(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Mt_thread

(* Mthread registers once and for all a few callbacks inside the value
   analysis. Depending on whether the plugin is active and the mthread analysis
   has not already been computed, the callbacks are set to functions that
   do nothing, or to real functions
*)

let no_hook = fun _ _ _ _ -> ()
let ref_hook_call_function = ref no_hook
let ref_hook_end_function = ref no_hook

let () = Cvalue_callbacks.register_call_hook
    (fun args -> !ref_hook_call_function args)

let () = Cvalue_callbacks.register_call_results_hook
    (fun args -> !ref_hook_end_function args)

(* Conversion from the simplified type of an mthread function into one suitable
   as a hook *)
let wrap_builtin analysis builtin = fun state args ->
  let state, res =
    try builtin analysis state args
    with Mt_analysis_hooks.Hook_failure res ->
      state, Some (Mt_memory.int_to_value res)
  in
  Builtins.Full
    { c_values = [res, state];
      c_clobbered = Base.SetLattice.bottom;
      c_assigns = None;
      cacheable = NoCacheCallers;
    }

let wrap_multi_builtin analysis builtin = fun state args ->
  let c_values =
    try builtin analysis state args
    with Mt_analysis_hooks.Hook_failure res ->
      [ Some (Mt_memory.int_to_value res), state ]
  in
  Builtins.Full
    { c_values;
      c_clobbered = Base.SetLattice.bottom;
      c_assigns = None;
      cacheable = NoCacheCallers;
    }

let register_hooks analysis =
  ref_hook_call_function := Mt_analysis_hooks.catch_functions_calls analysis;
  ref_hook_end_function := Mt_analysis_hooks.catch_functions_record analysis;
  let register (name, builtin) =
    wrap_builtin analysis builtin
    |> Builtins.register_builtin name
  in
  List.iter register Mt_analysis_hooks.mthread_builtins;
  let register_multi (name, builtin) =
    wrap_multi_builtin analysis builtin
    |> Builtins.register_builtin name
  in
  List.iter register_multi Mt_analysis_hooks.mthread_multi_builtins

let register_no_hooks () =
  ref_hook_call_function := no_hook;
  ref_hook_end_function := no_hook;
  let register (name, _builtin) =
    let builtin _state _args =
      Self.abort
        "Builtin %s requires -mthread parameter \
         for the analysis of concurrent programs." name
    in
    Builtins.register_builtin name builtin
  in
  List.iter register Mt_analysis_hooks.mthread_builtins;
  List.iter register Mt_analysis_hooks.mthread_multi_builtins

(** Registers Mthread builtins so that they appear in the builtins list,
    even if Mthread has not been enabled yet. *)
let () = register_no_hooks ()


let check_options () =
  if not (Mt_options.ConcatDotFilesTo.is_empty ()) &&
     not (Mt_options.ExtractModels.mem "html") then
    Self.error "Option %S needs option \"%s html\" to work."
      Mt_options.ConcatDotFilesTo.option_name
      Mt_options.ExtractModels.option_name

let make_analysis_state () =
  Mt_analysis_hooks.reset_join_state ();
  (* We create the record containing the state of the analysis (which must
     remain unique, as it is used to define the callback for the value
     analysis.)

     For the current thread field, we use a dummy main thread, that will get
     overwritten once the real one is determined *)
  let f_main = fst @@ Globals.entry_point () in
  let dummy_main_thread =
    Mt_analysis_hooks.main_thread f_main Cvalue.Model.empty_map in
  {
    all_threads = Thread.Hashtbl.create 17;
    all_mutexes = Mutex.Set.empty;
    all_queues = Mqueue.Set.empty;
    iteration = 0;
    curr_thread = dummy_main_thread;
    main_thread = dummy_main_thread;
    curr_events_stack = [];
    memexec_cache = Datatype.Int.Hashtbl.create 16;
    curr_stack = Callstack.init ~thread:Thread.main_id ~entry_point:f_main;
    concurrent_accesses = Memory_zone.bottom;
    precise_concurrent_accesses = Memory_zone.bottom;
    concurrent_accesses_by_nodes = [];
  }

let pre_analysis () =
  if Mt_options.Enabled.get ()
  then begin
    Self.warning ~wkey:Log_key.warn_experimental
      "Analysis of concurrent programs is an experimental feature.";
    Mt_lib.check_mthread_library ();
    check_options ();
    let analysis = make_analysis_state () in
    register_hooks analysis;
    (* Let Eva know about interrupt handlers. *)
    Thread.register_interrupt_handlers (Mt_options.InterruptHandlers.get ());
    Some analysis
  end else begin
    register_no_hooks ();
    None
  end

(* Print information about shared memory detected by the analysis. *)
let print_shared_memory analysis =
  Self.result ~mkey:Log_key.shared_memory_zone
    "@[<hov 2>Shared memory:@ %a@]"
    Memory_zone.pretty analysis.precise_concurrent_accesses;
  let precise_accesses = analysis.concurrent_accesses_by_nodes in
  let mutexes = Mt_mutexes.mutexes_protecting_zones' precise_accesses in
  Self.result ~mkey:Log_key.shared_memory_mutex
    "@[<v 2>Mutexes protecting access to shared memory:@ %a@]"
    Mt_mutexes_types.MutexesByZone.pretty mutexes;
  if Self.is_message_category_enabled Log_key.shared_memory_mutex_details then
    let protections = Mt_mutexes.check_protection analysis precise_accesses in
    Self.result ~mkey:Log_key.shared_memory_mutex_details
      "@[<v 2>Detailed shared memory protections:@ %a@]"
      Mt_mutexes.pretty_protections protections;
    let ill_protected = Mt_mutexes.ill_protected precise_accesses protections in
    let need_sync = Mt_mutexes.need_sync ill_protected in
    if need_sync <> [] then
      (* Sort statements before printing *)
      let cmp (stmt1, _) (stmt2, _) = Cil_datatype.Stmt.compare stmt1 stmt2 in
      let need_sync = List.sort cmp need_sync in
      let pp fmt (stmt, z) =
        Format.fprintf fmt "@[%a (for %a)@]"
          Fileloc.pretty (Cil_datatype.Stmt.loc stmt)
          Memory_zone.pretty z
      in
      Self.result ~mkey:Log_key.shared_memory_mutex_details
        "Statements needing manual synchronisation@.%a"
        (Pretty_utils.pp_list ~pre:"@[<v>" ~sep:"@ " ~suf:"@]" pp) need_sync

(* Does at least one mutex protects all accesses from [access_set]? *)
let is_protected access_set =
  let exception Unprotected in
  (* Computes the intersection of surely locked mutexes for all accesses.
     If it is empty, then [access_set] is not guaranteed to be protected. *)
  let inter_locked_mutex (_rw, node, _thread) acc =
    let mutexes = Mt_cfg_types.(node.cfgn_context.locked_mutexes) in
    let locked = Mt_types.MutexPresence.only_present mutexes in
    let acc = Option.fold ~none:locked ~some:(Mutex.Set.inter locked) acc in
    if Mutex.Set.is_empty acc then raise Unprotected;
    Some acc
  in
  let fold = Mt_cfg_types.SetNodeIdAccess.fold in
  try ignore (fold inter_locked_mutex access_set None); true
  with Unprotected -> false

(* List data races detected by the analysis. *)
let print_data_races analysis =
  let concurrent_accesses = analysis.concurrent_accesses_by_nodes in
  let is_unprotected (_zone, access_set) = not (is_protected access_set) in
  let unprotected_accesses = List.filter is_unprotected concurrent_accesses in
  let is_write_only (_zone, access_set) =
    let is_read (rw, _, _) = Mt_types.RW.is_read rw in
    not (Mt_cfg_types.SetNodeIdAccess.exists is_read access_set)
  in
  let ww_accesses, rw_accesses =
    List.partition is_write_only unprotected_accesses
  in
  Self.result ~mkey:Log_key.data_races
    "@[<v 2>Possible read/write data races:@ %a@]"
    Mt_mutexes.pretty_with_mutexes rw_accesses;
  if Mt_options.WriteWriteRaces.get () then
    Self.result ~mkey:Log_key.data_races
      "@[<v 2>Possible write/write data races:@ %a@]"
      Mt_mutexes.pretty_with_mutexes ww_accesses


let post_analysis analysis =
  if not (Mt_thread.needs_recomputation analysis) then
    Self.feedback ~mkey:Log_key.thread_fixpoint
      "Analysis performed in %d iterations" analysis.iteration
  else
    Self.warning
      "@[<hov>Analysis stopped after %d iterations.@ %a@]"
      analysis.iteration
      Mt_thread.pretty_recompute_reasons analysis;

  print_shared_memory analysis;
  print_data_races analysis;

  (* In the cfgs, mark whether the accesses are concurrent or not,
      and remove superfluous node *)
  Mt_analysis_fixpoint.mark_shared_nodes_kind analysis;

  (* Printing results to files *)
  Mt_options.ExtractModels.iter
    (fun s ->
       Self.debug "Outputting model for %s." s;
       (match s with
        | "html" -> Mt_outputs.Html.output_threads analysis;
        | _ -> Self.error "Unknown model %s specified" s;
       );
       Self.debug "%s output done." (String.capitalize_ascii s);
    );

  Mt_summary.compute analysis

let () =
  (* Automatically add Mthread shared directory to the include path and add the
     threads lib to the parsed sources if either -mt-threads-lib or -mthread
     is used.
     We do a best effort to add the stubbed files to the list of our files.
     This should work even if a plugin requests the computation of
     the AST before we have started running *)
  Cmdline.run_after_setting_files
    (fun _l ->
       if Mt_options.ThreadsLib.is_set () || Mt_options.Enabled.get () then
         Mt_lib.load_threads_library (Mt_options.ThreadsLib.get ()))

let () =
  (* Check that the threads lib stays consistent if the AST has already been
     computed with a specific variant. *)
  Mt_options.ThreadsLib.add_set_hook
    (fun old_value new_value ->
       if old_value <> new_value && Ast.is_computed () then
         Self.warning
           "Ignoring option %s specified after parsing."
           Mt_options.ThreadsLib.option_name)
