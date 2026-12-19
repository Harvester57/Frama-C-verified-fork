(* Frama-C proxy plugin for CIL-native per-function verified Eva domain and
   partitioning heuristics.
   Exposes:
     -verified-heuristic-mode {off,suggest,combine,apply} (default: off)
     -verified-heuristic-tier {tier0,tier1}               (default: tier0)
     -verified-heuristic-dump-features <path>             (default: "")
     -verified-heuristic-max-unroll <n>                   (default: 64)
     -verified-heuristic-max-slevel <n>                   (default: 64)
     -verified-heuristic-max-domains <n>                  (default: 4)
     -verified-heuristic-max-total-domains <n>            (default: 24)
     -verified-heuristic-max-combine-unroll <n>           (default: 16)
     -verified-heuristic-use-verified-domains             (default: true)

   When mode is "off" and dump-features is empty, this plugin performs zero
   work (no AST computation, no parameter writes, no AST annotations) so
   existing Frama-C and verified-fork test suites incur zero overhead or drift.
   Sits strictly outside the verification TCB. *)

open Frama_c_kernel
open Cil_types

module Self = Plugin.Register (struct
  let name = "Verified Heuristics"
  let shortname = "verified-heuristic"
  let help =
    "CIL-native per-function verified Eva domain and partitioning heuristics"
end)

module Mode = Self.String (struct
  let option_name = "-verified-heuristic-mode"
  let default = "off"
  let arg_name = "off|suggest|combine|apply"
  let help =
    "Heuristic operating mode: off (complete no-op), suggest (print \
     recommended flags), combine (apply per-function domains, bounded \
     slevel, and clamped -eva-auto-loop-unroll / UnrollAuto), or apply \
     (apply per-function domains, bounded slevel, and in-memory CIL AST \
     partitioning annotations)."
end)
let () = Mode.set_possible_values [ "off"; "suggest"; "combine"; "apply" ]

module Tier = Self.String (struct
  let option_name = "-verified-heuristic-tier"
  let default = "tier0"
  let arg_name = "tier0|tier1"
  let help =
    "Predictor tier: tier0 (deterministic static CIL predicate rules) or \
     tier1 (compiled pure-OCaml GBDT ensemble)."
end)
let () = Tier.set_possible_values [ "tier0"; "tier1" ]

module DumpFeatures = Self.String (struct
  let option_name = "-verified-heuristic-dump-features"
  let default = ""
  let arg_name = "file"
  let help =
    "Write extracted CIL function/loop/branch features as deterministic JSON \
     (schema v2.0) to <file> for offline labeling and Tier 1 GBDT training."
end)

module MaxUnroll = Self.Int (struct
  let option_name = "-verified-heuristic-max-unroll"
  let default = 64
  let arg_name = "n"
  let help = "Fail-closed upper bound on heuristic loop unroll factor."
end)
let () = MaxUnroll.set_range ~min:0 ~max:256

module MaxSlevel = Self.Int (struct
  let option_name = "-verified-heuristic-max-slevel"
  let default = 64
  let arg_name = "n"
  let help = "Fail-closed upper bound on heuristic per-function slevel."
end)
let () = MaxSlevel.set_range ~min:0 ~max:256

module MaxDomains = Self.Int (struct
  let option_name = "-verified-heuristic-max-domains"
  let default = 4
  let arg_name = "n"
  let help = "Fail-closed maximum number of extra domains per function."
end)
let () = MaxDomains.set_range ~min:0 ~max:8

module MaxTotalDomains = Self.Int (struct
  let option_name = "-verified-heuristic-max-total-domains"
  let default = 24
  let arg_name = "n"
  let help =
    "Fail-closed program-wide budget on total (function, domain) assignments."
end)
let () = MaxTotalDomains.set_range ~min:0 ~max:256

module MaxCombineUnroll = Self.Int (struct
  let option_name = "-verified-heuristic-max-combine-unroll"
  let default = 16
  let arg_name = "n"
  let help =
    "Fail-closed upper bound on global -eva-auto-loop-unroll in combine mode."
end)
let () = MaxCombineUnroll.set_range ~min:0 ~max:64

module UseVerifiedDomains = Self.True (struct
  let option_name = "-verified-heuristic-use-verified-domains"
  let help =
    "Target Rocq-verified Eva domains (verified-*) instead of vanilla domain \
     names when suggesting or applying per-function domain activations."
end)

let heuristic_emitter =
  Emitter.create
    "Verified_heuristics"
    [ Emitter.Code_annot ]
    ~correctness:[]
    ~tuning:
      [
        Mode.parameter;
        Tier.parameter;
        MaxUnroll.parameter;
        MaxSlevel.parameter;
        MaxDomains.parameter;
        MaxTotalDomains.parameter;
        MaxCombineUnroll.parameter;
        UseVerifiedDomains.parameter;
      ]

(* --- Helpers for suggestion formatting & safe application ---------------- *)

let build_caps () : Heuristic_model.safety_caps =
  {
    Heuristic_model.max_unroll = MaxUnroll.get ();
    max_slevel = MaxSlevel.get ();
    max_domains_per_fn = MaxDomains.get ();
    max_splits_per_fn = Heuristic_model.default_caps.max_splits_per_fn;
    max_total_domains = MaxTotalDomains.get ();
    max_auto_unroll_combine = MaxCombineUnroll.get ();
  }

let domain_flag_entries ~(verified : bool) (preds : Heuristic_model.func_prediction list)
    : (string * string list) list =
  let by_dom : (string, string list) Hashtbl.t = Hashtbl.create 16 in
  List.iter (fun fp ->
    List.iter (fun d ->
      let dname = Heuristic_model.eva_domain_name ~verified d in
      let prev = Option.value ~default:[] (Hashtbl.find_opt by_dom dname) in
      Hashtbl.replace by_dom dname (fp.Heuristic_model.fp_name :: prev)
    ) fp.Heuristic_model.fp_domains
  ) preds;
  Hashtbl.fold (fun d fns acc ->
    (d, List.sort_uniq String.compare fns) :: acc
  ) by_dom []
  |> List.sort (fun (a, _) (b, _) -> String.compare a b)

let log_suggestions
    ~(verified : bool)
    (preds : Heuristic_model.func_prediction list) : unit =
  let dom_entries = domain_flag_entries ~verified preds in
  let dom_args =
    List.concat_map (fun (d, fns) ->
      List.map (fun fn -> Printf.sprintf "%s:%s" d fn) fns
    ) dom_entries
  in
  if dom_args <> [] then
    Self.result
      "Suggested per-function domains: -eva-domains-function %s"
      (String.concat "," dom_args)
  else
    Self.result "Suggested per-function domains: (cvalue baseline only)";

  let slevel_args =
    List.filter_map (fun fp ->
      if fp.Heuristic_model.fp_slevel > 0 then
        Some (Printf.sprintf "%s:%d" fp.Heuristic_model.fp_name fp.Heuristic_model.fp_slevel)
      else None
    ) preds
  in
  if slevel_args <> [] then
    Self.result
      "Suggested per-function slevel: -eva-slevel-function %s"
      (String.concat "," slevel_args);

  List.iter (fun fp ->
    if fp.Heuristic_model.fp_loops <> [] || fp.Heuristic_model.fp_branches <> [] then
      let loops_s =
        List.map (fun ld ->
          if ld.Heuristic_model.ld_auto then
            Printf.sprintf "sid:%d->unroll_auto(%d)"
              ld.Heuristic_model.ld_sid ld.Heuristic_model.ld_unroll
          else
            Printf.sprintf "sid:%d->unroll(%d)"
              ld.Heuristic_model.ld_sid ld.Heuristic_model.ld_unroll
        ) fp.Heuristic_model.fp_loops
        |> String.concat ", "
      in
      let branches_s =
        List.map (fun bd ->
          Printf.sprintf "sid:%d->split" bd.Heuristic_model.bd_sid
        ) fp.Heuristic_model.fp_branches
        |> String.concat ", "
      in
      Self.result
        "Suggested directives for %s: loops=[%s] branches=[%s]"
        fp.Heuristic_model.fp_name loops_s branches_s
  ) preds

let local_domain_mode : Eva__Domain_mode.mode =
  {
    Eva__Domain_mode.current = { Eva__Domain_mode.read = true; write = true };
    calls = { Eva__Domain_mode.read = false; write = false };
  }

let apply_per_function_domains
    ~(verified : bool)
    (preds : Heuristic_model.func_prediction list) : int =
  let by_dom = domain_flag_entries ~verified preds in
  let applied_pairs = ref 0 in
  List.iter (fun (dom_name, fn_names) ->
    (* Skip if domain is already globally enabled by the user. *)
    if not (Eva.Parameters.Domains.mem dom_name) then (
      let existing =
        try Eva.Parameters.DomainsFunction.find dom_name with Not_found -> []
      in
      let existing_ids =
        List.map (fun (kf, _) -> Kernel_function.get_id kf) existing
      in
      let new_entries =
        List.filter_map (fun fn ->
          try
            let kf = Globals.Functions.find_by_name fn in
            let id = Kernel_function.get_id kf in
            if List.mem id existing_ids then None
            else (
              incr applied_pairs;
              Some (kf, local_domain_mode))
          with Not_found -> None
        ) fn_names
      in
      if new_entries <> [] then (
        try Eva.Parameters.DomainsFunction.add (dom_name, new_entries)
        with exn ->
          Self.warning
            "Skipping per-function domain '%s' (fail-closed): %s"
            dom_name (Printexc.to_string exn)))
  ) by_dom;
  !applied_pairs

let apply_per_function_slevel
    (preds : Heuristic_model.func_prediction list) : int =
  let global_slevel = Eva.Parameters.SLevel.get () in
  let count = ref 0 in
  List.iter (fun fp ->
    if fp.Heuristic_model.fp_slevel > global_slevel then (
      try
        let kf = Globals.Functions.find_by_name fp.Heuristic_model.fp_name in
        if not (Eva.Parameters.SlevelFunction.mem kf) then (
          Eva.Parameters.SlevelFunction.add (kf, fp.Heuristic_model.fp_slevel);
          incr count)
      with _ -> ())
  ) preds;
  !count

(* In-place CIL AST visitor injecting bounded loop-unroll and conditional-split
   directives via Eva.Eva_annotations without touching files on disk. *)
let inject_ast_directives
    ~(combine_mode : bool)
    (preds : Heuristic_model.func_prediction list)
    (ast : Cil_types.file) : int * int =
  let loop_map : (int, int * bool) Hashtbl.t = Hashtbl.create 32 in
  let split_set : (int, unit) Hashtbl.t = Hashtbl.create 32 in
  List.iter (fun fp ->
    List.iter (fun ld ->
      if ld.Heuristic_model.ld_unroll > 0 then
        Hashtbl.replace
          loop_map
          ld.Heuristic_model.ld_sid
          (ld.Heuristic_model.ld_unroll, ld.Heuristic_model.ld_auto)
    ) fp.Heuristic_model.fp_loops;
    if not combine_mode then
      List.iter (fun bd ->
        if bd.Heuristic_model.bd_split then
          Hashtbl.replace split_set bd.Heuristic_model.bd_sid ()
      ) fp.Heuristic_model.fp_branches
  ) preds;

  let unrolls_added = ref 0 in
  let splits_added = ref 0 in
  let vis =
    object
      inherit Visitor.frama_c_inplace

      method! vstmt_aux s =
        (match Hashtbl.find_opt loop_map s.sid with
         | Some (n, is_auto) when n > 0 ->
           if Eva.Eva_annotations.get_unroll_annot s = [] then (
             let loc = Cil_datatype.Stmt.loc s in
             let annot =
               if combine_mode || is_auto then Eva.Eva_annotations.UnrollAuto n
               else Eva.Eva_annotations.UnrollAmount (Logic_const.tinteger ~loc n)
             in
             (try
                Eva.Eva_annotations.add_unroll_annot ~emitter:heuristic_emitter s annot;
                incr unrolls_added
              with exn ->
                Self.warning
                  "Skipping loop unroll on sid %d (fail-closed): %s"
                  s.sid (Printexc.to_string exn)))
         | _ -> ());
        if Hashtbl.mem split_set s.sid then (
          if Eva.Eva_annotations.get_flow_annot s = [] then (
            let annot =
              Eva.Eva_annotations.FlowSplit
                (Eva.Eva_annotations.ConditionalCases, Eva.Eva_annotations.Static)
            in
            try
              Eva.Eva_annotations.add_flow_annot ~emitter:heuristic_emitter s annot;
              incr splits_added
            with exn ->
              Self.warning
                "Skipping branch split on sid %d (fail-closed): %s"
                s.sid (Printexc.to_string exn)));
        Cil.DoChildren
    end
  in
  if Hashtbl.length loop_map > 0 || Hashtbl.length split_set > 0 then
    Visitor.visitFramacFileSameGlobals vis ast;
  (!unrolls_added, !splits_added)

(* --- Main hook (executed after CLI configuring, before Eva.Analysis) ----- *)

let run_heuristics () : unit =
  let mode_str = Mode.get () in
  let dump_path = DumpFeatures.get () in
  (* Strict no-op when mode=off and no feature dump is requested. *)
  if String.equal mode_str "off" && String.equal dump_path "" then ()
  else if Kernel.Files.get () = [] && not (Ast.is_computed ()) then ()
  else (
    Ast.compute ();
    let ast = Ast.get () in

    let t0 = Unix.gettimeofday () in
    let file_feats = Cil_features.extract_file ast in
    let t1 = Unix.gettimeofday () in
    let extract_ms = (t1 -. t0) *. 1000.0 in

    if not (String.equal dump_path "") then (
      Cil_features.write_json_file ~path:dump_path ~extract_ms file_feats;
      Self.result
        "Dumped CIL features for %d functions to %s (extract_ms=%.2f)"
        (List.length file_feats.Cil_features.ff_functions)
        dump_path
        extract_ms);

    if not (String.equal mode_str "off") then (
      let tier = Heuristic_model.tier_of_string (Tier.get ()) in
      let caps = build_caps () in
      let verified = UseVerifiedDomains.get () in

      let t_inf0 = Unix.gettimeofday () in
      let preds = Heuristic_model.predict_file ~tier ~caps file_feats in
      let t_inf1 = Unix.gettimeofday () in
      let infer_ms = (t_inf1 -. t_inf0) *. 1000.0 in

      let t_app0 = Unix.gettimeofday () in
      let (domains_applied, unrolls_applied, splits_applied, slevels_applied) =
        match mode_str with
        | "suggest" ->
          log_suggestions ~verified preds;
          let dom_n =
            List.fold_left (fun acc fp -> acc + List.length fp.Heuristic_model.fp_domains) 0 preds
          in
          let lp_n =
            List.fold_left (fun acc fp -> acc + List.length fp.Heuristic_model.fp_loops) 0 preds
          in
          let br_n =
            List.fold_left (fun acc fp -> acc + List.length fp.Heuristic_model.fp_branches) 0 preds
          in
          let sl_n =
            List.fold_left (fun acc fp -> if fp.Heuristic_model.fp_slevel > 0 then acc + 1 else acc) 0 preds
          in
          (dom_n, lp_n, br_n, sl_n)
        | "combine" ->
          let dom_n = apply_per_function_domains ~verified preds in
          let sl_n = apply_per_function_slevel preds in
          (* Never propagate an unclamped single-function unroll factor to
             global AutoLoopUnroll (which caused oscs_chrony timeouts and
             tweetnacl slowdowns). Clamp global AutoLoopUnroll strictly to
             <= min(max_auto_unroll_combine, 16) and further to <= 8 whenever
             Multidim is active on any function in the file. *)
          let any_multidim =
            List.exists
              (fun fp -> List.mem Heuristic_model.Multidim fp.Heuristic_model.fp_domains)
              preds
          in
          let max_pred_unroll =
            List.fold_left (fun acc fp ->
              List.fold_left (fun a ld -> max a ld.Heuristic_model.ld_unroll) acc fp.Heuristic_model.fp_loops
            ) 0 preds
          in
          let combine_cap =
            let base =
              min caps.Heuristic_model.max_unroll
                (min caps.Heuristic_model.max_auto_unroll_combine 16)
            in
            if any_multidim then min base 8 else base
          in
          if max_pred_unroll > 0 && combine_cap > 0 && Eva.Parameters.AutoLoopUnroll.get () = 0 then
            Eva.Parameters.AutoLoopUnroll.set (min combine_cap max_pred_unroll);
          let (u_n, s_n) = inject_ast_directives ~combine_mode:true preds ast in
          (dom_n, u_n, s_n, sl_n)
        | "apply" ->
          let dom_n = apply_per_function_domains ~verified preds in
          let sl_n = apply_per_function_slevel preds in
          let (u_n, s_n) = inject_ast_directives ~combine_mode:false preds ast in
          (dom_n, u_n, s_n, sl_n)
        | _ -> (0, 0, 0, 0)
      in
      let t_app1 = Unix.gettimeofday () in
      let apply_ms = (t_app1 -. t_app0) *. 1000.0 in
      let total_ms = (t_app1 -. t0) *. 1000.0 in
      Self.result
        "mode=%s tier=%s funcs=%d domains_assigned=%d unrolls=%d splits=%d slevels=%d extract_ms=%.2f infer_ms=%.2f apply_ms=%.2f total_ms=%.2f"
        mode_str
        (Heuristic_model.string_of_tier tier)
        (List.length file_feats.Cil_features.ff_functions)
        domains_applied
        unrolls_applied
        splits_applied
        slevels_applied
        extract_ms
        infer_ms
        apply_ms
        total_ms))

let () = Cmdline.run_after_setting_files (fun _ -> run_heuristics ())

let registered : bool = true
