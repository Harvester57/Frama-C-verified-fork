(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Cil_datatype

open Pdg_types
open PdgIndex

open Reason_graph

(** Computation of the PDG nodes that are impacted by the "execution"
    of some initial PDG nodes. This is implemented as a forward
    inter-procedural analysis on top of the PDG plugin. *)

module NS = Pdg_aux.NS
type nodes = NS.t
module NM = PdgTypes.Node.Map
module KFS = Kernel_function.Hptset
module KFM = Kernel_function.Map
let kfmns_find_default key m =
  try KFM.find key m
  with Not_found -> NS.empty

(* Data associated to PDG nodes that are impacted, and that have not been
   treated yet. *)
type todo = {
  kf: kernel_function (* kernel_function in which the node can be found *);
  pdg: PdgTypes.Pdg.t (* pdg of this kernel_function *);
  zone: Memory_zone.t (* fragment of the node that is impacted *);
  init: bool (* is this node in the worklist only because it is part of the
                nodes initially selected as source? The initial nodes are not
                in the final result, but must be present in intermediate
                results for technical reasons *);
}
(* Nodes that are impacted, and that will have to be considered at some point.*)
and todolist = todo NM.t

(* All nodes that have been found to be impacted. Presented as a map from
   Kf, because this information cannot be recovered from the PDG nodes.
   (Also, this speeds up some operations *)
type result = nodes KFM.t

(* Modelization of a call. The first function (the caller) calls the second
   (the callee) at the given statement. *)
module KfKfCall = Datatype.Triple_with_collections
    (Kernel_function)(Kernel_function)(Cil_datatype.Stmt)

(** Worklist maintained by the plugin to build its results *)
type worklist = {
  mutable todo: todolist (** nodes that are impacted, but that have not been
                             propagated yet. *);

  mutable result: result (** impacted nodes. This field only grows.
                             An invariant is that nodes in [todolist] are not already in [result],
                             except with differing [init] fields. *);

  mutable downward_calls: Pdg_aux.call_interface KfKfCall.Map.t
(** calls for which an input may be impacted. If so, we must compute the
    impact within the called function. For each call, we associate to each
    PDG input of the callee the nodes that define the input in the caller.
    The contents of this field grow. *);

  mutable callers: KFS.t (** all the callers of the functions in which the
                             initial nodes are located. Constant after initialization, used to
                             initialize [upward_calls] below. *);

  mutable upward_calls:  Pdg_aux.call_interface Lazy.t KfKfCall.Map.t
(** calls for which an output may be impacted. If so, we must compute the
    impact after the call in the caller (which is part of the [callers]
    field by construction). For each output node at the call point in the
    caller, associate all the nodes of the callee that define this output.
    The field is lazy: if the impact "dies" before before reaching the call,
    we may avoid a costly computation. Constant once initialized. *);

  mutable fun_changed_downward: KFS.t (** Functions in which a new pdg node has
                                          been found since the last iteration. The impact on downward calls with
                                          those callers will have to be computed again. *);

  mutable downward_scanned: KFS.t (** Functions whose callsites have already been
                                      registered in [downward_calls]. *);

  mutable fun_changed_upward: KFS.t  (** Functions in which a new pdg node has
                                         been found. The impact on upward calls to those callees
                                         will have to be computed again. *);

  skip: Memory_zone.t (** Locations for which the impact is
                             dismissed. Nodes that involve only those zones
                             are skipped. Constant after initialization *);

  mutable initial_nodes: nodes KFM.t
(** Nodes that are part of the initial impact query, or directly
    equivalent to those (corresponding nodes in a caller). *);

  mutable unimpacted_initial: nodes KFM.t
(** Initial nodes (as defined above) that are not "self-impacting"
    so far. Those nodes will not be part of the final results. *);

  mutable reason: reason_graph
(** Reasons why nodes in [result] are marked as impacted. *);

  compute_reason: bool (** compute the field [reason]; may be costly *);
}

(** Extract the node of the kf that are only part of the initial impact *)
let unimpacted_initial_by_kf wl kf =
  kfmns_find_default kf wl.unimpacted_initial

(** Extract the current results for a given function *)
let result_by_kf wl kf =
  kfmns_find_default kf wl.result

let result_to_node_origin (r: result) : Reason_graph.nodes_origin =
  KFM.fold
    (fun kf ns acc ->
       NS.fold (fun (n, _) acc -> PdgTypes.Node.Map.add n kf acc) ns acc)
    r PdgTypes.Node.Map.empty

let initial_to_node_set (init: nodes KFM.t) : NS.t =
  KFM.fold (fun _  -> NS.union) init NS.empty

(* -------------------------------------------------------------------------- *)
(* --- Adding nodes to the worklist, or to the results                    --- *)
(* -------------------------------------------------------------------------- *)

(** Mark that [n] comes from an indirect impact, ie. remove it from the
    set of initial nodes that are not impacted. *)
let remove_from_unimpacted_initial wl kf (n, z) =
  let unimpacted = unimpacted_initial_by_kf wl kf in
  if NS.mem' (n, z) unimpacted then begin
    Options.debug ~level:2 "node of initial impact %a is indirectly impacted"
      PdgTypes.Node.pretty n;
    wl.unimpacted_initial <-
      KFM.add kf (NS.remove n unimpacted) wl.unimpacted_initial;
  end
;;

(** Add a node to the sets of impacted nodes. Update the various fields
    of the worklist that need it. [init] indicates that the node
    is added only because it belongs to the set of initial nodes. *)
let add_to_result wl n kf init =
  if init = false then remove_from_unimpacted_initial wl kf n;
  (* if useful, mark that a new node was found in [kf] *)
  if not (KFS.mem kf wl.fun_changed_downward) then
    (* wl.fun_changed_upward is not updated, because we merge
       wl.fun_changed_downward with wl.fun_changed_upward when needed *)
    wl.fun_changed_downward <- KFS.add kf wl.fun_changed_downward;
  let set = result_by_kf wl kf in
  let s' = NS.add' n set in
  wl.result <- KFM.add kf s' wl.result

(** return [true] if the location in [n] is contained in [skip], in which
    case the node should be skipped entirely *)
let node_to_skip skip n =
  match Pdg.Api.node_key n with
  | Key.SigKey (Signature.In (Signature.InImpl z))
  | Key.SigKey (Signature.Out (Signature.OutLoc z))
  | Key.SigCallKey (_, Signature.In (Signature.InImpl z))
  | Key.SigCallKey (_, Signature.Out (Signature.OutLoc z)) ->
    Memory_zone.equal Memory_zone.bottom
      (Memory_zone.diff z skip)
  | _ -> false

let filter_node_kind_verified n z =
  let module Fps_rocq = Frama_c_verified_v4_cores.From_pdg_slicing_core_rocq in
  let z_rocq = if Memory_zone.is_bottom z then [] else [Z.zero] in
  let kind =
    match Pdg.Api.node_key n with
    | Key.SigKey (Signature.In Signature.InCtrl) -> Fps_rocq.INK_InCtrl Z.zero
    | _ -> Fps_rocq.INK_Stmt Z.zero
  in
  Fps_rocq.api_impact_filter kind z_rocq

(** Auxiliary function, used to refuse some nodes that should not go in
    the results *)
let filter wl (n, z) =
  match Pdg.Api.node_key n with
  | Key.SigKey (Signature.In Signature.InCtrl) ->
    filter_node_kind_verified n z
  | Key.VarDecl _ -> false
  (* do not consider variable declarations. This is probably impossible
     in a forward analysis anyway. *)
  | _ ->
    filter_node_kind_verified n z &&
    if node_to_skip wl.skip n then (
      Options.debug ~once:true ~level:2 "skipping node %a as required"
        PdgTypes.Node.pretty n;
      false)
    else true

(** Add a new edge in the graph explaining the results *)
let add_to_reason wl ~nsrc ~ndst rt =
  if wl.compute_reason && filter wl ndst then
    let reason = Reason.Set.add (fst nsrc, fst ndst, rt) wl.reason in
    Options.debug ~level:2 "@[<hov 4>Adding %a@ because of@ %a/%a@]"
      Pdg_aux.pretty_node ndst Reason_graph.ReasonType.pretty rt
      Pdg_aux.pretty_node nsrc;
    wl.reason <- reason
;;

(** Add some nodes to the [todo] field of the worklist, while enforcing some
    invariants. Some kind of pdg nodes must not appear in it, plus the nodes
    must not be in result already. *)
let merge_todo_init_verified cur_init cur_zone init zone =
  let module Fps_rocq = Frama_c_verified_v4_cores.From_pdg_slicing_core_rocq in
  let cur_z = if Memory_zone.is_bottom cur_zone then [] else [Z.zero] in
  let new_z =
    if Memory_zone.is_included zone cur_zone then cur_z
    else if Memory_zone.is_bottom zone then []
    else [Z.one]
  in
  let tm0 = [(Z.zero, Fps_rocq.{ te_init = cur_init; te_zone = cur_z })] in
  let tm1 = Fps_rocq.api_impact_add_todo tm0 Z.zero init new_z in
  Option.fold
    ~none:(cur_init && init)
    ~some:(fun e -> e.Fps_rocq.te_init)
    (Fps_rocq.todo_find tm1 Z.zero)

let add_to_do_aux ~init wl kf pdg (pn, zone as n) =
  if filter wl n then
    let pp fmt =
      Format.fprintf fmt "node %a (in %a)"
        Pdg_aux.pretty_node n Kernel_function.pretty kf;
    in
    let add init zone =
      let todo = { kf; pdg; init; zone } in
      wl.todo <- NM.add pn todo wl.todo
    in
    try
      let cur = NM.find pn wl.todo in
      (* Node is already in the todo list. Merge init and zone via
         Fps_rocq.api_impact_add_todo instead of overwriting cur.zone. *)
      let merged_init = merge_todo_init_verified cur.init cur.zone init zone in
      let merged_zone = Memory_zone.join cur.zone zone in
      if merged_init <> cur.init || not (Memory_zone.equal merged_zone cur.zone)
      then begin
        Options.debug ~level:2 "todo list node %t updated (init=%b)" pp merged_init;
        add merged_init merged_zone;
      end
    with Not_found ->
      (* Node is not in todo list. Check if it is already in results *)
      if NS.mem' n (result_by_kf wl kf) then begin
        (* Already in results. Check if [init] flag matches. *)
        if init = false && NS.mem' n (unimpacted_initial_by_kf wl kf) then begin
          (* TODO: check above *)
          (* Node was already there with [init=true] or with smaller .
             Compute impact again
             with [init=false] *)
          Options.debug ~level:2 "adding again node %t, with init=false" pp;
          add init zone
        end
      end
      else begin (* General case *)
        Options.debug ~level:2 "adding %t" pp;
        add init zone
      end
;;

(** Build the initial value of the [todo] field, from a list of initial nodes *)
let initial_to_do_list wl kf pdg nodes =
  List.iter (fun n -> add_to_do_aux ~init:true wl kf pdg n) nodes

(** Mark a new node as impacted, and simultaneously mark that it is equivalent
    to nodes that are all initial nodes *)
let add_to_do_part_of_initial wl kf pdg n =
  add_to_do_aux ~init:true wl kf pdg n;
  let initial_nodes = kfmns_find_default kf wl.initial_nodes in
  if not (NS.mem' n initial_nodes) then begin
    (* n has never been marked as initial. Mark it in both initial and
       unimpacted_initial fields (it may leave the second later) *)
    Options.debug ~level:2 "node %a is a part of the initial impact"
      Pdg_aux.pretty_node n;
    let unimpacted_kf = unimpacted_initial_by_kf wl kf in
    let new_unimpacted = NS.add' n unimpacted_kf in
    let new_initial = NS.add' n initial_nodes in
    wl.unimpacted_initial <- KFM.add kf new_unimpacted wl.unimpacted_initial;
    wl.initial_nodes <- KFM.add kf new_initial wl.initial_nodes;
  end
;;

(** From now on, most functions will pass [init = false] to [add_to_do_aux]. We
    define an alias instead *)
let add_to_do = add_to_do_aux ~init:false


(* -------------------------------------------------------------------------- *)
(* --- Basic propagation                                                  --- *)
(* -------------------------------------------------------------------------- *)

(** Purely intra-procedural propagation from one impacted node. Just follow
    the PDG once, for all kind of dependencies. *)
let intraprocedural_one_node wl (node, z as nsrc) kf pdg =
  Options.debug ~level:3 "intraprocedural part";
  PdgTypes.Pdg.fold_direct_codpds pdg
    (fun () (dpd, zopt) n ->
       (* Filter edge according to the subzone of the node that is impacted *)
       let follow = match zopt with
         | None -> true
         | Some z' -> Memory_zone.intersects z z'
       in
       if follow then begin
         (* YYY: is it possible to compute a refinement on this zone? *)
         let ndst = (n, Memory_zone.top) in
         add_to_reason wl ~nsrc ~ndst (Intraprocedural dpd);
         add_to_do wl kf pdg ndst;
       end
    ) () node;
  Options.debug ~level:3 "intraprocedural part done"


(* -------------------------------------------------------------------------- *)
(* --- Downward call propagation                                          --- *)
(* -------------------------------------------------------------------------- *)

(** Add a downward call to the worklist the first time it is encountered. This
    functions implicitly caches the mapping from the PDG nodes of the caller to
    the ones of the callee, as this information is expensive to compute *)
let add_downward_call wl (caller_kf, pdg) (called_kf, called_pdg) stmt =
  Options.debug ~level:3 "downward part";
  if not (KfKfCall.Map.mem (caller_kf, called_kf, stmt) wl.downward_calls) then
    let callee = (called_kf, called_pdg) in
    let deps = Pdg_aux.all_call_input_nodes ~caller:pdg ~callee stmt in
    wl.downward_calls <-
      KfKfCall.Map.add (caller_kf, called_kf, stmt) deps wl.downward_calls;
    Options.debug ~level:3 "downward part done"
  else
    Options.debug ~level:3 "empty downward part"
;;

(** Propagate impact from node [node] if it corresponds to a call statement.
    This is a partially inter-procedural propagation: some nodes of the
    callee are directly in the worklist, and the call is registered in the
    field [downward_calls]. *)
let downward_one_call_node wl (pnode, _ as node) caller_kf pdg =
  match Pdg.Api.node_key pnode with
  | Key.VarDecl _ (* never in the worklist *)
  | Key.CallStmt _ (* pdg returns a SigCallKey instead *)
    -> assert false

  | Key.SigKey _ | Key.Stmt _ | Key.Label _ ->
    (* Only intraprocedural part needed, done by
       [intraprocedural_one_node] *) ()

  | Key.SigCallKey(id, key) ->
    let stmt = Key.call_from_id id in
    let called_kfs = Eva.Results.callee stmt in
    List.iter
      (fun called_kf ->
         let called_pdg = Pdg.Api.get called_kf in
         let nodes_callee, pdg_ok =
           Options.debug ~level:3 "%a: considering call to %a"
             Pdg_aux.pretty_node node Kernel_function.pretty called_kf;
           try
             (match key with
              | Signature.In (Signature.InNum n) ->
                (try [Pdg.Api.find_input_node called_pdg n,
                      Memory_zone.top]
                 with Not_found -> [])
              | Signature.In Signature.InCtrl ->
                (try [Pdg.Api.find_entry_point_node called_pdg,
                      Memory_zone.top]
                 with Not_found -> [])
              | Signature.In (Signature.InImpl _) -> assert false
              | Signature.Out _ -> []
             ), true
           with
           | Pdg.Api.Top ->
             Options.warning
               "no precise pdg for function %s. \n\
                Ignoring this function in the analysis (potentially incorrect results)."
               (Kernel_function.get_name called_kf);
             [], false
           | Pdg.Api.Bottom ->
             (*Function that fails or never returns immediately *)
             [], false
           | Not_found -> assert false
         in
         Options.debug ~level:4 "Direct call nodes %a"
           (Pretty_utils.pp_list ~sep:" " Pdg_aux.pretty_node) nodes_callee;
         List.iter
           (fun n ->
              add_to_reason wl ~nsrc:node ~ndst:n InterproceduralDownward;
              add_to_do wl called_kf called_pdg n
           ) nodes_callee;
         if pdg_ok then
           add_downward_call wl (caller_kf, pdg) (called_kf, called_pdg) stmt
      ) called_kfs;
    Options.debug ~level:3 "propagation of call  %a done"
      Pdg_aux.pretty_node node



(* TODO: document *)
let zone_restrict set_src_impact =
  let aux (_, z) acc = Memory_zone.join z acc in
  NS.fold aux set_src_impact Memory_zone.bottom


(** Propagate impact for one call registered in [downward_calls].  If the set
    of impacted nodes in the caller intersect the nodes [deps] that define the
    input [node] of the call, add [node] to the impacted nodes. *)
let downward_one_call_inputs wl kf_caller kf_callee (node, deps)  =
  let results_for_kf_caller = result_by_kf wl kf_caller in
  if NS.intersects deps results_for_kf_caller then
    let inter = NS.inter deps results_for_kf_caller in
    let z = zone_restrict inter in
    let node' = (node, z) in
    NS.iter'
      (fun nsrc ->
         add_to_reason wl ~nsrc ~ndst:node' InterproceduralDownward)
      inter;
    add_to_do wl kf_callee (Pdg.Api.get kf_callee) node';
;;

let register_caller_downward_calls wl kf_caller =
  if not (KFS.mem kf_caller wl.downward_scanned) then begin
    wl.downward_scanned <- KFS.add kf_caller wl.downward_scanned;
    if Kernel_function.is_definition kf_caller &&
       not (Eva.Analysis.use_spec_instead_of_definition kf_caller) then begin
      let pdg_caller = Pdg.Api.get kf_caller in
      if not (PdgTypes.Pdg.is_top pdg_caller || PdgTypes.Pdg.is_bottom pdg_caller) then
        let fundec = Kernel_function.get_definition kf_caller in
        List.iter
          (fun stmt ->
             match stmt.skind with
             | Instr (Call _ | Local_init (_, ConsInit _, _))
               when Eva.Results.is_reachable stmt ->
               List.iter
                 (fun called_kf ->
                    let called_pdg = Pdg.Api.get called_kf in
                    if not (PdgTypes.Pdg.is_top called_pdg ||
                            PdgTypes.Pdg.is_bottom called_pdg) then
                      add_downward_call wl (kf_caller, pdg_caller)
                        (called_kf, called_pdg) stmt)
                 (Eva.Results.callee stmt)
             | _ -> ())
          fundec.sallstmts
    end
  end

(** Propagate impact for all calls registered in [downward_calls]. For each
    caller, if new impacted nodes have been found, try to propagate the call.
    Then, zero out the list of functions that must be considered again. *)
let downward_calls_inputs wl =
  KFS.iter (register_caller_downward_calls wl) wl.fun_changed_downward;
  let aux (kf_caller, kf_callee, _stmt) ldeps =
    if KFS.mem kf_caller wl.fun_changed_downward then begin
      Options.debug ~level:3 "Inputs from call %a -> %a"
        Kernel_function.pretty kf_caller Kernel_function.pretty kf_callee;
      List.iter (downward_one_call_inputs wl kf_caller kf_callee) ldeps;
      Options.debug ~level:3 "call done"
    end
  in
  KfKfCall.Map.iter aux wl.downward_calls;
  wl.fun_changed_downward <- KFS.empty


(* -------------------------------------------------------------------------- *)
(* --- Upward call propagation                                            --- *)
(* -------------------------------------------------------------------------- *)

(** Fill out the field [upward_calls] of the worklist. This is done by
    visiting (transitively) all the callers of functions in [kfs], and
    registering all the calls found this way. The callers found are added
    to the field [callers]. For each find, we find the nodes of the callee
    that define a given output in the caller using [Pdg_aux.all_call_out_nodes].
    [kfs] must be all the functions containing the initial nodes of the
    analysis. *)
let all_upward_callers wl kfs =
  let aux_call (caller, pdg_caller) (callee, pdg_callee) callsite =
    Options.debug ~level:2
      ~loc:(Cil_datatype.Stmt.loc callsite)
      "Found call %a -> %a"
      Kernel_function.pretty caller Kernel_function.pretty callee;
    let nodes =
      lazy (Pdg_aux.all_call_out_nodes ~callee:pdg_callee ~caller:pdg_caller
              callsite)
    in
    wl.upward_calls <-
      KfKfCall.Map.add (caller, callee, callsite) nodes wl.upward_calls
  in
  let rec fixpoint todo =
    try
      let kf = KFS.choose todo in
      let todo = KFS.remove kf todo in
      let todo =
        if not (KFS.mem kf wl.callers) then (
          Options.debug "Found caller %a" Kernel_function.pretty kf;
          let pdg_kf = Pdg.Api.get kf in
          List.fold_left
            (fun todo (caller, callsites) ->
               let pdg_caller = Pdg.Api.get caller in
               List.iter (aux_call (caller, pdg_caller) (kf, pdg_kf)) callsites;
               KFS.add caller todo
            ) todo (Eva.Results.callsites kf);
        )
        else todo
      in
      wl.callers <- KFS.add kf wl.callers;
      fixpoint todo
    with Not_found -> ()
  in
  fixpoint kfs

(** Upward propagation in all the callers. For all upward-registered calls,
    find if new impacted nodes have been found in the callee. If so, check if
    they intersect with the nodes of the callee defining the output. Then, mark
    the (caller) output node as impacted. At the end, zero out the list of
    function that must be examined again. *)
let upward_in_callers wl =
  let aux (caller, callee, _callsite) l =
    if KFS.mem callee wl.fun_changed_upward then
      List.iter
        (fun (n, nodes) ->
           let results_for_callee = result_by_kf wl callee in
           if NS.intersects nodes results_for_callee then
             let inter = NS.inter nodes results_for_callee in
             let unimpacted_callee = unimpacted_initial_by_kf wl callee in
             let init =
               NS.for_all' (fun n -> NS.mem' n unimpacted_callee) inter
             in
             let z = zone_restrict inter in
             let n = (n, z) in
             NS.iter' (fun nsrc ->
                 add_to_reason wl ~nsrc ~ndst:n InterproceduralUpward
               ) inter;
             if init then
               add_to_do_part_of_initial wl caller (Pdg.Api.get caller) n
             else
               add_to_do wl caller (Pdg.Api.get caller) n
        ) (Lazy.force l)
  in
  KfKfCall.Map.iter aux wl.upward_calls;
  wl.fun_changed_upward <- KFS.empty


(* -------------------------------------------------------------------------- *)
(* --- Initialization                                                     --- *)
(* -------------------------------------------------------------------------- *)

(** Compute the initial state of the worklist. *)
let initial_worklist ?(skip=Memory_zone.bottom) ?(reason=false) nodes kf =
  let initial =
    KFM.add kf
      (List.fold_left (fun s n -> NS.add' n s) NS.empty nodes)
      KFM.empty;
  in
  let wl = {
    todo = NM.empty;
    result = KFM.empty;
    downward_calls = KfKfCall.Map.empty;
    callers = KFS.empty;
    upward_calls = KfKfCall.Map.empty;
    initial_nodes = initial;
    unimpacted_initial = initial;
    fun_changed_downward = KFS.empty;
    downward_scanned = KFS.empty;
    fun_changed_upward = KFS.empty;
    skip = skip;
    reason = Reason.Set.empty;
    compute_reason = reason;
  }
  in
  (* Fill the [todo] field *)
  initial_to_do_list wl kf (Pdg.Api.get kf) nodes;
  let initial_callers =
    if Options.Upward.get () then KFS.singleton kf else KFS.empty
  in
  (* Fill the [callers] and [upward_calls] fields *)
  all_upward_callers wl initial_callers;
  wl

(** To compute the impact of a statement, find the initial PDG nodes that must
    be put in the worklist. The only subtlety consists in skipping input nodes
    on statements that are calls; otherwise, we would get an impact in the
    callees of the call. *)
let initial_nodes ~skip kf stmt =
  Options.debug ~level:3 "computing initial nodes for %d" stmt.sid;
  let pdg = Pdg.Api.get kf in
  if Eva.Results.is_reachable stmt then
    try
      let all = Pdg.Api.find_simple_stmt_nodes pdg stmt in
      let filter n = match PdgTypes.Node.elem_key n with
        | Key.SigCallKey (_, Signature.In _) -> false
        | _ -> not (node_to_skip skip n)
      in
      List.filter filter all
    with
    | PdgTypes.Pdg.Top ->
      Options.warning
        "analysis of %a is too imprecise, impact cannot be computed@."
        Kernel_function.pretty kf;
      []
    | Not_found -> assert false
  else begin
    Options.debug ~level:3 "stmt %d is dead. skipping." stmt.sid;
    []
  end

(* -------------------------------------------------------------------------- *)
(* --- Fixpoint                                                           --- *)
(* -------------------------------------------------------------------------- *)

(** Choose one node to process in the todo list, if one remains *)
let pick wl =
  try
    let (n, _ as r) = NM.choose wl.todo in
    wl.todo <- NM.remove n wl.todo;
    Some r
  with Not_found -> None


(** Empty the [todo] field of the worklist by applying as many basic steps as
    possible: intra-procedural steps, plus basic inter-procedural steps on
    downward calls. *)
let rec intraprocedural wl = match pick wl with
  | None -> ()
  | Some (pnode, { kf; pdg; init; zone }) ->
    let node = pnode, zone in
    add_to_result wl node kf init;
    Async.yield ();
    Options.debug ~level:2 "considering new node %a in %a:@ <%a>%t"
      PdgTypes.Node.pretty pnode Kernel_function.pretty kf
      Pdg_aux.pretty_node node
      (fun fmt -> if init then Format.pp_print_string fmt " (init)");
    intraprocedural_one_node wl node kf pdg;
    downward_one_call_node wl node kf pdg;
    intraprocedural wl

let something_to_do wl = not (NM.is_empty wl.todo)

(** Make the worklist reach a fixpoint, by propagating all possible source of
    impact as much as possible. Due to the way calls are treated (by
    intersecting new impacted nodes with constant sets of nodes), it is more
    efficient to saturate the field [result] before calling
    [downward_calls_inputs] and [upward_in_callers]. We also make sure all
    downward propagation is done before starting upward propagation. *)
let rec fixpoint wl =
  if something_to_do wl then begin
    intraprocedural wl;
    (* Save functions on which the results have changed, as
       [downward_calls_inputs] clears the field [fun_changed_downward] *)
    wl.fun_changed_upward <-
      KFS.union wl.fun_changed_downward wl.fun_changed_upward;
    downward_calls_inputs wl;
    if something_to_do wl then
      fixpoint wl
    else (
      upward_in_callers wl;
      fixpoint wl
    )
  end

let remove_unimpacted _kf impact initial =
  match impact, initial with
  | None, None | Some _, None | None, Some _ (* impossible *) -> impact
  | Some impact, Some initial -> Some (NS.diff impact initial)

(** Impact of a set of nodes. Once the worklist has reached its fixpoint,
    remove the initial nodes that are not self-impacting from the result,
    and return this result. *)
let impact ?skip ?reason nodes kf =
  let wl = initial_worklist ?skip ?reason nodes kf in
  fixpoint wl;
  let without_init =
    KFM.merge remove_unimpacted wl.result wl.unimpacted_initial
  in
  without_init, wl.unimpacted_initial, wl.initial_nodes, wl.reason


(* -------------------------------------------------------------------------- *)
(* --- High-level API                                                     --- *)
(* -------------------------------------------------------------------------- *)

(** Impact of a list of PDG nodes coming from the same function *)
let nodes_impacted_by_nodes ?(skip=Memory_zone.bottom) ?(restrict=Memory_zone.top) ?(reason=false) kf nodes =
  let nodes = List.map (fun n -> n, restrict) nodes in
  let r, unimpacted, initial, reason_graph = impact ~skip ~reason nodes kf in
  let pp_kf fmt (kf, ns) =
    Format.fprintf fmt "@[%a: %a@]@ " Kernel_function.pretty kf
      (Pretty_utils.pp_iter ~sep:",@ " ~pre:"" ~suf:""
         NS.iter' Pdg_aux.pretty_node) ns
  in
  let iter f = KFM.iter (fun kf ns -> f (kf, ns)) in
  Options.debug ~level:1 "@[<v>Results:@ %a@]"
    (Pretty_utils.pp_iter ~sep:"@ " ~pre:"" ~suf:"" iter pp_kf) r;
  let reason_full = {
    Reason_graph.reason_graph;
    nodes_origin = result_to_node_origin r;
    initial_nodes = initial_to_node_set initial;
  } in
  if reason then Reason_graph.print_dot_graph reason_full;
  r, unimpacted, reason_full

(** Impact of a list stmts coming from the same function *)
let nodes_impacted_by_stmts ?(skip=Memory_zone.bottom) ?(restrict=Memory_zone.top) ?(reason=false) kf stmts =
  let nodes = List.map (initial_nodes ~skip kf) stmts in
  let nodes = List.concat nodes in
  Options.debug
    "about to compute impact for stmt(s) %a, %d initial nodes"
    (Pretty_utils.pp_list ~sep:",@ " Stmt.pretty_sid) stmts
    (List.length nodes);
  nodes_impacted_by_nodes ~skip ~restrict ~reason kf nodes


(** Transform the result of an analysis into a set of PDG nodes *)
let result_to_nodes (res: result) : nodes =
  KFM.fold (fun _ s acc -> NS.union s acc) res NS.empty

(** Transform a set of PDG nodes into a set of statements *)
let nodes_to_stmts ns =
  let get_stmt node = Key.stmt (Pdg.Api.node_key node) in
  let set =
    (* Do not generate a list immediately, some nodes would be duplicated *)
    NS.fold
      (fun (n, _z) acc ->
         Option.fold ~none:acc ~some:(fun s -> Stmt.Set.add s acc) (get_stmt n)
      ) ns  Stmt.Set.empty
  in
  Stmt.Set.elements set


(** Impact of a list of statements as a set of statements *)
let stmts_impacted ?(skip=Memory_zone.bottom) ~reason kf stmts =
  let r, _, _ = nodes_impacted_by_stmts ~skip ~reason kf stmts in
  nodes_to_stmts (result_to_nodes r)

(** Impact of a list of PDG nodes as a set of nodes *)
let nodes_impacted ?(skip=Memory_zone.bottom) ~reason kf nodes =
  let r, _, _ = nodes_impacted_by_nodes ~skip ~reason kf nodes in
  result_to_nodes r


(** Nodes impacted in a given function *)
let impact_in_kf (res: result) kf = kfmns_find_default kf res

(** Computation of the [skip] field from a list of variables *)
let skip_bases vars =
  let aux acc v =
    let z = Memory_zone.inject v Int_Intervals.top in
    Memory_zone.join z acc
  in
  List.fold_left aux Memory_zone.bottom vars

(** Computation of the [skip] field from the [-impact-skip] option *)
let skip () =
  let bases = Options.Skip.fold
      (fun name l ->
         let vi =
           try
             Base.of_varinfo (Globals.Vars.find_from_astinfo name Global)
           with Not_found ->
             if name = "NULL" then Base.null
             else
               Options.abort "cannot skip unknown variable %s" name
         in
         vi :: l) []
  in
  skip_bases bases



(* TODO: dynamically register more high-level functions *)
