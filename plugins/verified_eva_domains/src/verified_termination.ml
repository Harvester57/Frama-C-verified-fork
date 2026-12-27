(* verified_termination: thin Frama-C plugin wiring Eva + verified-gauges
   (Gauges_core_rocq) directly to all 14 Rocq-verified operations of
   GaugesTerm_core (gauges_term_core_rocq.ml).

   CLI options:
     -eva-verified-termination            Enable verified termination pass
     -eva-verified-termination-out <path> Write structured JSON report
     -eva-termination-emit-variants       Emit ACSL loop variant annotations

   Type-safe bridge with zero unsafe casts, zero unreachable-branch aborts,
   and zero compiler warnings. *)

open Frama_c_kernel
open Eva

module StdOpt = Stdlib.Option
module C = Gauges_core_rocq
module T = Gauges_term_core_rocq
module B = Dropin_bridge
module EA = Eva__Eva_automata

(* Plugin registration & CLI options *)

module Self = Plugin.Register (struct
  let name = "Verified-termination"
  let shortname = "verified-termination"
  let help = "Rocq-verified gauges-based loop-counter termination analysis (GaugesTerm_core)"
end)

module Enabled = Self.False (struct
  let option_name = "-eva-verified-termination"
  let help =
    "Enable verified termination analysis over verified-gauges states, \
     Bourdoncle WTO, and callgraph acyclicity"
end)

module OutFile = Self.String (struct
  let option_name = "-eva-verified-termination-out"
  let default = ""
  let arg_name = "file.json"
  let help =
    "Write structured per-loop and per-function termination JSON report \
     (verdicts, bounds, max step budgets, and emitted loop variants)"
end)

module EmitVariants = Self.False (struct
  let option_name = "-eva-termination-emit-variants"
  let help =
    "Emit verified ACSL loop variant annotations for terminating loops \
     (consumable by WP)"
end)

let variant_emitter =
  Emitter.create "Verified_termination" [ Emitter.Code_annot ]
    ~correctness:[ Enabled.parameter; EmitVariants.parameter ] ~tuning:[]

(* Type-safe structural bridge: Gauges_core_rocq -> Gauges_term_core_rocq *)

let term_gbounds_of (gb : C.gbounds) : T.gbounds = { T.gb_lo = gb.C.gb_lo; T.gb_hi = gb.C.gb_hi }

let term_iter_info_of = function
  | C.PreciseIteration n -> T.PreciseIteration n
  | C.MultipleIterations (nb, _cs) ->
    (* api_term_extract_iter_bound reads only nb; T.Empty avoids O(|vars|) copying. *)
    T.MultipleIterations (term_gbounds_of nb, T.Empty)

let term_gstate_of (gs : C.gstate) : T.gstate =
  { T.gs_mv = T.Empty;
    T.gs_loops = List.map (fun (lid, ii) -> (lid, term_iter_info_of ii)) (C.api_state_loops gs) }

let term_gstate_ext_of = function C.GSTop -> T.GSTop | C.GSVal gs -> T.GSVal (term_gstate_of gs)
let extract_iter_bound ii = T.api_term_extract_iter_bound (term_iter_info_of ii)

(* Per-loop observation table (populated during Eva at incr_loop_counter) *)

type var_aff_obs = {
  mutable va_c_lo : Z.t option;
  mutable va_c_hi : Z.t option;
  mutable va_k_lo : Z.t option;
  mutable va_k_hi : Z.t option;
  mutable va_outer_dep : bool;
}

type loop_obs = {
  mutable obs_calls : int;
  mutable obs_first_bound : Z.t option;
  mutable obs_merged_bound : Z.t option;
  mutable obs_has_affine : bool;
  obs_assign_bounds : (int, Z.t) Hashtbl.t;
  obs_var_aff : (Cil_types.varinfo, var_aff_obs) Hashtbl.t;
}

let obs_tbl : (int, loop_obs) Hashtbl.t = Hashtbl.create 257
let has_run_for_eva : bool ref = ref false
let reset_observations () = Hashtbl.clear obs_tbl; has_run_for_eva := false

let get_or_create_obs (sid : int) : loop_obs =
  match Hashtbl.find_opt obs_tbl sid with
  | Some o -> o
  | None ->
    let o = {
      obs_calls = 0; obs_first_bound = None; obs_merged_bound = None; obs_has_affine = false;
      obs_assign_bounds = Hashtbl.create 8; obs_var_aff = Hashtbl.create 8;
    } in
    Hashtbl.replace obs_tbl sid o; o

let is_nonzero_gbounds (gb : C.gbounds) : bool =
  match gb.C.gb_lo, gb.C.gb_hi with
  | Some lo, Some hi when Z.is_zero lo && Z.is_zero hi -> false
  | _ -> true

let join_lo_opt a b = match a, b with Some x, Some y -> Some (Z.min x y) | _ -> None
let join_hi_opt a b = match a, b with Some x, Some y -> Some (Z.max x y) | _ -> None

let compute_outer_loop_shift (gs : C.gstate) (target_lid : Z.t) (bid : Z.t) : C.gbounds * bool =
  List.fold_left (fun (shift, outer_dep) (lid', ii') ->
    if not (Z.equal lid' target_lid) then
      let ck = C.coeff_of bid ii' in
      if is_nonzero_gbounds ck then (C.gb_add shift (C.gb_mul ck (C.nb_of ii')), true)
      else (shift, outer_dep)
    else (shift, outer_dep)
  ) (C.gb_zero, false) (C.api_state_loops gs)

(* Pure Gauges_core lookup & shift addition for affine induction variables;
   all result branches are core-derived (results_native = 0). *)
let find_var_aff (gs : C.gstate) (target_lid : Z.t) (bid : Z.t) (gb : C.gbounds)
  : (C.gbounds * C.gbounds * bool) option =
  match C.am_find bid gs.C.gs_mv with
  | Some gv when Z.equal gv.C.gv_base C.base_null0 ->
    let shift, outer_dep = compute_outer_loop_shift gs target_lid bid in
    let base_gb = { C.gb_lo = gv.C.gv_itv.C.min; gb_hi = gv.C.gv_itv.C.max } in
    Some (C.gb_add base_gb shift, gb, outer_dep)
  | _ -> None

let record_var_aff (o : loop_obs) (gs : C.gstate) (target_lid : Z.t) (bid : Z.t) (gb : C.gbounds) : unit =
  match B.varinfo_of_bijective_bid bid, find_var_aff gs target_lid bid gb with
  | Some vi, Some (c_gb, k_gb, outer_dep) ->
    let c_lo = c_gb.C.gb_lo and c_hi = c_gb.C.gb_hi
    and k_lo = k_gb.C.gb_lo and k_hi = k_gb.C.gb_hi in
    (match Hashtbl.find_opt o.obs_var_aff vi with
     | None ->
       Hashtbl.replace o.obs_var_aff vi
         { va_c_lo = c_lo; va_c_hi = c_hi; va_k_lo = k_lo; va_k_hi = k_hi; va_outer_dep = outer_dep }
     | Some va ->
       va.va_c_lo <- join_lo_opt va.va_c_lo c_lo;
       va.va_c_hi <- join_hi_opt va.va_c_hi c_hi;
       va.va_k_lo <- join_lo_opt va.va_k_lo k_lo;
       va.va_k_hi <- join_hi_opt va.va_k_hi k_hi;
       va.va_outer_dep <- va.va_outer_dep || outer_dep)
  | _ -> ()

let back_edge_loop_info (lid : Z.t) (gs_ext : C.gstate_ext)
  : Z.t option * (C.gstate * (Z.t * C.gbounds) list) option =
  let b_loop = T.api_term_extract_loop_bound lid (term_gstate_ext_of gs_ext) in
  match gs_ext with
  | C.GSTop -> (b_loop, None)
  | C.GSVal gs ->
    match List.find_opt (fun (k, _) -> Z.equal k lid) (C.api_state_loops gs) with
    | None -> (b_loop, None)
    | Some (_, ii) ->
      let coeffs_opt = match ii with
        | C.PreciseIteration _ -> None
        | C.MultipleIterations (_, coeffs) -> Some (gs, C.am_to_list coeffs)
      in
      (T.api_term_merge_bound b_loop (extract_iter_bound ii), coeffs_opt)

let merge_obs_bound (o : loop_obs) (b_cur : Z.t option) =
  T.api_term_merge_bound o.obs_merged_bound b_cur

let observe_back_edge (stmt : Cil_types.stmt) (gs_ext : C.gstate_ext) : unit =
  let sid = stmt.Cil_types.sid in
  let lid = Z.of_int sid and o = get_or_create_obs sid in
  let b_cur, coeffs_opt = back_edge_loop_info lid gs_ext in
  StdOpt.iter (fun (gs, coeffs_list) ->
    List.iter (fun (bid, gb) ->
      if is_nonzero_gbounds gb then begin
        o.obs_has_affine <- true;
        record_var_aff o gs lid bid gb
      end) coeffs_list) coeffs_opt;
  if o.obs_calls = 0 then (o.obs_first_bound <- b_cur; o.obs_merged_bound <- b_cur)
  else o.obs_merged_bound <- merge_obs_bound o b_cur;
  o.obs_calls <- o.obs_calls + 1

let reduced_assign_loop_bounds (sb : C.gstate) (sa : C.gstate) : (int * Z.t) list =
  let loops_a = C.api_state_loops sa in
  List.filter_map (fun (lid, ii_b) ->
    if Z.fits_int lid && StdOpt.is_none (extract_iter_bound ii_b) then
      match List.find_opt (fun (k, _) -> Z.equal k lid) loops_a with
      | Some (_, ii_a) -> StdOpt.map (fun m -> (Z.to_int lid, m)) (extract_iter_bound ii_a)
      | None -> None
    else None) (C.api_state_loops sb)

let observe_assign_reduction (pos : Position.t) (gs_before : C.gstate_ext) (gs_after : C.gstate_ext) : unit =
  match Position.stmt pos, gs_before, gs_after with
  | Some stmt, C.GSVal sb, C.GSVal sa ->
    let asid = stmt.Cil_types.sid in
    List.iter (fun (lid_int, m) ->
      let o = get_or_create_obs lid_int in
      let next = match Hashtbl.find_opt o.obs_assign_bounds asid with None -> m | Some p -> Z.max p m in
      Hashtbl.replace o.obs_assign_bounds asid next) (reduced_assign_loop_bounds sb sa)
  | _ -> ()

(* Eva Abstractions Hook (zero-cost identity when disabled) *)

let hook (module A : Eva__Abstractions.S) : (module Eva__Abstractions.S) =
  if not (Enabled.get ()) then (module A)
  else
    match A.Dom.get Verified_gauges.Domain.key with
    | None ->
      Self.warning ~once:true
        "verified-gauges domain is not active; -eva-verified-termination observer skipped \
         (enable with -eva-domains verified-gauges)";
      (module A)
    | Some get_vg ->
      let module WrappedDom = struct
        include A.Dom
        let incr_loop_counter stmt state =
          observe_back_edge stmt (get_vg state);
          A.Dom.incr_loop_counter stmt state
        let assign ~pos lv e assigned valuation state =
          let gs_before = get_vg state in
          match A.Dom.assign ~pos lv e assigned valuation state with
          | `Bottom -> `Bottom
          | `Value state' -> observe_assign_reduction pos gs_before (get_vg state'); `Value state'
      end in
      (module struct module Ctx = A.Ctx module Val = A.Val module Loc = A.Loc module Dom = WrappedDom end)

let () = Eva__Abstractions.Hooks.register hook

(* WTO conversion and component helpers *)

let head_stmt_of_vertex (v : EA.vertex) : Cil_types.stmt option =
  match v.EA.vertex_info with
  | Interpreted_automata.LoopHead { stmt } -> Some stmt
  | Interpreted_automata.NoneInfo -> v.EA.vertex_start_of

let wto_head_id (h : EA.vertex) : Z.t =
  match head_stmt_of_vertex h with
  | Some hs -> Z.of_int hs.Cil_types.sid
  | None -> Z.of_int (-1 - h.EA.vertex_key)

let rec term_wto_of_ea (part : EA.wto) : T.wto_partition =
  List.map (function
    | Wto.Node v -> T.WtoNode (Z.of_int (-1 - v.EA.vertex_key))
    | Wto.Component (h, body) -> T.WtoComp (wto_head_id h, term_wto_of_ea body)) part

let rec index_wto_components (tbl : (int, EA.vertex * EA.wto) Hashtbl.t) (part : EA.wto) : unit =
  List.iter (function
    | Wto.Node _ -> ()
    | Wto.Component (h, body) ->
      StdOpt.iter (fun hs -> Hashtbl.replace tbl hs.Cil_types.sid (h, body)) (head_stmt_of_vertex h);
      index_wto_components tbl body) part

let rec collect_wto_vertices (acc : EA.Vertex.Set.t) (part : EA.wto) : EA.Vertex.Set.t =
  List.fold_left (fun s -> function
    | Wto.Node v -> EA.Vertex.Set.add v s
    | Wto.Component (h, body) -> collect_wto_vertices (EA.Vertex.Set.add h s) body) acc part

let collect_component_guard_vars (aut : EA.automaton) (verts : EA.Vertex.Set.t) : Cil_datatype.Varinfo.Set.t =
  let guard_vars = ref Cil_datatype.Varinfo.Set.empty in
  EA.Vertex.Set.iter (fun u ->
    EA.G.iter_succ_e (fun (_, e, _) ->
      match e.EA.edge_transition with
      | EA.Guard (exp, _, _) -> guard_vars := Cil_datatype.Varinfo.Set.union !guard_vars (Eva_ast.vars_in_exp exp)
      | _ -> ()) aut.EA.graph u) verts;
  !guard_vars

(* Callgraph construction & verified acyclicity / recursive node detection *)

module KfSet = Kernel_function.Set
module KfHashtbl = Kernel_function.Hashtbl

type cg_info = {
  cgi_acyclic : bool;
  cgi_rec_sccs : KfSet.t;
  cgi_reaches_rec_or_partial : KfSet.t;
  cgi_callees_of : Kernel_function.t -> KfSet.t;
}

let compute_callgraph_info () : cg_info =
  let cg = Callgraph.Cg.get () in
  let id_to_kf : (int, Kernel_function.t) Hashtbl.t = Hashtbl.create 64 in
  let succ_tbl : KfSet.t KfHashtbl.t = KfHashtbl.create 64 in
  let rev_tbl : KfSet.t KfHashtbl.t = KfHashtbl.create 64 in
  let partial_or_unresolved = ref KfSet.empty in
  let is_reachable_kf kf = Eva.Analysis.status kf <> Eva.Analysis.Unreachable in
  let add_set tbl k v =
    let s = StdOpt.value ~default:KfSet.empty (KfHashtbl.find_opt tbl k) in
    KfHashtbl.replace tbl k (KfSet.add v s)
  in
  let add_edge src dst =
    if is_reachable_kf src && is_reachable_kf dst then (add_set succ_tbl src dst; add_set rev_tbl dst src)
  in
  Globals.Functions.iter (fun kf ->
    let st = Eva.Analysis.status kf in
    if st <> Eva.Analysis.Unreachable then begin
      Hashtbl.replace id_to_kf (Kernel_function.get_id kf) kf;
      if not (KfHashtbl.mem succ_tbl kf) then KfHashtbl.replace succ_tbl kf KfSet.empty;
      match st with
      | Eva.Analysis.Analyzed (Eva.Analysis.Partial | Eva.Analysis.NoResults) ->
        partial_or_unresolved := KfSet.add kf !partial_or_unresolved
      | Eva.Analysis.Analyzed Eva.Analysis.Complete when Kernel_function.is_definition kf ->
        let aut : EA.automaton = EA.get_automaton kf in
        EA.G.iter_edges_e (fun (_, e, _) ->
          match e.EA.edge_transition with
          | EA.Call (_, callee_host, _, call_stmt) when Eva.Results.is_reachable call_stmt ->
            (match callee_host with
             | Eva_ast.Var fvi ->
               (* Fail closed on unresolved callee varinfo: mark caller partial_or_unresolved. *)
               (try add_edge kf (Globals.Functions.get fvi)
                with Not_found -> partial_or_unresolved := KfSet.add kf !partial_or_unresolved)
             | Eva_ast.Mem _ ->
               let callees = Eva.Results.callee call_stmt in
               if callees = [] then partial_or_unresolved := KfSet.add kf !partial_or_unresolved
               else List.iter (add_edge kf) callees)
          | _ -> ()) aut.EA.graph
      | _ -> ()
    end);
  Callgraph.Cg.G.iter_edges add_edge cg;
  let term_cg : T.cg_graph =
    KfHashtbl.fold (fun kf succs acc ->
      (Z.of_int (Kernel_function.get_id kf),
       KfSet.fold (fun dst ds -> Z.of_int (Kernel_function.get_id dst) :: ds) succs []) :: acc) succ_tbl []
  in
  let cg_acyclic = T.api_term_cg_is_acyclic term_cg in
  let cg_rec_kfs =
    List.fold_left (fun acc zid ->
      if Z.fits_int zid then
        StdOpt.fold ~none:acc ~some:(fun kf -> KfSet.add kf acc) (Hashtbl.find_opt id_to_kf (Z.to_int zid))
      else acc) KfSet.empty (T.api_term_cg_recursive_nodes term_cg)
  in
  let reaches = ref (KfSet.union cg_rec_kfs !partial_or_unresolved) in
  let q = Queue.create () in
  KfSet.iter (fun kf -> Queue.push kf q) !reaches;
  while not (Queue.is_empty q) do
    let cur = Queue.pop q in
    KfSet.iter (fun c ->
      if not (KfSet.mem c !reaches) then (reaches := KfSet.add c !reaches; Queue.push c q))
      (StdOpt.value ~default:KfSet.empty (KfHashtbl.find_opt rev_tbl cur))
  done;
  { cgi_acyclic = cg_acyclic; cgi_rec_sccs = cg_rec_kfs;
    cgi_reaches_rec_or_partial = !reaches;
    cgi_callees_of = fun kf -> StdOpt.value ~default:KfSet.empty (KfHashtbl.find_opt succ_tbl kf) }

(* Overflow-taint check (narrowed to guard / induction variables) *)

type ovf_alarm_info = { oa_exp : Cil_types.exp; oa_bound : Z.t; oa_kind : Alarms.bound_kind }

let collect_overflow_alarm_stmts () : (int, ovf_alarm_info list) Hashtbl.t =
  let tbl = Hashtbl.create 64 in
  Alarms.iter (fun _emitter kf stmt ~rank:_ alarm annot ->
    match alarm with
    | Alarms.Overflow (_, exp, bnd, bkind) ->
      let prop = Property.ip_of_code_annot_single kf stmt annot in
      let is_valid = match Property_status.Feedback.get prop with
        | Property_status.Feedback.(Valid | Valid_under_hyp | Considered_valid | Valid_but_dead) -> true
        | _ -> false
      in
      if not is_valid then
        let prev = StdOpt.value ~default:[] (Hashtbl.find_opt tbl stmt.Cil_types.sid) in
        Hashtbl.replace tbl stmt.Cil_types.sid ({ oa_exp = exp; oa_bound = bnd; oa_kind = bkind } :: prev)
    | _ -> ());
  tbl

let rec cil_exp_mentions_varset vs (e : Cil_types.exp) = match e.Cil_types.enode with
  | Cil_types.Lval (Cil_types.Var vi, _) -> Cil_datatype.Varinfo.Set.mem vi vs
  | Cil_types.Lval (Cil_types.Mem e1, _) | Cil_types.UnOp (_, e1, _) | Cil_types.CastE (_, e1) -> cil_exp_mentions_varset vs e1
  | Cil_types.BinOp (_, e1, e2, _) -> cil_exp_mentions_varset vs e1 || cil_exp_mentions_varset vs e2
  | _ -> false

let rec cil_exp_all_vars_in_varset vs (e : Cil_types.exp) = match e.Cil_types.enode with
  | Cil_types.Lval (Cil_types.Var vi, Cil_types.NoOffset) -> Cil_datatype.Varinfo.Set.mem vi vs
  | Cil_types.Lval _ -> false | Cil_types.Const _ -> true
  | Cil_types.UnOp (_, e1, _) | Cil_types.CastE (_, e1) -> cil_exp_all_vars_in_varset vs e1
  | Cil_types.BinOp (_, e1, e2, _) -> cil_exp_all_vars_in_varset vs e1 && cil_exp_all_vars_in_varset vs e2
  | _ -> false

let rec eval_cil_range_at_m (o : loop_obs) (m1 : Z.t) (e : Cil_types.exp) : (Z.t * Z.t) option =
  match e.Cil_types.enode with
  | Cil_types.Const (Cil_types.CInt64 (z, _, _)) -> Some (z, z)
  | Cil_types.Const (Cil_types.CChr c) -> let z = Z.of_int (Char.code c) in Some (z, z)
  | Cil_types.Const (Cil_types.CEnum ei) -> eval_cil_range_at_m o m1 ei.Cil_types.eival
  | Cil_types.CastE (_, e1) -> eval_cil_range_at_m o m1 e1
  | Cil_types.Lval (Cil_types.Var vi, Cil_types.NoOffset) ->
    (match Hashtbl.find_opt o.obs_var_aff vi with
     | Some { va_c_lo = Some cl; va_c_hi = Some ch; va_k_lo = Some kl; va_k_hi = Some kh; _ } ->
       Some (Z.add cl (Z.min Z.zero (Z.mul kl m1)), Z.add ch (Z.max Z.zero (Z.mul kh m1)))
     | _ -> None)
  | Cil_types.UnOp (Cil_types.Neg, e1, _) ->
    StdOpt.map (fun (l, h) -> (Z.neg h, Z.neg l)) (eval_cil_range_at_m o m1 e1)
  | Cil_types.BinOp ((Cil_types.PlusA | Cil_types.MinusA | Cil_types.Mult) as op, e1, e2, _) ->
    (match eval_cil_range_at_m o m1 e1, eval_cil_range_at_m o m1 e2 with
     | Some (l1, h1), Some (l2, h2) ->
       (match op with
        | Cil_types.PlusA -> Some (Z.add l1 l2, Z.add h1 h2)
        | Cil_types.MinusA -> Some (Z.sub l1 h2, Z.sub h1 l2)
        | _ ->
          let p1 = Z.mul l1 l2 and p2 = Z.mul l1 h2 and p3 = Z.mul h1 l2 and p4 = Z.mul h1 h2 in
          Some (Z.min (Z.min p1 p2) (Z.min p3 p4), Z.max (Z.max p1 p2) (Z.max p3 p4)))
     | _ -> None)
  | _ -> None

let alarm_safe_at_m1 o m1 oa =
  match eval_cil_range_at_m o m1 oa.oa_exp with
  | None -> false
  | Some (lo, hi) -> match oa.oa_kind with Alarms.Upper_bound -> Z.leq hi oa.oa_bound | Alarms.Lower_bound -> Z.geq lo oa.oa_bound

let bound_tainted_by_overflow (aut : EA.automaton) (verts : EA.Vertex.Set.t)
    (o : loop_obs) (m : Z.t) (ovf_tbl : (int, ovf_alarm_info list) Hashtbl.t) : bool =
  let assign_tainted = Hashtbl.fold (fun asid am acc -> acc || (Hashtbl.mem ovf_tbl asid && Z.geq m am)) o.obs_assign_bounds false in
  if assign_tainted then true
  else
    let guard_vars = collect_component_guard_vars aut verts in
    if Cil_datatype.Varinfo.Set.is_empty guard_vars then false
    else
      let m1 = Z.succ m and tainted = ref false in
      EA.Vertex.Set.iter (fun u ->
        if not !tainted then
          EA.G.iter_succ_e (fun (_, e, v) ->
            if not !tainted && EA.Vertex.Set.mem v verts then
              match e.EA.edge_kinstr with
              | Cil_types.Kstmt s ->
                StdOpt.iter (fun alarms ->
                  let is_guard = match e.EA.edge_transition with EA.Guard _ -> true | _ -> false in
                  let lhs_is_gv = match e.EA.edge_transition with
                    | EA.Assign ({ Eva_ast.node = Eva_ast.Var vi, _; _ }, _, _) -> Cil_datatype.Varinfo.Set.mem vi guard_vars
                    | _ -> false
                  in
                  if List.exists (fun oa ->
                    let mentions_gv = cil_exp_mentions_varset guard_vars oa.oa_exp in
                    (lhs_is_gv || (is_guard && mentions_gv) || (mentions_gv && cil_exp_all_vars_in_varset guard_vars oa.oa_exp))
                    && not (alarm_safe_at_m1 o m1 oa)) alarms then tainted := true)
                  (Hashtbl.find_opt ovf_tbl s.Cil_types.sid)
              | Cil_types.Kglobal -> ()) aut.EA.graph u) verts;
      !tainted

(* WTO outgoing-edge reachability (Nonterm-first) & recursive call check *)

let is_guard_edge_feasible (e : EA.edge) : bool =
  match e.EA.edge_transition with
  | EA.Guard (exp, kind, gs) ->
    if not (Eva.Results.is_reachable gs) then false
    else (match exp.Eva_ast.origin with
      | Eva_ast.Exp cil_e ->
        let cv = Eva.Results.(before gs |> eval_exp cil_e |> as_cvalue) in
        if Cvalue.V.is_bottom cv then false
        else if kind = EA.Then then not (Cvalue.V.is_zero cv)
        else Cvalue.V.contains_zero cv
      | _ -> true)
  | EA.Return (_, rs) -> Eva.Results.is_reachable rs
  | _ -> match e.EA.edge_kinstr with Cil_types.Kstmt s -> Eva.Results.is_reachable s | Cil_types.Kglobal -> true

let is_vertex_exit_reachable (kf : Kernel_function.t) (aut : EA.automaton)
    (verts : EA.Vertex.Set.t) (v_start : EA.vertex) : bool =
  let visited = ref EA.Vertex.Set.empty and q = Queue.create () and found = ref false in
  Queue.push v_start q;
  while not !found && not (Queue.is_empty q) do
    let v = Queue.pop q in
    if not (EA.Vertex.Set.mem v !visited) && not (EA.Vertex.Set.mem v verts) then begin
      visited := EA.Vertex.Set.add v !visited;
      if EA.Vertex.equal v aut.EA.return_point then begin
        (* Fail closed on exception: assume end is reachable so we never falsely claim NonTerminating. *)
        if not (try Eva.Results.(at_end_of kf |> is_empty) with _ -> false) then found := true
      end else match v.EA.vertex_start_of with
        | Some s -> if Eva.Results.is_reachable s then found := true
        | None ->
          EA.G.iter_succ_e (fun (_, e, w) ->
            match e.EA.edge_transition with
            | EA.Skip | EA.Leave _ | EA.Enter _ -> Queue.push w q
            | _ -> if is_guard_edge_feasible e then Queue.push w q) aut.EA.graph v
    end
  done;
  !found

let component_has_reachable_exit kf aut h body =
  let verts = collect_wto_vertices (EA.Vertex.Set.singleton h) body and found = ref false in
  EA.Vertex.Set.iter (fun u ->
    if not !found && StdOpt.fold ~none:true ~some:Eva.Results.is_reachable u.EA.vertex_start_of then
      EA.G.iter_succ_e (fun (_, e, v) ->
        if not !found && not (EA.Vertex.Set.mem v verts)
           && is_guard_edge_feasible e && is_vertex_exit_reachable kf aut verts v
        then found := true) aut.EA.graph u) verts;
  !found

let component_calls_recursive (aut : EA.automaton) (verts : EA.Vertex.Set.t) (reaches_rec : KfSet.t) : bool =
  let found = ref false in
  EA.Vertex.Set.iter (fun u ->
    if not !found then
      EA.G.iter_succ_e (fun (_, e, _) ->
        if not !found then match e.EA.edge_transition with
          | EA.Call (_, callee_host, _, call_stmt) when Eva.Results.is_reachable call_stmt ->
            (match callee_host with
             | Eva_ast.Var fvi ->
               (* Fail closed on unresolved callee varinfo: assume potentially recursive. *)
               (try if KfSet.mem (Globals.Functions.get fvi) reaches_rec then found := true
                with Not_found -> found := true)
             | Eva_ast.Mem _ ->
               let callees = Eva.Results.callee call_stmt in
               if callees = [] || List.exists (fun c -> KfSet.mem c reaches_rec) callees then found := true)
          | _ -> ()) aut.EA.graph u) verts;
  !found

(* Blocker classification for unproved loops *)

let rec exp_has_deref (e : Eva_ast.exp) = match e.Eva_ast.node with
  | Eva_ast.Lval { Eva_ast.node = Eva_ast.Mem _, _; _ } -> true
  | Eva_ast.UnOp (_, e1, _) | Eva_ast.CastE (_, e1) -> exp_has_deref e1
  | Eva_ast.BinOp (_, e1, e2, _) -> exp_has_deref e1 || exp_has_deref e2
  | _ -> false

let rec exp_has_mem_or_global (e : Eva_ast.exp) = match e.Eva_ast.node with
  | Eva_ast.Lval lv ->
    (match lv.Eva_ast.node with
     | Eva_ast.Mem _, _ -> true
     | Eva_ast.Var vi, Eva_ast.NoOffset -> vi.Cil_types.vglob || vi.Cil_types.vaddrof
     | Eva_ast.Var _, (Eva_ast.Field _ | Eva_ast.Index _) -> true)
  | Eva_ast.UnOp (_, e1, _) | Eva_ast.CastE (_, e1) -> exp_has_mem_or_global e1
  | Eva_ast.BinOp (_, e1, e2, _) -> exp_has_mem_or_global e1 || exp_has_mem_or_global e2
  | _ -> false

let rec exp_has_non_affine_op (e : Eva_ast.exp) = match e.Eva_ast.node with
  | Eva_ast.BinOp ((Eva_ast.Shiftlt | Eva_ast.Shiftrt | Eva_ast.Div | Eva_ast.Mod
                   | Eva_ast.BAnd | Eva_ast.BOr | Eva_ast.BXor), _, _, _) -> true
  | Eva_ast.BinOp (Eva_ast.Mult, e1, e2, _) ->
    let is_const x = match x.Eva_ast.node with Eva_ast.Const _ -> true | _ -> false in
    (not (is_const e1) && not (is_const e2)) || exp_has_non_affine_op e1 || exp_has_non_affine_op e2
  | Eva_ast.BinOp (_, e1, e2, _) -> exp_has_non_affine_op e1 || exp_has_non_affine_op e2
  | Eva_ast.UnOp (_, e1, _) | Eva_ast.CastE (_, e1) -> exp_has_non_affine_op e1
  | _ -> false

let classify_unknown_blocker (aut : EA.automaton) (verts : EA.Vertex.Set.t) (obs_opt : loop_obs option) =
  let guard_deref = ref false and guard_ptr_cmp_null = ref false and guard_mem_global = ref false
  and body_non_affine = ref false and body_has_call = ref false in
  let has_affine = match obs_opt with Some o -> o.obs_has_affine | None -> false in
  let is_const x = match x.Eva_ast.node with Eva_ast.Const _ -> true | _ -> false in
  EA.Vertex.Set.iter (fun u ->
    EA.G.iter_succ_e (fun (_, e, v) ->
      match e.EA.edge_transition with
      | EA.Guard (exp, _, _) when not (EA.Vertex.Set.mem v verts) ->
        if exp_has_deref exp then guard_deref := true;
        if Ast_types.C.is_ptr exp.Eva_ast.typ then guard_ptr_cmp_null := true;
        (match exp.Eva_ast.node with
         | Eva_ast.BinOp ((Eva_ast.Eq | Eva_ast.Ne), e1, e2, _)
           when (Ast_types.C.is_ptr e1.Eva_ast.typ && is_const e2) || (Ast_types.C.is_ptr e2.Eva_ast.typ && is_const e1) ->
           guard_ptr_cmp_null := true
         | _ -> ());
        if exp_has_mem_or_global exp then guard_mem_global := true;
        if exp_has_non_affine_op exp then body_non_affine := true
      | EA.Assign (_, rhs, _) when EA.Vertex.Set.mem v verts -> if exp_has_non_affine_op rhs then body_non_affine := true
      | EA.Call (Some _, _, _, _) when EA.Vertex.Set.mem v verts -> body_has_call := true
      | _ -> ()) aut.EA.graph u) verts;
  if !guard_deref || (!guard_ptr_cmp_null && not has_affine) then (T.UR_PointerSentinel, "pointer dereference or null-sentinel exit condition")
  else if !body_non_affine && not has_affine then (T.UR_NonAffine, "non-affine induction update or guard (shift/div/mod/bitwise/nonlinear)")
  else if (!guard_mem_global || !body_has_call) && not has_affine then (T.UR_DataDependent, "exit condition depends on memory/global/call data without affine counter")
  else if has_affine then (T.UR_UnreducedGuard, "affine counter tracked but guard unreduced or wraparound not proven")
  else if !body_non_affine then (T.UR_NonAffine, "non-affine loop expression")
  else (T.UR_DataDependent, "no affine loop counter detected")

(* ACSL loop variant synthesis & attachment for WP *)

let lift_cvar_to_integer (loc : Fileloc.t) (vi : Cil_types.varinfo) : Cil_types.term =
  Logic_const.term ~loc (Cil_types.TCast (true, Cil_types.Linteger, Logic_const.tvar ~loc (Cil.cvar_to_lvar vi))) Cil_types.Linteger

let stmt_has_variant (stmt : Cil_types.stmt) =
  List.exists (fun ca -> match ca.Cil_types.annot_content with Cil_types.AVariant _ -> true | _ -> false)
    (Annotations.code_annot stmt)

let attach_acsl_loop_variant (kf : Kernel_function.t) (aut : EA.automaton)
    (verts : EA.Vertex.Set.t) (hs : Cil_types.stmt) (obs_opt : loop_obs option) (ve : T.variant_expr) : string option =
  match hs.Cil_types.skind with
  | Cil_types.Loop _ when not (stmt_has_variant hs) ->
    let T.VE_SubBoundCounter (m, _) = ve in
    let loc = Cil_datatype.Stmt.loc hs and m_exit = Z.succ m in
    let guard_vars = collect_component_guard_vars aut verts in
    let best : (int * Cil_types.term * string) option ref = ref None in
    let consider score t desc = match !best with
      | None -> best := Some (score, t, desc)
      | Some (s0, _, _) when score < s0 -> best := Some (score, t, desc) | _ -> ()
    in
    StdOpt.iter (fun o ->
      Hashtbl.iter (fun vi va ->
        if Ast_types.C.is_integral vi.Cil_types.vtype then
          let base_pen = (if va.va_outer_dep then 100 else 0) + (if Cil_datatype.Varinfo.Set.mem vi guard_vars then 0 else 50) in
          match va.va_c_lo, va.va_c_hi, va.va_k_lo, va.va_k_hi with
          | _, Some ch, Some kl, Some kh when Z.gt kl Z.zero ->
            let upper = Z.add ch (Z.mul kh m_exit) in
            let t = Logic_const.term ~loc (Cil_types.TBinOp (Cil_types.MinusA, Logic_const.tint ~loc upper, lift_cvar_to_integer loc vi)) Cil_types.Linteger in
            let pen = base_pen + (if Z.equal kl kh then 0 else 10) + (if Z.equal kl Z.one && Z.equal kh Z.one then 0 else 2) in
            consider pen t (Printf.sprintf "%s - %s" (Z.to_string upper) vi.Cil_types.vname)
          | Some cl, _, Some kl, Some kh when Z.lt kh Z.zero ->
            let lower = Z.add cl (Z.mul kl m_exit) and t_vi = lift_cvar_to_integer loc vi in
            let t, desc =
              if Z.is_zero lower then (t_vi, vi.Cil_types.vname)
              else (Logic_const.term ~loc (Cil_types.TBinOp (Cil_types.MinusA, t_vi, Logic_const.tint ~loc lower)) Cil_types.Linteger,
                    Printf.sprintf "%s - (%s)" vi.Cil_types.vname (Z.to_string lower))
            in
            let pen = base_pen + (if Z.equal kl kh then 0 else 10) + (if Z.equal kl Z.minus_one && Z.equal kh Z.minus_one then 0 else 2) in
            consider pen t desc
          | _ -> ()) o.obs_var_aff) obs_opt;
    let emit t desc =
      Annotations.add_code_annot variant_emitter ~kf hs (Logic_const.new_code_annotation (Cil_types.AVariant (t, None)));
      Some desc
    in
    (match !best with
     | Some (_, t, desc) -> emit t desc
     | None when Z.is_zero m -> emit (Logic_const.tint ~loc Z.zero) "0"
     | None -> None)
  | _ -> None

(* Verdict formatting & minimal JSON emitter *)

let string_of_unknown_reason = function
  | T.UR_NonAffine -> "Unknown_non_affine" | T.UR_PointerSentinel -> "Unknown_pointer_sentinel"
  | T.UR_DataDependent -> "Unknown_data_dependent" | T.UR_UnreducedGuard -> "Unknown_unreduced_guard"
  | T.UR_Recursive -> "Unknown_recursive" | T.UR_OverflowTainted -> "Unknown_overflow_tainted"
  | T.UR_PartialAnalysis -> "Unknown_partial_analysis"

let string_of_term_verdict = function
  | T.TV_Terminates _ -> "Terminates" | T.TV_NonTerm -> "NonTerminating"
  | T.TV_Unknown r -> string_of_unknown_reason r

let string_of_variant_expr (T.VE_SubBoundCounter (m, lid)) =
  Printf.sprintf "%s - lambda_%s" (Z.to_string m) (Z.to_string lid)

let json_escape (s : string) : string =
  let buf = Buffer.create (String.length s + 8) in
  Buffer.add_char buf '"';
  String.iter (function
    | '"' -> Buffer.add_string buf "\\\"" | '\\' -> Buffer.add_string buf "\\\\"
    | '\b' -> Buffer.add_string buf "\\b" | '\012' -> Buffer.add_string buf "\\f"
    | '\n' -> Buffer.add_string buf "\\n" | '\r' -> Buffer.add_string buf "\\r"
    | '\t' -> Buffer.add_string buf "\\t"
    | c when Char.code c < 0x20 -> Printf.bprintf buf "\\u%04x" (Char.code c)
    | c -> Buffer.add_char buf c) s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let json_str_opt = function None -> "null" | Some s -> json_escape s
let json_z_opt = function None -> "null" | Some z -> Z.to_string z

(* Post-Eva Main Analysis Driver (14 / 14 live GaugesTerm_core operations) *)

type loop_record = {
  lr_func : string; lr_sid : int; lr_file : string; lr_line : int;
  lr_is_backgoto : bool; lr_wto_wf : bool; lr_verdict : T.term_verdict;
  lr_bound : Z.t option; lr_variant_expr : string option;
  lr_acsl_variant : string option; lr_reason : string;
}

type func_record = {
  fr_func : string; fr_eva_status : string; fr_wto_wf : bool;
  fr_is_rec_scc : bool; fr_reaches_rec : bool; fr_num_loops : int; fr_num_term_loops : int;
  fr_verdict : T.term_verdict; fr_bound : Z.t option; fr_max_steps : Z.t option;
  fr_worst_loop_verdict : T.term_verdict option; fr_reason : string;
}

let analyze_term_wto (part : EA.wto) : bool * Z.t list =
  let wto_p = term_wto_of_ea part in
  (T.api_term_wto_is_well_formed wto_p, T.api_term_wto_heads wto_p)

let classify_and_join_loop ~is_rec_or_partial ~all_exits_unreachable ~overflow_tainted
    ~eff_first_bound ~eff_merged_bound ~fallback_reason : T.term_verdict =
  let cls b = T.api_term_classify_loop is_rec_or_partial true all_exits_unreachable overflow_tainted b fallback_reason in
  T.api_term_join_verdict (cls eff_first_bound) (cls eff_merged_bound)

let summarize_loop_verdict ~lid ~is_rec_or_partial ~all_exits_unreachable ~overflow_tainted
    ~eff_first_bound ~eff_merged_bound ~fallback_reason =
  let verdict = classify_and_join_loop ~is_rec_or_partial ~all_exits_unreachable ~overflow_tainted
      ~eff_first_bound ~eff_merged_bound ~fallback_reason in
  (verdict, T.api_term_verdict_bound verdict, T.api_term_emit_loop_variant lid verdict)

let eval_func_verdict_uncached cg_info lvs st_str visiting eval_callee kf : T.term_verdict =
  let is_rec_flag, eff_lvs, callee_vs =
    if KfSet.mem kf visiting || KfSet.mem kf cg_info.cgi_reaches_rec_or_partial then (true, lvs, [])
    else if st_str = "Builtin" || st_str = "SpecUsed" then (false, [], [])
    else if st_str <> "Complete" then (true, lvs, [])
    else
      let visiting' = KfSet.add kf visiting in
      let cvs = KfSet.fold (fun ckf acc ->
        (if Kernel_function.equal ckf kf then T.TV_Unknown T.UR_Recursive else eval_callee visiting' ckf) :: acc)
        (cg_info.cgi_callees_of kf) []
      in
      (false, lvs, cvs)
  in
  T.api_term_eval_function is_rec_flag eff_lvs callee_vs

let is_terminating_of to_verdict item = T.api_term_verdict_is_terminates (to_verdict item)
let compute_wto_max_steps lvs = T.api_term_wto_max_steps (List.filter_map (fun v -> T.api_term_verdict_bound v) lvs)
let decode_fn_bound_and_steps lvs fn_bound is_term = (fn_bound, if is_term then Some (compute_wto_max_steps lvs) else None)
let summarize_func_verdict lvs fn_verdict =
  decode_fn_bound_and_steps lvs (T.api_term_verdict_bound fn_verdict) (T.api_term_verdict_is_terminates fn_verdict)
let join_verdict_nonempty first rest =
  List.fold_left (fun acc v -> T.api_term_join_verdict acc v) (T.api_term_join_verdict first first) rest

let write_json_report out_path cg_info loops funcs ~unreachable_loops ~emitted_acsl_count ~c_term ~c_fn_term =
  let count_u r = List.length (List.filter (fun l -> l.lr_verdict = T.TV_Unknown r) loops) in
  let c_nonterm = List.length (List.filter (fun l -> l.lr_verdict = T.TV_NonTerm) loops) in
  let c_backgoto = List.length (List.filter (fun l -> l.lr_is_backgoto) loops) in
  let buf = Buffer.create 4096 in
  Printf.bprintf buf
    "{\n  \"core\": \"GaugesTerm_core\",\n  \"summary\": {\n\
     \    \"callgraph_acyclic\": %b,\n    \"total_functions\": %d,\n    \"terminating_functions\": %d,\n\
     \    \"total_wto_loops\": %d,\n    \"unreachable_wto_loops\": %d,\n    \"wto_backgoto_loops\": %d,\n\
     \    \"acsl_variants_emitted\": %d,\n    \"verdict_counts\": {\n\
     \      \"Terminates\": %d,\n      \"Unknown_non_affine\": %d,\n      \"Unknown_pointer_sentinel\": %d,\n\
     \      \"Unknown_data_dependent\": %d,\n      \"Unknown_unreduced_guard\": %d,\n      \"Unknown_recursive\": %d,\n\
     \      \"Unknown_overflow_tainted\": %d,\n      \"Unknown_partial_analysis\": %d,\n      \"NonTerminating\": %d\n\
     \    }\n  },\n  \"loops\": [\n"
    cg_info.cgi_acyclic (List.length funcs) c_fn_term (List.length loops) unreachable_loops c_backgoto
    emitted_acsl_count c_term (count_u T.UR_NonAffine) (count_u T.UR_PointerSentinel) (count_u T.UR_DataDependent)
    (count_u T.UR_UnreducedGuard) (count_u T.UR_Recursive) (count_u T.UR_OverflowTainted) (count_u T.UR_PartialAnalysis) c_nonterm;
  List.iteri (fun i l ->
    if i > 0 then Buffer.add_string buf ",\n";
    Printf.bprintf buf
      "    {\"function\": %s, \"sid\": %d, \"file\": %s, \"line\": %d, \
       \"is_wto_backgoto\": %b, \"wto_well_formed\": %b, \"verdict\": %s, \"proven_bound\": %s, \
       \"variant_expr\": %s, \"acsl_variant\": %s, \"reason\": %s}"
      (json_escape l.lr_func) l.lr_sid (json_escape l.lr_file) l.lr_line l.lr_is_backgoto l.lr_wto_wf
      (json_escape (string_of_term_verdict l.lr_verdict)) (json_z_opt l.lr_bound)
      (json_str_opt l.lr_variant_expr) (json_str_opt l.lr_acsl_variant) (json_escape l.lr_reason)) loops;
  Buffer.add_string buf "\n  ],\n  \"functions\": [\n";
  List.iteri (fun i f ->
    if i > 0 then Buffer.add_string buf ",\n";
    Printf.bprintf buf
      "    {\"function\": %s, \"eva_status\": %s, \"wto_well_formed\": %b, \
       \"is_recursive_scc\": %b, \"reaches_recursive\": %b, \"num_loops\": %d, \"num_terminating_loops\": %d, \
       \"verdict\": %s, \"bound\": %s, \"max_steps\": %s, \"worst_loop_verdict\": %s, \"reason\": %s}"
      (json_escape f.fr_func) (json_escape f.fr_eva_status) f.fr_wto_wf f.fr_is_rec_scc f.fr_reaches_rec
      f.fr_num_loops f.fr_num_term_loops (json_escape (string_of_term_verdict f.fr_verdict))
      (json_z_opt f.fr_bound) (json_z_opt f.fr_max_steps)
      (json_str_opt (StdOpt.map string_of_term_verdict f.fr_worst_loop_verdict)) (json_escape f.fr_reason)) funcs;
  Buffer.add_string buf "\n  ]\n}\n";
  let oc = open_out_bin out_path in
  Fun.protect ~finally:(fun () -> close_out oc) (fun () -> output_string oc (Buffer.contents buf));
  Self.feedback "wrote %s (%d WTO loops, %d Terminates, %d NonTerminating)" out_path (List.length loops) c_term c_nonterm

let run_termination_pass () =
  let cg_info = compute_callgraph_info () and ovf_tbl = collect_overflow_alarm_stmts () and emit_acsl = EmitVariants.get () in
  let loop_records = ref [] and unreachable_loops = ref 0 and emitted_acsl_count = ref 0 in
  let func_loop_verdicts : (Kernel_function.t, T.term_verdict list) Hashtbl.t = Hashtbl.create 64 in
  let func_status_str : (Kernel_function.t, string) Hashtbl.t = Hashtbl.create 64 in
  let func_wto_wf : (Kernel_function.t, bool) Hashtbl.t = Hashtbl.create 64 in

  Globals.Functions.iter (fun kf ->
    let st = Eva.Analysis.status kf in
    if st <> Eva.Analysis.Unreachable then begin
      let st_str = match st with
        | Eva.Analysis.Analyzed Eva.Analysis.Complete -> "Complete"
        | Eva.Analysis.Analyzed Eva.Analysis.Partial -> "Partial"
        | Eva.Analysis.Analyzed Eva.Analysis.NoResults -> "NoResults"
        | Eva.Analysis.SpecUsed -> "SpecUsed" | Eva.Analysis.Builtin _ -> "Builtin"
        | Eva.Analysis.Unreachable -> "Unreachable"
      in
      Hashtbl.replace func_status_str kf st_str;
      let kf_verdicts = ref [] and wto_wf = ref true in
      if Kernel_function.is_definition kf && (match st with Eva.Analysis.Analyzed _ -> true | _ -> false) then begin
        let aut : EA.automaton = EA.get_automaton kf in
        let wf, head_ids = analyze_term_wto aut.EA.wto in
        wto_wf := wf;
        let comp_tbl : (int, EA.vertex * EA.wto) Hashtbl.t = Hashtbl.create 16 in
        index_wto_components comp_tbl aut.EA.wto;
        let kf_is_rec = KfSet.mem kf cg_info.cgi_reaches_rec_or_partial in
        let kf_complete = (st = Eva.Analysis.Analyzed Eva.Analysis.Complete) in
        List.iter (fun lid ->
          if Z.fits_int lid then
            let sid = Z.to_int lid in
            match Hashtbl.find_opt comp_tbl sid with
            | Some (h, body) ->
              (match head_stmt_of_vertex h with
               | Some hs when not (Eva.Results.is_reachable hs) -> incr unreachable_loops
               | Some hs ->
                 let loc = Cil_datatype.Stmt.loc hs in
                 let file = Format.asprintf "%a" Filepath.pretty (Fileloc.path loc) and line = Fileloc.line loc in
                 let is_backgoto = match hs.Cil_types.skind with Cil_types.Loop _ -> false | _ -> true in
                 let verts = collect_wto_vertices (EA.Vertex.Set.singleton h) body in
                 let obs_opt = Hashtbl.find_opt obs_tbl sid in
                 let is_rec_or_partial =
                   kf_is_rec || not kf_complete || component_calls_recursive aut verts cg_info.cgi_reaches_rec_or_partial
                 in
                 let all_exits_unreachable = not is_rec_or_partial && not (component_has_reachable_exit kf aut h body) in
                 let raw_merged, raw_first = match obs_opt with
                   | Some o when o.obs_calls > 0 -> (o.obs_merged_bound, o.obs_first_bound)
                   | _ -> (Some Z.zero, Some Z.zero)
                 in
                 (* Fail closed if WTO partition is not well-formed *)
                 let eff_merged_bound = if wf then raw_merged else None in
                 let eff_first_bound = if wf then raw_first else None in
                 let overflow_tainted =
                   if is_rec_or_partial || all_exits_unreachable then false
                   else match obs_opt, eff_merged_bound with
                     | Some o, Some m when o.obs_calls > 0 -> bound_tainted_by_overflow aut verts o m ovf_tbl
                     | _ -> false
                 in
                 let fallback_reason, fallback_desc =
                   if not wf then (T.UR_UnreducedGuard, "malformed WTO partition (failed api_term_wto_is_well_formed)")
                   else if StdOpt.is_none eff_merged_bound && not is_rec_or_partial && not all_exits_unreachable then
                     classify_unknown_blocker aut verts obs_opt
                   else (T.UR_UnreducedGuard, "unbounded counter")
                 in
                 let verdict, bound_opt, variant_opt =
                   summarize_loop_verdict ~lid ~is_rec_or_partial ~all_exits_unreachable ~overflow_tainted
                     ~eff_first_bound ~eff_merged_bound ~fallback_reason
                 in
                 let acsl_variant =
                   if emit_acsl then StdOpt.bind variant_opt (fun ve ->
                     let res = attach_acsl_loop_variant kf aut verts hs obs_opt ve in
                     if StdOpt.is_some res then incr emitted_acsl_count; res)
                   else None
                 in
                 let reason = match verdict with
                   | T.TV_Terminates m ->
                     (match obs_opt with
                      | Some o when o.obs_calls > 0 -> Printf.sprintf "GaugesTerm_core certified counter bound lambda <= %s" (Z.to_string m)
                      | _ -> "back-edge never reached in Eva (0 back-edge iterations, reachable exit)")
                   | T.TV_NonTerm -> "WTO head is reachable but all outgoing exits are unreachable in Eva"
                   | T.TV_Unknown T.UR_Recursive ->
                     if not kf_complete then "enclosing function Eva status is Partial/NoResults"
                     else "enclosing function or callee inside loop reaches a recursive SCC"
                   | T.TV_Unknown T.UR_OverflowTainted ->
                     "finite bound rejected: guard variable can hit unproved overflow alarm at lambda = m+1"
                   | T.TV_Unknown _ -> fallback_desc
                 in
                 kf_verdicts := verdict :: !kf_verdicts;
                 loop_records := {
                   lr_func = Kernel_function.get_name kf; lr_sid = sid; lr_file = file; lr_line = line;
                   lr_is_backgoto = is_backgoto; lr_wto_wf = wf; lr_verdict = verdict; lr_bound = bound_opt;
                   lr_variant_expr = StdOpt.map string_of_variant_expr variant_opt;
                   lr_acsl_variant = acsl_variant; lr_reason = reason;
                 } :: !loop_records
               | None -> ())
            | None -> ()) head_ids
      end;
      Hashtbl.replace func_wto_wf kf !wto_wf;
      Hashtbl.replace func_loop_verdicts kf (List.rev !kf_verdicts)
    end);

  let func_verdict_memo : (Kernel_function.t, T.term_verdict) Hashtbl.t = Hashtbl.create 64 in
  let rec eval_func_verdict visiting kf =
    match Hashtbl.find_opt func_verdict_memo kf with
    | Some v -> v
    | None ->
      let lvs = StdOpt.value ~default:[] (Hashtbl.find_opt func_loop_verdicts kf) in
      let st_str = StdOpt.value ~default:"Unreachable" (Hashtbl.find_opt func_status_str kf) in
      let v = eval_func_verdict_uncached cg_info lvs st_str visiting eval_func_verdict kf in
      Hashtbl.replace func_verdict_memo kf v; v
  in

  let func_records = ref [] in
  Hashtbl.iter (fun kf st_str ->
    let lvs = StdOpt.value ~default:[] (Hashtbl.find_opt func_loop_verdicts kf) in
    let wf = StdOpt.value ~default:true (Hashtbl.find_opt func_wto_wf kf) in
    let n_term = List.length (List.filter (is_terminating_of Fun.id) lvs) in
    let fn_verdict = eval_func_verdict KfSet.empty kf in
    let fn_bound, max_steps = summarize_func_verdict lvs fn_verdict in
    let worst_loop = match lvs with [] -> None | first :: rest -> Some (join_verdict_nonempty first rest) in
    let reason = match fn_verdict with
      | T.TV_Terminates _ ->
        if st_str = "Builtin" || st_str = "SpecUsed" then Printf.sprintf "external %s (acyclic leaf)" st_str
        else "acyclic callgraph, all loops and callees certified terminating"
      | T.TV_NonTerm -> "contains or calls definitely non-terminating loop"
      | T.TV_Unknown T.UR_Recursive ->
        if KfSet.mem kf cg_info.cgi_reaches_rec_or_partial then "function is in or reaches a recursive/partial callgraph component"
        else if st_str <> "Complete" then Printf.sprintf "Eva analysis status is %s" st_str
        else "contains or calls recursive/partial loop or callee"
      | T.TV_Unknown r -> Printf.sprintf "contains or calls unproved loop/callee (%s)" (string_of_unknown_reason r)
    in
    func_records := {
      fr_func = Kernel_function.get_name kf; fr_eva_status = st_str; fr_wto_wf = wf;
      fr_is_rec_scc = KfSet.mem kf cg_info.cgi_rec_sccs;
      fr_reaches_rec = KfSet.mem kf cg_info.cgi_reaches_rec_or_partial;
      fr_num_loops = List.length lvs; fr_num_term_loops = n_term;
      fr_verdict = fn_verdict; fr_bound = fn_bound; fr_max_steps = max_steps;
      fr_worst_loop_verdict = worst_loop; fr_reason = reason;
    } :: !func_records) func_status_str;

  let loops = List.sort (fun a b ->
    let c = String.compare a.lr_func b.lr_func in if c <> 0 then c else Int.compare a.lr_sid b.lr_sid) !loop_records in
  let funcs = List.sort (fun a b -> String.compare a.fr_func b.fr_func) !func_records in
  let c_term = List.length (List.filter (is_terminating_of (fun l -> l.lr_verdict)) loops) in
  let c_nonterm = List.length (List.filter (fun l -> l.lr_verdict = T.TV_NonTerm) loops) in
  let c_fn_term = List.length (List.filter (is_terminating_of (fun f -> f.fr_verdict)) funcs) in

  Self.result
    "GaugesTerm_core summary: callgraph_acyclic=%b, functions=%d/%d Terminates, \
     loops=%d/%d Terminates (%d NonTerminating, %d unreachable), acsl_variants_emitted=%d"
    cg_info.cgi_acyclic c_fn_term (List.length funcs) c_term (List.length loops)
    c_nonterm !unreachable_loops !emitted_acsl_count;

  List.iter (fun l -> match l.lr_verdict with
    | T.TV_Terminates m ->
      let v_note = StdOpt.fold ~none:"" ~some:(Printf.sprintf ", acsl_variant=(%s)") l.lr_acsl_variant in
      Self.result "  loop %s (sid=%d, %s:%d): Terminates (bound <= %s%s)" l.lr_func l.lr_sid l.lr_file l.lr_line (Z.to_string m) v_note
    | T.TV_NonTerm -> Self.result "  loop %s (sid=%d, %s:%d): NonTerminating (%s)" l.lr_func l.lr_sid l.lr_file l.lr_line l.lr_reason
    | T.TV_Unknown r -> Self.result "  loop %s (sid=%d, %s:%d): Unknown (%s: %s)" l.lr_func l.lr_sid l.lr_file l.lr_line (string_of_unknown_reason r) l.lr_reason) loops;

  List.iter (fun f -> match f.fr_verdict, f.fr_bound, f.fr_max_steps with
    | T.TV_Terminates _, Some b, Some s -> Self.result "  function %s: Terminates (bound <= %s, max_steps <= %s)" f.fr_func (Z.to_string b) (Z.to_string s)
    | T.TV_NonTerm, _, _ -> Self.result "  function %s: NonTerminating (%s)" f.fr_func f.fr_reason
    | T.TV_Unknown r, _, _ -> Self.result "  function %s: Unknown (%s: %s)" f.fr_func (string_of_unknown_reason r) f.fr_reason
    | T.TV_Terminates m, _, _ -> Self.result "  function %s: Terminates (bound <= %s)" f.fr_func (Z.to_string m)) funcs;

  let out_path = String.trim (OutFile.get ()) in
  if out_path <> "" then
    write_json_report out_path cg_info loops funcs
      ~unreachable_loops:!unreachable_loops ~emitted_acsl_count:!emitted_acsl_count ~c_term ~c_fn_term

let () =
  Eva.Analysis.register_computation_hook ~on:Eva.Analysis.Computing (fun _ -> reset_observations ());
  Eva.Analysis.register_computation_hook ~on:Eva.Analysis.Computed (fun _ ->
    if Enabled.get () && not !has_run_for_eva then (has_run_for_eva := true; run_termination_pass ()))

let main () =
  if Enabled.get () && not !has_run_for_eva then begin
    if not (Eva.Analysis.is_computed ()) then Eva.Analysis.compute ();
    if not !has_run_for_eva then (has_run_for_eva := true; run_termination_pass ())
  end

let () = Boot.Main.extend main
let registered = true
