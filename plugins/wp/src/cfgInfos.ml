(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module Cfg = Interpreted_automata
module Fset = Kernel_function.Set
module Sset = Cil_datatype.Stmt.Set
module Pset = Property.Set
module Shash = Cil_datatype.Stmt.Hashtbl

(* -------------------------------------------------------------------------- *)
(* --- Compute Kernel-Function & CFG Infos for WP                         --- *)
(* -------------------------------------------------------------------------- *)

module CheckPath = Graph.Path.Check(Cfg.G)
module Vhash = Cfg.Vertex.Hashtbl

type wb_cfg_data = {
  wb_nodes : (Frama_c_verified_v4_cores.Wp_backend_core_rocq.nkind * int list) list ;
  wb_has_asm_goto : bool ;
  wb_v_to_idx : int Vhash.t ;
  wb_entry_idx : int ;
  wb_loop_indices : int list ;
  wb_reachable : bool array option ;
}

type t = {
  body : Cfg.automaton option ;
  checkpath : CheckPath.path_checker option ;
  wb_cfg : wb_cfg_data option ;
  reachability : WpReached.reachability option ;
  mutable annots : bool; (* has goals to prove *)
  mutable doomed : WpPropId.prop_id Bag.t;
  mutable calls : Kernel_function.Set.t;
  mutable dead_exit_flag : bool;
  mutable no_variant_loops : Sset.t;
  mutable terminates_deps : Pset.t;
}

(* -------------------------------------------------------------------------- *)
(* --- Getters                                                            --- *)
(* -------------------------------------------------------------------------- *)

let body infos = infos.body
let calls infos = infos.calls
let dead_exit infos = infos.dead_exit_flag
let annots infos = infos.annots
let doomed infos = infos.doomed

let wp_reached_smoking s = function
  | None -> false
  | Some reachability -> WpReached.smoking reachability s

let smoking infos s = wp_reached_smoking s infos.reachability

(* Verified drop-in (WpBackend_core, issues #308 & #309): build the CFG with
   KAsmGoto targets and route reachability via Wp_backend_core_rocq.{api_dead,
   closure,succ_fixed} and cycle-free termination via api_terminates. *)
let build_wb_cfg (cfg : Cfg.automaton) : wb_cfg_data =
  let module WB = Frama_c_verified_v4_cores.Wp_backend_core_rocq in
  let verts = Cfg.G.fold_vertex (fun v acc -> v :: acc) cfg.graph [] in
  let n = List.length verts in
  let v_to_idx = Vhash.create (max 16 n) in
  List.iteri (fun i v -> Vhash.add v_to_idx v i) verts ;
  let has_asm_goto = ref false in
  let loop_indices = ref [] in
  let nodes =
    List.mapi (fun i v ->
      let edges = Cfg.G.succ_e cfg.graph v in
      let nsucc =
        List.filter_map (fun (_, _, dst) -> Vhash.find_opt v_to_idx dst) edges
      in
      let asm_targets =
        List.concat_map (fun (_, e, _) ->
          match e.Cfg.edge_transition with
          | Cfg.Instr (Cil_types.Asm (_, _, Some { asm_gotos = (_ :: _) as gs; _ }, _), _) ->
            List.filter_map (fun tref ->
              match Shash.find_opt cfg.stmt_table !tref with
              | Some (tv, _) -> Vhash.find_opt v_to_idx tv
              | None -> None
            ) gs
          | _ -> []
        ) edges
      in
      let nk =
        if asm_targets <> [] then begin
          has_asm_goto := true ;
          WB.KAsmGoto asm_targets
        end else match v.Cfg.vertex_control with
          | Cfg.Loop _ ->
            loop_indices := i :: !loop_indices ;
            WB.KLoop
          | _ ->
            if Cfg.Vertex.equal v cfg.return_point then WB.KReturn
            else WB.KPlain
      in
      (nk, nsucc)
    ) verts
  in
  let entry_idx = Option.value ~default:0 (Vhash.find_opt v_to_idx cfg.entry_point) in
  let wb_reachable =
    if !has_asm_goto && n > 64 then
      let wcfg = WB.cfg_of nodes in
      let arr = Array.make n false in
      (match WB.closure (WB.succ_fixed wcfg) (n + 1) [entry_idx] with
       | None -> Array.fill arr 0 n true
       | Some rs -> List.iter (fun r -> if 0 <= r && r < n then arr.(r) <- true) rs) ;
      Some arr
    else None
  in
  {
    wb_nodes = nodes ;
    wb_has_asm_goto = !has_asm_goto ;
    wb_v_to_idx = v_to_idx ;
    wb_entry_idx = entry_idx ;
    wb_loop_indices = !loop_indices ;
    wb_reachable ;
  }

let unreachable infos v =
  match infos.wb_cfg with
  | Some wd when wd.wb_has_asm_goto ->
    (match Vhash.find_opt wd.wb_v_to_idx v with
     | None -> true
     | Some idx ->
       match wd.wb_reachable with
       | Some arr -> not arr.(idx)
       | None ->
         Frama_c_verified_v4_cores.Wp_backend_core_rocq.api_dead
           wd.wb_nodes wd.wb_entry_idx idx)
  | _ ->
    match infos.body, infos.checkpath with
    | Some cfg , Some checkpath ->
      not @@ CheckPath.check_path checkpath cfg.entry_point v
    | _ -> true

let cfg_acyclic_for_termination infos =
  let module WB = Frama_c_verified_v4_cores.Wp_backend_core_rocq in
  match infos.wb_cfg with
  | None -> true
  | Some wd ->
    if wd.wb_loop_indices = [] then
      WB.api_terminates wd.wb_nodes wd.wb_entry_idx
    else begin
      (* All reachable syntactic Loop statements have variants (checked by
         infos.no_variant_loops = Sset.empty). Redirect edges entering any
         Loop header to a fresh sink node so api_terminates rejects every
         reachable non-natural goto cycle (outside or inside any loop body)
         while preserving natural variant-checked loops. *)
      let n = List.length wd.wb_nodes in
      let is_loop = Array.make n false in
      List.iter (fun i -> if 0 <= i && i < n then is_loop.(i) <- true) wd.wb_loop_indices ;
      let redirect t = if 0 <= t && t < n && is_loop.(t) then n else t in
      let cut_nodes =
        List.map (fun (nk, succs) ->
          let nk' = match nk with
            | WB.KAsmGoto ts -> WB.KAsmGoto (List.map redirect ts)
            | other -> other
          in
          (nk', List.map redirect succs)
        ) wd.wb_nodes @ [(WB.KReturn, [])]
      in
      WB.api_terminates cut_nodes wd.wb_entry_idx &&
      List.for_all (fun lv -> WB.api_terminates cut_nodes lv) wd.wb_loop_indices
    end

let terminates_deps infos = infos.terminates_deps

(* -------------------------------------------------------------------------- *)
(* --- Selected Properties                                                --- *)
(* -------------------------------------------------------------------------- *)

let selected ~bhv ~prop pid =
  (prop = [] || WpPropId.select_by_name prop pid) &&
  (bhv = [] || WpPropId.select_for_behaviors bhv pid)

let selected_default ~bhv =
  bhv=[] || List.mem Cil.default_behavior_name bhv

let selected_name ~prop name =
  prop=[] || WpPropId.are_selected_names prop [name]

let selected_assigns ~prop = function
  | Cil_types.WritesAny -> false
  | Writes _ when prop = [] -> true
  | Writes l ->
    let collect_names l (t, _) =
      WpPropId.ident_names t.Cil_types.it_content.term_name @ l
    in
    let names = List.fold_left collect_names ["@assigns"] l in
    WpPropId.are_selected_names prop names

let selected_allocates ~prop = function
  | Cil_types.FreeAllocAny -> false
  | _ -> (selected_name ~prop "@allocates" || selected_name ~prop "@frees")

let selected_precond ~prop ip =
  prop = [] ||
  let tk_name = "@requires" in
  let tp_names = WpPropId.user_pred_names ip.Cil_types.ip_content in
  WpPropId.are_selected_names prop (tk_name :: tp_names)

let selected_postcond ~prop (tk,ip) =
  prop = [] ||
  let tk_name = "@" ^ WpPropId.string_of_termination_kind tk in
  let tp_names = WpPropId.user_pred_names ip.Cil_types.ip_content in
  WpPropId.are_selected_names prop (tk_name :: tp_names)

let selected_requires ~prop (b : Cil_types.funbehavior) =
  List.exists (selected_precond ~prop) b.b_requires

let selected_call ~bhv ~prop kf =
  bhv = [] && List.exists (selected_requires ~prop) (Annotations.behaviors kf)

let selected_clause ~prop name getter kf =
  getter kf <> [] && selected_name ~prop name

let selected_terminates ~prop kf =
  match Annotations.terminates kf with
  | None ->
    false
  | Some ip ->
    let tk_name = "@terminates" in
    let tp_names = WpPropId.user_pred_names ip.Cil_types.ip_content in
    WpPropId.are_selected_names prop (tk_name :: tp_names)

let selected_decreases ~prop kf =
  match Annotations.decreases kf with
  | None -> false
  | Some (it, _) ->
    let tk_name = "@decreases" in
    let tp_names = WpPropId.ident_names it.term_name in
    WpPropId.are_selected_names prop (tk_name :: tp_names)

let selected_disjoint_complete kf ~bhv ~prop =
  selected_default ~bhv &&
  ( selected_clause ~prop "@complete_behaviors" Annotations.complete kf ||
    selected_clause ~prop "@disjoint_behaviors" Annotations.disjoint kf )

let selected_bhv ~smoking ~bhv ~prop (b : Cil_types.funbehavior) =
  (bhv = [] || List.mem b.b_name bhv) &&
  begin
    (selected_assigns ~prop b.b_assigns) ||
    (selected_allocates ~prop b.b_allocation) ||
    (smoking && b.b_requires <> []) ||
    (List.exists (selected_postcond ~prop) b.b_post_cond)
  end

let selected_main_bhv ~bhv ~prop (b : Cil_types.funbehavior) =
  (bhv = [] || List.mem b.b_name bhv) && (selected_requires ~prop b)

(* -------------------------------------------------------------------------- *)
(* --- Calls                                                              --- *)
(* -------------------------------------------------------------------------- *)

let collect_calls ~bhv ?(on_missing_calls=fun _ -> ()) kf stmt =
  let open Cil_types in
  match stmt.skind with
  | Instr(Call(_,fct,_,_)) ->
    begin
      match Kernel_function.get_called fct with
      | Some kf -> Fset.singleton kf
      | None ->
        let bhvs =
          if bhv = []
          then begin
            List.map (fun b -> b.b_name) (Annotations.behaviors kf)
          end
          else bhv in
        let calls =
          List.fold_left
            (fun fs bhv -> match Dyncall.get ~bhv stmt with
               | None -> fs
               | Some(_,kfs) -> List.fold_right Fset.add kfs fs
            ) Fset.empty bhvs
        in
        if Fset.is_empty calls then
          on_missing_calls stmt ;
        calls
    end
  | Instr(Local_init(x,ConsInit(vf, args, kind), loc)) ->
    Cil.treat_constructor_as_func
      (fun _r fct _args _loc ->
         match Kernel_function.get_called fct with
         | Some kf -> Fset.singleton kf
         | None -> Fset.empty)
      x vf args kind loc
  | _ -> Fset.empty

(* -------------------------------------------------------------------------- *)
(* --- Recursion                                                          --- *)
(* -------------------------------------------------------------------------- *)

module Callees = WpContext.StaticGenerator(Kernel_function)
    (struct
      type key = Kernel_function.t
      type data = Fset.t * Cil_types.stmt list
      (** functions + unspecified function pointer calls *)

      let name = "Wp.CfgInfos.SCallees"
      let compile = function
        | { Cil_types.fundec = Definition(fd, _ ) } as kf ->
          let stmts = ref [] in
          let on_missing_calls s = stmts := s :: !stmts in
          let fold e s =
            Fset.union e (collect_calls ~on_missing_calls ~bhv:[] kf s)
          in
          let kfs = List.fold_left fold Fset.empty fd.sallstmts in
          kfs, !stmts
        | _ -> Fset.empty, []
    end)

module RecursiveClusters : sig
  val is_recursive : Kernel_function.t -> bool
  val in_cluster : caller:Kernel_function.t -> Kernel_function.t -> bool
end =
struct
  (* Tarjan's algorithm, adapted from:
       http://pauillac.inria.fr/~levy/why3/graph/abs/scct/2/scc.html
     (proved in Why3)
  *)
  let successors kf = fst @@ Callees.get kf

  module HT = Cil_datatype.Kf.Hashtbl

  type env = {
    mutable stack: Fset.elt list;
    mutable id: int;
    table: (Fset.elt, int) Hashtbl.t ;
    clusters: Fset.t option HT.t ;
  }

  let rec unstack_to x ?(cluster=[]) = function
    | [] -> cluster, []
    | y :: s' when Kernel_function.equal y x -> x :: cluster, s'
    | y :: s' -> unstack_to x ~cluster:(y :: cluster) s'

  let rec dfs roots env =
    try
      let v = Fset.choose roots in
      let vn =
        try Hashtbl.find env.table v
        with Not_found -> visit_node v env
      in
      let others_n = dfs (Fset.remove v roots) env in
      min vn others_n
    with Not_found -> max_int
  and visit_node x env =
    let n = env.id in
    Hashtbl.replace env.table x n ;
    env.id <- n + 1;
    env.stack <- x :: env.stack;
    let base = dfs (successors x) env in
    if base < n then base
    else begin
      let (cluster, stack) = unstack_to x env.stack in
      List.iter (fun v -> Hashtbl.replace env.table v max_int) cluster ;
      env.stack <- stack;
      begin match cluster with
        | [ x ] when base = max_int ->
          HT.add env.clusters x None
        | cluster ->
          let set = Some (Fset.of_list cluster) in
          List.iter (fun kf -> HT.add env.clusters kf set) cluster
      end ;
      max_int
    end

  let make_clusters s =
    let e = {
      stack = []; id = 0; table = Hashtbl.create 37; clusters = HT.create 37
    } in
    ignore (dfs s e);
    e.clusters

  module RTable =
    State_builder.Option_ref(HT.Make(Datatype.Option(Fset)))
      (struct
        let name = "Wp.CfgInfo.RecursiveClusters"
        let dependencies = [ Ast.self ]
      end)

  let create () =
    let kfs = ref Kernel_function.Set.empty in
    Globals.Functions.iter(fun kf -> kfs := Fset.add kf !kfs) ;
    make_clusters !kfs

  let table () = RTable.memo create

  let get_cluster kf = HT.find (table ()) kf
  let is_recursive kf =
    (* in a recursive cluster or contains unspecified function pointer call *)
    None <> get_cluster kf || [] <> snd @@ Callees.get kf

  let in_cluster ~caller callee =
    match get_cluster caller with
    | None -> false
    | Some cluster -> Fset.mem callee cluster
end

let is_recursive = RecursiveClusters.is_recursive
let in_cluster = RecursiveClusters.in_cluster

let is_entry_point kf =
  not @@ Kernel.LibEntry.get () && Kernel_function.is_entry_point kf

(* -------------------------------------------------------------------------- *)
(* --- No variant loops                                                   --- *)
(* -------------------------------------------------------------------------- *)

let collect_loops_no_variant kf stmt =
  let open Cil_types in
  let fold_no_variant _ = function
    | { annot_content = AVariant v } as ca -> fun _ -> Some (ca, v)
    | _ -> Fun.id
  in
  let props_of_v ca v =
    let (d, _), (p, _) = CfgAnnot.mk_variant_properties kf stmt ca v in
    Pset.union
      (Pset.singleton @@ WpPropId.property_of_id d)
      (Pset.singleton @@ WpPropId.property_of_id p)
  in
  match stmt.skind with
  | Loop _ ->
    begin match Annotations.fold_code_annot fold_no_variant stmt None with
      | None -> Sset.singleton stmt, Pset.empty
      | Some (ca, v) -> Sset.empty, props_of_v ca (fst v)
    end
  | _ ->
    Sset.empty, Pset.empty

(* -------------------------------------------------------------------------- *)
(* --- Trivially terminates                                               --- *)
(* -------------------------------------------------------------------------- *)

let trivial_terminates = ref 0

let set_trivially_terminates p hyps =
  incr trivial_terminates ;
  if Wp_parameters.is_interactive ()
  || Wp_parameters.has_dkey Prover.dkey_shell
  then
    Wp_parameters.result "[Valid] Goal %a (Cfg) (Trivial)"
      WpPropId.pp_propid p ;
  let kf = Option.get @@ Property.get_kf @@ WpPropId.property_of_id p in
  let vc_annot = Wpo.VC_Annot.{
      axioms = None;
      goal = Wpo.GOAL.trivial;
      tags = [];
      warn = [];
      deps = hyps;
      path = Sset.empty;
      source = None;
    } in
  let model = WpContext.get_model () in
  let mid = WpContext.MODEL.id model in
  let po_sid = WpPropId.get_propid p in
  let po = Wpo.{
      po_model = model ;
      po_pid = p ;
      po_sid = WpPropId.get_propid p ;
      po_gid = Printf.sprintf "%s_%s" mid po_sid ;
      po_name = Pretty_utils.to_string WpPropId.pretty_local p ;
      po_idx = Wpo.Function(kf, None);
      po_formula = vc_annot ;
    }
  in
  Wpo.add po ;
  Wpo.set_result po Prover.CFG (VCS.valid)

(* -------------------------------------------------------------------------- *)
(* --- Memoization Key                                                    --- *)
(* -------------------------------------------------------------------------- *)

module Key =
struct
  type t = {
    kf: Kernel_function.t ;
    smoking: bool ;
    bhv : string list ;
    prop : string list ;
  }

  let compare a b =
    let cmp = Kernel_function.compare a.kf b.kf in
    if cmp <> 0 then cmp else
      let cmp = Stdlib.compare a.smoking b.smoking in
      if cmp <> 0 then cmp else
        let cmp = Stdlib.compare a.bhv b.bhv in
        if cmp <> 0 then cmp else
          Stdlib.compare a.prop b.prop

  let pp_filter kind fmt xs =
    match xs with
    | [] -> ()
    | x::xs ->
      Format.fprintf fmt "~%s:%s" kind x ;
      List.iter (Format.fprintf fmt ",%s") xs

  let pretty fmt k =
    begin
      Kernel_function.pretty fmt k.kf ;
      pp_filter "smoking" fmt (if k.smoking then ["true"] else []) ;
      pp_filter "bhv" fmt k.bhv ;
      pp_filter "prop" fmt k.prop ;
    end

end

(* -------------------------------------------------------------------------- *)
(* --- Main Collection Pass                                               --- *)
(* -------------------------------------------------------------------------- *)

let dead_posts ~bhv ~prop tk (bhvs : CfgAnnot.behavior list) =
  let post ~bhv ~prop tk (b: CfgAnnot.behavior) =
    let assigns, ps =  match tk with
      | Cil_types.Exits -> b.bhv_exit_assigns, b.bhv_exits
      | _ -> b.bhv_post_assigns, b.bhv_ensures in
    let ps = List.filter (selected ~prop ~bhv) @@ List.map fst ps in
    match assigns with
    | WpPropId.AssignsLocations(id, _) -> Bag.list (id :: ps)
    | _ -> Bag.list ps
  in Bag.umap_list (post ~bhv ~prop tk) bhvs

let loop_contract_pids kf stmt =
  match stmt.Cil_types.skind with
  | Loop _ ->
    let invs = CfgAnnot.get_loop_contract kf stmt in
    let add_assigns assigns l =
      match assigns with
      | WpPropId.NoAssignsInfo | AssignsAny _ -> l
      | AssignsLocations (pid, _) -> pid :: l
    in
    let verif_fold CfgAnnot.{ loop_est ; loop_ind } l =
      let l = Option.fold ~none:l ~some:(fun i -> i :: l) loop_est in
      Option.fold ~none:l ~some:(fun i -> i :: l) loop_ind
    in
    List.fold_right verif_fold invs.loop_invariants @@
    List.fold_right add_assigns invs.loop_assigns []
  | _ -> []

let compile Key.{ kf ; smoking ; bhv ; prop } =
  let open Current_loc.Operators in
  let<> UpdatedCurrentLoc = Kernel_function.get_location kf in
  let body, checkpath, wb_cfg, reachability =
    if Kernel_function.has_definition kf then
      let cfg = Cfg.get_automaton kf in
      Some cfg,
      Some (CheckPath.create cfg.graph),
      Some (build_wb_cfg cfg),
      if smoking then Some (WpReached.reachability kf) else None
    else None, None, None, None
  in
  let infos = {
    body ; checkpath ; wb_cfg ; reachability ;
    annots = false ;
    doomed = Bag.empty ;
    calls = Fset.empty ;
    dead_exit_flag = true ;
    no_variant_loops = Sset.empty ;
    terminates_deps = Pset.empty ;
  } in
  let behaviors = Annotations.behaviors kf in
  (* Inits *)
  if is_entry_point kf then
    infos.annots <- List.exists (selected_main_bhv ~bhv ~prop) behaviors ;
  (* Function Body *)
  Option.iter
    begin fun (cfg : Cfg.automaton) ->
      (* Spec Iteration *)
      if selected_decreases ~prop kf ||
         selected_terminates ~prop kf ||
         selected_disjoint_complete kf ~bhv ~prop ||
         (List.exists (selected_bhv ~smoking ~bhv ~prop) behaviors)
      then infos.annots <- true ;
      (* Stmt Iteration *)
      let module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq in
      let call_kinds = ref [] in
      Shash.iter
        (fun stmt (src,_) ->
           let missing_indirect = ref false in
           let on_missing_calls _ = missing_indirect := true in
           let fs = collect_calls ~on_missing_calls ~bhv kf stmt in
           let nv_loops, term_deps = collect_loops_no_variant kf stmt in
           let dead = unreachable infos src in
           let cas = CfgAnnot.get_code_assertions kf stmt in
           let ca_pids =
             List.filter_map
               (fun CfgAnnot.{ code_verified=ca } -> Option.map fst ca) cas in
           let loop_pids = loop_contract_pids kf stmt in
           if dead then
             begin
               if wp_reached_smoking stmt reachability then
                 (let p = CfgAnnot.get_unreachable kf stmt in
                  infos.doomed <- Bag.append infos.doomed p) ;
               infos.doomed <- Bag.concat infos.doomed (Bag.list ca_pids) ;
               infos.doomed <- Bag.concat infos.doomed (Bag.list loop_pids) ;
             end
           else
             begin
               if !missing_indirect then
                 call_kinds := WV.Indirect None :: !call_kinds
               else if not (Fset.is_empty fs) then
                 Fset.iter (fun callee ->
                   call_kinds := WV.Direct (Kernel_function.get_id callee) :: !call_kinds
                 ) fs ;
               if not infos.annots &&
                  ( List.exists (selected ~bhv ~prop) ca_pids ||
                    List.exists (selected ~bhv ~prop) loop_pids ||
                    Fset.exists (selected_call ~bhv ~prop) fs )
               then infos.annots <- true ;
               infos.calls <- Fset.union fs infos.calls ;
               infos.no_variant_loops <-
                 Sset.union nv_loops infos.no_variant_loops ;
               infos.terminates_deps <-
                 Pset.union term_deps infos.terminates_deps
             end
        ) cfg.stmt_table ;
      (* Dead Post Conditions — Verified drop-in (WpVc_core, issue #220):
         compute dead_exit via Wp_vc_core_rocq.api_dead_exit so unannotated
         indirect calls do not discharge exits clauses as Unreachable. *)
      let dead_exit = WV.api_dead_exit !call_kinds in
      infos.dead_exit_flag <- dead_exit ;
      let dead_post = unreachable infos cfg.return_point in
      let bhvs =
        if dead_exit || dead_post then
          let exits = not dead_exit in
          List.map (CfgAnnot.get_behavior_goals kf ~exits) behaviors
        else [] in
      if dead_exit then
        infos.doomed <-
          Bag.concat infos.doomed (dead_posts ~bhv ~prop Exits bhvs) ;
      if dead_post then
        infos.doomed <-
          Bag.concat infos.doomed (dead_posts ~bhv ~prop Normal bhvs) ;
    end body ;
  (* Doomed *)
  Bag.iter
    (fun p -> if WpPropId.filter_status p then WpReached.set_unreachable p)
    infos.doomed ;
  (* Termination *)
  let infos =
    if Kernel_function.is_definition kf then
      match CfgAnnot.get_terminates_goal kf with
      | Some (id, _) when selected_terminates ~prop kf ->
        let warning_locs =
          List.map Cil_datatype.Stmt.loc @@ snd @@ Callees.get kf
        in
        if warning_locs <> [] then
          Wp_parameters.warning ~once:true
            "In '%a', no 'calls' specification for statement(s) at %a, @\n\
             Assuming that they can call '%a'"
            Kernel_function.pretty kf
            (List.pretty_text Fileloc.pretty)
            warning_locs
            Kernel_function.pretty kf ;
        if is_recursive kf then
          (* Notes:
             - a recursive function never trivially terminates,
             - in absence of decreases, CfgCalculus will warn *)
          begin match CfgAnnot.get_decreases_goal kf with
            | None -> infos
            | Some (id, _) ->
              let deps =
                Pset.add (WpPropId.property_of_id id) infos.terminates_deps
              in
              { infos with terminates_deps = deps }
          end
        else if infos.calls = Fset.empty
             && infos.no_variant_loops = Sset.empty then begin
          if cfg_acyclic_for_termination infos then begin
            set_trivially_terminates id infos.terminates_deps ;
            (* Drop dependencies for this terminates, we've used it. *)
            { infos with terminates_deps = Pset.empty }
          end else begin
            let emitter = WpContext.get_emitter (WpContext.get_model ()) in
            Property_status.emit emitter ~hyps:[]
              (WpPropId.property_of_id id) Property_status.Dont_know ;
            infos
          end
        end
        else infos
      | _ -> infos
    else infos
  in
  (* Collected Infos *)
  infos

(* -------------------------------------------------------------------------- *)
(* --- Memoization Data                                                   --- *)
(* -------------------------------------------------------------------------- *)

module Generator = WpContext.StaticGenerator(Key)
    (struct
      type key = Key.t
      type data = t
      let name = "Wp.CfgInfos.Generator"
      let compile = compile
    end)

let get kf ?(smoking=false) ?(bhv=[]) ?(prop=[]) () =
  Generator.get { kf ; smoking ; bhv ; prop }

let clear () = Generator.clear ()

(* -------------------------------------------------------------------------- *)
