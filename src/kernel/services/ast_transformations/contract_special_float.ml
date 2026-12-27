(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types

let is_special_float_term term =
  match term.term_node with
  | TLval (TVar {lv_name = "\\plus_infinity"}, _)
  | TLval (TVar {lv_name = "\\minus_infinity"}, _) ->
    Kernel.SpecialFloat.get () = "non-finite"
  | TLval (TVar {lv_name = "\\NaN"}, _) -> true
  | _ -> false

let rec is_special_float_pred pred =
  match pred.pred_content with
  | Pand (a, b) -> is_special_float_pred a || is_special_float_pred b
  | Por (a, b)  -> is_special_float_pred a && is_special_float_pred b
  | Papp (logic_info, [], [_]) ->
    begin
      match logic_info.l_var_info.lv_name with
      | "\\is_NaN" -> true
      | "\\is_plus_infinity" | "\\is_minus_infinity" | "\\is_infinite" ->
        Kernel.SpecialFloat.get () = "non-finite"
      | _ -> false
    end
  | Pnot {pred_content = Papp
              ({l_var_info = {lv_name = "\\is_finite"}}, [], [_])} ->
    true
  | Prel (Req, t1, t2) ->
    (is_special_float_term t1) <> (is_special_float_term t2)
  | _ -> false

let ensures_special_float = function
  | Normal, ip -> is_special_float_pred ip.ip_content.tp_statement
  | _ -> false

(* #248: negate only the assumes clauses of a removed special-float behavior,
   not its requires clauses, as verified by Cil_transform_core_rocq.sf_fixed. *)
let negate_behavior_preconds ~only_assumes bhv =
  let clauses =
    if only_assumes then bhv.b_assumes
    else bhv.b_requires @ bhv.b_assumes
  in
  let neg_preconds =
    List.map
      (fun e -> (Logic_const.pnot (e.ip_content.tp_statement)))
      clauses
  in
  let pred = Logic_const.pors ~names:["not_" ^ bhv.b_name] neg_preconds in
  Logic_const.new_predicate pred

let are_complete_disjoint spec behaviors =
  match spec.spec_complete_behaviors, spec.spec_disjoint_behaviors with
  | [complete], [disjoint] ->
    let mem bhv = List.(mem bhv.b_name complete && mem bhv.b_name disjoint) in
    List.for_all mem behaviors
  | _ -> false

let find_behavior name spec =
  let rec find acc = function
    | [] -> None, spec.spec_behavior
    | b :: tl -> if b.b_name = name then Some b, acc @ tl else find (b :: acc) tl
  in
  find [] spec.spec_behavior

(* Build a syntactic term-ID map and intersect two assigns/allocation lists
   using Cil_transform_core_rocq.intersect_assigns (#249). Returns Some merged
   when the intersection is exact (at least one side is WritesAny, empty, or
   a syntactic subset of the other); returns None when the two frames have
   incomparable non-empty locations so merging would risk unsoundness. *)
let intersect_from_lists a1 a2 =
  let module CT = Frama_c_verified_non_eva_cores.Cil_transform_core_rocq in
  let terms = ref [] in
  let intern t =
    let rec find = function
      | [] ->
        let id = Z.of_int (List.length !terms) in
        terms := (id, t) :: !terms;
        id
      | (id, t') :: rest ->
        if Logic_utils.is_same_identified_term t t' then id else find rest
    in
    find !terms
  in
  let l1, opt1 =
    match a1 with
    | WritesAny -> [], None
    | Writes l -> l, Some (List.map (fun (t, _) -> intern t) l)
  in
  let l2, opt2 =
    match a2 with
    | WritesAny -> [], None
    | Writes l -> l, Some (List.map (fun (t, _) -> intern t) l)
  in
  let pick_from id =
    match List.find_opt (fun (t, _) -> Z.equal (intern t) id) l2 with
    | Some entry -> entry
    | None -> List.find (fun (t, _) -> Z.equal (intern t) id) l1
  in
  Stdlib.Option.fold
    ~none:(Some WritesAny)
    ~some:(fun kept_ids ->
      let exact =
        match opt1, opt2 with
        | Some ids1, Some ids2 ->
          let is_subset xs =
            List.for_all (fun x -> List.exists (Z.equal x) kept_ids) xs
          in
          is_subset ids1 || is_subset ids2
        | _ -> true
      in
      if exact then Some (Writes (List.map pick_from kept_ids))
      else None)
    (CT.intersect_assigns opt1 opt2)

let intersect_alloc_lists f1 f2 =
  let module CT = Frama_c_verified_non_eva_cores.Cil_transform_core_rocq in
  let terms = ref [] in
  let intern t =
    let rec find = function
      | [] ->
        let id = Z.of_int (List.length !terms) in
        terms := (id, t) :: !terms;
        id
      | (id, t') :: rest ->
        if Logic_utils.is_same_identified_term t t' then id else find rest
    in
    find !terms
  in
  let ids1 = List.map intern f1 in
  let ids2 = List.map intern f2 in
  Stdlib.Option.bind
    (CT.intersect_assigns (Some ids1) (Some ids2))
    (fun kept_ids ->
      let is_subset xs =
        List.for_all (fun x -> List.exists (Z.equal x) kept_ids) xs
      in
      if is_subset ids1 || is_subset ids2 then
        let lookup id = snd (List.find (fun (id', _) -> Z.equal id' id) !terms) in
        Some (List.map lookup kept_ids)
      else None)

let intersect_allocation a1 a2 =
  match a1, a2 with
  | FreeAllocAny, _ -> Some a2
  | _, FreeAllocAny -> Some a1
  | FreeAlloc (f1, al1), FreeAlloc (f2, al2) ->
    match intersect_alloc_lists f1 f2, intersect_alloc_lists al1 al2 with
    | Some f', Some al' -> Some (FreeAlloc (f', al'))
    | _ -> None

let sf_build_rocq_ctr ~filter ~default ~behaviors ~cd =
  let module CT = Frama_c_verified_non_eva_cores.Cil_transform_core_rocq in
  let mk_rocq_bhv idx bhv : CT.bhv =
    let witness = Z.of_int idx in
    { b_assumes = (fun x -> Z.equal x witness);
      b_requires = (if bhv.b_requires <> [] then [fun _ -> false] else []);
      b_special = filter bhv;
      b_assigns =
        (match bhv.b_assigns with
         | WritesAny -> None
         | Writes l -> Some (List.mapi (fun i _ -> Z.of_int i) l)) }
  in
  ({ c_requires = [];
     c_assigns =
       (match default with
        | Some { b_assigns = Writes l } -> Some (List.mapi (fun i _ -> Z.of_int i) l)
        | _ -> None);
     c_bhvs = List.mapi mk_rocq_bhv behaviors;
     c_cd = cd } : CT.ctr)

let sf_can_merge_default ~filter ~default ~behaviors ~cd =
  let module CT = Frama_c_verified_non_eva_cores.Cil_transform_core_rocq in
  let rocq_ctr = sf_build_rocq_ctr ~filter ~default ~behaviors ~cd in
  let rocq_res = CT.sf_fixed rocq_ctr in
  rocq_res.c_bhvs = [] && rocq_res.c_cd

let sf_negation_only_assumes ~filter ~default ~behaviors =
  let module CT = Frama_c_verified_non_eva_cores.Cil_transform_core_rocq in
  let rocq_ctr = sf_build_rocq_ctr ~filter ~default ~behaviors ~cd:false in
  let rocq_nonmerge = CT.sf_fixed rocq_ctr in
  let disabled_indices =
    List.filter_map
      (fun (idx, b) -> if filter b then Some (Z.of_int idx) else None)
      (List.mapi (fun idx b -> (idx, b)) behaviors)
  in
  let check_reqs reqs =
    List.for_all (fun w -> not (CT.holds_all reqs w)) disabled_indices
  in
  check_reqs rocq_nonmerge.c_requires

let update_spec spec =
  let default, behaviors = find_behavior Cil.default_behavior_name spec in
  let filter bhv = List.exists ensures_special_float bhv.b_post_cond in
  let disabled, normal = List.partition filter behaviors in
  if disabled <> [] then
    let cd = are_complete_disjoint spec behaviors in
    (* Route both the merge decision and the removed-behavior negation polarity
       through Cil_transform_core_rocq.sf_fixed (#248, #249). *)
    let can_merge = sf_can_merge_default ~filter ~default ~behaviors ~cd in
    let do_non_merge () =
      (* Check on the live disabled behaviors whether sf_fixed forbids calling a
         disabled behavior even when its requires fails (only_assumes = true). *)
      let only_assumes = sf_negation_only_assumes ~filter ~default ~behaviors in
      let requires = List.map (negate_behavior_preconds ~only_assumes) disabled in
      let default =
        match default with
        | None -> Cil.mk_behavior ~requires ()
        | Some default ->
          default.b_requires <- default.b_requires @ requires;
          default
      in
      spec.spec_behavior <- default :: normal;
      let filter name = List.for_all (fun b -> b.b_name <> name) disabled in
      let map_filter = List.map (List.filter filter) in
      spec.spec_complete_behaviors <- map_filter spec.spec_complete_behaviors;
      spec.spec_disjoint_behaviors <- map_filter spec.spec_disjoint_behaviors
    in
    match normal with
    | [ bhv ] when cd && can_merge ->
      let requires = bhv.b_requires @ bhv.b_assumes in
      (match default with
       | None ->
         bhv.b_name <- Cil.default_behavior_name;
         bhv.b_requires <- requires;
         bhv.b_assumes <- [];
         spec.spec_behavior <- [bhv];
         spec.spec_complete_behaviors <- [];
         spec.spec_disjoint_behaviors <- []
       | Some default ->
         match intersect_from_lists default.b_assigns bhv.b_assigns,
               intersect_allocation default.b_allocation bhv.b_allocation with
         | Some merged_assigns, Some merged_alloc ->
           default.b_requires <- default.b_requires @ requires;
           default.b_assigns <- merged_assigns;
           default.b_allocation <- merged_alloc;
           default.b_post_cond <- default.b_post_cond @ bhv.b_post_cond;
           default.b_extended <- default.b_extended @ bhv.b_extended;
           spec.spec_behavior <- [default];
           spec.spec_complete_behaviors <- [];
           spec.spec_disjoint_behaviors <- []
         | _ ->
           (* Incomparable non-empty frames: keep bhv unmerged so both frames hold. *)
           do_non_merge ())
    | _ ->
      do_non_merge ()

let visit_global = function
  | GFun (fundec, _) -> update_spec fundec.sspec
  | GFunDecl (spec, _, _) -> update_spec spec
  | _ -> ()

let run ast =
  if Kernel.SpecialFloat.get () <> "none" then
    Cil.iterGlobals ast visit_global

let transform =
  File.register_code_transformation_category "contract_special_float"

let () =
  File.add_code_transformation_before_cleanup
    ~deps:[(module Kernel.SpecialFloat)]
    transform run
