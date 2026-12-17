(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module ET = Frama_c_verified_eva_v7_cores.Eval_transfer_core_rocq
module ME = Frama_c_verified_eva_v7_cores.Memexec_core_rocq

(* #113: Safe finite float bound when Z.to_float overflows to +-inf (e.g. f2u128). *)
let non_finite_float_bound (fkind : Cil_types.fkind)
    (bound_kind : Alarms.bound_kind) (int_bound : Z.t) (fbound : float) : float =
  let max_fin = match fkind with
    | Cil_types.FFloat | Cil_types.FFloat32 ->
      Int32.float_of_bits 0x7f7fffffl
    | Cil_types.FDouble | Cil_types.FFloat64 | Cil_types.FLongDouble ->
      Float.max_float
  in
  let target_itv = match bound_kind with
    | Alarms.Upper_bound -> ET.inject_range None (Some int_bound)
    | Alarms.Lower_bound -> ET.inject_range (Some int_bound) None
  in
  let check_bound z = ET.mem z target_itv in
  match bound_kind with
  | Alarms.Upper_bound ->
    if fbound > 0.0 && check_bound Z.zero then max_fin
    else -. max_fin
  | Alarms.Lower_bound ->
    if fbound < 0.0 && check_bound Z.zero then -. max_fin
    else max_fin

(* fix informed by a verified model (EvalTransfer_core, #112): do not
   backward-reduce a formal parameter that appears in written_ids. *)
let can_reduce_formal ~formal_id ~written_ids : bool =
  not (List.mem formal_id written_ids)

(* fix informed by a verified model (SubdividedEval_core, #42): keep only
   non-volatile, singleton-location lvalues for nonlinear subdivision. *)
let filter_subdividable_lvals
    (cands : (int * bool * bool * (Z.t * Z.t) option) list) : int list =
  let all_safe id =
    List.for_all
      (fun (cid, is_vol, is_sing, _) -> cid <> id || (not is_vol && is_sing))
      cands
  in
  let rec dedup = function
    | [] -> []
    | (id, _, _, _) :: rest ->
      if List.exists (fun (cid, _, _, _) -> cid = id) rest then dedup rest
      else id :: dedup rest
  in
  List.filter all_safe (dedup cands)

(* fix informed by a verified model (MemExec_core, #32): map recursive copy
   bases back to their original bases in the octagons modified zone. *)
let revert_recursive_modified_zone (recursion : Eval.recursion option)
    (modified : Memory_zone.t) : Memory_zone.t =
  match recursion with
  | None -> modified
  | Some r ->
    (* Note: Transfer_stmt already applied Recursion.revert before finalize_call,
       so r.Eval.substitution maps (copy -> orig). *)
    match modified with
    | Memory_zone.Top _ ->
      if r.Eval.substitution = [] then Memory_zone.bottom else modified
    | Memory_zone.Map _ ->
      let copy_to_orig = Hashtbl.create (List.length r.Eval.substitution + 8) in
      List.iter
        (fun (copy, orig) ->
           let bc = Base.of_varinfo copy and bo = Base.of_varinfo orig in
           Hashtbl.replace copy_to_orig (Base.id bc) bo)
        (List.rev r.Eval.substitution);
      Memory_zone.fold_topset_ok
        (fun b itvs acc ->
           let b' =
             match Hashtbl.find_opt copy_to_orig (Base.id b) with
             | Some dst -> dst
             | None -> b
           in
           Memory_zone.join acc (Memory_zone.inject b' itvs))
        modified Memory_zone.bottom

(* Mem_exec: uncertain output base filtering via Memexec_core.api_diff_base_full_zone *)
let filter_bases_by_z_ids kept_ids output_bases =
  let kept_set =
    List.fold_left
      (fun acc z -> Datatype.Int.Set.add (Z.to_int z) acc)
      Datatype.Int.Set.empty kept_ids
  in
  Base.Hptset.filter (fun b -> Datatype.Int.Set.mem (Base.id b) kept_set) output_bases

let memexec_filter_uncertain_bases_map output_bases under_outputs =
  let base_ids =
    Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) output_bases []
    |> List.sort Z.compare
  in
  let id_to_base = Hashtbl.create (List.length base_ids + 1) in
  Base.Hptset.iter (fun b -> Hashtbl.replace id_to_base (Base.id b) b) output_bases;
  let validity_of z =
    match Hashtbl.find_opt id_to_base (Z.to_int z) with
    | None -> ME.BVVariable
    | Some b ->
      match Base.validity b with
      | Base.Empty -> ME.BVEmpty
      | Base.Known (lo, hi) -> ME.BVKnown (lo, hi)
      | Base.Unknown (lo, Some k, hi) -> ME.BVUnknown (lo, k, hi)
      | Base.Unknown (lo, None, hi) -> ME.BVUnknown (lo, Z.pred lo, hi)
      | Base.Variable _ | Base.Invalid -> ME.BVVariable
  in
  let zmap =
    Memory_zone.fold_topset_ok
      (fun b itvs acc ->
         let bid = Z.of_int (Base.id b) in
         let enc_itvs =
           if Int_Intervals.is_top itvs then ME.IItvTop
           else if Int_Intervals.equal itvs Int_Intervals.bottom then ME.IItvBot
           else
             let pairs =
               List.rev (Int_Intervals.fold (fun (lo, hi) l -> (lo, hi) :: l) itvs [])
             in
             ME.IItvList pairs
         in
         (bid, enc_itvs) :: acc)
      under_outputs []
    |> List.sort (fun (a, _) (b, _) -> Z.compare a b)
  in
  filter_bases_by_z_ids
    (ME.api_diff_base_full_zone validity_of base_ids (ME.ZMap zmap))
    output_bases

let memexec_filter_uncertain_bases (output_bases : Base.Hptset.t)
    (under_outputs : Memory_zone.t) : Base.Hptset.t =
  match under_outputs with
  | Memory_zone.Top _ -> output_bases
  | Memory_zone.Map _ -> memexec_filter_uncertain_bases_map output_bases under_outputs

let memexec_extend_output_bases (c_bases : Base.Hptset.t)
    (logic_bases : Base.Hptset.t) : Base.Hptset.t =
  let c_ids = Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) c_bases [] in
  let l_ids = Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) logic_bases [] in
  let ts = {
    ME.ts_data = ME.ZMap [];
    ME.ts_ctrl = ME.ZMap [];
    ME.ts_tainted_call = false;
    ME.ts_acsl_written = l_ids;
  } in
  let kept = ME.taint_memexec_output_bases_fixed c_ids ts in
  let kept_set =
    List.fold_left
      (fun acc z -> Datatype.Int.Set.add (Z.to_int z) acc)
      Datatype.Int.Set.empty kept
  in
  Base.Hptset.filter
    (fun b -> Datatype.Int.Set.mem (Base.id b) kept_set)
    (Base.Hptset.union c_bases logic_bases)
