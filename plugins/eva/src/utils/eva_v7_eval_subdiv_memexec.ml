(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module ET = Frama_c_verified_eva_v7_cores.Eval_transfer_core_rocq
module SE = Frama_c_verified_eva_v7_cores.Subdivided_eval_rocq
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

(* #112: Formal back-reduction guard routed through Eval_transfer_core.reduce_one_arg *)
let can_reduce_formal ~formal_id ~written_ids : bool =
  let fid = Z.of_int formal_id in
  let cid = Z.of_int (formal_id + 1000003) in
  let written_z = List.map Z.of_int written_ids in
  let venv = [
    (fid, { ET.vi_cells = Z.one; ET.vi_volatile = false });
    (cid, { ET.vi_cells = Z.one; ET.vi_volatile = false });
  ] in
  let ik = { ET.ik_size = Z.of_int 32; ET.ik_signed = true } in
  let pre_cell = { ET.ac_val = Some (ET.inject_range (Some Z.zero) (Some (Z.of_int 9))); ET.ac_uninit = false } in
  let post_cell = { ET.ac_val = Some (ET.inject_singleton (Z.of_int 5)); ET.ac_uninit = false } in
  let mem v _ = if Z.equal v fid then post_cell else pre_cell in
  let arg_exp = ET.EVar (cid, Z.zero, ik) in
  let mem' = ET.reduce_one_arg venv written_z [] mem (fid, arg_exp) in
  match (mem' cid Z.zero).ET.ac_val with
  | Some iv ->
    (match iv.ET.min, iv.ET.max with
     | Some lo, Some hi -> Z.equal lo (Z.of_int 5) && Z.equal hi (Z.of_int 5)
     | _ -> false)
  | None -> false

(* #42: Volatile-safe non-linear variable selection via Subdivided_eval_rocq *)
let filter_subdividable_lvals
    (cands : (int * bool * bool * (Z.t * Z.t) option) list) : int list =
  let occs =
    List.concat_map
      (fun (id, is_vol, is_sing, _) ->
         let o = {
           SE.lo_id = Z.of_int id;
           SE.lo_volatile = is_vol;
           SE.lo_singleton_loc = is_sing;
         } in
         [ o; o ])
      cands
  in
  let tbl = Hashtbl.create (List.length cands + 1) in
  List.iter
    (fun (id, _, _, bounds_opt) ->
       let cv = match bounds_opt with
         | Some (lo, hi) when Z.lt lo hi -> SE.api_cv_range lo hi
         | _ -> SE.api_cv_range Z.zero Z.one
       in
       Hashtbl.replace tbl id cv)
    cands;
  let lookup z = Hashtbl.find_opt tbl (Z.to_int z) in
  List.map Z.to_int (SE.api_select_nonlinear_vars occs lookup)

(* #32: Octagons recursive finalize_call modified-zone revert via Memexec_core *)
let revert_recursive_modified_zone (recursion : Eval.recursion option)
    (modified : Memory_zone.t) : Memory_zone.t =
  match recursion with
  | None -> modified
  | Some r ->
    (* Note: Transfer_stmt already applied Recursion.revert before finalize_call,
       so r.Eval.substitution maps (copy -> orig). *)
    let subst_pairs =
      List.map
        (fun (copy, orig) ->
           let b_orig = Z.of_int (Base.id (Base.of_varinfo orig)) in
           let b_copy = Z.of_int (Base.id (Base.of_varinfo copy)) in
           (b_orig, b_copy))
        r.Eval.substitution
    in
    let rec_info = {
      ME.rec_depth = Z.of_int r.Eval.depth;
      ME.rec_subst = subst_pairs;
      ME.rec_withdrawal =
        List.map (fun vi -> Z.of_int (Base.id (Base.of_varinfo vi))) r.Eval.withdrawal;
    } in
    let dummy_pre = {
      ME.rs_pairs =
        List.map
          (fun (b_orig, _) ->
             { ME.rp_x = b_orig; ME.rp_y = Z.of_int (-1);
               ME.rp_lo = Z.zero; ME.rp_hi = Z.zero })
          subst_pairs;
      ME.rs_modified = [];
    } in
    let id_to_base = Hashtbl.create (List.length r.Eval.substitution * 2 + 8) in
    List.iter
      (fun (copy, orig) ->
         let bc = Base.of_varinfo copy and bo = Base.of_varinfo orig in
         Hashtbl.replace id_to_base (Base.id bc) bc;
         Hashtbl.replace id_to_base (Base.id bo) bo)
      r.Eval.substitution;
    match modified with
    | Memory_zone.Top _ ->
      let mod_copy_ids = List.map snd subst_pairs in
      let final_rs =
        ME.api_rec_finalize_oct_fixed (Some rec_info) dummy_pre
          { ME.rs_pairs = []; ME.rs_modified = mod_copy_ids }
      in
      if final_rs.ME.rs_modified = [] then Memory_zone.bottom else modified
    | Memory_zone.Map _ ->
      Memory_zone.fold_topset_ok
        (fun b itvs acc ->
           Hashtbl.replace id_to_base (Base.id b) b;
           let final_rs =
             ME.api_rec_finalize_oct_fixed (Some rec_info) dummy_pre
               { ME.rs_pairs = []; ME.rs_modified = [ Z.of_int (Base.id b) ] }
           in
           let b' =
             match final_rs.ME.rs_modified with
             | bid :: _ ->
               (match Hashtbl.find_opt id_to_base (Z.to_int bid) with
                | Some dst -> dst
                | None -> b)
             | [] -> b
           in
           Memory_zone.join acc (Memory_zone.inject b' itvs))
        modified Memory_zone.bottom

(* Mem_exec: uncertain output base filtering via Memexec_core.api_diff_base_full_zone *)
let memexec_filter_uncertain_bases (output_bases : Base.Hptset.t)
    (under_outputs : Memory_zone.t) : Base.Hptset.t =
  match under_outputs with
  | Memory_zone.Top _ -> output_bases
  | Memory_zone.Map _ ->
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
    let kept = ME.api_diff_base_full_zone validity_of base_ids (ME.ZMap zmap) in
    let kept_set =
      List.fold_left
        (fun acc z -> Datatype.Int.Set.add (Z.to_int z) acc)
        Datatype.Int.Set.empty kept
    in
    Base.Hptset.filter (fun b -> Datatype.Int.Set.mem (Base.id b) kept_set) output_bases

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
