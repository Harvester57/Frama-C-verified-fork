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

(* -------------------------------------------------------------------------- *)
(* Subdivided_eval_rocq marshaling & verified operations                      *)
(* -------------------------------------------------------------------------- *)

let se_ival_of_ival ?(is_f32=false) (iv : Ival.t) : SE.ival =
  if Ival.is_bottom iv then SE.ISet []
  else if Ival.is_int iv then
    match Ival.project_small_set iv with
    | Some zs -> SE.ISet (List.sort_uniq Z.compare zs)
    | None ->
      let min, max, rem, modu = Ival.min_max_r_mod iv in
      SE.ITop { SE.min; max; rem; modu }
  else
    match Ival.min_and_max_float iv with
    | None, _ ->
      if is_f32 then SE.IFloat32 SE.FNaN else SE.IFloat64 SE.FNaN
    | Some (lo, hi), has_nan ->
      let fv = SE.FItv (Fval.F.to_float lo, Fval.F.to_float hi, has_nan) in
      if is_f32 then SE.IFloat32 fv else SE.IFloat64 fv

let fval_of_se_fval ~is_f32 = function
  | SE.FNaN -> Fval.nan
  | SE.FItv (lo, hi, has_nan) ->
    let kind = if is_f32 then Fval.Single else Fval.Double in
    Fval.inject ~nan:has_nan kind (Fval.F.of_float lo) (Fval.F.of_float hi)

let ival_of_se_ival = function
  | SE.ISet [] -> Ival.bottom
  | SE.ISet zs ->
    List.fold_left
      (fun acc z -> Ival.join acc (Ival.inject_singleton z))
      Ival.bottom zs
  | SE.ITop t ->
    Ival.inject_interval ~min:t.SE.min ~max:t.SE.max ~rem:t.SE.rem ~modu:t.SE.modu
  | SE.IFloat32 fv -> Ival.inject_float (fval_of_se_fval ~is_f32:true fv)
  | SE.IFloat64 fv -> Ival.inject_float (fval_of_se_fval ~is_f32:false fv)

let se_cval_of_cval ?(is_float=false) ?(is_f32=false) (v : Cvalue.V.t) : SE.cval =
  match v with
  | Cvalue.V.Top _ -> SE.CVTop (SE.BSTop, Z.zero)
  | Cvalue.V.Map m ->
    if Cvalue.V.is_bottom v then SE.CVMap []
    else
      try
        let iv = Cvalue.V.project_ival v in
        if is_float && Ival.is_zero iv then
          SE.CVMap
            [ (Z.zero,
               if is_f32 then SE.IFloat32 (SE.FItv (0.0, 0.0, false))
               else SE.IFloat64 (SE.FItv (0.0, 0.0, false))) ]
        else if Ival.is_int iv then
          match Ival.project_small_set iv with
          | Some zs -> SE.CVMap [ (Z.zero, SE.ISet (List.sort_uniq Z.compare zs)) ]
          | None ->
            let mn, mx, rem, modu = Ival.min_max_r_mod iv in
            (match mn, mx with
             | Some lo, Some hi when Z.equal rem Z.zero && Z.equal modu Z.one ->
               SE.api_cv_range lo hi
             | _ -> SE.CVMap [ (Z.zero, SE.ITop { SE.min = mn; max = mx; rem; modu }) ])
        else
          match Ival.min_and_max_float iv with
          | None, _ ->
            SE.CVMap [ (Z.zero, if is_f32 then SE.IFloat32 SE.FNaN else SE.IFloat64 SE.FNaN) ]
          | Some (lo, hi), has_nan ->
            let flo = Fval.F.to_float lo and fhi = Fval.F.to_float hi in
            if is_f32 then SE.api_cv_f32_range flo fhi has_nan
            else SE.api_cv_f64_range flo fhi has_nan
      with Cvalue.V.Not_based_on_null ->
        let entries =
          Cvalue.V.M.fold
            (fun b iv acc ->
               let bid = if Base.is_null b then Z.zero else Z.of_int (Base.id b) in
               (bid, se_ival_of_ival ~is_f32 iv) :: acc)
            m []
        in
        SE.CVMap entries

let cval_of_se_null_cval (cv : SE.cval) : Cvalue.V.t =
  match cv with
  | SE.CVTop _ -> Cvalue.V.top
  | SE.CVMap [] -> Cvalue.V.bottom
  | SE.CVMap ((_, iv) :: _) -> Cvalue.V.inject_ival (ival_of_se_ival iv)

let cval_of_se_with_bases (base_tbl : (int, Base.t) Hashtbl.t) (cv : SE.cval) : Cvalue.V.t =
  match cv with
  | SE.CVTop _ -> Cvalue.V.top
  | SE.CVMap entries ->
    List.fold_left
      (fun acc (bid, iv) ->
         let b =
           if Z.equal bid Z.zero then Base.null
           else
             match Hashtbl.find_opt base_tbl (Z.to_int bid) with
             | Some b -> b
             | None -> Base.null
         in
         Cvalue.V.join acc (Cvalue.V.inject b (ival_of_se_ival iv)))
      Cvalue.V.bottom entries

let subdiv_can_subdivide (v : Cvalue.V.t) : bool =
  SE.api_can_subdivide_cval (se_cval_of_cval v)

let subdiv_is_enumerable (v : Cvalue.V.t) : bool =
  SE.api_is_enumerable_cval (se_cval_of_cval v)

let subdiv_scale_budget (subdivnb : int) (nb : int) : int =
  SE.api_scale_budget subdivnb nb

let subdiv_split_int_set (zs : Z.t list) : (Ival.t * Ival.t) option =
  Option.map
    (fun (s1, s2) -> ival_of_se_ival (SE.ISet s1), ival_of_se_ival (SE.ISet s2))
    (SE.api_split_int_set zs)

let subdiv_split_itv mn mx rem modu : (Ival.t * Ival.t) option =
  let t = { SE.min = mn; max = mx; rem; modu } in
  Option.map
    (fun (t1, t2) -> ival_of_se_ival (SE.ITop t1), ival_of_se_ival (SE.ITop t2))
    (SE.api_split_itv t)

let subdiv_split_fval32 (fv : SE.fval) : (Ival.t * Ival.t) option =
  Option.map
    (fun (f1, f2) ->
       Ival.inject_float (fval_of_se_fval ~is_f32:true f1),
       Ival.inject_float (fval_of_se_fval ~is_f32:true f2))
    (SE.api_split_fval32 fv)

let subdiv_split_fval64 (fv : SE.fval) : (Ival.t * Ival.t) option =
  Option.map
    (fun (f1, f2) ->
       Ival.inject_float (fval_of_se_fval ~is_f32:false f1),
       Ival.inject_float (fval_of_se_fval ~is_f32:false f2))
    (SE.api_split_fval64 fv)

let subdiv_split_ival (iv : SE.ival) : (Ival.t * Ival.t) option =
  Option.map
    (fun (iv1, iv2) -> ival_of_se_ival iv1, ival_of_se_ival iv2)
    (SE.api_split_ival iv)

let subdiv_split_cval (cv : SE.cval) : (Cvalue.V.t * Cvalue.V.t) option =
  Option.map
    (fun (c1, c2) -> cval_of_se_null_cval c1, cval_of_se_null_cval c2)
    (SE.api_split_cval cv)

let subdiv_split_env_list (sizes_and_vals : (Z.t * Cvalue.V.t) list) :
    Cvalue.V.t list list option =
  let cvs =
    List.map
      (fun (sz, v) -> se_cval_of_cval ~is_f32:(Z.equal sz (Z.of_int 32)) v)
      sizes_and_vals
  in
  Option.map (List.map (List.map cval_of_se_null_cval)) (SE.api_split_env_list cvs)

let subdiv_split_one (size : Z.t) (cvalue : Cvalue.V.t) :
    (Cvalue.V.t * Cvalue.V.t) option =
  try
    let iv = Cvalue.V.project_ival cvalue in
    if Ival.is_bottom iv then None
    else if Ival.is_int iv then
      match Ival.project_small_set iv with
      | Some zs ->
        Option.map
          (fun (a, b) -> Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
          (subdiv_split_int_set (List.sort_uniq Z.compare zs))
      | None ->
        let mn, mx, rem, modu = Ival.min_max_r_mod iv in
        (match mn, mx with
         | Some lo, Some hi when Z.equal rem Z.zero && Z.equal modu Z.one ->
           if Z.lt lo Z.zero then
             (try
                let a, b = Ival.subdivide ~size iv in
                Some (Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
              with Abstract_interp.Can_not_subdiv -> None)
           else
             subdiv_split_cval (SE.api_cv_range lo hi)
         | Some _, Some _ ->
           Option.map
             (fun (a, b) -> Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
             (subdiv_split_itv mn mx rem modu)
         | _ ->
           Option.map
             (fun (a, b) -> Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
             (subdiv_split_ival (SE.ITop { SE.min = mn; max = mx; rem; modu })))
    else
      match Ival.min_and_max_float iv with
      | None, _ -> None
      | Some (lo, hi), has_nan ->
        let fv = SE.FItv (Fval.F.to_float lo, Fval.F.to_float hi, has_nan) in
        if Z.equal size (Z.of_int 32) then
          let crosses_zero =
            Fval.F.compare lo (Fval.F.of_float (-0.0)) <= 0
            && Fval.F.compare (Fval.F.of_float 0.0) hi <= 0
          in
          let exact_f32 =
            has_nan
            || not (Fval.F.is_finite lo)
            || not (Fval.F.is_finite hi)
            || crosses_zero
            || Fval.F.equal
                 (Fval.F.of_float (Fval.F.next_float Fval.Single (Fval.F.to_float lo)))
                 hi
          in
          if exact_f32 then
            Option.map
              (fun (a, b) -> Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
              (subdiv_split_fval32 fv)
          else
            (try
               let a, b = Ival.subdivide ~size iv in
               Some (Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
             with Abstract_interp.Can_not_subdiv -> None)
        else
          Option.map
            (fun (a, b) -> Cvalue.V.inject_ival a, Cvalue.V.inject_ival b)
            (subdiv_split_fval64 fv)
  with Cvalue.V.Not_based_on_null -> None

let subdiv_enumerate_ival (upto : int) (iv : Ival.t) : Ival.t list =
  List.map ival_of_se_ival (SE.api_enumerate_ival upto (se_ival_of_ival iv))

let subdiv_enumerate_cval (upto : int) (v : Cvalue.V.t) : Cvalue.V.t list =
  let base_tbl = Hashtbl.create 8 in
  (match v with
   | Cvalue.V.Map m ->
     Cvalue.V.M.iter (fun b _ -> Hashtbl.replace base_tbl (Base.id b) b) m
   | Cvalue.V.Top _ -> ());
  List.map (cval_of_se_with_bases base_tbl)
    (SE.api_enumerate_cval upto (se_cval_of_cval v))

let subdiv_cv_contains_non_zero (v : Cvalue.V.t) : bool =
  SE.api_cv_contains_non_zero (se_cval_of_cval v)

let subdiv_cond_may_hold (positive : bool) (v : Cvalue.V.t) : bool =
  SE.api_cond_may_hold_cval positive (se_cval_of_cval v)

(* #42: filter_subdividable_lvals routed through Subdivided_eval_rocq.api_select_nonlinear_vars *)
let filter_subdividable_lvals
    (cands : (int * bool * bool * Cvalue.V.t) list) : int list =
  let tbl = Hashtbl.create (List.length cands + 1) in
  let occs =
    List.fold_left
      (fun acc (id, is_vol, is_sing, v) ->
         let zid = Z.of_int id in
         Hashtbl.replace tbl id (se_cval_of_cval v);
         let occ = { SE.lo_id = zid; lo_volatile = is_vol; lo_singleton_loc = is_sing } in
         (* Each candidate from gather_non_linear appeared >= 2 times in subexpr. *)
         occ :: occ :: acc)
      [] cands
  in
  let lookup zid = Hashtbl.find_opt tbl (Z.to_int zid) in
  List.map Z.to_int (SE.api_select_nonlinear_vars occs lookup)

let filter_influential_lvals
    (cands : (int * bool * bool * Cvalue.V.t) list) : int list =
  let tbl = Hashtbl.create (List.length cands + 1) in
  let occs =
    List.map
      (fun (id, is_vol, is_sing, v) ->
         Hashtbl.replace tbl id (se_cval_of_cval v);
         { SE.lo_id = Z.of_int id; lo_volatile = is_vol; lo_singleton_loc = is_sing })
      cands
  in
  let lookup zid = Hashtbl.find_opt tbl (Z.to_int zid) in
  List.map Z.to_int (SE.api_select_influential_vars occs lookup)

let se_alarms_is_empty (a : SE.alarmset) : bool =
  match a with
  | SE.ASJust [] -> true
  | _ -> false

let subdiv_flatten_disjuncts (var_kinds : (bool * bool) list)
    (ds : (Cvalue.V.t list * Cvalue.V.t * bool) list) :
    Cvalue.V.t list * bool =
  let n = List.length var_kinds in
  let se_ds =
    List.mapi
      (fun idx (hyps, v, has_al) ->
         let sd_alarms =
           if has_al then SE.al1 SE.AKInitialization (Z.of_int idx) SE.STUnknown
           else SE.as_none
         in
         let enc_hyps =
           List.map2
             (fun (is_float, is_f32) h -> se_cval_of_cval ~is_float ~is_f32 h)
             var_kinds hyps
         in
         { SE.sd_hyps = enc_hyps;
           sd_val = se_cval_of_cval v;
           sd_alarms })
      ds
  in
  let d = SE.api_flatten_disjuncts n se_ds in
  let hyps = List.map cval_of_se_null_cval (SE.api_disjunct_hyps d) in
  let has_alarms = not (se_alarms_is_empty (SE.api_disjunct_alarms d)) in
  hyps, has_alarms

(* fix informed by a verified model (EvalTransfer_core, #112): do not
   backward-reduce a formal parameter that appears in written_ids. *)
let can_reduce_formal ~formal_id ~written_ids : bool =
  not (List.mem formal_id written_ids)

(* -------------------------------------------------------------------------- *)
(* MemExec_core hooks                                                         *)
(* -------------------------------------------------------------------------- *)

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
let memexec_filter_uncertain_bases (output_bases : Base.Hptset.t)
    (under_outputs : Memory_zone.t) : Base.Hptset.t =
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
  let zone =
    match under_outputs with
    | Memory_zone.Top _ -> ME.ZTop (ME.BSTop, Z.zero)
    | Memory_zone.Map _ ->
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
      ME.ZMap zmap
  in
  let kept = ME.api_diff_base_full_zone validity_of base_ids zone in
  List.fold_left
    (fun acc z ->
       match Hashtbl.find_opt id_to_base (Z.to_int z) with
       | Some b -> Base.Hptset.add b acc
       | None -> acc)
    Base.Hptset.empty kept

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
