(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module LE = Frama_c_verified_eva_ext_cores.Logic_eval_core_rocq
module LX = Frama_c_verified_eva_ext_cores.Logic_eval_ext_core_rocq

(* -------------------------------------------------------------------------- *)
(* Shared status, interval, and base-validity conversions                     *)
(* -------------------------------------------------------------------------- *)

let le_status_of_alarmset = function
  | Alarmset.True -> LE.STrue
  | Alarmset.False -> LE.SFalse
  | Alarmset.Unknown -> LE.SUnknown

let alarmset_of_le_status = function
  | LE.STrue -> Alarmset.True
  | LE.SFalse -> Alarmset.False
  | LE.SUnknown -> Alarmset.Unknown

let lx_status_of_alarmset = function
  | Alarmset.True -> LX.STrue
  | Alarmset.False -> LX.SFalse
  | Alarmset.Unknown -> LX.SUnknown

let alarmset_of_lx_status = function
  | LX.STrue -> Alarmset.True
  | LX.SFalse -> Alarmset.False
  | LX.SUnknown -> Alarmset.Unknown

let le_itv_single z = { LE.min = Some z; max = Some z; rem = Z.zero; modu = Z.one }

let le_itv_of_ival iv =
  let lo, hi = Ival.min_and_max iv in
  LE.api_itv_range lo hi

let base_info_of_base ~force_ro ~alive b =
  if not alive then LE.api_base_invalid
  else if Base.is_null b then LE.api_base_invalid
  else
    let ro = force_ro || Base.is_read_only b in
    match Base.validity b with
    | Base.Empty | Base.Invalid -> LE.api_base_invalid
    | Base.Known (mn, mx) when Z.equal mn Z.zero ->
      let bytes = Z.div (Z.succ mx) (Z.of_int 8) in
      if Z.gt bytes Z.zero then LE.api_base_valid bytes ro else LE.api_base_invalid
    | Base.Variable { Base.max_alloc; _ } ->
      let bytes = Z.div (Z.succ max_alloc) (Z.of_int 8) in
      if Z.gt bytes Z.zero then LE.api_base_valid bytes ro else LE.api_base_invalid
    | _ ->
      (* Conservative fallback for Unknown/Weak/non-zero-start validity *)
      LE.api_base_valid (Z.of_int 1) ro

(* -------------------------------------------------------------------------- *)
(* LogicEval_core hooks (#82, #84, #85, #86, #89, #91, #92, #93)              *)
(* -------------------------------------------------------------------------- *)

let bnot_value_of_itv res_itv =
  let rlo, rhi = LE.api_itv_bounds res_itv in
  Cvalue.V.inject_ival (Ival.inject_range rlo rhi)

let decode_bnot_result = function
  | Some (LE.AInt res_itv) -> bnot_value_of_itv res_itv
  | _ -> Cvalue.V.top_int

let eval_bnot_bounds lo hi =
  let env =
    LE.api_env_make
      (fun _ -> LE.api_base_invalid)
      LE.api_state_empty
      LE.api_state_empty
      [ LE.api_itv_range lo hi ]
  in
  decode_bnot_result (LE.api_eval_term env (LE.TUnop (LE.UBNot, LE.TVar 0)))

let eval_bnot_integer v =
  match
    try Some (Ival.min_and_max (Cvalue.V.project_ival v))
    with Cvalue.V.Not_based_on_null -> None
  with
  | Some (lo, hi) -> eval_bnot_bounds lo hi
  | None -> Cvalue.V.top_int

let reduce_aligned_keep itv align_z =
  Option.is_some (LE.api_reduce_aligned false itv align_z)

let reduce_aligned_value ~positive align v =
  if positive then
    v
  else
    let align_z = Z.of_int align in
    match v with
    | Cvalue.V.Top _ -> v
    | Cvalue.V.Map m ->
      Cvalue.V.M.fold
        (fun b iv acc ->
           if Ival.is_bottom iv then acc
           else if Ival.is_float iv then Cvalue.V.join acc (Cvalue.V.inject b iv)
           else
             let itv = le_itv_of_ival iv in
             if reduce_aligned_keep itv align_z then
               Cvalue.V.join acc (Cvalue.V.inject b iv)
             else acc)
        m Cvalue.V.bottom

let le_itv_range_via_core lo hi =
  LE.api_itv_range lo hi

let try_int_itv_opt v =
  if Cvalue.V.is_bottom v then Some None
  else
    try
      let iv = Cvalue.V.project_ival v in
      if Ival.is_float iv then None
      else
        let lo, hi = Ival.min_and_max iv in
        if Ival.equal iv (Ival.inject_range lo hi) then
          Some (Some (le_itv_range_via_core lo hi))
        else None
    with Cvalue.V.Not_based_on_null -> None

let eval_subset_int_via_core ~l_empty ~r_empty lo lu ro ru =
  let sr_l = LE.api_set_make lo lu l_empty in
  let sr_r = LE.api_set_make ro ru r_empty in
  alarmset_of_le_status (LE.api_subset sr_l sr_r)

let eval_subset ~l_over ~l_under ~l_empty ~r_over ~r_under ~r_empty =
  match
    try_int_itv_opt l_over, try_int_itv_opt l_under,
    try_int_itv_opt r_over, try_int_itv_opt r_under
  with
  | Some lo, Some lu, Some ro, Some ru ->
    (* Direct real-interval delegation to LogicEval_core.api_subset. *)
    eval_subset_int_via_core ~l_empty ~r_empty lo lu ro ru
  | _ ->
    (* Pointer/mixed sets: standard sound set-inclusion rules. *)
    if Cvalue.V.is_bottom l_over then Alarmset.True
    else if Cvalue.V.is_included l_over r_under && not r_empty then Alarmset.True
    else if (not l_empty) && not (Cvalue.V.is_included l_under r_over) then Alarmset.False
    else if (not l_empty) && not (Cvalue.V.intersects l_over r_over) then Alarmset.False
    else Alarmset.Unknown

let reduce_not_initialized_slices slices =
  let flag_of_vou vou =
    match vou with
    | Cvalue.V_Or_Uninitialized.C_init_noesc _ -> LE.FInit
    | Cvalue.V_Or_Uninitialized.C_init_esc _ -> LE.FInit
    | Cvalue.V_Or_Uninitialized.C_uninit_noesc v
    | Cvalue.V_Or_Uninitialized.C_uninit_esc v ->
      if Cvalue.V.is_bottom v then LE.FUninit else LE.FMaybe
  in
  let flags = List.map flag_of_vou slices in
  Option.is_some (LE.api_reduce_not_initialized flags)

let cast_f2i_ok_via_core ~signed ~bits zlo zhi =
  let itv =
    if signed then le_itv_range_via_core (Some zlo) (Some zhi)
    else
      let shift = Z.shift_left Z.one (bits - 1) in
      le_itv_range_via_core (Some (Z.sub zlo shift)) (Some (Z.sub zhi shift))
  in
  Option.is_some (LE.api_cast_f2i (Z.of_int bits) itv)

let check_float_to_int_range ~signed ~bits v ~on_alarm =
  try
    let fv = Cvalue.V.project_float v in
    match Fval.min_and_max fv with
    | None, _ -> on_alarm ()
    | Some (fl, fu), _ ->
      let fl_f = Fval.F.to_float fl in
      let fu_f = Fval.F.to_float fu in
      if not (Float.is_finite fl_f && Float.is_finite fu_f) then on_alarm ()
      else
        let zlo = Z.of_float fl_f in
        let zhi = Z.of_float fu_f in
        if not (cast_f2i_ok_via_core ~signed ~bits zlo zhi) then on_alarm ()
  with
  | Cvalue.V.Not_based_on_null -> on_alarm ()
  | Z.Overflow -> on_alarm ()

let decode_valid_const_status ~empty ~is_empty_ptrs st =
  let st = alarmset_of_le_status st in
  if is_empty_ptrs && empty then st
  else if empty then Alarmset.Unknown
  else st

let eval_valid_const_map ~empty elem_bytes m =
  let tbl = Hashtbl.create 8 in
  let ptrs =
    Cvalue.V.M.fold
      (fun b iv acc ->
         let bid = Z.of_int (Base.id b) in
         Hashtbl.replace tbl bid (base_info_of_base ~force_ro:true ~alive:true b);
         (bid, le_itv_of_ival iv) :: acc)
      m []
  in
  let env bid =
    Option.value ~default:LE.api_base_invalid (Hashtbl.find_opt tbl bid)
  in
  let is_empty_ptrs = ptrs = [] in
  let il, ih =
    if is_empty_ptrs && empty then le_itv_single Z.one, le_itv_single Z.zero
    else le_itv_single Z.zero, le_itv_single Z.zero
  in
  decode_valid_const_status ~empty ~is_empty_ptrs
    (LE.valid_const true env true elem_bytes ptrs il ih)

let eval_valid_const ~is_write ~is_const ~size ~over ~empty ~base_status =
  if not (is_write && is_const) then base_status
  else
    let elem_bytes =
      match size with
      | `Value bits -> Z.max Z.one (Z.div bits (Z.of_int 8))
      | `Top -> Z.one
    in
    match over with
    | Cvalue.V.Top _ ->
      if empty then Alarmset.Unknown else Alarmset.False
    | Cvalue.V.Map m ->
      eval_valid_const_map ~empty elem_bytes m

let decode_valid_at_status std_status st =
  let rocq_st = alarmset_of_le_status st in
  if std_status = Alarmset.False then Alarmset.False else rocq_st

let eval_valid_at_via_core ~std_status ~is_write elem_bytes ptrs here_tbl lbl_tbl =
  let env_here bid =
    Option.value ~default:LE.api_base_invalid (Hashtbl.find_opt here_tbl bid)
  in
  let env_lbl bid =
    Option.value ~default:LE.api_base_invalid (Hashtbl.find_opt lbl_tbl bid)
  in
  decode_valid_at_status std_status
    (LE.valid_at env_here env_lbl is_write elem_bytes ptrs
       (le_itv_single Z.zero) (le_itv_single Z.zero))

let eval_valid_at_label ~base_alive_at_label ~kind ~size ~over ~under =
  let make_loc l = Locations.make (Addresses.Bits.of_bytes l) size in
  let loc_over = make_loc over in
  let std_status =
    if Locations.is_valid kind loc_over then Alarmset.True
    else if Locations.(is_bottom (valid_part kind loc_over)) then Alarmset.False
    else
      let loc_under = make_loc under in
      if (not (Locations.is_bottom loc_under))
         && not (Locations.is_valid kind loc_under)
      then Alarmset.False
      else Alarmset.Unknown
  in
  let elem_bytes =
    match size with
    | `Value bits -> Z.max Z.one (Z.div bits (Z.of_int 8))
    | `Top -> Z.one
  in
  match over with
  | Cvalue.V.Top _ ->
    if std_status = Alarmset.False then Alarmset.False else Alarmset.Unknown
  | Cvalue.V.Map m ->
    let here_tbl = Hashtbl.create 8 in
    let lbl_tbl = Hashtbl.create 8 in
    let all_live = ref true in
    let ptrs =
      Cvalue.V.M.fold
        (fun b iv acc ->
           let bid = Z.of_int (Base.id b) in
           let alive = base_alive_at_label b in
           if not alive then all_live := false;
           Hashtbl.replace here_tbl bid (base_info_of_base ~force_ro:false ~alive:true b);
           Hashtbl.replace lbl_tbl bid (base_info_of_base ~force_ro:false ~alive b);
           (bid, le_itv_of_ival iv) :: acc)
        m []
    in
    if !all_live then std_status
    else
      eval_valid_at_via_core ~std_status ~is_write:(kind = Locations.Write)
        elem_bytes ptrs here_tbl lbl_tbl

let decode_behavior_clause_pair s1 s2 =
  match s1, s2 with
  | LE.STrue, LX.STrue -> Alarmset.True
  | LE.SFalse, LX.SFalse -> Alarmset.False
  | _ -> Alarmset.Unknown

let behavior_clause_status ~assumes ~clause =
  let sa = le_status_of_alarmset assumes in
  let se = le_status_of_alarmset clause in
  let s1 = LE.behavior_clause_status sa se in
  let s2 = LX.api_behavior_clause (lx_status_of_alarmset assumes) (lx_status_of_alarmset clause) in
  decode_behavior_clause_pair s1 s2

(* -------------------------------------------------------------------------- *)
(* LogicEvalExt_core hooks (#123, #125, #126, #127, #128, #129)               *)
(* -------------------------------------------------------------------------- *)

let base_ids_of_zone z =
  match Memory_zone.get_bases z with
  | Base.SetLattice.Top -> None
  | Base.SetLattice.Set s ->
    Some (Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) s [])

let check_from_ids_via_core f_ids s_ids =
  LX.api_check_from [] [ Z.one ] s_ids (fun _ -> f_ids) = LX.STrue

let check_from_verified ~found_direct ~found_indirect ~stated_direct ~stated_indirect =
  let check_pair found stated =
    let zone_incl = Memory_zone.is_included found stated in
    match base_ids_of_zone found, base_ids_of_zone stated with
    | Some f_ids, Some s_ids ->
      check_from_ids_via_core f_ids s_ids && zone_incl
    | _ -> zone_incl
  in
  let dir_ok = check_pair found_direct stated_direct in
  let ind_ok = check_pair found_indirect stated_indirect in
  let st =
    if dir_ok && ind_ok then Alarmset.True else Alarmset.Unknown
  in
  st, dir_ok, ind_ok

let for_behavior_status ~in_behavior status =
  let b_st =
    match in_behavior with
    | `True -> LX.STrue
    | `Unknown -> LX.SUnknown
  in
  alarmset_of_lx_status (LX.api_for_behavior b_st (lx_status_of_alarmset status))

let lx_itv_of_ival iv =
  let lo, hi = Ival.min_and_max iv in
  LX.api_itv_range lo hi

let eval_freeable_map ~state ~base_status m =
  let kind_tbl = Hashtbl.create 8 in
  let life_tbl = Hashtbl.create 8 in
  let alloc_ids, aptr =
    Cvalue.V.M.fold
      (fun b iv (alloc_ids, acc) ->
         let bid = Z.of_int (Base.id b) in
         let is_dyn_malloc =
           match base_status b with
           | Alarmset.True -> true
           | Alarmset.False | Alarmset.Unknown -> false
         in
         let alloc_ids =
           if is_dyn_malloc then begin
             Hashtbl.replace kind_tbl bid LX.KHeap;
             let alive =
               match Cvalue.Model.find_base b state with
               | `Value _ | `Top -> true
               | `Bottom -> false
               | exception Not_found -> false
             in
             let life =
               if not alive then { LX.may_alive = false; may_dead = true }
               else if Base.is_weak b then { LX.may_alive = true; may_dead = true }
               else { LX.may_alive = true; may_dead = false }
             in
             Hashtbl.replace life_tbl bid life;
             bid :: alloc_ids
           end else begin
             Hashtbl.replace kind_tbl bid LX.KGlobal;
             Hashtbl.replace life_tbl bid { LX.may_alive = true; may_dead = false };
             alloc_ids
           end
         in
         alloc_ids, (bid, lx_itv_of_ival iv) :: acc)
      m ([], [])
  in
  let st =
    { LX.a_kind = (fun bid -> Option.value ~default:LX.KGlobal (Hashtbl.find_opt kind_tbl bid));
      a_life = (fun bid -> Option.value ~default:{ LX.may_alive = false; may_dead = true } (Hashtbl.find_opt life_tbl bid));
      a_alloc = alloc_ids }
  in
  alarmset_of_lx_status (LX.api_freeable st aptr)

let eval_freeable ~state ~base_status v =
  if Cvalue.V.is_bottom v then Alarmset.True
  else
    match v with
    | Cvalue.V.Top _ -> Alarmset.Unknown
    | Cvalue.V.Map m -> eval_freeable_map ~state ~base_status m

let decode_extremum_nonempty = function
  | Some LX.NBot | None -> false
  | Some _ -> true

let extremum_bounds_nonempty a b =
  decode_extremum_nonempty (LX.api_extremum a b LX.EVar)

let extremum_range_nonempty lo hi =
  match lo, hi with
  | Some a, Some b -> extremum_bounds_nonempty a b
  | _ -> true

let offsm_under_binding_ok ~b_start ~b_stop ~b_vsize ~b_voffset ~min ~max ~modu ~size =
  let binding =
    { LX.b_start;
      b_stop;
      b_value = Z.one;
      b_vsize;
      b_voffset }
  in
  let res = LX.api_under [ binding ] min max modu size in
  res <> []
