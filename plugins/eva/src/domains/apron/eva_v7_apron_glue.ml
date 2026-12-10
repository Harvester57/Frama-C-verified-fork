(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module A = Frama_c_verified_eva_v7_cores.Apron_glue_core_rocq

let mk_cfg ~warn_signed ~warn_unsigned : A.overflow_cfg =
  { A.warn_signed_overflow = warn_signed;
    A.warn_unsigned_overflow = warn_unsigned }

let mk_range ~bits ~signed : A.int_range =
  { A.ir_bits = Z.of_int bits; A.ir_signed = signed; A.ir_is_bool = false }

(* #118: CastE operand coercion check via Apron_glue_core.overflow_forbidden *)
let cast_needs_operand_coerce ~warn_signed ~warn_unsigned ~src_bits ~src_signed =
  let cfg = mk_cfg ~warn_signed ~warn_unsigned in
  let rng = mk_range ~bits:src_bits ~signed:src_signed in
  not (A.overflow_forbidden cfg rng)

(* #119: start_call argument coercion check via Apron_glue_core.overflow_forbidden *)
let start_call_needs_coerce ~warn_signed ~warn_unsigned ~formal_bits ~formal_signed =
  let cfg = mk_cfg ~warn_signed ~warn_unsigned in
  let rng = mk_range ~bits:formal_bits ~signed:formal_signed in
  not (A.overflow_forbidden cfg rng)

(* #120: truncate_interval overflow guard via Apron_glue_core.overflow_forbidden *)
let overflow_forbidden ~warn_signed ~warn_unsigned ~bits ~signed =
  A.overflow_forbidden (mk_cfg ~warn_signed ~warn_unsigned) (mk_range ~bits ~signed)

(* #121: ival_to_interval / reduce_apron_itv bottom checks *)
let ival_is_bottom_for_apron (is_bot : bool) : bool =
  let arg = if is_bot then A.Bottom else A.Value A.top in
  A.aitv_is_bottom (A.api_apron_ival_to_aitv arg)

let reduce_apron_itv_is_bottom (lo1, hi1, rem1, mod1) (lo2, hi2, rem2, mod2) : bool =
  let iv1 = { A.min = lo1; A.max = hi1; A.rem = rem1; A.modu = mod1 } in
  let iv2 = { A.min = lo2; A.max = hi2; A.rem = rem2; A.modu = mod2 } in
  match A.api_apron_reduce_itv iv1 (Some iv2) with
  | A.Bottom -> true
  | A.Value _ -> false

(* #122: enter_scope deduplication via Apron_glue_core.env_add_nodup *)
let env_filter_new_vars ~existing ~candidates =
  let ex_z = List.map Z.of_int existing in
  let cand_z = List.map Z.of_int candidates in
  let merged = A.env_add_nodup cand_z ex_z in
  List.filter_map
    (fun z ->
       if List.exists (Z.equal z) ex_z then None else Some (Z.to_int z))
    merged

(* #122: total antisymmetric comparison via Apron_glue_core.api_apron_box_compare *)
let compare_box_bounds b1 b2 =
  let to_box bs =
    let env = List.map (fun (id, _) -> Z.of_int id) bs in
    let binds =
      List.map
        (fun (id, (lo, hi)) -> (Z.of_int id, A.aitv_of_bounds lo hi))
        bs
    in
    A.BState (env, binds)
  in
  A.api_apron_box_compare (to_box b1) (to_box b2)
