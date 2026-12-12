
val xorb : bool -> bool -> bool

val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val compOpp : int -> int

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)

val eqb : bool -> bool -> bool

module Pos :
 sig
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  val succ_double_mask : mask -> mask

  val double_mask : mask -> mask

  val double_pred_mask : Zarith_shim.z -> mask

  val sub_mask : Zarith_shim.z -> Zarith_shim.z -> mask

  val sub_mask_carry : Zarith_shim.z -> Zarith_shim.z -> mask

  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Coq_Pos :
 sig
  val pred_N : Zarith_shim.z -> Zarith_shim.z

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module N :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Coq_N :
 sig
  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Coq_Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

type qint =
| QIKint of Zarith_shim.z
| QIVar of Zarith_shim.z
| QIAdd of qint * qint
| QISub of qint * qint
| QIMul of qint * qint
| QITimes of Zarith_shim.z * qint
| QIDiv of qint * qint
| QIMod of qint * qint
| QIIf of qbool * qint * qint
| QIAget of qarr * qint
and qarr =
| QAVar of Zarith_shim.z
| QAAcst of qint
| QAAset of qarr * qint * qint
and qbool =
| QBTrue
| QBFalse
| QBVar of Zarith_shim.z
| QBNot of qbool
| QBAnd of qbool * qbool
| QBOr of qbool * qbool
| QBImply of qbool * qbool
| QBIf of qbool * qbool * qbool
| QBEq of qint * qint
| QBNeq of qint * qint
| QBLt of qint * qint
| QBLeq of qint * qint
| QBAeq of qarr * qarr

val qint_eqb : qint -> qint -> bool

val qarr_eqb : qarr -> qarr -> bool

val qbool_eqb : qbool -> qbool -> bool

val qed_not : qbool -> qbool

val qed_and_pair : qbool -> qbool -> qbool

val qed_and : qbool -> qbool -> qbool

val qed_or_pair : qbool -> qbool -> qbool

val qed_or : qbool -> qbool -> qbool

val qed_imply_pair : qbool -> qbool -> qbool

val qed_imply : qbool -> qbool -> qbool

val qed_if_branch : qbool -> qbool -> qbool -> qbool

val qed_if : qbool -> qbool -> qbool -> qbool

val consequence_atom : qbool -> qbool -> bool option

val consequence_and_bin : qbool -> qbool -> (qbool -> qbool -> qbool) -> qbool

val qed_consequence_imply : bool -> qbool -> qbool -> qbool

val qed_consequence_gen : bool -> qbool -> qbool -> qbool

val qed_consequence : qbool -> qbool -> qbool

val qed_consequence_upstream : qbool -> qbool -> qbool

val qed_times_rec : Zarith_shim.z -> qint -> qint

val qed_times : Zarith_shim.z -> qint -> qint

val qed_add_pair : qint -> qint -> qint

val qed_add : qint -> qint -> qint

val qed_sub_pair : qint -> qint -> qint

val qed_sub : qint -> qint -> qint

val qed_mul : qint -> qint -> qint

val qed_div : qint -> qint -> qint

val qed_mod : qint -> qint -> qint

val qed_gcd_cong_eq : Zarith_shim.z -> Zarith_shim.z -> qint -> qbool

val qed_gcd_cong_lt : Zarith_shim.z -> Zarith_shim.z -> qint -> qbool

val qed_ratio_max_le :
  Zarith_shim.z -> qint -> Zarith_shim.z -> Zarith_shim.z -> qbool

val qed_ratio_min_le :
  Zarith_shim.z -> qint -> Zarith_shim.z -> Zarith_shim.z -> qbool

val qed_aget : qarr -> qint -> qint

val qed_aset : qarr -> qint -> qint -> qarr

val qed_eq_acst_aset : qarr -> qint -> qint -> qint -> qbool

val qed_eq_acst_aset_upstream : qarr -> qint -> qint -> qint -> qbool

val qed_subst_int_gen : bool -> Zarith_shim.z -> qint -> qint -> qint

val qed_subst_arr_gen : bool -> Zarith_shim.z -> qint -> qarr -> qarr

val qed_subst_bool_gen : bool -> Zarith_shim.z -> qint -> qbool -> qbool

val qed_subst_arr : Zarith_shim.z -> qint -> qarr -> qarr

val qed_subst_arr_upstream : Zarith_shim.z -> qint -> qarr -> qarr

type cint =
| CBool
| UInt8
| SInt8
| UInt16
| SInt16
| UInt32
| SInt32
| UInt64
| SInt64
| UInt128
| SInt128

val cint_bits : cint -> Zarith_shim.z

val cint_signed : cint -> bool

val is_cbool : cint -> bool

val cint_min : cint -> Zarith_shim.z

val cint_max : cint -> Zarith_shim.z

val is_cint_b : cint -> Zarith_shim.z -> bool

val to_cint : cint -> Zarith_shim.z -> Zarith_shim.z

val simplify_range_comp : cint -> cint -> Zarith_shim.z -> Zarith_shim.z

val simplify_f_to_bounds :
  cint -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val simplify_leq_lo : cint -> Zarith_shim.z -> Zarith_shim.z -> bool option

val simplify_leq_hi : cint -> Zarith_shim.z -> Zarith_shim.z -> bool option

val simplify_is_cint_bounds :
  cint -> Zarith_shim.z -> Zarith_shim.z -> bool option

val cint_downcast : bool -> cint -> Zarith_shim.z -> Zarith_shim.z

val cint_downcast_upstream : bool -> cint -> Zarith_shim.z -> Zarith_shim.z

val cint_overflow : bool -> cint -> Zarith_shim.z -> Zarith_shim.z

val cint_cdiv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val cint_cmod : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val cmath_iabs : Zarith_shim.z -> Zarith_shim.z

val cmath_pow_simp_opt :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val cmath_pow_simp_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val z_lnot : Zarith_shim.z -> Zarith_shim.z

val z_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val z_lor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val z_lxor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val to_uint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val is_uint_b : Zarith_shim.z -> Zarith_shim.z -> bool

type sign_val = { sv_neg : bool; sv_zero : bool; sv_pos : bool }

val sign_gt_zero : sign_val -> bool

val sign_ge_zero : sign_val -> bool

val sign_lt_zero : sign_val -> bool

val smp_cmp_with_lsl :
  sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option

val smp_cmp_with_lsl_upstream :
  sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option

val smp_bitk_lsr : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val smp_bitk_lsr_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val smp_bitk_lsl :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option option

val smp_bitk_lsl_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option option

val smp_bitk_power2 : Zarith_shim.z -> Zarith_shim.z -> bool option

val smp_bitk_power2_upstream : Zarith_shim.z -> Zarith_shim.z -> bool option

val smp_eq_with_lsl_cst :
  sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option

val smp_eq_with_lsl_cst_upstream :
  sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option

val shift_cap : Zarith_shim.z

val pow2_62 : Zarith_shim.z

type shift_eval_res =
| ShiftOk of Zarith_shim.z
| ShiftUnchanged
| ShiftOverflow

val smp_shift_lsl_safe :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val smp_shift_lsr_safe :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val smp_shift_lsl_upstream : Zarith_shim.z -> Zarith_shim.z -> shift_eval_res

val smp_eq_with_land_mask : Zarith_shim.z -> Zarith_shim.z -> bool option

val smp_leq_with_land : Zarith_shim.z -> Zarith_shim.z -> bool

val smp_leq_with_lsr_lo :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val smp_leq_with_lsr_hi :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val smp_eq_with_lsr : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val to_uint_land_rewrite :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val to_uint_lor_rewrite :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val to_uint_lnot_rewrite : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val is_uint_lor_rewrite :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val tac_bitrange_land_leq : Zarith_shim.z list -> Zarith_shim.z -> bool

val tac_bitrange_land_leq_upstream :
  Zarith_shim.z list -> Zarith_shim.z -> bool

type bw_mask = { bm_set : Zarith_shim.z; bm_unset : Zarith_shim.z }

val mask_top : bw_mask

val mask_lnot : bw_mask -> bw_mask

val mask_land : bw_mask -> bw_mask -> bw_mask

val mask_lor : bw_mask -> bw_mask -> bw_mask

val mask_lxor : bw_mask -> bw_mask -> bw_mask

val mask_to_uint : Zarith_shim.z -> bw_mask -> bw_mask

val mask_bittest : bw_mask -> Zarith_shim.z -> bool option

type spec_float =
| S754_zero of bool
| S754_infinity of bool
| S754_nan
| S754_finite of bool * Zarith_shim.z * Zarith_shim.z

val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val fexp : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val digits2_pos : Zarith_shim.z -> Zarith_shim.z

val zdigits2 : Zarith_shim.z -> Zarith_shim.z

val iter_pos : ('a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

type location =
| Loc_Exact
| Loc_Inexact of int

type shr_record = { shr_m : Zarith_shim.z; shr_r : bool; shr_s : bool }

val shr_1 : shr_record -> shr_record

val loc_of_shr_record : shr_record -> location

val shr_record_of_loc : Zarith_shim.z -> location -> shr_record

val shr :
  shr_record -> Zarith_shim.z -> Zarith_shim.z -> shr_record * Zarith_shim.z

val shr_fexp :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> location
  -> shr_record * Zarith_shim.z

val shl_align :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val sFcompare : spec_float -> spec_float -> int option

val cond_Zopp : bool -> Zarith_shim.z -> Zarith_shim.z

val new_location_even : Zarith_shim.z -> Zarith_shim.z -> location

val new_location_odd : Zarith_shim.z -> Zarith_shim.z -> location

val new_location : Zarith_shim.z -> Zarith_shim.z -> location

val sFdiv_core_binary :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) * location

val cond_incr : bool -> Zarith_shim.z -> Zarith_shim.z

val round_sign_DN : bool -> location -> bool

val round_sign_UP : bool -> location -> bool

val round_N : bool -> location -> bool

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

val sF2B : Zarith_shim.z -> Zarith_shim.z -> spec_float -> binary_float

val b2SF : Zarith_shim.z -> Zarith_shim.z -> binary_float -> spec_float

val bsign : Zarith_shim.z -> Zarith_shim.z -> binary_float -> bool

val is_finite : Zarith_shim.z -> Zarith_shim.z -> binary_float -> bool

val is_nan : Zarith_shim.z -> Zarith_shim.z -> binary_float -> bool

val bopp : Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float

val bcompare :
  Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float -> int option

type mode =
| Mode_NE
| Mode_ZR
| Mode_DN
| Mode_UP
| Mode_NA

val choice_mode : mode -> bool -> Zarith_shim.z -> location -> Zarith_shim.z

val overflow_to_inf : mode -> bool -> bool

val binary_overflow :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> spec_float

val binary_fit_aux :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> spec_float

val binary_round_aux :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> location -> spec_float

val bmult :
  Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
  binary_float

val shl_align_fexp :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val binary_round :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> spec_float

val binary_normalize :
  Zarith_shim.z -> Zarith_shim.z -> mode -> Zarith_shim.z -> Zarith_shim.z ->
  bool -> binary_float

val fplus_naive :
  bool -> Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val bplus :
  Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
  binary_float

val bminus :
  Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
  binary_float

val bdiv :
  Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
  binary_float

type full_float =
| F754_zero of bool
| F754_infinity of bool
| F754_nan of bool * Zarith_shim.z
| F754_finite of bool * Zarith_shim.z * Zarith_shim.z

type binary_float0 =
| B754_zero0 of bool
| B754_infinity0 of bool
| B754_nan0 of bool * Zarith_shim.z
| B754_finite0 of bool * Zarith_shim.z * Zarith_shim.z

val b2BSN : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float

val fF2B : Zarith_shim.z -> Zarith_shim.z -> full_float -> binary_float0

val bsign0 : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> bool

val get_nan_pl :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z

val build_nan :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float0

val bSN2B :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float ->
  binary_float0

val join_bits :
  Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val split_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  (bool * Zarith_shim.z) * Zarith_shim.z

val bits_of_binary_float :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z

val binary_float_of_bits_aux :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> full_float

val binary_float_of_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float0

type binary32 = binary_float0

val b32_of_bits : Zarith_shim.z -> binary32

val bits_of_b32 : binary32 -> Zarith_shim.z

type binary64 = binary_float0

val b64_of_bits : Zarith_shim.z -> binary64

val bits_of_b64 : binary64 -> Zarith_shim.z

type f32 = binary_float

type f64 = binary_float

val f32_qnan_payload : Zarith_shim.z

val f64_qnan_payload : Zarith_shim.z

val f32_canonical_nan : binary_float0

val f64_canonical_nan : binary_float0

val f32_of_bits : Zarith_shim.z -> f32

val bits_of_f32 : f32 -> Zarith_shim.z

val f64_of_bits : Zarith_shim.z -> f64

val bits_of_f64 : f64 -> Zarith_shim.z

val f32_zero : bool -> f32

val f32_pos_zero : f32

val f32_inf : bool -> f32

val f32_pos_inf : f32

val f32_neg_inf : f32

val f32_nan : f32

val f64_zero : bool -> f64

val f64_inf : bool -> f64

val f64_nan : f64

val b32_opp : f32 -> f32

val b32_plus : mode -> f32 -> f32 -> f32

val b32_minus : mode -> f32 -> f32 -> f32

val b32_mult : mode -> f32 -> f32 -> f32

val b32_div : mode -> f32 -> f32 -> f32

val b32_compare : f32 -> f32 -> int option

val f32_sign : f32 -> bool

val cfloat_of_Z_mode : mode -> Zarith_shim.z -> f32

val cfloat_f64_of_Z_mode : mode -> Zarith_shim.z -> f64

val f32_is_finite : f32 -> bool

val f32_is_nan : f32 -> bool

val f32_is_inf : f32 -> bool

val f32_is_zero : f32 -> bool

val f32_is_pos_zero : f32 -> bool

val f32_is_neg_zero : f32 -> bool

val f32_feq : f32 -> f32 -> bool

val cfloat_f32_neg : f32 -> f32

val cfloat_f32_add : f32 -> f32 -> f32

val cfloat_f32_sub : f32 -> f32 -> f32

val cfloat_f32_mul : f32 -> f32 -> f32

val cfloat_f32_div : f32 -> f32 -> f32

val cfloat_f32_fold_upstream : f32 -> f32

val cfloat_round_of_real_f32 : f32 -> f32 option

val cfloat_round_of_real_f32_upstream : f32 -> f32

val f32_max_real_num : Zarith_shim.z

val cfloat_mlw_overflow_upstream : Zarith_shim.z -> bool

val cfloat_mlw_rtz_upstream : Zarith_shim.z -> f32

type fsign =
| FPos
| FNeg

val cfloat_sign_f32 : f32 -> fsign option

val cfloat_sign_f32_upstream : f32 -> fsign

val cfloat_f32_to_bool : f32 -> bool

val cfloat_f32_to_bool_struct_upstream : f32 -> bool

val cfloat_f64_to_f32_mode : mode -> f64 -> f32

val cfloat_f32_to_f64_mode : mode -> f32 -> f64

val cfloat_f64_to_f32 : f64 -> f32

val cfloat_f32_to_f64 : f32 -> f64

val cfloat_z_to_f32_single : Zarith_shim.z -> f32

val cfloat_z_to_f64 : Zarith_shim.z -> f64

val cfloat_z_to_f32_double_upstream : Zarith_shim.z -> f32

val membytes_f32_of_int : Zarith_shim.z -> f32 option

val membytes_int_of_f32 : f32 -> Zarith_shim.z

val membytes_codec_upstream : Zarith_shim.z -> f32

type wp_addr = { a_base : Zarith_shim.z; a_offset : Zarith_shim.z }

val addr_shift : wp_addr -> Zarith_shim.z -> wp_addr

val addr_eqb : wp_addr -> wp_addr -> bool

val r_eq_shift : wp_addr -> wp_addr -> bool

type alloc_table = Zarith_shim.z -> Zarith_shim.z

val valid_rd : alloc_table -> wp_addr -> Zarith_shim.z -> bool

val valid_rw : alloc_table -> wp_addr -> Zarith_shim.z -> bool

val valid_obj : alloc_table -> wp_addr -> Zarith_shim.z -> bool

val valid_obj_upstream : alloc_table -> wp_addr -> Zarith_shim.z -> bool

val r_invalid : alloc_table -> wp_addr -> Zarith_shim.z -> bool

val r_separated : wp_addr -> Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool

val r_included : wp_addr -> Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool

type range_bound = Zarith_shim.z option

type addr_range = (Zarith_shim.z * range_bound) * range_bound

val memaddr_range_of_rseg :
  wp_addr -> Zarith_shim.z -> range_bound -> range_bound -> addr_range

val memaddr_range_upstream :
  wp_addr -> Zarith_shim.z -> range_bound -> range_bound -> addr_range

val range_is_empty : addr_range -> bool

val range_included : addr_range -> addr_range -> bool

val memvar_included_delta_upstream : addr_range -> addr_range -> bool

val ptr_modulus : Zarith_shim.z -> Zarith_shim.z

val addr_of_int_trunc : Zarith_shim.z -> Zarith_shim.z -> wp_addr

val int_of_addr_trunc : Zarith_shim.z -> wp_addr -> Zarith_shim.z

val int_of_addr_upstream : Zarith_shim.z -> Zarith_shim.z

type chunk_kind =
| CM_Bool
| CM_U8
| CM_S8
| CM_U16
| CM_S16
| CM_U32
| CM_S32
| CM_U64
| CM_S64
| CM_U128
| CM_S128
| CM_F32
| CM_F64
| CM_Ptr
| CM_Alloc
| CM_Init

val chunk_eqb : chunk_kind -> chunk_kind -> bool

val chunk_rank : chunk_kind -> Zarith_shim.z

val chunk_rank_upstream : chunk_kind -> Zarith_shim.z

type typed_mem = wp_addr -> Zarith_shim.z

val tm_write : typed_mem -> wp_addr -> Zarith_shim.z -> typed_mem

val memloader_2d_get :
  typed_mem -> wp_addr -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val memloader_2d_get_rev_upstream :
  typed_mem -> wp_addr -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val memloader_oob_get_upstream :
  typed_mem -> wp_addr -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z

type field_layout = { fl_byte_off : Zarith_shim.z; fl_size : Zarith_shim.z;
                      fl_chunk : chunk_kind }

val field_layout_eqb : field_layout -> field_layout -> bool

val layout_fits : field_layout list -> field_layout list -> bool

val layout_fits_upstream : field_layout list -> field_layout list -> bool

type typed_field = { tf_layout : field_layout; tf_ptee : chunk_kind option }

val option_chunk_eqb : chunk_kind option -> chunk_kind option -> bool

val typed_fields_fit : typed_field list -> typed_field list -> bool

val layout_fits_typed :
  Zarith_shim.z -> Zarith_shim.z -> typed_field list -> typed_field list ->
  bool

val layout_fits_typed_upstream :
  Zarith_shim.z -> Zarith_shim.z -> typed_field list -> typed_field list ->
  bool

val cstring_char_val : bool -> Zarith_shim.z -> Zarith_shim.z

val cstring_char_val_upstream : Zarith_shim.z -> Zarith_shim.z

type var_usage =
| U_NoAccess
| U_ByRef
| U_ByArray
| U_ByValue
| U_ByAddr

val refusage_param : var_usage -> var_usage

val refusage_param_upstream : var_usage -> var_usage

val memvar_range_check_2d :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val memvar_range_check_2d_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

type cmp_res =
| CmpTrue
| CmpFalse
| CmpUnknown

val memvar_loc_lt : bool -> Zarith_shim.z -> Zarith_shim.z -> cmp_res

val memvar_loc_lt_upstream : bool -> Zarith_shim.z -> Zarith_shim.z -> cmp_res

val memvar_loc_eq_nullable : bool -> bool -> bool -> bool -> bool -> cmp_res

val memvar_loc_eq_nullable_upstream :
  bool -> bool -> bool -> bool -> bool -> cmp_res

val memvar_cref_initialized : bool -> bool

val memvar_cref_initialized_upstream : bool -> bool

val memvar_valid_base : bool -> bool -> bool -> bool

val memvar_valid_base_upstream : bool -> bool -> bool -> bool -> bool

val typed_cast_sound : chunk_kind -> chunk_kind -> bool

type split_typed_heap = chunk_kind -> typed_mem

val sth_read : split_typed_heap -> chunk_kind -> wp_addr -> Zarith_shim.z

val sth_write :
  split_typed_heap -> chunk_kind -> wp_addr -> Zarith_shim.z ->
  split_typed_heap

val typed_cast_unsafe_read_after_write_upstream :
  chunk_kind -> chunk_kind -> split_typed_heap -> wp_addr -> Zarith_shim.z ->
  Zarith_shim.z

type byte_heap = wp_addr -> Zarith_shim.z

val bh_write_u32_le : byte_heap -> wp_addr -> Zarith_shim.z -> byte_heap

val bh_read_s32_le : byte_heap -> wp_addr -> Zarith_shim.z

val api_qed_not : qbool -> qbool

val api_qed_and : qbool -> qbool -> qbool

val api_qed_or : qbool -> qbool -> qbool

val api_qed_imply : qbool -> qbool -> qbool

val api_qed_if : qbool -> qbool -> qbool -> qbool

val api_qed_consequence : qbool -> qbool -> qbool

val api_qed_consequence_upstream : qbool -> qbool -> qbool

val api_qed_add : qint -> qint -> qint

val api_qed_sub : qint -> qint -> qint

val api_qed_mul : qint -> qint -> qint

val api_qed_times : Zarith_shim.z -> qint -> qint

val api_qed_div : qint -> qint -> qint

val api_qed_mod : qint -> qint -> qint

val api_qed_gcd_cong_eq : Zarith_shim.z -> Zarith_shim.z -> qint -> qbool

val api_qed_gcd_cong_lt : Zarith_shim.z -> Zarith_shim.z -> qint -> qbool

val api_qed_ratio_max_le :
  Zarith_shim.z -> qint -> Zarith_shim.z -> Zarith_shim.z -> qbool

val api_qed_ratio_min_le :
  Zarith_shim.z -> qint -> Zarith_shim.z -> Zarith_shim.z -> qbool

val api_qed_aget : qarr -> qint -> qint

val api_qed_aset : qarr -> qint -> qint -> qarr

val api_qed_eq_acst_aset : qarr -> qint -> qint -> qint -> qbool

val api_qed_eq_acst_aset_upstream : qarr -> qint -> qint -> qint -> qbool

val api_qed_subst_arr : Zarith_shim.z -> qint -> qarr -> qarr

val api_qed_subst_arr_upstream : Zarith_shim.z -> qint -> qarr -> qarr

val api_cint_min : cint -> Zarith_shim.z

val api_cint_max : cint -> Zarith_shim.z

val api_is_cint : cint -> Zarith_shim.z -> bool

val api_to_cint : cint -> Zarith_shim.z -> Zarith_shim.z

val api_simplify_range_comp : cint -> cint -> Zarith_shim.z -> Zarith_shim.z

val api_simplify_f_to_bounds :
  cint -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_simplify_leq_lo :
  cint -> Zarith_shim.z -> Zarith_shim.z -> bool option

val api_simplify_leq_hi :
  cint -> Zarith_shim.z -> Zarith_shim.z -> bool option

val api_simplify_is_cint_bounds :
  cint -> Zarith_shim.z -> Zarith_shim.z -> bool option

val api_cint_downcast : bool -> cint -> Zarith_shim.z -> Zarith_shim.z

val api_cint_downcast_upstream :
  bool -> cint -> Zarith_shim.z -> Zarith_shim.z

val api_cint_overflow : bool -> cint -> Zarith_shim.z -> Zarith_shim.z

val api_cint_cdiv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_cint_cmod : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_cmath_iabs : Zarith_shim.z -> Zarith_shim.z

val api_cmath_pow_simp :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_cmath_pow_simp_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_z_lnot : Zarith_shim.z -> Zarith_shim.z

val api_z_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_z_lor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_z_lxor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_to_uint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_is_uint : Zarith_shim.z -> Zarith_shim.z -> bool

val api_smp_cmp_with_lsl :
  sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option

val api_smp_cmp_with_lsl_upstream :
  sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option

val api_smp_bitk_lsr : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_smp_bitk_lsr_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_smp_bitk_lsl :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option option

val api_smp_bitk_lsl_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option option

val api_smp_bitk_power2 : Zarith_shim.z -> Zarith_shim.z -> bool option

val api_smp_bitk_power2_upstream :
  Zarith_shim.z -> Zarith_shim.z -> bool option

val api_smp_eq_with_lsl_cst :
  sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option

val api_smp_eq_with_lsl_cst_upstream :
  sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option

val api_smp_shift_lsl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_smp_shift_lsr : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_smp_shift_lsl_upstream :
  Zarith_shim.z -> Zarith_shim.z -> shift_eval_res

val api_smp_eq_with_land_mask : Zarith_shim.z -> Zarith_shim.z -> bool option

val api_smp_leq_with_land : Zarith_shim.z -> Zarith_shim.z -> bool

val api_smp_leq_with_lsr_lo :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_smp_leq_with_lsr_hi :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_smp_eq_with_lsr :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_to_uint_land :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_to_uint_lor :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_to_uint_lnot : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_is_uint_lor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_tac_bitrange_land_leq : Zarith_shim.z list -> Zarith_shim.z -> bool

val api_tac_bitrange_land_leq_upstream :
  Zarith_shim.z list -> Zarith_shim.z -> bool

val api_mask_lnot : bw_mask -> bw_mask

val api_mask_land : bw_mask -> bw_mask -> bw_mask

val api_mask_lor : bw_mask -> bw_mask -> bw_mask

val api_mask_lxor : bw_mask -> bw_mask -> bw_mask

val api_mask_to_uint : Zarith_shim.z -> bw_mask -> bw_mask

val api_mask_bittest : bw_mask -> Zarith_shim.z -> bool option

val api_f32_is_finite : Zarith_shim.z -> bool

val api_f32_is_nan : Zarith_shim.z -> bool

val api_f32_is_inf : Zarith_shim.z -> bool

val api_f32_is_neg_zero : Zarith_shim.z -> bool

val api_f32_feq : Zarith_shim.z -> Zarith_shim.z -> bool

val api_f32_neg : Zarith_shim.z -> Zarith_shim.z

val api_f32_add : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_f32_sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_f32_mul : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_f32_div : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_f32_fold_upstream : Zarith_shim.z -> Zarith_shim.z

val api_f32_round_of_real : Zarith_shim.z -> Zarith_shim.z option

val api_f32_round_of_real_upstream : Zarith_shim.z -> Zarith_shim.z

val api_f32_of_Z_rne : Zarith_shim.z -> Zarith_shim.z

val api_f32_of_Z_rtz : Zarith_shim.z -> Zarith_shim.z

val api_f32_of_Z_rtn : Zarith_shim.z -> Zarith_shim.z

val api_f32_of_Z_rtp : Zarith_shim.z -> Zarith_shim.z

val api_f32_mlw_overflow_upstream : Zarith_shim.z -> bool

val api_f32_mlw_rtz_upstream : Zarith_shim.z -> Zarith_shim.z

val api_f32_sign : Zarith_shim.z -> fsign option

val api_f32_sign_upstream : Zarith_shim.z -> fsign

val api_f32_to_bool : Zarith_shim.z -> bool

val api_f32_to_bool_upstream : Zarith_shim.z -> bool

val api_f32_to_f64 : Zarith_shim.z -> Zarith_shim.z

val api_f64_to_f32 : Zarith_shim.z -> Zarith_shim.z

val api_z_to_f32_single : Zarith_shim.z -> Zarith_shim.z

val api_z_to_f32_double_upstream : Zarith_shim.z -> Zarith_shim.z

val api_membytes_f32_of_int : Zarith_shim.z -> Zarith_shim.z option

val api_membytes_int_of_f32 : Zarith_shim.z -> Zarith_shim.z

val api_membytes_codec_upstream : Zarith_shim.z -> Zarith_shim.z

val api_addr_shift : wp_addr -> Zarith_shim.z -> wp_addr

val api_r_eq_shift : wp_addr -> wp_addr -> bool

val api_valid_rd : Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool

val api_valid_rw : Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool

val api_valid_obj : Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool

val api_valid_obj_upstream : Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool

val api_r_invalid : Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool

val api_r_separated :
  wp_addr -> Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool

val api_r_included :
  wp_addr -> Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool

val api_memaddr_range :
  wp_addr -> Zarith_shim.z -> range_bound -> range_bound -> addr_range

val api_memaddr_range_upstream :
  wp_addr -> Zarith_shim.z -> range_bound -> range_bound -> addr_range

val api_range_included : addr_range -> addr_range -> bool

val api_memvar_included_delta_upstream : addr_range -> addr_range -> bool

val api_addr_of_int_trunc : Zarith_shim.z -> Zarith_shim.z -> wp_addr

val api_int_of_addr_trunc : Zarith_shim.z -> wp_addr -> Zarith_shim.z

val api_int_of_addr_upstream : Zarith_shim.z -> Zarith_shim.z

val api_chunk_rank : chunk_kind -> Zarith_shim.z

val api_chunk_rank_upstream : chunk_kind -> Zarith_shim.z

val api_memloader_2d_get :
  typed_mem -> wp_addr -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val api_memloader_2d_get_rev_upstream :
  typed_mem -> wp_addr -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val api_memloader_oob_get_upstream :
  typed_mem -> wp_addr -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z

val api_layout_fits : field_layout list -> field_layout list -> bool

val api_layout_fits_upstream : field_layout list -> field_layout list -> bool

val api_layout_fits_typed :
  Zarith_shim.z -> Zarith_shim.z -> typed_field list -> typed_field list ->
  bool

val api_layout_fits_typed_upstream :
  Zarith_shim.z -> Zarith_shim.z -> typed_field list -> typed_field list ->
  bool

val api_cstring_char_val : bool -> Zarith_shim.z -> Zarith_shim.z

val api_cstring_char_val_upstream : Zarith_shim.z -> Zarith_shim.z

val api_refusage_param : var_usage -> var_usage

val api_refusage_param_upstream : var_usage -> var_usage

val api_memvar_range_check_2d :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val api_memvar_range_check_2d_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val api_memvar_loc_lt : bool -> Zarith_shim.z -> Zarith_shim.z -> cmp_res

val api_memvar_loc_lt_upstream :
  bool -> Zarith_shim.z -> Zarith_shim.z -> cmp_res

val api_memvar_loc_eq_nullable :
  bool -> bool -> bool -> bool -> bool -> cmp_res

val api_memvar_loc_eq_nullable_upstream :
  bool -> bool -> bool -> bool -> bool -> cmp_res

val api_memvar_cref_init : bool -> bool

val api_memvar_cref_init_upstream : bool -> bool

val api_memvar_valid_base : bool -> bool -> bool -> bool

val api_memvar_valid_base_upstream : bool -> bool -> bool -> bool -> bool

val api_typed_cast_sound : chunk_kind -> chunk_kind -> bool

val api_typed_cast_unsafe_upstream :
  chunk_kind -> chunk_kind -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_byte_heap_u32_to_s32 : Zarith_shim.z -> Zarith_shim.z
