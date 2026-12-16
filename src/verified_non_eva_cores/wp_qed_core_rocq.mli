
val negb : bool -> bool

val compOpp : int -> int

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)

module Pos :
 sig
  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Coq_Pos :
 sig
 end

module Z :
 sig
 end

module Coq_Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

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

val qed_eq_acst_aset : qarr -> qint -> qint -> qint -> qbool

val qed_subst_int_gen : bool -> Zarith_shim.z -> qint -> qint -> qint

val qed_subst_arr_gen : bool -> Zarith_shim.z -> qint -> qarr -> qarr

val qed_subst_bool_gen : bool -> Zarith_shim.z -> qint -> qbool -> qbool

val qed_subst_arr : Zarith_shim.z -> qint -> qarr -> qarr

val cmath_pow_simp_opt :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

type sign_val = { sv_neg : bool; sv_zero : bool; sv_pos : bool }

val sign_gt_zero : sign_val -> bool

val sign_ge_zero : sign_val -> bool

val sign_lt_zero : sign_val -> bool

val smp_cmp_with_lsl :
  sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option

val smp_bitk_lsr : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val smp_bitk_lsl :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option option

val smp_bitk_power2 : Zarith_shim.z -> Zarith_shim.z -> bool option

val smp_eq_with_lsl_cst :
  sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option

val shift_cap : Zarith_shim.z

val smp_shift_lsl_safe :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val smp_shift_lsr_safe :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

type spec_float =
| S754_zero of bool
| S754_infinity of bool
| S754_nan
| S754_finite of bool * Zarith_shim.z * Zarith_shim.z

val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val sFcompare : spec_float -> spec_float -> int option

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

val b2SF : Zarith_shim.z -> Zarith_shim.z -> binary_float -> spec_float

val bsign : Zarith_shim.z -> Zarith_shim.z -> binary_float -> bool

val is_finite : Zarith_shim.z -> Zarith_shim.z -> binary_float -> bool

val bcompare :
  Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float -> int option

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

type f32 = binary_float

val f32_qnan_payload : Zarith_shim.z

val f32_canonical_nan : binary_float0

val f32_of_bits : Zarith_shim.z -> f32

val bits_of_f32 : f32 -> Zarith_shim.z

val f32_zero : bool -> f32

val f32_pos_zero : f32

val b32_compare : f32 -> f32 -> int option

val f32_sign : f32 -> bool

val f32_is_finite : f32 -> bool

val f32_is_zero : f32 -> bool

val f32_is_neg_zero : f32 -> bool

val cfloat_round_of_real_f32 : f32 -> f32 option

val cfloat_f32_to_bool : f32 -> bool

type wp_addr = { a_base : Zarith_shim.z; a_offset : Zarith_shim.z }

type alloc_table = Zarith_shim.z -> Zarith_shim.z

val valid_obj : alloc_table -> wp_addr -> Zarith_shim.z -> bool

val ptr_modulus : Zarith_shim.z -> Zarith_shim.z

val addr_of_int_trunc : Zarith_shim.z -> Zarith_shim.z -> wp_addr

val int_of_addr_trunc : Zarith_shim.z -> wp_addr -> Zarith_shim.z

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

type field_layout = { fl_byte_off : Zarith_shim.z; fl_size : Zarith_shim.z;
                      fl_chunk : chunk_kind }

val field_layout_eqb : field_layout -> field_layout -> bool

type typed_field = { tf_layout : field_layout; tf_ptee : chunk_kind option }

val option_chunk_eqb : chunk_kind option -> chunk_kind option -> bool

val typed_fields_fit : typed_field list -> typed_field list -> bool

val layout_fits_typed :
  Zarith_shim.z -> Zarith_shim.z -> typed_field list -> typed_field list ->
  bool

val memvar_range_check_2d :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

type cmp_res =
| CmpTrue
| CmpFalse
| CmpUnknown

val memvar_loc_lt : bool -> Zarith_shim.z -> Zarith_shim.z -> cmp_res

val memvar_cref_initialized : bool -> bool

val memvar_valid_base : bool -> bool -> bool -> bool

val typed_cast_sound : chunk_kind -> chunk_kind -> bool

val api_qed_consequence : qbool -> qbool -> qbool

val api_qed_eq_acst_aset : qarr -> qint -> qint -> qint -> qbool

val api_qed_subst_arr : Zarith_shim.z -> qint -> qarr -> qarr

val api_cmath_pow_simp :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_smp_cmp_with_lsl :
  sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option

val api_smp_bitk_lsr : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_smp_bitk_lsl :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option option

val api_smp_bitk_power2 : Zarith_shim.z -> Zarith_shim.z -> bool option

val api_smp_eq_with_lsl_cst :
  sign_val -> Zarith_shim.z -> Zarith_shim.z -> bool option

val api_smp_shift_lsl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_smp_shift_lsr : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_f32_is_neg_zero : Zarith_shim.z -> bool

val api_f32_round_of_real : Zarith_shim.z -> Zarith_shim.z option

val api_f32_to_bool : Zarith_shim.z -> bool

val api_valid_obj : Zarith_shim.z -> wp_addr -> Zarith_shim.z -> bool

val api_addr_of_int_trunc : Zarith_shim.z -> Zarith_shim.z -> wp_addr

val api_int_of_addr_trunc : Zarith_shim.z -> wp_addr -> Zarith_shim.z

val api_chunk_rank : chunk_kind -> Zarith_shim.z

val api_layout_fits_typed :
  Zarith_shim.z -> Zarith_shim.z -> typed_field list -> typed_field list ->
  bool

val api_memvar_range_check_2d :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val api_memvar_loc_lt : bool -> Zarith_shim.z -> Zarith_shim.z -> cmp_res

val api_memvar_cref_init : bool -> bool

val api_memvar_valid_base : bool -> bool -> bool -> bool

val api_typed_cast_sound : chunk_kind -> chunk_kind -> bool
