
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Nat :
 sig
  val leb : int -> int -> bool

  val divmod : int -> int -> int -> int -> int * int
 end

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

  val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

  val to_nat : Zarith_shim.z -> int

  val of_succ_nat : int -> Zarith_shim.z
 end

module Coq_Pos :
 sig
  type mask = Pos.mask =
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

  val size_nat : Zarith_shim.z -> int

  val gcdn : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val shiftl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
 end

module N :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val coq_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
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

val firstn : int -> 'a1 list -> 'a1 list

val skipn : int -> 'a1 list -> 'a1 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

type relation =
| Lt
| Le
| Gt
| Ge
| Eq
| Ne

type truth =
| True
| False
| Unknown

val ediv_eucl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val erem_eucl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val z_cast : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val opt_map2 : ('a1 -> 'a2 -> 'a3) -> 'a1 option -> 'a2 option -> 'a3 option

val min_le_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val max_ge_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val min_is_lower : Zarith_shim.z option -> Zarith_shim.z option -> bool

val max_is_greater : Zarith_shim.z option -> Zarith_shim.z option -> bool

val min_min :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val max_max :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val bound_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val itv_eqb : itv -> itv -> bool

val round_up_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_down_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val top : itv

val inject_singleton : Zarith_shim.z -> itv

val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val make_or_bottom :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> itv or_bottom

val make :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> itv or_bottom

val mem : Zarith_shim.z -> itv -> bool

val rem_is_included :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val is_included : itv -> itv -> bool

type fprec =
| Single
| Double

val prec_of : fprec -> Zarith_shim.z

val emax_of : fprec -> Zarith_shim.z

type flt = float

type relation0 =
| Lt0
| Le0
| Gt0
| Ge0
| Eq0
| Ne0

val flt_pos_zero : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg_zero : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_pos_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_min_fin : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ltb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_eqb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val flt_next_ieee : Zarith_shim.z -> Zarith_shim.z -> flt -> flt

val flt_prev_ieee : Zarith_shim.z -> Zarith_shim.z -> flt -> flt



type fval =
| FNaN
| FItv of flt * flt * bool

type 'a or_bottom0 =
| Bottom0
| Value0 of 'a

type truth0 =
| True0
| False0
| Unknown0

val singleton : Zarith_shim.z -> Zarith_shim.z -> flt -> fval

val inject :
  Zarith_shim.z -> Zarith_shim.z -> bool -> flt -> flt -> fval or_bottom0

val top0 : Zarith_shim.z -> Zarith_shim.z -> fval

val top_finite : Zarith_shim.z -> Zarith_shim.z -> fval

val add_nan : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val add_pos_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val add_neg_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val contains_pos_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_neg_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_a_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_non_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_pos_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_neg_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_nan : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val fb32_sign_bit : Zarith_shim.z

val fb32_max_int : Zarith_shim.z

val fb32_pos_inf_bits : Zarith_shim.z

val fb32_neg_inf_sbits : Zarith_shim.z

val fb32_mod_bits : Zarith_shim.z

val fb64_sign_bit : Zarith_shim.z

val fb64_max_int : Zarith_shim.z

val fb64_pos_inf_bits : Zarith_shim.z

val fb64_neg_inf_sbits : Zarith_shim.z

val fb64_mod_bits : Zarith_shim.z

val fb_sbits32 : Zarith_shim.z -> Zarith_shim.z

val fb_sbits64 : Zarith_shim.z -> Zarith_shim.z

val fb_flt32_to_sbits : flt -> Zarith_shim.z

val fb_flt64_to_sbits : flt -> Zarith_shim.z

val fb_split_by_sign :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> (flt * flt)
  option * (flt * flt) option

val fb_prepend_opt : 'a1 option -> 'a1 list -> 'a1 list

val fb32_nan_ranges : (Zarith_shim.z * Zarith_shim.z) list

val fb64_nan_ranges : (Zarith_shim.z * Zarith_shim.z) list

val bits_of_float32_list : fval -> (Zarith_shim.z * Zarith_shim.z) list

val bits_of_float64_list : fval -> (Zarith_shim.z * Zarith_shim.z) list

type base_validity =
| VInvalid
| VEmpty
| VKnown of Zarith_shim.z * Zarith_shim.z
| VUnknown of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| VVariable of bool * Zarith_shim.z * Zarith_shim.z

val is_weak_validity : base_validity -> bool

type 'a cval_or_bottom =
| CVBot
| CVVal of 'a

type crel =
| CLt
| CLe
| CGt
| CGe
| CEq
| CNe

val crel_to_ival : crel -> relation

val crel_to_fval : crel -> relation0

val eval_crel_bool : crel -> Zarith_shim.z -> Zarith_shim.z -> bool

type ctruth =
| CTTrue
| CTFalse
| CTUnknown

val ctruth_of_ival : truth -> ctruth

type 'a atruth =
| TTrue
| TFalse
| TUnknown of 'a

type int_set = Zarith_shim.z list

val default_small_cardinal : Zarith_shim.z

type ival =
| ISet of int_set
| IFloat32 of fval
| IFloat64 of fval
| ITop of itv

type base_id = Zarith_shim.z

val base_null : base_id

type base_env = base_id -> base_validity

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type cval =
| CVTop of base_set * origin
| CVMap of (base_id * ival) list

val map_lookup : base_id -> (base_id * ival) list -> ival option

type unop =
| UNeg
| UBNot
| ULNot

type binop =
| BPlusA
| BMinusA
| BMult
| BDiv
| BMod
| BShiftlt
| BShiftrt
| BBAnd
| BBOr
| BBXor
| BLt
| BGt
| BLe
| BGe
| BEq
| BNe
| BPlusPI of Zarith_shim.z
| BMinusPI of Zarith_shim.z
| BMinusPP of Zarith_shim.z

type ikind = { ik_size : Zarith_shim.z; ik_signed : bool }

type ctype =
| CTInt of ikind
| CTFloat of fprec
| CTPtr of Zarith_shim.z

val is_singleton : Zarith_shim.z -> int_set

val is_insert : Zarith_shim.z -> int_set -> int_set

val is_of_list : Zarith_shim.z list -> int_set

val is_mem : Zarith_shim.z -> int_set -> bool

val is_subset_aux : int_set -> int_set -> bool

val is_subset : int_set -> int_set -> bool

val is_union : int_set -> int_set -> int_set

val is_inter : int_set -> int_set -> int_set

val is_filter : (Zarith_shim.z -> bool) -> int_set -> int_set

val is_map : (Zarith_shim.z -> Zarith_shim.z) -> int_set -> int_set

val is_map2 :
  (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> int_set -> int_set ->
  int_set

val is_min : int_set -> Zarith_shim.z option

val is_last : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val is_max : int_set -> Zarith_shim.z option

val is_intersects : int_set -> int_set -> bool

val is_eqb : int_set -> int_set -> bool

val is_cardinal_zero_or_one : int_set -> bool

val is_contains_non_zero : int_set -> bool

val gcd_diffs :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val is_to_itv : int_set -> itv

val gen_arith : int -> Zarith_shim.z -> Zarith_shim.z -> int_set

val is_of_itv_opt : Zarith_shim.z -> itv -> int_set option

val is_promote_or_set : Zarith_shim.z -> int_set -> ival

val euclid_ext_aux :
  Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z)

val euclid_ext :
  Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z)

val join : itv -> itv -> itv

val compute_first_common :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val compute_last_common :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val narrow : itv -> itv -> itv or_bottom

val nearest_le_acc :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> Zarith_shim.z
  option

val nearest_le : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option

val nearest_ge_acc :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> Zarith_shim.z
  option

val nearest_ge : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option

val widen : Zarith_shim.z list -> itv -> itv -> itv

val neg : itv -> itv

val abs : itv -> itv

val add_singleton_int : Zarith_shim.z -> itv -> itv

val add : itv -> itv -> itv

val sub : itv -> itv -> itv

val scale : Zarith_shim.z -> itv -> itv

type ext_value =
| Ninf
| Pinf
| Val of Zarith_shim.z

val inject_min : Zarith_shim.z option -> ext_value

val inject_max : Zarith_shim.z option -> ext_value

val ext_mul : ext_value -> ext_value -> ext_value

val ext_min : ext_value -> ext_value -> ext_value

val ext_max : ext_value -> ext_value -> ext_value

val ext_proj : ext_value -> Zarith_shim.z option

val mul : itv -> itv -> itv

val div_range :
  (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> itv -> Zarith_shim.z ->
  Zarith_shim.z -> itv

val bottom_join : itv or_bottom -> itv or_bottom -> itv or_bottom

val div_generic :
  (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> itv -> itv -> itv
  or_bottom

val div : itv -> itv -> itv or_bottom

val ediv : itv -> itv -> itv or_bottom

val c_rem : itv -> itv -> itv or_bottom

val complement_under : Zarith_shim.z -> Zarith_shim.z -> itv -> itv or_bottom

val cast : Zarith_shim.z -> bool -> itv -> itv

val shift_cap : Zarith_shim.z

val bit_mask : Zarith_shim.z -> Zarith_shim.z

val pow2_factor_aux : Zarith_shim.z -> Zarith_shim.z

val pow2_factor : Zarith_shim.z -> Zarith_shim.z

val bitwise_signed_not : itv -> itv

val bitwise_unsigned_not : Zarith_shim.z -> itv -> itv

val is_singleton_val : itv -> Zarith_shim.z option

val refine_with_mod : itv -> Zarith_shim.z -> Zarith_shim.z -> itv

val opt_min_upper :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val bitwise_and_quad : itv -> itv -> itv

val quad_app :
  (itv -> itv -> itv) -> itv or_bottom -> itv or_bottom -> itv or_bottom

val eval_quads : (itv -> itv -> itv) -> itv -> itv -> itv

val bitwise_and : itv -> itv -> itv

val bitwise_or : itv -> itv -> itv

val bitwise_xor_quad : itv -> itv -> itv

val bitwise_xor : itv -> itv -> itv

val is_zero_singleton : itv -> bool

val shift_left : itv -> itv -> itv or_bottom

val shift_right_exact : itv -> Zarith_shim.z -> itv

val shift_right : itv -> itv -> itv or_bottom

val extract_bits : Zarith_shim.z -> Zarith_shim.z -> itv -> itv

val inv_truth : truth -> truth

val forward_le : itv -> itv -> truth

val forward_lt : itv -> itv -> truth

val forward_eq : itv -> itv -> truth

val forward_comp : relation -> itv -> itv -> truth

val diff_if_one : itv -> itv -> itv or_bottom

val backward_comp_left : relation -> itv -> itv -> itv or_bottom

val infty_lt0 : Zarith_shim.z option -> bool

val infty_div :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val infty_neg : Zarith_shim.z option -> Zarith_shim.z option

val backward_mult_pos_left :
  Zarith_shim.z -> Zarith_shim.z option -> itv -> itv

val backward_mult_neg_left :
  Zarith_shim.z option -> Zarith_shim.z -> itv -> itv

val backward_mult_int_left : itv -> itv -> itv option or_bottom

val is_included0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool

val join0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val narrow0 :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom0

val nearest_le_flt_acc :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt option -> flt list -> flt
  option

val nearest_le_flt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt list -> flt option

val nearest_ge_flt_acc :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt option -> flt list -> flt
  option

val nearest_ge_flt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt list -> flt option

val widen_down_bound :
  Zarith_shim.z -> Zarith_shim.z -> flt list -> flt -> flt

val widen_up_bound : Zarith_shim.z -> Zarith_shim.z -> flt list -> flt -> flt

val widen0 :
  Zarith_shim.z -> Zarith_shim.z -> flt list -> fval -> fval -> fval

val forward_cast_gen :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval ->
  fval

val forward_cast_s2d : fval -> fval

val forward_cast_d2s : fval -> fval

val backward_cast_narrow_gen :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval ->
  fval or_bottom0

val backward_cast_s2d : fval -> fval or_bottom0

val backward_cast_widen_gen :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval ->
  fval or_bottom0

val backward_cast_d2s : fval -> fval or_bottom0

val cast_int_to_float :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z
  option -> fval

val min_int : bool -> Zarith_shim.z -> Zarith_shim.z

val max_int : bool -> Zarith_shim.z -> Zarith_shim.z

type trunc_bound =
| TB_Underflow
| TB_InRange of Zarith_shim.z
| TB_Overflow

val classify_trunc_bound :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> flt ->
  trunc_bound

val cast_float_to_int :
  Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z -> fval ->
  (Zarith_shim.z * Zarith_shim.z) or_bottom0

val iv_to_itv_opt : ival -> itv option

val iv_of_itv : Zarith_shim.z -> itv -> ival

val iv_of_itv_or_bottom : Zarith_shim.z -> itv or_bottom -> ival

val iv_bottom : ival

val iv_zero : ival

val iv_one : ival

val iv_top : ival

val iv_inject_singleton : Zarith_shim.z -> Zarith_shim.z -> ival

val iv_inject_set : Zarith_shim.z -> Zarith_shim.z list -> ival

val iv_inject_range :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option -> ival

val iv_inject_interval :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option ->
  Zarith_shim.z -> Zarith_shim.z -> ival

val iv_inject_float32 : fval -> ival

val iv_inject_float64 : fval -> ival

val iv_is_bottom : ival -> bool

val iv_is_zero : ival -> bool

val iv_is_int : ival -> bool

val iv_is_float : ival -> bool

val iv_contains_zero : ival -> bool

val iv_contains_non_zero : ival -> bool

val iv_cardinal_zero_or_one : ival -> bool

val iv_project_small_set : ival -> int_set option

val fval_is_pos_zero_only : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val iv_is_included : ival -> ival -> bool

val iv_join : Zarith_shim.z -> ival -> ival -> ival option

val iv_narrow : Zarith_shim.z -> ival -> ival -> ival

val iv_widen :
  Zarith_shim.z -> Zarith_shim.z list -> ival -> ival -> ival option

val iv_binop_int :
  Zarith_shim.z -> (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> (itv
  -> itv -> itv) -> ival -> ival -> ival

val iv_add_int : Zarith_shim.z -> ival -> ival -> ival

val iv_sub_int : Zarith_shim.z -> ival -> ival -> ival

val iv_mul : Zarith_shim.z -> ival -> ival -> ival

val iv_div : Zarith_shim.z -> ival -> ival -> ival

val iv_c_rem : Zarith_shim.z -> ival -> ival -> ival

val iv_cast_int_to_int :
  Zarith_shim.z -> Zarith_shim.z -> bool -> ival -> ival

val iv_bitwise_and : Zarith_shim.z -> ival -> ival -> ival

val iv_bitwise_or : Zarith_shim.z -> ival -> ival -> ival

val iv_bitwise_xor : Zarith_shim.z -> ival -> ival -> ival

val iv_bitwise_not : Zarith_shim.z -> Zarith_shim.z -> bool -> ival -> ival

val iv_shift_left : Zarith_shim.z -> ival -> ival -> ival

val iv_shift_right : Zarith_shim.z -> ival -> ival -> ival

val iv_forward_comp_int : crel -> ival -> ival -> ctruth

val iv_backward_comp_int_left : Zarith_shim.z -> crel -> ival -> ival -> ival

val iv_backward_mult_int_left :
  Zarith_shim.z -> ival -> ival -> ival option cval_or_bottom

val f32_sign_bit : Zarith_shim.z

val f32_pos_inf_bits : Zarith_shim.z

val f32_neg_inf_bits : Zarith_shim.z

val f32_mod_bits : Zarith_shim.z

val f64_sign_bit : Zarith_shim.z

val f64_pos_inf_bits : Zarith_shim.z

val f64_neg_inf_bits : Zarith_shim.z

val f64_mod_bits : Zarith_shim.z

val opt_fval_join :
  Zarith_shim.z -> Zarith_shim.z -> fval option -> fval option -> fval option

val reinterpret_range_f32 : Zarith_shim.z -> Zarith_shim.z -> fval option

val reinterpret_range_f64 : Zarith_shim.z -> Zarith_shim.z -> fval option

val join_fval_list :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z -> flt) -> Zarith_shim.z
  list -> fval option

val iv_reinterpret_as_float : fprec -> ival -> ival

val opt_range_join :
  (Zarith_shim.z * Zarith_shim.z) option -> (Zarith_shim.z * Zarith_shim.z)
  option -> (Zarith_shim.z * Zarith_shim.z) option

val f32_bits_range : fval -> Zarith_shim.z * Zarith_shim.z

val f64_bits_range : fval -> Zarith_shim.z * Zarith_shim.z

val iv_reinterpret_as_int :
  Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival

val iv_cast_float_to_int :
  Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival

val iv_cast_int_to_float : fprec -> ival -> ival

val trunc_preimage_lo :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> flt

val trunc_preimage_hi :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> flt

val trunc_preimage_fval :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z
  option -> fval option

val iv_cast_float_to_int_inverse : fprec -> ival -> ival option

val int_of_flt_preimage_lo :
  Zarith_shim.z -> Zarith_shim.z -> flt -> Zarith_shim.z option

val int_of_flt_preimage_hi :
  Zarith_shim.z -> Zarith_shim.z -> flt -> Zarith_shim.z option

val int_of_fval_preimage :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval -> ival option

val iv_cast_int_to_float_inverse :
  Zarith_shim.z -> fprec -> ival -> ival option

val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool

val sorted_remove : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_union :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_inter :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_subset_b : Zarith_shim.z list -> Zarith_shim.z list -> bool

val bs_singleton : base_id -> base_set

val bs_mem_b : base_id -> base_set -> bool

val bs_subset_b : base_set -> base_set -> bool

val bs_union : base_set -> base_set -> base_set

val bs_inter : base_set -> base_set -> base_set

val bs_filter : (base_id -> bool) -> base_set -> base_set

val bs_remove : base_id -> base_set -> base_set

val cv_map_insert :
  base_id -> ival -> (base_id * ival) list -> (base_id * ival) list

val cv_map_remove : base_id -> (base_id * ival) list -> (base_id * ival) list

val cv_map_filter :
  (base_id -> bool) -> (base_id * ival) list -> (base_id * ival) list

val cv_map_bases_list : (base_id * ival) list -> base_id list

val cv_map_bases : (base_id * ival) list -> base_set

val ival_is_bottom_b : ival -> bool

val ival_is_int_only_b : ival -> bool

val ival_is_zero_b : ival -> bool

val ival_contains_zero_b : ival -> bool

val ival_contains_non_zero_b : ival -> bool

val ival_cardinal_zero_or_one_b : ival -> bool

val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val int_set_to_itv : int_set -> itv

val ival_to_itv_over : ival -> itv

val cv_bottom : cval

val cv_top : cval

val cv_top_int : cval

val cv_singleton_zero : cval

val cv_inject_int : Zarith_shim.z -> cval

val cv_inject_ival : ival -> cval

val cv_inject_float32 : fval -> cval

val cv_inject_float64 : fval -> cval

val cv_inject_ptr : base_id -> ival -> cval

val cv_is_bottom : cval -> bool

val cv_is_arithmetic : cval -> bool

val cv_is_isotropic : cval -> bool

val cv_contains_zero : cval -> bool

val cv_contains_non_zero : cval -> bool

val cv_cardinal_zero_or_one : cval -> bool

val cv_may_reach : base_id -> cval -> bool

val cv_topify_with_origin : origin -> cval -> cval

val cv_filter_base : (base_id -> bool) -> cval -> cval

val cv_remove_escaping_locals : (base_id -> bool) -> cval -> cval

val cv_replace_base : base_id -> base_id -> cval -> cval

val iv_is_included0 : ival -> ival -> bool

val iv_join0 : Zarith_shim.z -> ival -> ival -> ival option

val iv_narrow0 : ival -> ival -> ival

val iv_widen0 :
  Zarith_shim.z -> Zarith_shim.z list -> ival -> ival -> ival option

val cv_map_is_included :
  (base_id * ival) list -> (base_id * ival) list -> bool

val cv_map_merge_opt :
  (ival -> ival -> ival option) -> (base_id * ival) list -> (base_id * ival)
  list -> (base_id * ival) list option

val cv_map_narrow :
  (base_id * ival) list -> (base_id * ival) list -> (base_id * ival) list

val cv_is_included : cval -> cval -> bool

val cv_join : Zarith_shim.z -> cval -> cval -> cval

val cv_narrow : cval -> cval -> cval

val cv_widen : Zarith_shim.z -> Zarith_shim.z list -> cval -> cval -> cval

val cv_is_zero : cval -> bool

val cv_anisotropic_cast : Zarith_shim.z -> cval -> cval

val cv_extract_bits :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> cval -> cval

val cv_shift_bits : Zarith_shim.z -> cval -> cval

val cv_merge_neutral_element : cval

val cv_merge_distinct_bits : bool -> cval -> cval -> cval

val flt_ieee_ltb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ieee_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ieee_eqb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_is_a_zero : Zarith_shim.z -> Zarith_shim.z -> flt -> bool

val inv_truth0 : truth0 -> truth0

val opposite_rel : relation0 -> relation0

val ob_join :
  Zarith_shim.z -> Zarith_shim.z -> fval or_bottom0 -> fval or_bottom0 -> fval
  or_bottom0

val bwd_neg_fval : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val forward_eq0 :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth0

val forward_le0 :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth0

val forward_lt0 :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth0

val forward_comp0 :
  Zarith_shim.z -> Zarith_shim.z -> relation0 -> fval -> fval -> truth0

val backward_le_aux :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0

val backward_le :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0

val backward_lt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0

val backward_ge_aux :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0

val backward_ge :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0

val backward_gt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0

val backward_comp_left_true_finite :
  Zarith_shim.z -> Zarith_shim.z -> relation0 -> flt -> flt -> flt -> flt ->
  fval or_bottom0

val backward_comp_no_nan :
  Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval
  or_bottom0) -> fval -> fval -> fval or_bottom0

val backward_comp_with_nan :
  Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval
  or_bottom0) -> fval -> fval -> fval or_bottom0

val backward_comp_left_true :
  Zarith_shim.z -> Zarith_shim.z -> relation0 -> fval -> fval -> fval
  or_bottom0

val backward_comp_left_false :
  Zarith_shim.z -> Zarith_shim.z -> relation0 -> fval -> fval -> fval
  or_bottom0

val contains_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val backward_add_one :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom0

val backward_add :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval -> (fval * fval)
  or_bottom0

val backward_sub :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval -> (fval * fval)
  or_bottom0

val cv_topify_pair : cval -> cval -> cval

val cv_map_all_int_only : (base_id * ival) list -> bool

val cv_map_values :
  (base_id -> ival -> ival) -> (base_id * ival) list -> (base_id * ival) list

val cv_lift_binop_itv : (itv -> itv -> itv) -> cval -> cval -> cval

val cv_lift_binop_itv_opt :
  (itv -> itv -> itv or_bottom) -> cval -> cval -> cval

val cv_lift_unop_itv : (itv -> itv) -> cval -> cval

val cv_add_untyped : Zarith_shim.z -> cval -> cval -> cval

val cv_sub_untyped_pointwise : Zarith_shim.z -> cval -> cval -> cval

val cv_cast_int_to_int : Zarith_shim.z -> bool -> cval -> cval

val cv_mul : cval -> cval -> cval

val cv_div : cval -> cval -> cval

val cv_c_rem : cval -> cval -> cval

val cv_shift_left : cval -> cval -> cval

val cv_shift_right : cval -> cval -> cval

val cv_bitwise_and : cval -> cval -> cval

val cv_bitwise_or : cval -> cval -> cval

val cv_bitwise_xor : cval -> cval -> cval

val cv_bitwise_not : cval -> cval

val cv_forward_comp_int : crel -> cval -> cval -> ctruth

val cv_backward_comp_int_left : crel -> cval -> cval -> cval

val cv_backward_comp_float32_left_true : crel -> cval -> cval -> cval

val cv_backward_comp_float32_left_false : crel -> cval -> cval -> cval

val cv_backward_comp_float64_left_true : crel -> cval -> cval -> cval

val cv_backward_comp_float64_left_false : crel -> cval -> cval -> cval

val cv_backward_mult_int_left : cval -> cval -> cval option cval_or_bottom

val join_opt :
  Zarith_shim.z -> Zarith_shim.z -> fval option -> fval option -> fval option

val neg0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val add0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val sub0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val split_sign_bounds :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> (flt * flt)
  option * (flt * flt) option

val combine_quadrants :
  Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval) -> fval
  -> fval -> fval

val mul_pp :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> fval

val mul0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val div_pp :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> fval

val div0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val crel_swap : crel -> crel

val crel_neg : crel -> crel

val is_equality_rel : crel -> bool

val binop_to_crel : binop -> crel option

val ik_bounds_itv : ikind -> itv

val ik_bounds_cval : ikind -> cval

val no_overflow_int : ikind -> cval -> bool

val cv_extract_f32 : cval -> fval option

val cv_extract_f64 : cval -> fval option

val cv_of_ctruth : Zarith_shim.z -> ctruth -> cval

val cv_non_bottom_opt : cval -> cval option

val ival_remove_zero : ival -> ival

val assume_non_zero : Zarith_shim.z -> cval -> cval atruth

val range_cval : Zarith_shim.z -> Zarith_shim.z -> cval

val assume_bounded :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> cval -> cval atruth

val assume_not_nan : fprec -> cval -> cval atruth

val assume_pointer : Zarith_shim.z -> cval -> cval atruth

val align_itv : Zarith_shim.z -> itv

val cv_map_narrow_ival :
  ival -> (base_id * ival) list -> (base_id * ival) list

val assume_aligned : Zarith_shim.z -> Zarith_shim.z -> cval -> cval atruth

val valid_ptr_or_one_past_bounds :
  base_validity -> (Zarith_shim.z * Zarith_shim.z) option

val ptr_valid_ival : base_validity -> ival option

val assume_comparable :
  base_env -> Zarith_shim.z -> crel -> cval -> cval -> (cval * cval) atruth

val rewrap_integer : Zarith_shim.z -> ikind -> cval -> cval

val forward_unop : Zarith_shim.z -> unop -> ctype -> cval -> cval

val forward_binop_int :
  Zarith_shim.z -> binop -> ikind -> cval -> cval -> cval

val cv_of_fval_truth : truth0 -> cval

val forward_binop_float : fprec -> binop -> cval -> cval -> cval

val forward_cast : Zarith_shim.z -> ctype -> ctype -> cval -> cval

val reinterpret : Zarith_shim.z -> ctype -> cval -> cval

val backward_unop :
  Zarith_shim.z -> unop -> ctype -> cval -> cval -> cval option

val cv_pair_non_bottom_opt : cval -> cval -> (cval * cval) option

val backward_binop :
  Zarith_shim.z -> binop -> ctype -> cval -> cval -> cval -> (cval * cval)
  option

val backward_cast :
  Zarith_shim.z -> ctype -> ctype -> cval -> cval -> cval option

val sc_default : Zarith_shim.z

val api_iv_bottom : ival

val api_iv_zero : ival

val api_iv_one : ival

val api_iv_top : ival

val api_iv_inject_singleton : Zarith_shim.z -> ival

val api_iv_inject_set : Zarith_shim.z list -> ival

val api_iv_inject_range : Zarith_shim.z option -> Zarith_shim.z option -> ival

val api_iv_inject_interval :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> ival

val api_iv_inject_float32 : fval -> ival

val api_iv_inject_float64 : fval -> ival

val api_iv_is_bottom : ival -> bool

val api_iv_is_zero : ival -> bool

val api_iv_is_int : ival -> bool

val api_iv_is_float : ival -> bool

val api_iv_contains_zero : ival -> bool

val api_iv_contains_non_zero : ival -> bool

val api_iv_cardinal_zero_or_one : ival -> bool

val api_iv_project_small_set : ival -> int_set option

val api_iv_is_included : ival -> ival -> bool

val api_iv_join : ival -> ival -> ival option

val api_iv_narrow : ival -> ival -> ival

val api_iv_widen : Zarith_shim.z list -> ival -> ival -> ival option

val api_iv_add_int : ival -> ival -> ival

val api_iv_sub_int : ival -> ival -> ival

val api_iv_mul : ival -> ival -> ival

val api_iv_div : ival -> ival -> ival

val api_iv_c_rem : ival -> ival -> ival

val api_iv_cast_int_to_int : Zarith_shim.z -> bool -> ival -> ival

val api_iv_bitwise_and : ival -> ival -> ival

val api_iv_bitwise_or : ival -> ival -> ival

val api_iv_bitwise_xor : ival -> ival -> ival

val api_iv_bitwise_not : Zarith_shim.z -> bool -> ival -> ival

val api_iv_shift_left : ival -> ival -> ival

val api_iv_shift_right : ival -> ival -> ival

val api_iv_forward_comp_int : crel -> ival -> ival -> ctruth

val api_iv_backward_comp_int_left : crel -> ival -> ival -> ival

val api_iv_backward_mult_int_left : ival -> ival -> ival option cval_or_bottom

val api_iv_reinterpret_as_float : fprec -> ival -> ival

val api_iv_reinterpret_as_int : bool -> Zarith_shim.z -> ival -> ival

val api_iv_cast_float_to_int : bool -> Zarith_shim.z -> ival -> ival

val api_iv_cast_int_to_float : fprec -> ival -> ival

val api_iv_cast_float_to_int_inverse : fprec -> ival -> ival option

val api_iv_cast_int_to_float_inverse : fprec -> ival -> ival option

val api_cv_bottom : cval

val api_cv_top : cval

val api_cv_top_int : cval

val api_cv_singleton_zero : cval

val api_cv_inject_int : Zarith_shim.z -> cval

val api_cv_inject_ival : ival -> cval

val api_cv_inject_float32 : fval -> cval

val api_cv_inject_float64 : fval -> cval

val api_cv_inject_ptr : base_id -> ival -> cval

val api_cv_is_bottom : cval -> bool

val api_cv_is_arithmetic : cval -> bool

val api_cv_is_isotropic : cval -> bool

val api_cv_contains_zero : cval -> bool

val api_cv_contains_non_zero : cval -> bool

val api_cv_cardinal_zero_or_one : cval -> bool

val api_cv_may_reach : base_id -> cval -> bool

val api_cv_topify_with_origin : origin -> cval -> cval

val api_cv_filter_base : (base_id -> bool) -> cval -> cval

val api_cv_remove_escaping_locals : (base_id -> bool) -> cval -> cval

val api_cv_replace_base : base_id -> base_id -> cval -> cval

val api_cv_is_included : cval -> cval -> bool

val api_cv_join : cval -> cval -> cval

val api_cv_narrow : cval -> cval -> cval

val api_cv_widen : Zarith_shim.z list -> cval -> cval -> cval

val api_cv_anisotropic_cast : Zarith_shim.z -> cval -> cval

val api_cv_extract_bits :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> cval -> cval

val api_cv_shift_bits : Zarith_shim.z -> cval -> cval

val api_cv_merge_neutral_element : cval

val api_cv_merge_distinct_bits : bool -> cval -> cval -> cval

val api_cv_add_untyped : Zarith_shim.z -> cval -> cval -> cval

val api_cv_sub_untyped_pointwise : Zarith_shim.z -> cval -> cval -> cval

val api_cv_cast_int_to_int : Zarith_shim.z -> bool -> cval -> cval

val api_cv_mul : cval -> cval -> cval

val api_cv_div : cval -> cval -> cval

val api_cv_c_rem : cval -> cval -> cval

val api_cv_shift_left : cval -> cval -> cval

val api_cv_shift_right : cval -> cval -> cval

val api_cv_bitwise_and : cval -> cval -> cval

val api_cv_bitwise_or : cval -> cval -> cval

val api_cv_bitwise_xor : cval -> cval -> cval

val api_cv_bitwise_not : cval -> cval

val api_cv_forward_comp_int : crel -> cval -> cval -> ctruth

val api_cv_backward_comp_int_left : crel -> cval -> cval -> cval

val api_cv_backward_comp_float32_left_true : crel -> cval -> cval -> cval

val api_cv_backward_comp_float32_left_false : crel -> cval -> cval -> cval

val api_cv_backward_comp_float64_left_true : crel -> cval -> cval -> cval

val api_cv_backward_comp_float64_left_false : crel -> cval -> cval -> cval

val api_cv_backward_mult_int_left : cval -> cval -> cval option cval_or_bottom

val api_assume_non_zero : cval -> cval atruth

val api_assume_bounded : Zarith_shim.z -> Zarith_shim.z -> cval -> cval atruth

val api_assume_not_nan : fprec -> cval -> cval atruth

val api_assume_pointer : cval -> cval atruth

val api_assume_aligned : Zarith_shim.z -> cval -> cval atruth

val api_assume_comparable :
  base_env -> crel -> cval -> cval -> (cval * cval) atruth

val api_forward_unop : unop -> ctype -> cval -> cval

val api_forward_binop_int : binop -> ikind -> cval -> cval -> cval

val api_forward_binop_float : fprec -> binop -> cval -> cval -> cval

val api_forward_cast : ctype -> ctype -> cval -> cval

val api_rewrap_integer : ikind -> cval -> cval

val api_reinterpret : ctype -> cval -> cval

val api_backward_unop : unop -> ctype -> cval -> cval -> cval option

val api_backward_binop :
  binop -> ctype -> cval -> cval -> cval -> (cval * cval) option

val api_backward_cast : ctype -> ctype -> cval -> cval -> cval option

val cardinal : itv -> Zarith_shim.z option

val cardinal_zero_or_one : itv -> bool

val intersects : itv -> itv -> bool

val no_gap_bound :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z -> bool

val link : itv -> itv -> itv

val add_under : itv -> itv -> itv or_bottom

val all_positives : itv -> bool

val all_negatives : itv -> bool

val div_op : bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val scale_div_exact_cond : bool -> Zarith_shim.z -> itv -> bool

val scale_div : bool -> Zarith_shim.z -> itv -> itv

val scale_div_under : bool -> Zarith_shim.z -> itv -> itv or_bottom

val rem_op : bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val scale_rem : bool -> Zarith_shim.z -> itv -> itv

val subdivide : itv -> (itv * itv) option

val reduce_sign : itv -> bool -> itv or_bottom

val z_testbit : Zarith_shim.z -> Zarith_shim.z -> bool

val reduce_bit : Zarith_shim.z -> itv -> bool -> itv or_bottom

val is_singleton0 : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val subdiv_avg_candidate : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val fval_subdivide :
  Zarith_shim.z -> Zarith_shim.z -> fval -> (fval * fval) option

val is_remove : Zarith_shim.z -> int_set -> int_set

val is_subdivide : int_set -> (int_set * int_set) option

val fval_eqb : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool

val iv_eqb : ival -> ival -> bool

val gcd_with_set : Zarith_shim.z -> Zarith_shim.z -> int_set -> Zarith_shim.z

val join_set_and_itv : int_set -> itv -> itv

val iv_join_v2 : Zarith_shim.z -> ival -> ival -> ival option

val iv_join_int_v2 : Zarith_shim.z -> ival -> ival -> ival

val iv_project_singleton_int : ival -> Zarith_shim.z option

val iv_diff_if_one : Zarith_shim.z -> ival -> ival -> ival

val iv_diff : Zarith_shim.z -> ival -> ival -> ival

val iv_backward_comp_int_left_full :
  Zarith_shim.z -> crel -> ival -> ival -> ival

val size_widen_hints : Zarith_shim.z option -> Zarith_shim.z list

val iv_widen_full :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> ival -> ival
  -> ival option

val iv_cardinal : ival -> Zarith_shim.z option

val iv_intersects : ival -> ival -> bool

val move_max_up : Zarith_shim.z -> Zarith_shim.z -> int_set -> Zarith_shim.z

val move_min_down : Zarith_shim.z -> int_set -> Zarith_shim.z -> Zarith_shim.z

val link_set_and_itv : Zarith_shim.z -> int_set -> itv -> ival

val iv_link : Zarith_shim.z -> ival -> ival -> ival

val iv_add_under : Zarith_shim.z -> ival -> ival -> ival

val iv_add_singleton : Zarith_shim.z -> Zarith_shim.z -> ival -> ival

val iv_neg : Zarith_shim.z -> ival -> ival

val iv_abs : Zarith_shim.z -> ival -> ival

val iv_scale : Zarith_shim.z -> Zarith_shim.z -> ival -> ival

val iv_scale_div : Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival

val iv_scale_div_under :
  Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival

val iv_scale_rem : Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival

val iv_subdivide : Zarith_shim.z -> ival -> (ival * ival) option

val z_extract_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val iv_extract_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> ival -> ival

val iv_create_all_values : Zarith_shim.z -> bool -> Zarith_shim.z -> ival

val iv_all_values : Zarith_shim.z -> Zarith_shim.z -> ival -> bool

val widest_gap_aux :
  Zarith_shim.z -> Zarith_shim.z -> int_set -> (Zarith_shim.z * Zarith_shim.z)
  option -> (Zarith_shim.z * Zarith_shim.z) option

val iv_complement_under :
  Zarith_shim.z -> Zarith_shim.z -> bool -> ival -> ival

val iv_add_int_v2 : Zarith_shim.z -> ival -> ival -> ival

val iv_sub_int_v2 : Zarith_shim.z -> ival -> ival -> ival

val iv_mul_v2 : Zarith_shim.z -> ival -> ival -> ival

val fold_join_z :
  Zarith_shim.z -> (Zarith_shim.z -> ival) -> Zarith_shim.z list -> ival ->
  ival

val iv_div_generic_v2 : Zarith_shim.z -> bool -> ival -> ival -> ival

val iv_div_v2 : Zarith_shim.z -> ival -> ival -> ival

val iv_ediv_v2 : Zarith_shim.z -> ival -> ival -> ival

val iv_c_rem_v2 : Zarith_shim.z -> ival -> ival -> ival

val iv_positive_integers : ival

val iv_negative_integers : ival

val shift_overflow_fallback : ival -> ival

val iv_shift_aux_v2 : Zarith_shim.z -> bool -> ival -> ival -> ival

val iv_shift_left_v2 : Zarith_shim.z -> ival -> ival -> ival

val iv_shift_right_v2 : Zarith_shim.z -> ival -> ival -> ival

type bit_value =
| BOff
| BOn
| BBoth

val bit_eqb : bit_value -> bit_value -> bool

val bit_union : bit_value -> bit_value -> bit_value

val bit_not : bit_value -> bit_value

type bw_op =
| BWAnd
| BWOr
| BWXor

val bw_concrete : bw_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val bw_forward : bw_op -> bit_value -> bit_value -> bit_value

val bw_backward : bw_op -> bit_value -> bool -> bit_value

val z_sign_bits : Zarith_shim.z -> Zarith_shim.z

val iv_min_max : ival -> Zarith_shim.z option * Zarith_shim.z option

val iv_extract_sign : ival -> bit_value

val is_extract_bit_aux : Zarith_shim.z -> int_set -> bit_value -> bit_value

val iv_extract_bit : Zarith_shim.z -> ival -> bit_value

val iv_reduce_sign : Zarith_shim.z -> ival -> bit_value -> ival

val iv_reduce_bit :
  Zarith_shim.z -> Zarith_shim.z -> ival -> bit_value -> ival

val trailing_zeros_fuel : int -> Zarith_shim.z -> int

val z_trailing_zeros : Zarith_shim.z -> int

type low_bit_mask = { lbm_len : int; lbm_bits : Zarith_shim.z;
                      lbm_lead : bit_value }

val lbm_bit : low_bit_mask -> Zarith_shim.z -> bit_value

val iv_low_bit_mask : ival -> low_bit_mask

val compute_modulo_aux :
  bw_op -> low_bit_mask -> low_bit_mask -> Zarith_shim.z -> Zarith_shim.z ->
  int -> Zarith_shim.z * int

val compute_modulo : bw_op -> ival -> ival -> Zarith_shim.z * int

val iv_significant_bits : ival -> Zarith_shim.z option

val bw_result_size : bw_op -> ival -> ival -> Zarith_shim.z option

val compute_bound_loop :
  Zarith_shim.z -> bw_op -> bool -> int -> Zarith_shim.z -> ival -> ival ->
  Zarith_shim.z

val compute_bound :
  Zarith_shim.z -> bw_op -> int -> ival -> ival -> bool -> Zarith_shim.z

type bw_state = (Zarith_shim.z * ival) * ival

val set_bit_state :
  Zarith_shim.z -> bw_op -> Zarith_shim.z -> bw_state list -> bw_state ->
  bw_state list

val set_sign_state :
  Zarith_shim.z -> bw_op -> int -> Zarith_shim.z -> ival -> ival -> bw_state
  list

val compute_small_set_loop :
  Zarith_shim.z -> bw_op -> int -> int -> bw_state list -> bw_state list
  option

val bw_state_admissible : bw_op -> bw_state -> bool

val compute_small_set :
  Zarith_shim.z -> bw_op -> int -> int -> Zarith_shim.z -> ival -> ival ->
  ival option

val iv_bitwise_precise : Zarith_shim.z -> bw_op -> ival -> ival -> ival

val iv_bitwise_and_precise : Zarith_shim.z -> ival -> ival -> ival

val iv_bitwise_or_precise : Zarith_shim.z -> ival -> ival -> ival

val iv_bitwise_xor_precise : Zarith_shim.z -> ival -> ival -> ival

val iv_is_top : ival -> bool

val ival_narrow_full : Zarith_shim.z -> ival -> ival -> ival

val fval_intersects : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool

val ival_intersects_v2 : ival -> ival -> bool

val fold_join_ranges :
  Zarith_shim.z -> ((Zarith_shim.z * Zarith_shim.z) -> ival) ->
  (Zarith_shim.z * Zarith_shim.z) list -> ival -> ival

val ival_reinterpret_as_int_v2 :
  Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival

val ival_extract_bits_v2 :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> ival ->
  ival

val ival_subdivide : Zarith_shim.z -> ival -> (ival * ival) option

val ival_cardinal : ival -> Zarith_shim.z option

val ival_cardinal_zero_or_one : ival -> bool

val cv_contains_zero_v2 : (base_id -> ival -> bool) -> cval -> bool

val bs_eqb : base_set -> base_set -> bool

val cv_map_eqb : (base_id * ival) list -> (base_id * ival) list -> bool

val cv_eqb : cval -> cval -> bool

val cv_cardinal_zero_or_one_v2 : cval -> bool

val cv_intersects_v2 : cval -> cval -> bool

val ctruth_neg : ctruth -> ctruth

val cv_forward_eq_int_v2 : cval -> cval -> ctruth

val cv_forward_rel_int_v2 : bool -> crel -> cval -> cval -> ctruth

val cv_forward_comp_int_v2 : bool -> crel -> cval -> cval -> ctruth

val cv_map_set_or_remove :
  base_id -> ival -> (base_id * ival) list -> (base_id * ival) list

val cv_diff_if_one : Zarith_shim.z -> cval -> cval -> cval

val cv_backward_comp_int_left_v2 :
  Zarith_shim.z -> crel -> cval -> cval -> cval

val cv_to_int_v2 :
  Zarith_shim.z -> (Zarith_shim.z -> bool -> ival -> ival) -> origin ->
  Zarith_shim.z -> Zarith_shim.z -> bool -> cval -> cval

val cv_cast_int_to_int_v2 :
  Zarith_shim.z -> origin -> Zarith_shim.z -> Zarith_shim.z -> bool -> cval ->
  cval

val cv_reinterpret_as_int_v2 :
  Zarith_shim.z -> origin -> Zarith_shim.z -> Zarith_shim.z -> bool -> cval ->
  cval

val cv_map_shift :
  Zarith_shim.z -> ival -> (base_id * ival) list -> (base_id * ival) list

val cv_shift : Zarith_shim.z -> ival -> cval -> cval

val cv_add_untyped_v2 :
  Zarith_shim.z -> origin -> Zarith_shim.z -> cval -> cval -> cval

val cv_map_shift_under :
  Zarith_shim.z -> ival -> (base_id * ival) list -> (base_id * ival) list

val cv_shift_under : Zarith_shim.z -> ival -> cval -> cval

val cv_add_untyped_under :
  Zarith_shim.z -> Zarith_shim.z -> cval -> cval -> cval

val cv_map_sub_pointwise :
  Zarith_shim.z -> (base_id * ival) list -> (base_id * ival) list -> ival ->
  ival

val cv_sub_untyped_pointwise_v2 : Zarith_shim.z -> cval -> cval -> ival

val cv_arith_binop :
  Zarith_shim.z -> origin -> (ival -> ival -> ival) -> cval -> cval -> cval

val cv_bitwise_or_v2 : Zarith_shim.z -> origin -> cval -> cval -> cval

val cv_bitwise_and_v2 : Zarith_shim.z -> origin -> cval -> cval -> cval

val cv_bitwise_xor_v2 : Zarith_shim.z -> origin -> cval -> cval -> cval

val cv_extract_bits_v2 :
  Zarith_shim.z -> origin -> bool -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> cval -> bool * cval

val restrict_topint_to_size : Zarith_shim.z -> Zarith_shim.z -> cval -> cval

val cv_shift_bits_v2 :
  Zarith_shim.z -> origin -> Zarith_shim.z -> Zarith_shim.z -> cval -> cval

val cv_merge_distinct_bits_v2 :
  Zarith_shim.z -> origin -> bool -> cval -> cval -> cval

val cv_all_values_v2 : Zarith_shim.z -> Zarith_shim.z -> cval -> bool

val cv_anisotropic_cast_v2 : Zarith_shim.z -> Zarith_shim.z -> cval -> cval

val api_iv_join_v2 : Zarith_shim.z -> ival -> ival -> ival option

val api_iv_join_int_v2 : Zarith_shim.z -> ival -> ival -> ival

val api_iv_diff_if_one : Zarith_shim.z -> ival -> ival -> ival

val api_iv_diff : Zarith_shim.z -> ival -> ival -> ival

val api_iv_backward_comp_int_left_full :
  Zarith_shim.z -> crel -> ival -> ival -> ival

val api_iv_widen_full :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> ival -> ival
  -> ival option

val api_iv_cardinal : ival -> Zarith_shim.z option

val api_iv_intersects : ival -> ival -> bool

val api_iv_link : Zarith_shim.z -> ival -> ival -> ival

val api_iv_add_under : Zarith_shim.z -> ival -> ival -> ival

val api_iv_add_singleton : Zarith_shim.z -> Zarith_shim.z -> ival -> ival

val api_iv_neg : Zarith_shim.z -> ival -> ival

val api_iv_abs : Zarith_shim.z -> ival -> ival

val api_iv_scale : Zarith_shim.z -> Zarith_shim.z -> ival -> ival

val api_iv_scale_div : Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival

val api_iv_scale_div_under :
  Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival

val api_iv_scale_rem : Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival

val api_iv_subdivide : Zarith_shim.z -> ival -> (ival * ival) option

val api_iv_extract_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> ival -> ival

val api_iv_create_all_values : Zarith_shim.z -> bool -> Zarith_shim.z -> ival

val api_iv_all_values : Zarith_shim.z -> Zarith_shim.z -> ival -> bool

val api_iv_complement_under :
  Zarith_shim.z -> Zarith_shim.z -> bool -> ival -> ival

val api_iv_add_int_v2 : Zarith_shim.z -> ival -> ival -> ival

val api_iv_sub_int_v2 : Zarith_shim.z -> ival -> ival -> ival

val api_iv_mul_v2 : Zarith_shim.z -> ival -> ival -> ival

val api_iv_div_v2 : Zarith_shim.z -> ival -> ival -> ival

val api_iv_ediv_v2 : Zarith_shim.z -> ival -> ival -> ival

val api_iv_c_rem_v2 : Zarith_shim.z -> ival -> ival -> ival

val api_iv_shift_left_v2 : Zarith_shim.z -> ival -> ival -> ival

val api_iv_shift_right_v2 : Zarith_shim.z -> ival -> ival -> ival

val api_iv_bitwise_and_precise : Zarith_shim.z -> ival -> ival -> ival

val api_iv_bitwise_or_precise : Zarith_shim.z -> ival -> ival -> ival

val api_iv_bitwise_xor_precise : Zarith_shim.z -> ival -> ival -> ival

val api_ival_narrow_full : Zarith_shim.z -> ival -> ival -> ival

val api_ival_intersects_v2 : ival -> ival -> bool

val api_ival_reinterpret_as_int_v2 :
  Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival

val api_ival_extract_bits_v2 :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> ival ->
  ival

val api_ival_subdivide : Zarith_shim.z -> ival -> (ival * ival) option

val api_ival_cardinal : ival -> Zarith_shim.z option

val api_ival_cardinal_zero_or_one : ival -> bool

val api_cv_contains_zero_v2 : (base_id -> ival -> bool) -> cval -> bool

val api_cv_cardinal_zero_or_one_v2 : cval -> bool

val api_cv_intersects_v2 : cval -> cval -> bool

val api_cv_forward_comp_int_v2 : bool -> crel -> cval -> cval -> ctruth

val api_cv_diff_if_one : Zarith_shim.z -> cval -> cval -> cval

val api_cv_backward_comp_int_left_v2 :
  Zarith_shim.z -> crel -> cval -> cval -> cval

val api_cv_cast_int_to_int_v2 :
  Zarith_shim.z -> origin -> Zarith_shim.z -> Zarith_shim.z -> bool -> cval ->
  cval

val api_cv_reinterpret_as_int_v2 :
  Zarith_shim.z -> origin -> Zarith_shim.z -> Zarith_shim.z -> bool -> cval ->
  cval

val api_cv_add_untyped_v2 :
  Zarith_shim.z -> origin -> Zarith_shim.z -> cval -> cval -> cval

val api_cv_add_untyped_under :
  Zarith_shim.z -> Zarith_shim.z -> cval -> cval -> cval

val api_cv_sub_untyped_pointwise_v2 : Zarith_shim.z -> cval -> cval -> ival

val api_cv_bitwise_or_v2 : Zarith_shim.z -> origin -> cval -> cval -> cval

val api_cv_bitwise_and_v2 : Zarith_shim.z -> origin -> cval -> cval -> cval

val api_cv_bitwise_xor_v2 : Zarith_shim.z -> origin -> cval -> cval -> cval

val api_cv_extract_bits_v2 :
  Zarith_shim.z -> origin -> bool -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> cval -> bool * cval

val api_cv_shift_bits_v2 :
  Zarith_shim.z -> origin -> Zarith_shim.z -> Zarith_shim.z -> cval -> cval

val api_cv_merge_distinct_bits_v2 :
  Zarith_shim.z -> origin -> bool -> cval -> cval -> cval

val api_cv_all_values_v2 : Zarith_shim.z -> Zarith_shim.z -> cval -> bool

val api_cv_anisotropic_cast_v2 :
  Zarith_shim.z -> Zarith_shim.z -> cval -> cval
