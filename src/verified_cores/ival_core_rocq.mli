
val negb : bool -> bool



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
  type mask = Pos.mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  val succ_double_mask : mask -> mask

  val double_mask : mask -> mask

  val double_pred_mask : Zarith_shim.z -> mask

  val sub_mask : Zarith_shim.z -> Zarith_shim.z -> mask

  val sub_mask_carry : Zarith_shim.z -> Zarith_shim.z -> mask

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val size_nat : Zarith_shim.z -> int

  val gcdn : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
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

val wf_bool : itv -> bool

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
