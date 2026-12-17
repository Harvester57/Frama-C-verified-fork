
val negb : bool -> bool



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

  val sqrtrem_step :
    (Zarith_shim.z -> Zarith_shim.z) -> (Zarith_shim.z -> Zarith_shim.z) ->
    (Zarith_shim.z * mask) -> Zarith_shim.z * mask

  val sqrtrem : Zarith_shim.z -> Zarith_shim.z * mask
 end

module Coq_Pos :
 sig
  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val shiftl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
 end

module Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val sqrtrem : Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Coq_Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

type fprec =
| Single
| Double
| Long_Double
| Real

val prec_of : fprec -> Zarith_shim.z

val emax_of : fprec -> Zarith_shim.z

val is_exact_prec : fprec -> bool

type flt = float

type relation =
| Lt
| Le
| Gt
| Ge
| Eq
| Ne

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

type 'a or_bottom =
| Bottom
| Value of 'a

type truth =
| True
| False
| Unknown

val add_nan : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val add_pos_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val add_neg_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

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

val join_opt :
  Zarith_shim.z -> Zarith_shim.z -> fval option -> fval option -> fval option

val round_integral_fval :
  Zarith_shim.z -> Zarith_shim.z -> int -> fval -> fval

val split_sign_bounds :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> (flt * flt)
  option * (flt * flt) option

val combine_quadrants :
  Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval) -> fval
  -> fval -> fval

val mul_pp :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> fval

val div_pp :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> fval

val sqrt_outward : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val add_outward : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val sub_outward : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val mul_pp_outward :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> fval

val mul_outward : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val div_pp_outward :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> fval

val div_outward : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val flt_ieee_ltb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ieee_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ieee_eqb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_is_a_zero : Zarith_shim.z -> Zarith_shim.z -> flt -> bool

val inv_truth : truth -> truth

val opposite_rel : relation -> relation

val ob_join :
  Zarith_shim.z -> Zarith_shim.z -> fval or_bottom -> fval or_bottom -> fval
  or_bottom

val bwd_neg_fval : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val forward_eq :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth

val forward_le :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth

val forward_lt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth

val backward_le_aux :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom

val backward_le :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom

val backward_lt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom

val backward_ge_aux :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom

val backward_ge :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom

val backward_gt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom

val backward_comp_left_true_finite :
  Zarith_shim.z -> Zarith_shim.z -> relation -> flt -> flt -> flt -> flt ->
  fval or_bottom

val backward_comp_no_nan :
  Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval
  or_bottom) -> fval -> fval -> fval or_bottom

val backward_comp_with_nan :
  Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval
  or_bottom) -> fval -> fval -> fval or_bottom

val contains_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val backward_add_one :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom

val backward_lt_inexact :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom

val backward_gt_inexact :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom

val backward_comp_left_true_finite_inexact :
  Zarith_shim.z -> Zarith_shim.z -> relation -> flt -> flt -> flt -> flt ->
  fval or_bottom

val backward_comp_left_true_inexact :
  Zarith_shim.z -> Zarith_shim.z -> relation -> fval -> fval -> fval or_bottom

val backward_comp_left_false_inexact :
  Zarith_shim.z -> Zarith_shim.z -> relation -> fval -> fval -> fval or_bottom

val backward_is_finite_inexact :
  Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval or_bottom

val backward_is_infinite_inexact :
  Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval or_bottom

val backward_add_one_inexact :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom

val backward_add_inexact :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval -> (fval * fval)
  or_bottom

val backward_sub_inexact :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval -> (fval * fval)
  or_bottom

val forward_cast_gen :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval ->
  fval

val forward_cast_d2s : fval -> fval

val forward_cast_id : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val backward_cast_narrow_gen :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval ->
  fval or_bottom

val backward_cast_s2d : fval -> fval or_bottom

val backward_cast_widen_gen :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval ->
  fval or_bottom

val backward_cast_d2s : fval -> fval or_bottom

val backward_cast_id :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval or_bottom

val backward_cast_inexact_s : fval -> fval or_bottom

val backward_cast_inexact_d : fval -> fval or_bottom

val cast_int_to_float_outward :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z
  option -> fval

val widen_down_bound_d2s : flt list -> flt -> flt

val widen_up_bound_d2s : flt list -> flt -> flt

val widen_hints_single : flt list -> fval -> fval -> fval

val subdiv_avg_candidate : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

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

val default_prec : Zarith_shim.z

val default_emax : Zarith_shim.z

val nan : fval

val pos_infinity : fprec -> fval

val neg_infinity : fprec -> fval

val singleton : fprec -> flt -> fval

val inject : fprec -> bool -> flt -> flt -> fval or_bottom

val top : fprec -> fval

val top_finite : fprec -> fval

val is_included : fval -> fval -> bool

val join : fval -> fval -> fval

val narrow : fval -> fval -> fval or_bottom

val is_finite : fval -> truth

val is_infinite : fval -> truth

val is_not_nan : fval -> truth

val is_negative : fval -> truth

val contains_a_zero : fval -> bool

val contains_pos_zero : fval -> bool

val contains_neg_zero : fval -> bool

val contains_non_zero : fval -> bool

val contains_pos_infinity : fval -> bool

val contains_neg_infinity : fval -> bool

val contains_nan : fval -> bool

val neg : fval -> fval

val abs : fprec -> fval -> fval

val add : fprec -> fval -> fval -> fval

val sub : fprec -> fval -> fval -> fval

val mul : fprec -> fval -> fval -> fval

val div : fprec -> fval -> fval -> fval

val sqrt : fprec -> fval -> fval

val floor : fprec -> fval -> fval

val ceil : fprec -> fval -> fval

val trunc : fprec -> fval -> fval

val round : fprec -> fval -> fval

val forward_comp : relation -> fval -> fval -> truth

val backward_comp_left_true :
  relation -> fprec -> fval -> fval -> fval or_bottom

val backward_comp_left_false :
  relation -> fprec -> fval -> fval -> fval or_bottom

val backward_is_finite : fprec -> bool -> fval -> fval or_bottom

val backward_is_infinite : fprec -> bool -> fval -> fval or_bottom

val backward_is_nan : bool -> fval -> fval or_bottom

val backward_add : fprec -> fval -> fval -> fval -> (fval * fval) or_bottom

val backward_sub : fprec -> fval -> fval -> fval -> (fval * fval) or_bottom

val backward_cast : fprec -> fprec -> fval -> fval or_bottom

val cast_int_to_float :
  fprec -> Zarith_shim.z option -> Zarith_shim.z option -> fval

val is_singleton : fval -> bool

val has_greater_min_bound : fval -> fval -> int

val has_smaller_max_bound : fval -> fval -> int

val next_float_frama : fprec -> flt -> flt

val prev_float_frama : fprec -> flt -> flt

val widen_hints : fprec -> flt list -> fval -> fval -> fval

val subdivide : fprec -> fval -> (fval * fval) option

val bits_of_float32_list : fval -> (Zarith_shim.z * Zarith_shim.z) list

val bits_of_float64_list : fval -> (Zarith_shim.z * Zarith_shim.z) list
