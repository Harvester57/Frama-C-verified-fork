
val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2



module Pos :
 sig
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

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

module Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val forallb : ('a1 -> bool) -> 'a1 list -> bool

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

val inject_Z : Zarith_shim.z -> q

val qeq_bool : q -> q -> bool

val qle_bool : q -> q -> bool

val qplus : q -> q -> q

val qmult : q -> q -> q

val qopp : q -> q

val qminus : q -> q -> q

val qinv : q -> q

val qdiv : q -> q -> q

val qle : q -> q -> bool

val qlt : q -> q -> bool

val qeq : q -> q -> bool

val qmin : q -> q -> q

val qmax : q -> q -> q

val qabs : q -> q

val qnorm : q -> q

val qadd : q -> q -> q

val qsub : q -> q -> q

val qmul : q -> q -> q

val qdiv0 : q -> q -> q

val qneg : q -> q

val pow2q : Zarith_shim.z -> q

val qlog2_floor : q -> Zarith_shim.z

val isqrt_aux :
  int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val nat_of_log : Zarith_shim.z -> int

val isqrt : Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

type itv = { lo : q option; hi : q option }

val singleton : q -> itv

val zero : itv

val top : itv

val lo_min : q option -> q option -> q option

val hi_max : q option -> q option -> q option

val lo_max : q option -> q option -> q option

val hi_min : q option -> q option -> q option

val lo_le : q option -> q option -> bool

val hi_le : q option -> q option -> bool

val join : itv -> itv -> itv

val is_included : itv -> itv -> bool

val nonempty : q option -> q option -> bool

val narrow : itv -> itv -> itv option

val is_top : itv -> bool

val lift2 : (q -> q -> q) -> q option -> q option -> q option

val neg : itv -> itv

val add : itv -> itv -> itv

val sub : itv -> itv -> itv

val nonneg : itv -> bool

val mul : itv -> itv -> itv

val inv : itv -> itv

val excludes_zero : itv -> bool

val div : itv -> itv -> itv

val sqrt_scale : Zarith_shim.z

val qsqrt_pair : q -> q * q

val qsqrt_lo : q -> q

val qsqrt_hi : q -> q

val sqrt_itv : itv -> itv

val backward_le : itv -> itv -> itv option

val backward_ge : itv -> itv -> itv option

val abs_bounds : itv -> (q * q) option

type fmt =
| F32
| F64

val prec_of : fmt -> Zarith_shim.z

val emax_of : fmt -> Zarith_shim.z

val emin_of : fmt -> Zarith_shim.z

val ulp_one_q : fmt -> q

val delta_q : fmt -> q

val smallest_normal_q : fmt -> q

val max_float_q : fmt -> q

val elem_bound : fmt -> q -> q -> q

val elementary_abs : fmt -> itv -> itv

val linear_exact : itv -> itv -> bool

val sterbenz_pair : q -> q -> bool

val linear_exact_master : itv -> itv -> bool

val pow2_of : itv -> Zarith_shim.z option

type itv0 = { min : Zarith_shim.z option; max : Zarith_shim.z option;
              rem : Zarith_shim.z; modu : Zarith_shim.z }

type repr = { exact : itv; absolute : itv; relative : itv; format : fmt }

type value =
| VTop
| VFalse
| VRepr of repr

val approx : repr -> itv

val fmt_eqb : fmt -> fmt -> bool

val relative_of : itv -> itv -> itv

val make : itv -> itv -> fmt -> value

val add_v : value -> value -> value

val sub_v : value -> value -> value

val normal_range : fmt -> itv -> bool

val mul_v : value -> value -> value

val div_v : value -> value -> value

val neg_v : value -> value

val sqrt_v : value -> value

val cast_v : fmt -> value -> value

val qopt : Zarith_shim.z option -> q option

val small_int : fmt -> Zarith_shim.z option -> bool

val int_cast_v : fmt -> itv0 -> value

val double_interval_v : value -> value -> value

val constant_v : fmt -> q -> value

val with_exact : repr -> itv -> repr

val backward_le_v : value -> value -> (value * value) option

val backward_eq_v : value -> value -> (value * value) option

val join_v : value -> value -> value

val is_included_v : value -> value -> bool

val narrow_v : value -> value -> value option

val last_le : q list -> q -> q option -> q option

val first_ge : q list -> q -> q option -> q option

val opt_eqb : q option -> q option -> bool

val widen_itv : q list -> itv -> itv -> itv

val widen_v : q list -> q list -> value -> value -> value

type var = Zarith_shim.z

type env = (var * value) list

val find : var -> env -> value option

val remove : var -> env -> env

val assign : var -> value -> env -> env

val join_env : env -> env -> env

val is_included_env : env -> env -> bool

val rlog2_upstream : q -> Zarith_shim.z option

val elementary_upstream : fmt -> itv -> itv option

val is_power_of_two_upstream : itv -> bool

val mul_exact_upstream : itv -> itv -> bool

val backward_gt_false_upstream : repr -> repr -> (itv * itv) option

val backward_ne_false_upstream : repr -> repr -> itv option

val int_cast_upstream : fmt -> itv0 -> value

val double_interval_upstream : repr -> repr -> value

val api_itv_singleton : q -> itv

val api_itv_top : itv

val api_itv_join : itv -> itv -> itv

val api_itv_is_included : itv -> itv -> bool

val api_itv_narrow : itv -> itv -> itv option

val api_itv_neg : itv -> itv

val api_itv_add : itv -> itv -> itv

val api_itv_sub : itv -> itv -> itv

val api_itv_mul : itv -> itv -> itv

val api_itv_div : itv -> itv -> itv

val api_itv_sqrt : itv -> itv

val api_itv_backward_le : itv -> itv -> itv option

val api_itv_backward_ge : itv -> itv -> itv option

val api_itv_abs_bounds : itv -> (q * q) option

val api_qsqrt_lo : q -> q

val api_qsqrt_hi : q -> q

val api_qlog2_floor : q -> Zarith_shim.z

val api_elementary_abs : fmt -> itv -> itv

val api_linear_exact : itv -> itv -> bool

val api_pow2_of : itv -> Zarith_shim.z option

val api_normal_range : fmt -> itv -> bool

val api_value_add : value -> value -> value

val api_value_sub : value -> value -> value

val api_value_mul : value -> value -> value

val api_value_div : value -> value -> value

val api_value_neg : value -> value

val api_value_sqrt : value -> value

val api_value_cast : fmt -> value -> value

val api_value_int_cast : fmt -> itv0 -> value

val api_value_double_interval : value -> value -> value

val api_value_constant : fmt -> q -> value

val api_value_backward_le : value -> value -> (value * value) option

val api_value_backward_eq : value -> value -> (value * value) option

val api_value_join : value -> value -> value

val api_value_is_included : value -> value -> bool

val api_value_narrow : value -> value -> value option

val api_value_widen : q list -> q list -> value -> value -> value

val api_value_make : itv -> itv -> fmt -> value

val api_env_assign : Zarith_shim.z -> value -> env -> env

val api_env_remove : Zarith_shim.z -> env -> env

val api_env_join : env -> env -> env

val api_env_is_included : env -> env -> bool

val api_env_find : Zarith_shim.z -> env -> value option

val api_elementary_upstream : fmt -> itv -> itv option

val api_mul_exact_upstream : itv -> itv -> bool

val api_linear_exact_master : itv -> itv -> bool

val api_backward_gt_false_upstream : repr -> repr -> (itv * itv) option

val api_backward_ne_false_upstream : repr -> repr -> itv option

val api_int_cast_upstream : fmt -> itv0 -> value

val api_double_interval_upstream : repr -> repr -> value

val api_exported_ops : Zarith_shim.z
