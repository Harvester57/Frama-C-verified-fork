
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int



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

  val of_succ_nat : int -> Zarith_shim.z
 end

module Coq_Pos :
 sig
  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val sqrtrem : Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Coq_Z :
 sig
  val of_nat : int -> Zarith_shim.z

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

type fprec =
| Single
| Double
| Long_Double
| Real

val prec_of : fprec -> Zarith_shim.z

val emax_of : fprec -> Zarith_shim.z

val is_exact_prec : fprec -> bool

type flt = float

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



type fval =
| FNaN
| FItv of flt * flt * bool

type 'a or_bottom =
| Bottom
| Value of 'a

val neg : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val sqrt_outward : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

type un_fn = flt -> flt

type bin_fn = flt -> flt -> flt

val f_one : Zarith_shim.z -> Zarith_shim.z -> flt

val f_minus_one : Zarith_shim.z -> Zarith_shim.z -> flt

val is_zero_flt : Zarith_shim.z -> Zarith_shim.z -> flt -> bool

val mk_itv : Zarith_shim.z -> Zarith_shim.z -> bool -> flt -> flt -> fval

type special_float_mode =
| SF_None
| SF_NaN
| SF_NonFinite

val flt_int_val : Zarith_shim.z -> Zarith_shim.z -> flt -> Zarith_shim.z

val flt_is_int : Zarith_shim.z -> Zarith_shim.z -> flt -> bool

val flt_is_odd : Zarith_shim.z -> Zarith_shim.z -> flt -> bool

val f_max_odd : Zarith_shim.z -> Zarith_shim.z -> flt

val f_half_int : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_eq_ieee : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_lt_ieee : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val split_by_parity :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> (flt * flt)
  option * (flt * flt) option

val contains_finite_nonint :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val approx_un : Zarith_shim.z -> Zarith_shim.z -> un_fn -> fval -> fval

val log_aux : Zarith_shim.z -> Zarith_shim.z -> un_fn -> fval -> fval

val clip_unit :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool -> (bool * flt) * flt

val acos_asin :
  Zarith_shim.z -> Zarith_shim.z -> bool -> un_fn -> fval -> fval

val with_nan : Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval

val cos_sin : Zarith_shim.z -> Zarith_shim.z -> flt -> un_fn -> fval -> fval

val extrema :
  Zarith_shim.z -> Zarith_shim.z -> bin_fn -> flt -> flt -> flt -> flt ->
  flt * flt

val atan2 :
  Zarith_shim.z -> Zarith_shim.z -> flt -> bool -> bin_fn -> fval -> fval ->
  fval

val fabs : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val one_v : Zarith_shim.z -> Zarith_shim.z -> fval

val is_one : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val is_a_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_one : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val join_opt :
  Zarith_shim.z -> Zarith_shim.z -> fval option -> fval option -> fval option

val join_all :
  Zarith_shim.z -> Zarith_shim.z -> fval option list -> fval option

val split_by_sign :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> (flt * flt)
  option * (flt * flt) option

val pow_pos_x :
  Zarith_shim.z -> Zarith_shim.z -> bin_fn -> flt -> flt -> flt -> flt -> fval

val pow_neg_main :
  Zarith_shim.z -> Zarith_shim.z -> bin_fn -> flt -> flt -> flt -> flt -> fval
  option

val pow_neg_x :
  Zarith_shim.z -> Zarith_shim.z -> bin_fn -> flt -> flt -> flt -> flt -> fval
  option

val pow_itv :
  Zarith_shim.z -> Zarith_shim.z -> bin_fn -> bool -> flt -> flt -> flt -> flt
  -> fval

val pow_shape :
  Zarith_shim.z -> Zarith_shim.z -> bin_fn -> fval -> fval -> fval

val add_one : Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval

val pow : Zarith_shim.z -> Zarith_shim.z -> bin_fn -> fval -> fval -> fval

val fmod_max_i : Zarith_shim.z -> Zarith_shim.z -> flt

val fmod_continuous :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> bool

val positive_fmod_gen :
  Zarith_shim.z -> Zarith_shim.z -> bool -> bin_fn -> flt -> flt -> flt -> flt
  -> flt * flt

val fmod_part_gen :
  Zarith_shim.z -> Zarith_shim.z -> bool -> bin_fn -> bool -> flt -> flt ->
  flt -> flt -> fval

val fmod_gen :
  Zarith_shim.z -> Zarith_shim.z -> bool -> bin_fn -> fval -> fval -> fval

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type int_set = Zarith_shim.z list

type ival =
| ISet of int_set
| IFloat32 of fval
| IFloat64 of fval
| ITop of itv

type base_id = Zarith_shim.z

val base_null : base_id

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type cval =
| CVTop of base_set * origin
| CVMap of (base_id * ival) list

val cv_map_bases_list : (base_id * ival) list -> base_id list

val cv_map_bases : (base_id * ival) list -> base_set

val cv_bottom : cval

val cv_top : cval

val cv_topify_with_origin : origin -> cval -> cval

type farg =
| FA_Float of fval
| FA_Bottom
| FA_NotNull

val project_arg :
  Zarith_shim.z -> Zarith_shim.z -> (ival -> farg) -> cval -> farg

val prj64 : ival -> farg

val prj32 : ival -> farg

val inj64 : fval -> cval

val inj32 : fval -> cval

val remove_special :
  Zarith_shim.z -> Zarith_shim.z -> special_float_mode -> fval -> fval option

val arity1 :
  Zarith_shim.z -> Zarith_shim.z -> (ival -> farg) -> (fval -> cval) ->
  special_float_mode -> (fval -> fval) -> cval -> cval list

val arity2 :
  Zarith_shim.z -> Zarith_shim.z -> (ival -> farg) -> (fval -> cval) ->
  special_float_mode -> (fval -> fval -> fval) -> cval -> cval -> cval list

type split_val = { sv_set : Zarith_shim.z list; sv_uninit : bool }

val split_v : Zarith_shim.z -> split_val -> split_val list

type split_outcome =
| SplitCrash
| SplitStates of split_val list

val ocaml_max_int : Zarith_shim.z

val ocaml_min_int : Zarith_shim.z

val aux_split_upstream : Zarith_shim.z -> split_val -> split_outcome

val aux_split : Zarith_shim.z -> split_val -> split_outcome

type 's watch_outcome =
| WatchFatal
| WatchStates of 's list

val add_watch_upstream :
  Zarith_shim.z option -> Zarith_shim.z option -> 'a1 -> 'a1 watch_outcome

val add_watch :
  Zarith_shim.z option -> Zarith_shim.z option -> 'a1 -> 'a1 watch_outcome

val list_min : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val list_max : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val abstract_min : Zarith_shim.z list -> Zarith_shim.z option

val abstract_max : Zarith_shim.z list -> Zarith_shim.z option

val interval_contract :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

type fcontract =
| FC_Alarm
| FC_Result of fval

val flt_ieee_le : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val widen_zero_lo : Zarith_shim.z -> Zarith_shim.z -> flt -> flt

val widen_zero_hi : Zarith_shim.z -> Zarith_shim.z -> flt -> flt

val float_interval_contract :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> fcontract

type fl = flt

type fv = fval

val pi_up : fprec -> fl

val cos_sin_sec : fprec -> fl

val atan2_precise : fprec -> bool

val api_exp : fprec -> (fl -> fl) -> fv -> fv

val api_atan : fprec -> (fl -> fl) -> fv -> fv

val api_log : fprec -> (fl -> fl) -> fv -> fv

val api_log10 : fprec -> (fl -> fl) -> fv -> fv

val api_asin : fprec -> (fl -> fl) -> fv -> fv

val api_acos : fprec -> (fl -> fl) -> fv -> fv

val api_cos : fprec -> (fl -> fl) -> fv -> fv

val api_sin : fprec -> (fl -> fl) -> fv -> fv

val api_pow : fprec -> (fl -> fl -> fl) -> fv -> fv -> fv

val api_pow_upstream : fprec -> (fl -> fl -> fl) -> fv -> fv -> fv

val api_fmod : fprec -> (fl -> fl -> fl) -> fv -> fv -> fv

val api_atan2 : fprec -> (fl -> fl -> fl) -> fv -> fv -> fv

val api_sqrt : fprec -> fv -> fv

val api_fabs : fprec -> fv -> fv

val api_floor : fprec -> fv -> fv

val api_ceil : fprec -> fv -> fv

val api_trunc : fprec -> fv -> fv

val api_round : fprec -> fv -> fv

val api_next_float : fprec -> fl -> fl

val api_prev_float : fprec -> fl -> fl

val api_pi_up : fprec -> fl

val api_remove_special : fprec -> special_float_mode -> fv -> fv option

val api_builtin_arity1_double :
  special_float_mode -> (fv -> fv) -> cval -> cval list

val api_builtin_arity2_double :
  special_float_mode -> (fv -> fv -> fv) -> cval -> cval -> cval list

val api_builtin_arity1_float :
  special_float_mode -> (fv -> fv) -> cval -> cval list

val api_builtin_arity2_float :
  special_float_mode -> (fv -> fv -> fv) -> cval -> cval -> cval list

val api_split_v : Zarith_shim.z -> split_val -> split_val list

val api_aux_split : Zarith_shim.z -> split_val -> split_outcome

val api_aux_split_upstream : Zarith_shim.z -> split_val -> split_outcome

val api_add_watch :
  Zarith_shim.z option -> Zarith_shim.z option -> split_val -> split_val
  watch_outcome

val api_add_watch_upstream :
  Zarith_shim.z option -> Zarith_shim.z option -> split_val -> split_val
  watch_outcome

val api_abstract_min : Zarith_shim.z list -> Zarith_shim.z option

val api_abstract_max : Zarith_shim.z list -> Zarith_shim.z option

val api_interval_contract :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val api_float_interval_contract : fprec -> fl -> fl -> fcontract

val api_exported_ops : Zarith_shim.z
