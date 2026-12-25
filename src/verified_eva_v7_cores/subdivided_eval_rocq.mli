
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val mul : int -> int -> int

val sub : int -> int -> int

module Nat :
 sig
  val add : int -> int -> int

  val mul : int -> int -> int

  val leb : int -> int -> bool

  val ltb : int -> int -> bool

  val pow : int -> int -> int

  val divmod : int -> int -> int -> int -> int * int

  val div : int -> int -> int
 end

module Pos :
 sig
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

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

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val size_nat : Zarith_shim.z -> int

  val gcdn : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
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

val repeat : 'a1 -> int -> 'a1 list

val firstn : int -> 'a1 list -> 'a1 list

val skipn : int -> 'a1 list -> 'a1 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

val min_le_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val max_ge_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val min_min :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val max_max :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val round_down_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val top : itv

val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val mem : Zarith_shim.z -> itv -> bool

type flt = float

val flt_pos_zero : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg_zero : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_pos_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ltb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_eqb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt



type fval =
| FNaN
| FItv of flt * flt * bool

type 'a or_bottom0 =
| Bottom0
| Value0 of 'a

val inject :
  Zarith_shim.z -> Zarith_shim.z -> bool -> flt -> flt -> fval or_bottom0

val contains_pos_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_neg_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_a_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_non_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val join : itv -> itv -> itv

val join0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

type int_set = Zarith_shim.z list

val default_small_cardinal : Zarith_shim.z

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

val map_lookup : base_id -> (base_id * ival) list -> ival option

val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool

val sorted_union :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val bs_singleton : base_id -> base_set

val bs_union : base_set -> base_set -> base_set

val cv_map_bases_list : (base_id * ival) list -> base_id list

val cv_map_bases : (base_id * ival) list -> base_set

val ival_is_bottom_b : ival -> bool

val ival_is_int_only_b : ival -> bool

val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val int_set_to_itv : int_set -> itv

val cv_bottom : cval

val cv_top : cval

val cv_inject_ival : ival -> cval

val cv_inject_float32 : fval -> cval

val cv_inject_float64 : fval -> cval

val cv_inject_ptr : base_id -> ival -> cval

val cv_is_bottom : cval -> bool

val cv_lat_iv_join : Zarith_shim.z -> ival -> ival -> ival option

val cv_map_merge_opt :
  (ival -> ival -> ival option) -> (base_id * ival) list -> (base_id * ival)
  list -> (base_id * ival) list option

val cv_join : Zarith_shim.z -> cval -> cval -> cval

val sc_default : Zarith_shim.z

val am_filter_map :
  (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list

val opt_cons :
  Zarith_shim.z -> 'a1 option -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a1) list

val am_merge :
  (Zarith_shim.z -> 'a1 -> 'a2 -> 'a3 option) -> (Zarith_shim.z -> 'a1 -> 'a3
  option) -> (Zarith_shim.z -> 'a2 -> 'a3 option) -> (Zarith_shim.z * 'a1)
  list -> (Zarith_shim.z * 'a2) list -> (Zarith_shim.z * 'a3) list

type alarm_kind =
| AKDivisionByZero
| AKSignedOverflow
| AKShift
| AKIndexOutOfBound
| AKMemoryAccess
| AKInitialization
| AKDangling
| AKFloatToInt
| AKIsNanOrInfinite
| AKPointerComparison

val alarm_kind_index : alarm_kind -> Zarith_shim.z

val alarm_key : alarm_kind -> Zarith_shim.z -> Zarith_shim.z

type alarm_status =
| STTrue
| STFalse
| STUnknown

type alarmset =
| ASJust of (Zarith_shim.z * alarm_status) list
| ASAllBut of (Zarith_shim.z * alarm_status) list

val as_get : alarmset -> (Zarith_shim.z * alarm_status) list

val as_default : alarmset -> alarm_status

val status_eqb : alarm_status -> alarm_status -> bool

val as_status_join : alarm_status -> alarm_status -> alarm_status

val as_none : alarmset

val as_singleton : alarm_status -> Zarith_shim.z -> alarmset

val as_of_default :
  alarm_status -> (Zarith_shim.z * alarm_status) list -> alarmset

val as_norm : alarm_status -> alarm_status -> alarm_status option

val as_merge :
  bool -> (alarm_status -> alarm_status -> alarm_status) -> alarmset ->
  alarmset -> alarmset

val as_union : alarmset -> alarmset -> alarmset

val al1 : alarm_kind -> Zarith_shim.z -> alarm_status -> alarmset

val split_int_set : int_set -> (int_set * int_set) option

val split_itv : itv -> (itv * itv) option

val flt_midpoint : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val split_fval :
  Zarith_shim.z -> Zarith_shim.z -> fval -> (fval * fval) option

val split_ival : ival -> (ival * ival) option

val split_cval : cval -> (cval * cval) option

val can_subdivide_cval : cval -> bool

val split_env_list_raw : cval list -> cval list list

val split_env_list : cval list -> cval list list option

val enum_itv_step :
  int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val enumerate_ival : int -> ival -> ival list

val enumerate_cval : int -> cval -> cval list

type lval_occ = { lo_id : Zarith_shim.z; lo_volatile : bool;
                  lo_singleton_loc : bool }

val count_occ : Zarith_shim.z -> lval_occ list -> int

val all_safe_occ : Zarith_shim.z -> lval_occ list -> bool

val mem_Z : Zarith_shim.z -> Zarith_shim.z list -> bool

val dedup_Z : Zarith_shim.z list -> Zarith_shim.z list

val select_nonlinear_vars :
  lval_occ list -> (Zarith_shim.z -> cval option) -> Zarith_shim.z list

val is_enumerable_cval : cval -> bool

val select_influential_vars :
  lval_occ list -> (Zarith_shim.z -> cval option) -> Zarith_shim.z list

type subdiv_disjunct = { sd_hyps : cval list; sd_val : cval;
                         sd_alarms : alarmset }

val scale_budget : int -> int -> int

val join_hyps : Zarith_shim.z -> cval list -> cval list -> cval list

val bottom_hyps : int -> cval list

val flatten_step :
  Zarith_shim.z -> subdiv_disjunct -> subdiv_disjunct -> subdiv_disjunct

val flatten_disjuncts :
  Zarith_shim.z -> int -> subdiv_disjunct list -> subdiv_disjunct

val iv_contains_zero : ival -> bool

val iv_contains_non_zero : ival -> bool

val subdiv_cv_contains_zero : cval -> bool

val subdiv_cv_contains_non_zero : cval -> bool

val cond_may_hold_cval : bool -> cval -> bool

val subdiv_sc : Zarith_shim.z

val api_split_int_set : int_set -> (int_set * int_set) option

val api_split_itv : itv -> (itv * itv) option

val api_split_fval32 : fval -> (fval * fval) option

val api_split_fval64 : fval -> (fval * fval) option

val api_split_ival : ival -> (ival * ival) option

val api_split_cval : cval -> (cval * cval) option

val api_can_subdivide_cval : cval -> bool

val api_split_env_list : cval list -> cval list list option

val api_enumerate_ival : int -> ival -> ival list

val api_enumerate_cval : int -> cval -> cval list

val api_select_nonlinear_vars :
  lval_occ list -> (Zarith_shim.z -> cval option) -> Zarith_shim.z list

val api_select_influential_vars :
  lval_occ list -> (Zarith_shim.z -> cval option) -> Zarith_shim.z list

val api_is_enumerable_cval : cval -> bool

val api_scale_budget : int -> int -> int

val api_flatten_disjuncts : int -> subdiv_disjunct list -> subdiv_disjunct

val api_cv_contains_non_zero : cval -> bool

val api_cond_may_hold_cval : bool -> cval -> bool

val api_cv_range : Zarith_shim.z -> Zarith_shim.z -> cval

val api_cv_f64_range : flt -> flt -> bool -> cval

val api_cv_f32_range : flt -> flt -> bool -> cval

val api_disjunct_alarms : subdiv_disjunct -> alarmset

val api_disjunct_hyps : subdiv_disjunct -> cval list

val api_exported_ops : Zarith_shim.z
