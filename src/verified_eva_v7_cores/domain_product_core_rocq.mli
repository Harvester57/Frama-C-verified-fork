
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val app : 'a1 list -> 'a1 list -> 'a1 list



module Pos :
 sig
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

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

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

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

val mem : Zarith_shim.z -> itv -> bool

type base_id = Zarith_shim.z

type base_id0 = base_id

val zmem : base_id0 list -> base_id0 -> bool

type status =
| STrue
| SFalse
| SUnknown

val status_inter : status -> status -> status option

type reductness =
| Unreduced
| Reduced
| Created

val bsl_join :
  base_id0 list option -> base_id0 list option -> base_id0 list option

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

val vp_join :
  ('a1 -> 'a1 -> 'a1) -> ('a2 -> 'a2 -> 'a2) -> ('a1 * 'a2) -> ('a1 * 'a2) ->
  'a1 * 'a2

val vp_narrow :
  ('a1 -> 'a1 -> 'a1 option) -> ('a2 -> 'a2 -> 'a2 option) -> ('a1 * 'a2) ->
  ('a1 * 'a2) -> ('a1 * 'a2) option

type 'a truth =
| TUnreachable
| TFalse
| TUnknown of 'a
| TTrueReduced of 'a
| TTrue

val narrow_any_truth :
  ('a1 -> 'a2 -> 'a3) -> ('a1 * 'a1 truth) -> ('a2 * 'a2 truth) -> 'a3 truth

val narrow_truth : ('a1 * 'a1 truth) -> ('a2 * 'a2 truth) -> ('a1 * 'a2) truth

type itv0 = itv

val ival_narrow : itv0 -> itv0 -> itv0 option

val ival_incl : itv0 -> itv0 -> bool

val ival_wfb : itv0 -> bool

val ival_join : itv0 -> itv0 -> itv0

val ival_const : Zarith_shim.z -> itv0

val ival_range : Zarith_shim.z option -> Zarith_shim.z option -> itv0

type sign = { s_neg : bool; s_zero : bool; s_pos : bool }

val sign_join : sign -> sign -> sign

val sign_narrow : sign -> sign -> sign option

val sign_of_z : Zarith_shim.z -> sign

val itv_of_sign : sign -> itv0

val sign_of_itv : itv0 -> sign

val reduce_cs : (itv0 * sign) -> itv0 * sign

val dp_incl :
  ('a1 -> 'a1 -> bool) -> ('a2 -> 'a2 -> bool) -> ('a1 * 'a2) -> ('a1 * 'a2)
  -> bool

val dp_pair : ('a1 -> 'a1) -> ('a2 -> 'a2) -> ('a1 * 'a2) -> 'a1 * 'a2

val dp_merge :
  ('a1 -> 'a1 -> 'a1 option) -> ('a1 -> 'a1 -> bool) -> 'a1 -> ('a1
  option * status) -> ('a1 option * status) ->
  ('a1 * (reductness * reductness)) option * status

val dp_extract :
  ('a1 -> 'a1 -> 'a1 option) -> ('a1 -> 'a1 -> bool) -> 'a1 -> ('a2 ->
  base_id0 -> 'a1 option * status) -> ('a3 -> base_id0 -> 'a1 option * status)
  -> ('a2 * 'a3) -> base_id0 -> ('a1 * (reductness * reductness))
  option * status

val dp_assign :
  (base_id0 -> base_id0 list -> 'a1 -> 'a2 -> 'a2 option) -> (base_id0 ->
  base_id0 list -> 'a1 -> 'a3 -> 'a3 option) -> base_id0 -> base_id0 list ->
  'a1 -> ('a2 * 'a3) -> ('a2 * 'a3) option

val dp_relate :
  (base_id0 list -> 'a1 -> base_id0 list option) -> (base_id0 list -> 'a2 ->
  base_id0 list option) -> base_id0 list -> ('a1 * 'a2) -> base_id0 list
  option

val dp_reuse :
  (base_id0 list -> 'a1 -> 'a1 -> 'a1) -> (base_id0 list -> 'a2 -> 'a2 -> 'a2)
  -> base_id0 list -> ('a1 * 'a2) -> ('a1 * 'a2) -> 'a1 * 'a2

val dp_eval_pred : status -> status -> status

type 'a tb =
| TBTop
| TBBot
| TBVal of 'a

val store_get_prod : 'a1 -> 'a2 -> 'a1 tb -> 'a2 tb -> ('a1 * 'a2) tb

val store_find : (Zarith_shim.z * 'a1) list -> Zarith_shim.z -> 'a1 option

val store_get : bool -> (Zarith_shim.z * 'a1) list -> Zarith_shim.z -> 'a1 tb

val store_set :
  (Zarith_shim.z * 'a1) list -> Zarith_shim.z -> 'a1 -> (Zarith_shim.z * 'a1)
  list

val drop_base : base_id0 -> (base_id0 * 'a1) list -> (base_id0 * 'a1) list

val drop_bases :
  base_id0 list -> (base_id0 * 'a1) list -> (base_id0 * 'a1) list

val keep_bases :
  base_id0 list -> (base_id0 * 'a1) list -> (base_id0 * 'a1) list

val lookup : (base_id0 * 'a1) list -> base_id0 -> 'a1 option

type cv_state = (base_id0 * itv0) list

val cv_join : cv_state -> cv_state -> cv_state

val cv_narrow : cv_state -> cv_state -> cv_state option

val cv_incl : cv_state -> cv_state -> bool

val itv_nz_status : itv0 -> status

val cv_extract : cv_state -> base_id0 -> itv0 option * status

val cv_assign :
  base_id0 -> base_id0 list -> itv0 -> cv_state -> cv_state option

val cv_havoc : base_id0 -> cv_state -> cv_state

val cv_enter : base_id0 list -> cv_state -> cv_state

val cv_relate : base_id0 list -> cv_state -> base_id0 list option

val cv_reuse : base_id0 list -> cv_state -> cv_state -> cv_state

type eq_state = (base_id0 * base_id0) list

val eq_mentions : base_id0 list -> (base_id0 * base_id0) -> bool

val eq_kill : base_id0 list -> eq_state -> eq_state

val eq_inside : base_id0 list -> eq_state -> eq_state

val pair_eqb : (base_id0 * base_id0) -> (base_id0 * base_id0) -> bool

val eq_join : eq_state -> eq_state -> eq_state

val eq_narrow : eq_state -> eq_state -> eq_state option

val eq_incl : eq_state -> eq_state -> bool

val eq_extract : eq_state -> base_id0 -> itv0 option * status

val eq_assign :
  base_id0 -> base_id0 list -> itv0 -> eq_state -> eq_state option

val eq_havoc : base_id0 -> eq_state -> eq_state

val eq_relate : base_id0 list -> eq_state -> base_id0 list option

val eq_reuse : base_id0 list -> eq_state -> eq_state -> eq_state

val eq_copy : base_id0 -> base_id0 -> eq_state -> eq_state

type taint_state = { t_all : bool; t_set : base_id0 list }

val taint_mem : taint_state -> base_id0 -> bool

val taint_add : base_id0 list -> taint_state -> taint_state

val taint_remove : base_id0 -> taint_state -> taint_state

val taint_join : taint_state -> taint_state -> taint_state

val taint_assign :
  base_id0 -> base_id0 list -> itv0 -> taint_state -> taint_state option

val taint_havoc_fixed : base_id0 -> taint_state -> taint_state

val taint_havoc_upstream : base_id0 -> taint_state -> taint_state

val taint_finalize : taint_state -> taint_state -> taint_state option

type perm = { p_read : bool; p_write : bool }

type mode = { m_current : perm; m_calls : perm }

val perm_all : perm

val perm_no : perm

val mode_default : mode

val mode_all : mode

val mode_none : mode

val perm_merge : (bool -> bool -> bool) -> perm -> perm -> perm

val mode_merge : (bool -> bool -> bool) -> mode -> mode -> mode

val mode_join : mode -> mode -> mode

val mode_narrow : mode -> mode -> mode

type mchar =
| Mr
| MR
| Mw
| MW
| Mother

val mchar_eqb : mchar -> mchar -> bool

val mode_of_chars : mchar list -> mode option

val mode_to_chars : mode -> mchar list

type fsuffix =
| FSBare
| FSMinus
| FSPlus of mchar list

val fmode_parse : fsuffix -> mode option

val fmode_print_upstream : mode -> fsuffix

val fmode_print_fixed : mode -> fsuffix

val is_write : mode -> bool

val is_read : mode -> bool

val rd_extract :
  'a2 -> ('a1 -> base_id0 -> 'a2 option * status) -> ('a1 * mode) option ->
  base_id0 -> 'a2 option * status

val rd_assign :
  (base_id0 -> base_id0 list -> 'a2 -> 'a1 -> 'a1 option) -> (base_id0 -> 'a1
  -> 'a1) -> base_id0 -> base_id0 list -> 'a2 -> ('a1 * mode) option ->
  ('a1 * mode) option option

val mode_lookup : (Zarith_shim.z * mode) list -> Zarith_shim.z -> mode option

val rd_start_with :
  ('a1 -> 'a1 option) -> ('a1 -> 'a1) -> mode option -> mode -> 'a1 ->
  ('a1 * mode) option option

val rd_start_call :
  (Zarith_shim.z * mode) list -> Zarith_shim.z -> ('a1 -> 'a1 option) -> ('a1
  -> 'a1) -> 'a1 -> ('a1 * mode) option -> ('a1 * mode) option option

val rd_finalize :
  ('a1 -> 'a1 -> 'a1 option) -> ('a1 * mode) option -> ('a1 * mode) option ->
  ('a1 * mode) option option

type reg = { r_name : Zarith_shim.z; r_enabled : bool;
             r_modes : (Zarith_shim.z * mode) list option; r_absent_top : 
             bool }

type cfg_entry = Zarith_shim.z * (Zarith_shim.z * mode) list option

val cfg_one_upstream : Zarith_shim.z -> reg -> cfg_entry list

val cfg_configure_upstream : Zarith_shim.z -> reg list -> cfg_entry list

val cfg_configure_fixed : Zarith_shim.z -> reg list -> cfg_entry list option

val api_status_inter : status -> status -> status option

val api_merge_ival :
  (itv0 option * status) -> (itv0 option * status) ->
  (itv0 * (reductness * reductness)) option * status

val api_eval_pred : status -> status -> status

val api_vp_narrow_cs : (itv0 * sign) -> (itv0 * sign) -> (itv0 * sign) option

val api_vp_join_cs : (itv0 * sign) -> (itv0 * sign) -> itv0 * sign

val api_narrow_truth_cs :
  (itv0 * itv0 truth) -> (sign * sign truth) -> (itv0 * sign) truth

val api_reduce_cs : (itv0 * sign) -> itv0 * sign

val api_ival_const : Zarith_shim.z -> itv0

val api_ival_range : Zarith_shim.z option -> Zarith_shim.z option -> itv0

val api_ival_join : itv0 -> itv0 -> itv0

val api_ival_narrow : itv0 -> itv0 -> itv0 option

val api_ival_mem : Zarith_shim.z -> itv0 -> bool

val api_sign_of_z : Zarith_shim.z -> sign

val api_ce_join :
  (cv_state * eq_state) -> (cv_state * eq_state) -> cv_state * eq_state

val api_ce_narrow :
  (cv_state * eq_state) -> (cv_state * eq_state) -> (cv_state * eq_state)
  option

val api_ce_incl : (cv_state * eq_state) -> (cv_state * eq_state) -> bool

val api_ce_extract :
  (cv_state * eq_state) -> base_id0 -> (itv0 * (reductness * reductness))
  option * status

val api_ce_assign :
  base_id0 -> base_id0 list -> itv0 -> (cv_state * eq_state) ->
  (cv_state * eq_state) option

val api_ce_havoc : base_id0 -> (cv_state * eq_state) -> cv_state * eq_state

val api_ce_relate :
  base_id0 list -> (cv_state * eq_state) -> base_id0 list option

val api_ce_reuse :
  base_id0 list -> (cv_state * eq_state) -> (cv_state * eq_state) ->
  cv_state * eq_state

val api_eq_copy : base_id0 -> base_id0 -> eq_state -> eq_state

val api_ct_assign :
  base_id0 -> base_id0 list -> itv0 -> (cv_state * taint_state) ->
  (cv_state * taint_state) option

val api_ct_join :
  (cv_state * taint_state) -> (cv_state * taint_state) ->
  cv_state * taint_state

val api_taint_mem : taint_state -> base_id0 -> bool

val api_taint_havoc_fixed : base_id0 -> taint_state -> taint_state

val api_taint_havoc_upstream : base_id0 -> taint_state -> taint_state

val api_store_get_prod_ce :
  cv_state tb -> eq_state tb -> (cv_state * eq_state) tb

val api_store_get_cv :
  bool -> (Zarith_shim.z * cv_state) list -> Zarith_shim.z -> cv_state tb

val api_store_set_cv :
  (Zarith_shim.z * cv_state) list -> Zarith_shim.z -> cv_state ->
  (Zarith_shim.z * cv_state) list

val api_mode_join : mode -> mode -> mode

val api_mode_narrow : mode -> mode -> mode

val api_mode_of_chars : mchar list -> mode option

val api_mode_to_chars : mode -> mchar list

val api_fmode_parse : fsuffix -> mode option

val api_fmode_print_upstream : mode -> fsuffix

val api_fmode_print_fixed : mode -> fsuffix

val api_rt_assign_fixed :
  base_id0 -> base_id0 list -> itv0 -> (taint_state * mode) option ->
  (taint_state * mode) option option

val api_rt_assign_upstream :
  base_id0 -> base_id0 list -> itv0 -> (taint_state * mode) option ->
  (taint_state * mode) option option

val api_rt_finalize :
  (taint_state * mode) option -> (taint_state * mode) option ->
  (taint_state * mode) option option

val start_formals_f :
  (base_id0 -> base_id0 list -> 'a2 -> 'a1 -> 'a1 option) ->
  ((base_id0 * base_id0 list) * 'a2) list -> 'a1 -> 'a1 option

val api_rc_start_call :
  (Zarith_shim.z * mode) list -> Zarith_shim.z -> ((base_id0 * base_id0
  list) * itv0) list -> base_id0 list -> (cv_state * mode) option ->
  (cv_state * mode) option option

val api_rc_extract :
  (cv_state * mode) option -> base_id0 -> itv0 option * status

val api_re_start_call :
  (Zarith_shim.z * mode) list -> Zarith_shim.z -> ((base_id0 * base_id0
  list) * itv0) list -> base_id0 list -> (eq_state * mode) option ->
  (eq_state * mode) option option

val api_re_extract :
  (eq_state * mode) option -> base_id0 -> itv0 option * status

val api_mode_lookup :
  (Zarith_shim.z * mode) list -> Zarith_shim.z -> mode option

val api_cfg_upstream : Zarith_shim.z -> reg list -> cfg_entry list

val api_cfg_fixed : Zarith_shim.z -> reg list -> cfg_entry list option

val api_exported_ops : Zarith_shim.z
