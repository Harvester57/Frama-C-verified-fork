
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val app : 'a1 list -> 'a1 list -> 'a1 list



module Pos :
 sig
  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

  val to_nat : Zarith_shim.z -> int
 end

module Z :
 sig
  val to_nat : Zarith_shim.z -> int

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val nth : int -> 'a1 list -> 'a1 -> 'a1

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type status =
| STrue
| SFalse
| SUnknown

val status_eqb : status -> status -> bool

type alarm_kind =
| KDangling
| KUninit
| KValidRead
| KValidWrite
| KSignedOverflow
| KUnsignedOverflow
| KSignedDowncast
| KUnsignedDowncast
| KDivZero
| KShift
| KPtrCmp
| KPtrDowncast
| KSpecialFloat
| KInvalidPointer
| KInvalidBool

val kind_code : alarm_kind -> Zarith_shim.z

type alarm = { a_kind : alarm_kind; a_id : Zarith_shim.z }

val alarm_eqb : alarm -> alarm -> bool

type amap = (alarm * status) list

val find_m : alarm -> amap -> status option

val remove_m : alarm -> amap -> amap

val keys : amap -> alarm list

val build : (alarm -> status option) -> alarm list -> amap

val status_join : status -> status -> status

val status_inter : status -> status -> status option

type t =
| Just of amap
| AllBut of amap

val default : t -> status

val map_of : t -> amap

val with_map : t -> amap -> t

val none : t

val all : t

val find : alarm -> t -> status

val set : alarm -> status -> t -> t

val singleton : status -> alarm -> t

val is_empty : t -> bool

val merge_closed : (status -> status -> status option) -> t -> t -> bool

val merge_default : (status -> status -> status option) -> t -> t -> status

val merge_val :
  bool -> (status -> status -> status option) -> t -> t -> alarm -> status
  option

val merge_entry :
  bool -> (status -> status -> status option) -> t -> t -> alarm -> status
  option

val merge_keys : t -> t -> alarm list

val merge : bool -> (status -> status -> status option) -> t -> t -> t option

val union : t -> t -> t

val inter : t -> t -> t option

val combine : t -> t -> t

type 'a or_bottom =
| Bottom
| Value of 'a

val product_alarms : t -> t -> bool * t

val inter_list : t list -> t option

val dangling : Zarith_shim.z -> alarm

val uninit : Zarith_shim.z -> alarm

val close_deref : Zarith_shim.z -> t -> t

type 'a flagged = { fv : 'a or_bottom; finit : bool; fesc : bool }

val indeterminate_copy :
  Zarith_shim.z -> 'a1 or_bottom -> t -> 'a1 flagged * t

val emitted_expr : t -> t list -> bool * t

val emitted_lval : Zarith_shim.z -> t -> t list -> bool * t

type cval =
| CInt of Zarith_shim.z
| CPtr of Zarith_shim.z

type cstate = { cvars : (Zarith_shim.z * cval) list;
                clive : Zarith_shim.z list }

val lookup : Zarith_shim.z -> (Zarith_shim.z * cval) list -> cval option

val rm_var :
  Zarith_shim.z -> (Zarith_shim.z * cval) list -> (Zarith_shim.z * cval) list

val upd : Zarith_shim.z -> cval -> cstate -> cstate

val memb : Zarith_shim.z -> Zarith_shim.z list -> bool

val kill_block : Zarith_shim.z -> cstate -> cstate

val dangb : cstate -> Zarith_shim.z -> bool

type stmt =
| SAddr of Zarith_shim.z * Zarith_shim.z
| SNondetAddr of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| SCopy of Zarith_shim.z * Zarith_shim.z
| SFreeUnless of Zarith_shim.z * Zarith_shim.z
| SFreeMaybe of Zarith_shim.z
| SLeave of Zarith_shim.z

val free_of : Zarith_shim.z -> cstate -> cstate

val exec_c : stmt -> cstate list -> cstate list

type eqstate = (Zarith_shim.z * Zarith_shim.z) list

val mentions : Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) -> bool

val kill : Zarith_shim.z -> eqstate -> eqstate

val in_class : eqstate -> Zarith_shim.z -> bool

val exec_eq : stmt -> eqstate -> eqstate

val run_c : stmt list -> cstate list -> cstate list

val run_eq : stmt list -> eqstate -> eqstate

val cv_status : cstate list -> Zarith_shim.z -> status

val cv_lval : cstate list -> Zarith_shim.z -> t

type coop = eqstate -> Zarith_shim.z -> t

val eq_coop_upstream : coop

val eq_coop_fixed : coop

val read_alarms : coop -> cstate list -> eqstate -> Zarith_shim.z -> bool * t

type warn_flags = { w_signed_overflow : bool; w_unsigned_overflow : bool;
                    w_signed_downcast : bool; w_unsigned_downcast : bool;
                    w_pointer_downcast : bool; w_left_shift_negative : 
                    bool; w_right_shift_negative : bool;
                    w_invalid_pointer : bool; w_invalid_bool : bool;
                    w_special_float : Zarith_shim.z }

val kernel_defaults : warn_flags

val kind_enabled : warn_flags -> alarm_kind -> bool

type domset = { d_cvalue : bool; d_symlocs : bool; d_equality : bool;
                d_gauges : bool; d_octagon : bool }

val precision_domains : Zarith_shim.z -> domset

val slevel_table : Zarith_shim.z list

val table_get : Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z

type 'a opt = { o_val : 'a; o_is_set : bool; o_prev : 'a option }

val user_set : 'a1 -> 'a1 opt -> 'a1 opt

val prec_set :
  ('a1 -> 'a1 -> bool) -> 'a1 -> bool -> 'a1 -> 'a1 opt -> 'a1 opt

type 'a vopt = { v_val : 'a; v_is_set : bool; v_owned : bool }

val vuser_set : 'a1 -> 'a1 vopt -> 'a1 vopt

val vprec_set : 'a1 -> bool -> 'a1 -> 'a1 vopt -> 'a1 vopt

type shift_dir =
| ShLeft
| ShRight

val lhs_shift_msg_upstream : shift_dir -> shift_dir option

val lhs_shift_msg_fixed : shift_dir -> shift_dir option

type cli_opt =
| OEqualityThroughCalls
| OEqualityThroughCallsFunction
| OEqualityCall

val registered : cli_opt -> bool

val help_refers_upstream : cli_opt -> cli_opt list

val help_refers_fixed : cli_opt -> cli_opt list

type offs =
| OSet of Zarith_shim.z list
| OItv of Zarith_shim.z * Zarith_shim.z
| OTop

type bits =
| BTopAll
| BTopSet of Zarith_shim.z list
| BMap of (Zarith_shim.z * offs) list

val project_small_set : offs -> Zarith_shim.z list option

type view =
| VTopAll
| VTopBases of Zarith_shim.z list
| VMap of (Zarith_shim.z * Zarith_shim.z list option) list

val view_of_bits : bits -> view

type itab = { it_map : (Zarith_shim.z * Zarith_shim.z) list;
              it_next : Zarith_shim.z }

val it_find :
  Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z
  option

val null_base : Zarith_shim.z

val intern : Zarith_shim.z -> itab -> Zarith_shim.z * itab

val empty_itab : itab

val byte_itv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

type zone =
| ZBot
| ZTop
| ZItvs of ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list

val over : zone option -> zone

val under : zone option -> zone

type vinfo = { vi_size : Zarith_shim.z; vi_typ : Zarith_shim.z;
               vi_tracked : bool; vi_volatile : bool }

val covers_base :
  (Zarith_shim.z -> vinfo option) -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z list option -> Zarith_shim.z -> bool

type int_itv_native = { n_min : Zarith_shim.z option;
                        n_max : Zarith_shim.z option; n_rem : Zarith_shim.z;
                        n_modu : Zarith_shim.z }

type int_itv_core = { c_min : Zarith_shim.z option;
                      c_max : Zarith_shim.z option; c_rem : Zarith_shim.z;
                      c_modu : Zarith_shim.z }

val to_core : int_itv_native -> int_itv_core

val of_core : int_itv_core -> int_itv_native

type fval_native =
| NItv of Zarith_shim.z * Zarith_shim.z * bool
| NNaN

type fval_core =
| FItv of Zarith_shim.z * Zarith_shim.z * bool
| FNaN

val fval_to : fval_native -> fval_core

val fval_of : fval_core -> fval_native

val hull : Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z) option

type rmode =
| RNE
| RUP
| RDN
| RTZ

val enter_round : rmode -> rmode -> rmode * rmode

val leave_round : rmode -> rmode -> rmode

val stub : rmode -> rmode -> (rmode -> Zarith_shim.z) -> Zarith_shim.z * rmode

val api_none : t

val api_all : t

val api_find : alarm -> t -> status

val api_set : alarm -> status -> t -> t

val api_singleton : status -> alarm -> t

val api_is_empty : t -> bool

val api_union : t -> t -> t

val api_inter : t -> t -> t option

val api_combine : t -> t -> t

val api_status_join : status -> status -> status

val api_status_inter : status -> status -> status option

val api_dangling : Zarith_shim.z -> alarm

val api_uninit : Zarith_shim.z -> alarm

val api_close_deref : Zarith_shim.z -> t -> t

val api_copy_flags : Zarith_shim.z -> t -> (bool * bool) * t

val api_product_alarms : t -> t -> bool * t

val api_emitted_expr : t -> t list -> bool * t

val api_emitted_lval : Zarith_shim.z -> t -> t list -> bool * t

val api_exec_c : stmt -> cstate list -> cstate list

val api_run_c : stmt list -> cstate list -> cstate list

val api_run_eq : stmt list -> eqstate -> eqstate

val api_dangb : cstate -> Zarith_shim.z -> bool

val api_cv_status : cstate list -> Zarith_shim.z -> status

val api_in_class : eqstate -> Zarith_shim.z -> bool

val api_eq_coop : eqstate -> Zarith_shim.z -> t

val api_eq_coop_upstream : eqstate -> Zarith_shim.z -> t

val api_read_alarms : cstate list -> eqstate -> Zarith_shim.z -> bool * t

val api_read_alarms_upstream :
  cstate list -> eqstate -> Zarith_shim.z -> bool * t

val api_kernel_defaults : warn_flags

val api_kind_enabled : warn_flags -> alarm_kind -> bool

val api_precision_domains : Zarith_shim.z -> domset

val api_slevel_of_precision : Zarith_shim.z -> Zarith_shim.z

val api_prec_set :
  bool -> Zarith_shim.z -> Zarith_shim.z vopt -> Zarith_shim.z vopt

val api_prec_set_upstream :
  bool -> Zarith_shim.z -> Zarith_shim.z opt -> Zarith_shim.z opt

val api_user_set : Zarith_shim.z -> Zarith_shim.z vopt -> Zarith_shim.z vopt

val api_user_set_upstream :
  Zarith_shim.z -> Zarith_shim.z opt -> Zarith_shim.z opt

val api_lhs_shift_msg : shift_dir -> shift_dir option

val api_lhs_shift_msg_upstream : shift_dir -> shift_dir option

val api_help_refers : cli_opt -> cli_opt list

val api_help_refers_upstream : cli_opt -> cli_opt list

val api_registered : cli_opt -> bool

val api_view_of_bits : bits -> view

val api_intern : Zarith_shim.z -> itab -> Zarith_shim.z * itab

val api_empty_itab : itab

val api_byte_itv :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val api_over : zone option -> zone

val api_under : zone option -> zone

val api_covers_base :
  (Zarith_shim.z -> vinfo option) -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z list option -> Zarith_shim.z -> bool

val api_hull : Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z) option

val api_int_itv_to_core : int_itv_native -> int_itv_core

val api_int_itv_of_core : int_itv_core -> int_itv_native

val api_fval_to : fval_native -> fval_core

val api_fval_of : fval_core -> fval_native

val api_stub_mode : rmode -> rmode -> rmode
