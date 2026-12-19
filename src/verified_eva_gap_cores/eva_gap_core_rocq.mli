
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



module Nat :
 sig
  val leb : int -> int -> bool

  val ltb : int -> int -> bool

  val max : int -> int -> int
 end

module Pos :
 sig
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

  val to_nat : Zarith_shim.z -> int

  val of_succ_nat : int -> Zarith_shim.z
 end

module Coq_Pos :
 sig
  val pred_N : Zarith_shim.z -> Zarith_shim.z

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

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module N :
 sig
  val coq_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
 end

module Coq_N :
 sig
  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module Z :
 sig
  val to_nat : Zarith_shim.z -> int

  val of_nat : int -> Zarith_shim.z

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val odd : Zarith_shim.z -> bool

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val repeat : 'a1 -> int -> 'a1 list

val nth : int -> 'a1 list -> 'a1 -> 'a1

val firstn : int -> 'a1 list -> 'a1 list

val skipn : int -> 'a1 list -> 'a1 list

val rev : 'a1 list -> 'a1 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

val qeq_bool : q -> q -> bool

val qle_bool : q -> q -> bool

val qplus : q -> q -> q

val qmult : q -> q -> q

val qopp : q -> q

val qinv : q -> q

type itv = { min : Zarith_shim.z option; max0 : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

val min_le_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val max_ge_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val min_is_lower : Zarith_shim.z option -> Zarith_shim.z option -> bool

val max_is_greater : Zarith_shim.z option -> Zarith_shim.z option -> bool

val min_min :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val max_max :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val round_up_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_down_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val top : itv

val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val make_or_bottom :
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

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

type flt = binary_float

val flt_zero : Zarith_shim.z -> Zarith_shim.z -> bool -> flt

val flt_pos_zero : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_is_nan : Zarith_shim.z -> Zarith_shim.z -> flt -> bool

val flt_total_compare : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> int

val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

type fval =
| FNaN
| FItv of flt * flt * bool

type 'a or_bottom0 =
| Bottom0
| Value0 of 'a

val singleton : Zarith_shim.z -> Zarith_shim.z -> flt -> fval

val contains_pos_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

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

val is_insert : Zarith_shim.z -> int_set -> int_set

val is_mem : Zarith_shim.z -> int_set -> bool

val is_subset_aux : int_set -> int_set -> bool

val is_subset : int_set -> int_set -> bool

val is_union : int_set -> int_set -> int_set

val is_inter : int_set -> int_set -> int_set

val is_included0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool

val join0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val narrow0 :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom0

val iv_bottom : ival

val iv_top : ival

val iv_is_bottom : ival -> bool

val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool

val sorted_union :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_inter :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_subset_b : Zarith_shim.z list -> Zarith_shim.z list -> bool

val bs_mem_b : base_id -> base_set -> bool

val bs_subset_b : base_set -> base_set -> bool

val bs_union : base_set -> base_set -> base_set

val bs_inter : base_set -> base_set -> base_set

val cv_map_filter :
  (base_id -> bool) -> (base_id * ival) list -> (base_id * ival) list

val cv_map_bases_list : (base_id * ival) list -> base_id list

val cv_map_bases : (base_id * ival) list -> base_set

val ival_is_bottom_b : ival -> bool

val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val int_set_to_itv : int_set -> itv

val cv_bottom : cval

val iv_is_included : ival -> ival -> bool

val cv_lat_iv_join : Zarith_shim.z -> ival -> ival -> ival option

val iv_narrow : ival -> ival -> ival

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

val am_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

val am_add :
  Zarith_shim.z -> 'a1 -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1)
  list

val am_remove :
  Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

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

type pmem_cell = { pc_v : cval; pc_init : bool; pc_esc : bool }

val pmem_cell_bot : pmem_cell

val pmem_cell_top : origin -> pmem_cell

val pmem_cell_join : Zarith_shim.z -> pmem_cell -> pmem_cell -> pmem_cell

val pmem_cell_narrow : pmem_cell -> pmem_cell -> pmem_cell

val pmem_cell_is_included : pmem_cell -> pmem_cell -> bool

type pmem_binding = { pb_lo : Zarith_shim.z; pb_hi : Zarith_shim.z;
                      pb_cell : pmem_cell }

type pmem_base_map = pmem_binding list

type pmem_state =
| PMBot
| PMTop
| PMMap of (base_id * pmem_base_map) list

val pmem_binding_covers : Zarith_shim.z -> pmem_binding -> bool

val pmem_base_read_cell :
  Zarith_shim.z -> Zarith_shim.z -> pmem_base_map -> pmem_cell

val pmem_read :
  Zarith_shim.z -> base_id -> Zarith_shim.z -> pmem_state -> pmem_cell

val pmem_base_write :
  Zarith_shim.z -> Zarith_shim.z -> pmem_cell -> pmem_base_map ->
  pmem_base_map

val pmem_write :
  base_id -> Zarith_shim.z -> Zarith_shim.z -> pmem_cell -> pmem_state ->
  pmem_state

type garbled_mix = { gm_bases : base_set; gm_origin : origin }

val gm_join : garbled_mix -> garbled_mix -> garbled_mix

val gm_narrow : garbled_mix -> garbled_mix -> garbled_mix

val gm_is_included : garbled_mix -> garbled_mix -> bool

val ival_is_aligned : Zarith_shim.z -> ival -> bool

val ptr_is_aligned : Zarith_shim.z -> cval -> bool

val ival_assume_aligned : Zarith_shim.z -> Zarith_shim.z -> ival -> ival

type abs_range = { ar_base : base_id; ar_start : Zarith_shim.z;
                   ar_size : Zarith_shim.z }

val cval_add_base_ival : Zarith_shim.z -> base_id -> ival -> cval -> cval

val cval_find_base : base_id -> cval -> ival

val ival_shift_const : Zarith_shim.z -> Zarith_shim.z -> ival -> ival

val iv_equal : ival -> ival -> bool

val cval_remove_base : base_id -> cval -> cval

val fixed_convert_abs_targets :
  abs_range list -> Zarith_shim.z -> (base_id * Zarith_shim.z) list

val bits_convert_set_targets :
  Zarith_shim.z -> abs_range list -> Zarith_shim.z list -> cval -> cval

val bits_convert_itv_one :
  Zarith_shim.z -> abs_range list -> ival -> cval -> abs_range -> cval

val bits_convert_absolute_addresses :
  Zarith_shim.z -> abs_range list -> cval -> cval

val bits_remove_one : Zarith_shim.z -> cval -> abs_range -> cval

val bits_remove_absolute_addresses :
  Zarith_shim.z -> abs_range list -> cval -> cval

type ctype_shape =
| TScalar of Zarith_shim.z
| TArrayShape of ctype_shape * Zarith_shim.z
| TStructShape of ctype_fields
| TUnionShape of ctype_fields
and ctype_fields =
| CTFNil
| CTFCons of ctype_shape * ctype_fields

val ctype_shape_bits : ctype_shape -> Zarith_shim.z

val ctype_fields_sum : ctype_fields -> Zarith_shim.z

val ctype_fields_max : ctype_fields -> Zarith_shim.z

val final_empty_struct_exact : ctype_shape -> bool

val final_empty_struct_last : ctype_fields -> bool

type base_validity_ext =
| VEmpty
| VInvalid
| VKnown of Zarith_shim.z * Zarith_shim.z
| VUnknown of Zarith_shim.z * Zarith_shim.z
| VVariable of Zarith_shim.z * Zarith_shim.z

type access_kind =
| ARead of Zarith_shim.z
| AWrite of Zarith_shim.z
| AObjectPtr
| AAnyPtr

val is_empty_access : access_kind -> bool

val last_valid_offset_ext :
  bool -> Zarith_shim.z -> access_kind -> Zarith_shim.z

val valid_offset_bool :
  bool -> base_validity_ext -> access_kind -> Zarith_shim.z -> bool

val int_set_periodic_aux :
  Zarith_shim.z -> Zarith_shim.z -> int -> Zarith_shim.z list

val int_set_inject_periodic :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int_set

val fuse_runs_aux :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
  (Zarith_shim.z * Zarith_shim.z) list

val int_set_fuse_intervals : int_set -> (Zarith_shim.z * Zarith_shim.z) list

type bit_val =
| BOff
| BOn
| BBoth

type bit_op =
| BwOr
| BwAnd
| BwXor

val bit_op_forward : bit_op -> bit_val -> bit_val -> bit_val

val bit_op_backward : bit_op -> bit_val -> bool -> bit_val

type bit_mask = { bm_low : bit_val list; bm_sign : bit_val }

val bm_low_of_z_aux : Zarith_shim.z -> Zarith_shim.z -> int -> bit_val list

val bm_zip_low :
  bit_op -> bit_val -> bit_val -> bit_val list -> bit_val list -> bit_val list

val bm_forward : bit_op -> bit_mask -> bit_mask -> bit_mask

val bm_const_prefix_aux : bit_val list -> Zarith_shim.z * Zarith_shim.z

val bm_to_rem_modu : bit_mask -> Zarith_shim.z * Zarith_shim.z

val bm_min_unsigned : bit_val list -> Zarith_shim.z

val bm_max_unsigned : bit_val list -> Zarith_shim.z

val buggy_base_alignof_abs : Zarith_shim.z -> Zarith_shim.z

val fixed_base_alignof_abs : Zarith_shim.z -> Zarith_shim.z

val buggy_final_empty_struct_last : ctype_fields -> bool

val buggy_final_empty_struct : ctype_shape -> bool

val buggy_convert_abs_targets :
  abs_range list -> Zarith_shim.z -> (base_id * Zarith_shim.z) list

val buggy_int_set_complement_under :
  Zarith_shim.z -> Zarith_shim.z -> int_set -> (Zarith_shim.z * Zarith_shim.z)
  option

val fixed_int_set_complement_under :
  Zarith_shim.z -> Zarith_shim.z -> int_set -> (Zarith_shim.z * Zarith_shim.z)
  option

val buggy_int_set_scale : Zarith_shim.z -> int_set -> int_set

val fixed_int_set_scale : Zarith_shim.z -> int_set -> int_set

val bit_join : bit_val -> bit_val -> bit_val

val bit_narrow : bit_val -> bit_val -> bit_val option

val bit_is_included : bit_val -> bit_val -> bool

val bit_not : bit_val -> bit_val

type offsm_val =
| OVTop
| OVBits of Zarith_shim.z * bit_val list

val list_bit_join : bit_val list -> bit_val list -> bit_val list

val list_bit_narrow : bit_val list -> bit_val list -> bit_val list option

val list_bit_is_included : bit_val list -> bit_val list -> bool

val ov_join : offsm_val -> offsm_val -> offsm_val

val ov_narrow : offsm_val -> offsm_val -> offsm_val option

val ov_is_included : offsm_val -> offsm_val -> bool

val ov_inject_int : Zarith_shim.z -> Zarith_shim.z -> offsm_val

val ov_forward_unop : unop -> offsm_val -> offsm_val

val list_bit_binop : bit_op -> bit_val list -> bit_val list -> bit_val list

val ov_forward_binop : binop -> offsm_val -> offsm_val -> offsm_val

val ov_shift : bool -> bool -> Zarith_shim.z -> offsm_val -> offsm_val

val ov_forward_cast :
  Zarith_shim.z -> Zarith_shim.z -> bool -> offsm_val -> offsm_val

val list_bit_backward :
  bit_op -> bit_val list -> bit_val list -> bit_val list -> (bit_val
  list * bit_val list) option

val ov_backward_binop :
  binop -> offsm_val -> offsm_val -> offsm_val -> (offsm_val * offsm_val)
  option

type cval_offsm_prod = { cop_cv : cval; cop_ov : offsm_val }

val ov_of_int_set : Zarith_shim.z -> Zarith_shim.z list -> offsm_val

val ov_of_cval : Zarith_shim.z -> cval -> offsm_val

val cval_of_ov_u : offsm_val -> cval

val co_strengthen_offsm :
  Zarith_shim.z -> cval_offsm_prod -> cval_offsm_prod option

val co_strengthen_cval : cval_offsm_prod -> cval_offsm_prod

val co_mutual_reduce :
  Zarith_shim.z -> cval_offsm_prod -> cval_offsm_prod option

type thread_id = Zarith_shim.z

type mutex_id = Zarith_shim.z

type abs_mqueue = { amq_cap : Zarith_shim.z option; amq_payload : pmem_cell;
                    amq_min_len : Zarith_shim.z;
                    amq_max_len : Zarith_shim.z option }

val amq_send : Zarith_shim.z -> pmem_cell -> abs_mqueue -> abs_mqueue

val amq_recv : abs_mqueue -> pmem_cell * abs_mqueue

type irq_state = { irq_lock_level : Zarith_shim.z; irq_mutex_held : bool;
                   irq_cur_prio : Zarith_shim.z }

val irq_lock : irq_state -> irq_state

val irq_unlock : irq_state -> irq_state

val irq_can_preempt : irq_state -> Zarith_shim.z -> bool

type mutex_state = { ms_owner : thread_id option; ms_valid : bool }

val pthread_mutex_lock_op :
  thread_id -> mutex_state -> Zarith_shim.z * mutex_state

val pthread_mutex_unlock_op :
  thread_id -> mutex_state -> Zarith_shim.z * mutex_state

type interf_chunk = { ic_thread : thread_id; ic_locks : mutex_id list;
                      ic_base : base_id; ic_lo : Zarith_shim.z;
                      ic_hi : Zarith_shim.z; ic_cell : pmem_cell }

val locks_disjoint : mutex_id list -> mutex_id list -> bool

val chunk_overlaps : base_id -> Zarith_shim.z -> interf_chunk -> bool

val chunk_may_interfere :
  thread_id -> mutex_id list -> base_id -> Zarith_shim.z -> interf_chunk ->
  bool

val apply_interferences_multi :
  Zarith_shim.z -> thread_id -> mutex_id list -> base_id -> Zarith_shim.z ->
  interf_chunk list -> pmem_cell -> pmem_cell

type mt_fp_state = { fp_shared_bases : int_set; fp_threads : int_set;
                     fp_msg_queues : int_set }

val mt_fp_leb : mt_fp_state -> mt_fp_state -> bool

val mt_fp_join : mt_fp_state -> mt_fp_state -> mt_fp_state

val buggy_pthread_mutex_trylock : mutex_state -> Zarith_shim.z list

val fixed_pthread_mutex_trylock : bool -> mutex_state -> Zarith_shim.z list

val buggy_pthread_join_ret : cval -> cval -> cval

val fixed_pthread_join_ret : cval -> cval

type spec_assigns =
| SANothing
| SAAny
| SALocs of int_set

val apply_spec_cell :
  Zarith_shim.z -> base_id -> spec_assigns -> pmem_cell -> pmem_cell ->
  pmem_cell

type call_status =
| CSComplete
| CSPartial
| CSNoResults

val merge_call_status : call_status -> call_status -> call_status

type rec_action =
| RecUnroll of Zarith_shim.z
| RecUseSpec

val recursion_decide : Zarith_shim.z -> Zarith_shim.z -> rec_action

val signal_async_merge : Zarith_shim.z -> pmem_cell -> pmem_cell -> pmem_cell

type inout_state = { io_over_out : int_set; io_over_in : int_set;
                     io_under_out : int_set; io_op_in : int_set }

val zset_diff : int_set -> int_set -> int_set

val inout_join : inout_state -> inout_state -> inout_state

val inout_seq : inout_state -> inout_state -> inout_state

type sm_map = (base_id * pmem_cell) list

val sm_top : sm_map

val sm_find : base_id -> sm_map -> pmem_cell

val sm_remove : base_id -> sm_map -> sm_map

val sm_join : Zarith_shim.z -> sm_map -> sm_map -> sm_map

val sm_narrow : sm_map -> sm_map -> sm_map

val sm_is_included : sm_map -> sm_map -> bool

type sexp =
| SEConst of Zarith_shim.z
| SELval of Zarith_shim.z
| SEAddr of Zarith_shim.z
| SEBin of binop * sexp * sexp

type hce_key =
| HCELval of Zarith_shim.z
| HCEExp of sexp

val hce_of_exp : sexp -> hce_key

val sexp_height : sexp -> int

val hce_height_limit : int

type hce_kill_kind =
| HCEModified
| HCEDeleted

val sexp_replace :
  hce_kill_kind -> Zarith_shim.z -> sexp -> sexp -> sexp option

val split_ival_states : Zarith_shim.z -> ival -> ival list

type watch_spec =
| WPValue of cval
| WPCardinal of Zarith_shim.z

val cv_intersects_bool : cval -> cval -> bool

val watch_triggers : watch_spec -> cval -> bool

val base_set_remove_escaping : int_set -> base_set -> base_set

val cval_contains_escaping : int_set -> cval -> bool

val cval_strip_escaping : int_set -> cval -> cval

val cell_make_escaping : int_set -> pmem_cell -> pmem_cell

type rec_req_status =
| ReqValid
| ReqUnknown
| ReqInvalid

val buggy_recursion_check_spec : bool -> rec_req_status -> rec_req_status

val fixed_recursion_check_spec : bool -> rec_req_status -> rec_req_status

val buggy_inout_assign :
  bool -> bool -> Zarith_shim.z -> inout_state -> inout_state

val fixed_inout_assign :
  bool -> bool -> Zarith_shim.z -> inout_state -> inout_state

val buggy_inout_overwrite : int_set -> int_set -> inout_state -> inout_state

val fixed_inout_overwrite : int_set -> int_set -> inout_state -> inout_state

type sm_remove_target =
| SMRTop
| SMRBases of base_id list

type sm_remove_res =
| SMROk of sm_map
| SMRErrorTop

val sm_remove_list : base_id list -> sm_map -> sm_map

val buggy_sm_remove : sm_remove_target -> sm_map -> sm_remove_res

val fixed_sm_remove : sm_remove_target -> sm_map -> sm_remove_res

type domain_mode =
| DMDisabled
| DMEnabled
| DMRestricted of Zarith_shim.z

type pretty_res =
| PROk of Zarith_shim.z
| PRAssertFailure

val buggy_domain_mode_pretty : domain_mode -> pretty_res

val fixed_domain_mode_pretty : domain_mode -> pretty_res

val ceil_div_pos : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val auto_unroll_bound :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z option

type unroll_bucket =
| UnrollExact of int
| UnrollTail of int

val assign_unroll_bucket : int -> int -> unroll_bucket

type split_return_mode =
| SRNone
| SRFull
| SRValues of Zarith_shim.z list

type split_bucket =
| SBExact of Zarith_shim.z
| SBOther of Zarith_shim.z list
| SBAll

val z_in_list : Zarith_shim.z -> Zarith_shim.z list -> bool

val split_return_classify : split_return_mode -> Zarith_shim.z -> split_bucket

type z_itv = { zi_lo : Zarith_shim.z; zi_hi : Zarith_shim.z }

val split_return_extract_keys :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> z_itv list

val split_return_abstract : split_return_mode -> z_itv -> z_itv list

type slevel_dir =
| SDNone
| SDMerge
| SDLocal of Zarith_shim.z
| SDFull of Zarith_shim.z
| SDDefault

val slevel_step :
  Zarith_shim.z list -> slevel_dir -> ((Zarith_shim.z
  list * Zarith_shim.z) * bool) option

val z_itv_join : z_itv -> z_itv -> z_itv

val partition_insert_budgeted : int -> z_itv list -> z_itv -> z_itv list

val pph_apply_decision : bool -> z_itv -> z_itv -> z_itv list

type basic_loc =
| BLVar of Zarith_shim.z
| BLHeap of Zarith_shim.z
| BLInputMem

val basic_loc_eqb : basic_loc -> basic_loc -> bool

val bl_mem : basic_loc -> basic_loc list -> bool

val bl_union : basic_loc list -> basic_loc list -> basic_loc list

val bl_subset : basic_loc list -> basic_loc list -> bool

type pt_map = (basic_loc * basic_loc list) list

val pt_lookup : basic_loc -> pt_map -> basic_loc list

val pt_set : basic_loc -> basic_loc list -> pt_map -> pt_map

val pt_join : pt_map -> pt_map -> pt_map

val pt_included : pt_map -> pt_map -> bool

val pt_widen_is_fixpoint : pt_map -> pt_map -> bool

val pt_do_assignment :
  Zarith_shim.z option -> bool -> basic_loc list -> basic_loc -> pt_map ->
  pt_map

val pt_step_locs : pt_map -> basic_loc list -> basic_loc list

val recursive_locs_fuel : int -> pt_map -> basic_loc list -> basic_loc list

type basic_access =
| BAReads of basic_loc
| BAWritesTo of basic_loc * bool

val basic_edge_accesses :
  basic_loc list -> bool -> basic_loc list -> basic_access list

type eva_vertex_kind =
| EVLoopHead
| EVStmtStart
| EVInternal

val eva_wto_priority : eva_vertex_kind -> Zarith_shim.z

type wto_elem =
| WNode of Zarith_shim.z
| WComp of Zarith_shim.z * wto_elem list

type wto = wto_elem list

val wto_elem_flatten : wto_elem -> Zarith_shim.z list

val wto_flatten : wto -> Zarith_shim.z list

val wto_elem_heads : wto_elem -> Zarith_shim.z list

val wto_heads : wto -> Zarith_shim.z list

val wto_elem_index :
  Zarith_shim.z list -> Zarith_shim.z -> wto_elem -> Zarith_shim.z list option

val wto_index_of : wto -> Zarith_shim.z -> Zarith_shim.z list option

type widen_hints = Zarith_shim.z list

val wh_join : widen_hints -> widen_hints -> widen_hints

val find_upper_hint : widen_hints -> Zarith_shim.z -> Zarith_shim.z option

val widen_upper_with_hints :
  widen_hints -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val zpair_eqb :
  (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) -> bool

val zpair_mem :
  (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) list ->
  bool

val z_max_list : Zarith_shim.z list -> Zarith_shim.z

val glue_fix_49 :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val glue_fix_55 :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val glue_fix_68 :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val glue_fix_69 : bool -> bool -> bool -> bool

type vertex_rationing_mode =
| VRMReturnSplit
| VRMStmtRation
| VRMNoRation

val glue_fix_69_v2 :
  bool -> bool -> bool -> bool -> bool * vertex_rationing_mode

val glue_fix_70 :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) ->
  bool * (Zarith_shim.z * Zarith_shim.z) list

val glue_fix_71 : Zarith_shim.z option list -> Zarith_shim.z list

val glue_fix_72 :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val glue_fix_73 : bool -> bool -> bool -> bool

val glue_fix_74_incl : bool -> bool -> bool

val glue_fix_74_join :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
  list

val glue_fix_75 :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) list

val alloc_temps_from :
  Zarith_shim.z -> Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z) list

val glue_fix_77 :
  Zarith_shim.z list -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list

val glue_fix_78 :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val glue_fix_79 :
  bool -> Zarith_shim.z -> Zarith_shim.z -> bool * Zarith_shim.z

val glue_fix_83 : bool -> bool -> bool

val glue_fix_87 : bool -> bool -> bool -> bool

val glue_fix_87_norm_bool : Zarith_shim.z -> Zarith_shim.z

type logic_scalar_kind =
| LSKInt of Zarith_shim.z * bool * bool
| LSKFloat of Zarith_shim.z
| LSKPtr
| LSKLInt
| LSKLReal
| LSKOther

val glue_fix_87_v2 : bool -> logic_scalar_kind -> logic_scalar_kind -> bool

type bool_cast_input =
| BCISet of Zarith_shim.z list
| BCIAbstract of bool * bool

val glue_fix_87_norm_bool_v2 : bool_cast_input -> Zarith_shim.z list

val glue_fix_88 : bool -> bool -> bool

val glue_fix_90 : bool -> bool -> bool

val glue_fix_94 : bool -> bool -> bool * bool

val glue_fix_95 :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val glue_fix_96 : bool -> bool -> Zarith_shim.z -> Zarith_shim.z

val glue_fix_100 : bool -> bool -> bool -> bool -> bool

val glue_fix_101 : Zarith_shim.z list -> bool -> Zarith_shim.z list

val glue_fix_103 :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val glue_fix_124 : bool -> bool -> bool -> Zarith_shim.z

type postcond_kf_kind =
| PKLeaf
| PKBody
| PKBuiltin
| PKUseSpec

val glue_fix_124_v2 : postcond_kf_kind -> bool -> bool -> Zarith_shim.z

val z_mem : Zarith_shim.z -> Zarith_shim.z list -> bool

val z_disjoint_b : Zarith_shim.z list -> Zarith_shim.z list -> bool

type sl_binding = { sle_key : Zarith_shim.z; sle_lo : Zarith_shim.z;
                    sle_hi : Zarith_shim.z;
                    sle_dep_bases : Zarith_shim.z list;
                    sle_val_bases : Zarith_shim.z list }

type sl_state = sl_binding list

val sl_extract_with_alarms :
  sl_state -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option * bool

val sl_binding_keep : Zarith_shim.z list -> sl_binding -> bool

val sl_remove_bases : Zarith_shim.z list -> sl_state -> sl_state

val sl_free_dispatch : Zarith_shim.z list option -> sl_state -> sl_state

val sl_leave_scope : Zarith_shim.z list -> sl_state -> sl_state

type eqk_ty =
| EKTyInt of Zarith_shim.z * bool
| EKTyFloat32
| EKTyFloat64
| EKTyPtr

type eqk_unop =
| EKUNeg
| EKUBNot
| EKULNot

type eqk_binop =
| EKBPlusA
| EKBMinusA
| EKBMult
| EKBDiv
| EKBMod
| EKBBAnd
| EKBBOx
| EKBBOr
| EKBLt
| EKBLe
| EKBGt
| EKBGe
| EKBEq
| EKBNe
| EKBPlusPI
| EKBMinusPI

type eqk_offset =
| EKOffNo
| EKOffField of Zarith_shim.z * eqk_offset
| EKOffIndex of eqk_expr * Zarith_shim.z * eqk_offset
and eqk_lval =
| EKLVar of Zarith_shim.z * eqk_offset * eqk_ty
| EKLMem of eqk_expr * eqk_offset * eqk_ty
and eqk_expr =
| EKConstInt of Zarith_shim.z * Zarith_shim.z * bool
| EKConstF32 of Zarith_shim.z
| EKConstF64 of Zarith_shim.z
| EKLval of eqk_lval
| EKAddrOf of eqk_lval
| EKStartOf of eqk_lval
| EKUnop of eqk_unop * eqk_expr * eqk_ty
| EKBinop of eqk_binop * eqk_expr * eqk_expr * eqk_ty
| EKCast of eqk_ty * eqk_expr

val encode_bool_z : bool -> Zarith_shim.z

val encode_eqk_ty_k : eqk_ty -> Zarith_shim.z list -> Zarith_shim.z list

val encode_eqk_unop : eqk_unop -> Zarith_shim.z

val encode_eqk_binop : eqk_binop -> Zarith_shim.z

val encode_eqk_expr_k : eqk_expr -> Zarith_shim.z list -> Zarith_shim.z list

val encode_eqk_lval_k : eqk_lval -> Zarith_shim.z list -> Zarith_shim.z list

val encode_eqk_offset_k :
  eqk_offset -> Zarith_shim.z list -> Zarith_shim.z list

val encode_eqk_expr : eqk_expr -> Zarith_shim.z list

val encode_eqk_lval : eqk_lval -> Zarith_shim.z list

val encode_eqk_offset : eqk_offset -> Zarith_shim.z list

val zlist_eqb : Zarith_shim.z list -> Zarith_shim.z list -> bool

val eqk_expr_key_eqb : eqk_expr -> eqk_expr -> bool

val ascii_lower : Zarith_shim.z -> Zarith_shim.z

val numerors_classify_str_bytes : Zarith_shim.z list -> Zarith_shim.z

type num_literal =
| NLFinite of bool * Zarith_shim.z * bool * Zarith_shim.z
| NLInf of bool
| NLNaN
| NLInvalid

val z_pos_pow : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val scale_q_by_base_exp : Zarith_shim.z -> bool -> Zarith_shim.z -> q

val num_literal_to_q : num_literal -> q option

val numerors_rational_of_string_guard : num_literal -> (q * q) option

type rat_str_lit =
| RSLDec of bool * Zarith_shim.z * Zarith_shim.z
| RSLHex of bool * Zarith_shim.z * Zarith_shim.z
| RSLDecHugeExp of bool * Zarith_shim.z
| RSLDecTinyExp of bool * Zarith_shim.z
| RSLInvalid

val buggy_rational_of_string : rat_str_lit -> q option

val fixed_rational_of_string : rat_str_lit -> q option

type numerors_const_input =
| NCNonReal
| NCRealFloat of num_literal
| NCRealStr of Zarith_shim.z list * num_literal

type numerors_const_res =
| NCRTop
| NCRExactNoErr of q
| NCRExactWithRound of q

val numerors_eval_constant : numerors_const_input -> numerors_const_res

type ext_q =
| EQNegInf
| EQFin of q
| EQPosInf
| EQNaN

val eq_is_valid : ext_q -> bool

val eq_leb : ext_q -> ext_q -> bool

val eq_ltb : ext_q -> ext_q -> bool

val eq_min : ext_q -> ext_q -> ext_q

val eq_max : ext_q -> ext_q -> ext_q

val eq_neg : ext_q -> ext_q

val eq_add : ext_q -> ext_q -> ext_q

val eq_sub : ext_q -> ext_q -> ext_q

val q_sgn : q -> Zarith_shim.z

val eq_mul : ext_q -> ext_q -> ext_q

val eq_div : ext_q -> ext_q -> ext_q

type field_itv = { fi_lo : ext_q; fi_hi : ext_q }

val fi_top : field_itv

val fi_between : ext_q -> ext_q -> field_itv

val fi_is_included : field_itv -> field_itv -> bool

val fi_join : field_itv -> field_itv -> field_itv

val fi_narrow : field_itv -> field_itv -> field_itv option

val fi_neg : field_itv -> field_itv

val fi_add : field_itv -> field_itv -> field_itv

val fi_sub : field_itv -> field_itv -> field_itv

val eq_min4 : ext_q -> ext_q -> ext_q -> ext_q -> ext_q

val eq_max4 : ext_q -> ext_q -> ext_q -> ext_q -> ext_q

val fi_mul : field_itv -> field_itv -> field_itv

val fi_div : field_itv -> field_itv -> field_itv

val fi_backward_lt : field_itv -> field_itv -> field_itv option

val fi_backward_gt : field_itv -> field_itv -> field_itv option

val fi_sqrt : field_itv -> field_itv

val api_base_alignof_abs : Zarith_shim.z -> Zarith_shim.z

val api_convert_abs_targets :
  abs_range list -> Zarith_shim.z -> (base_id * Zarith_shim.z) list

val api_int_set_complement_under :
  Zarith_shim.z -> Zarith_shim.z -> int_set -> (Zarith_shim.z * Zarith_shim.z)
  option

val api_int_set_scale : Zarith_shim.z -> int_set -> int_set

val api_pmem_cell_join : Zarith_shim.z -> pmem_cell -> pmem_cell -> pmem_cell

val api_pmem_cell_narrow : pmem_cell -> pmem_cell -> pmem_cell

val api_pmem_cell_is_included : pmem_cell -> pmem_cell -> bool

val api_pmem_read :
  Zarith_shim.z -> base_id -> Zarith_shim.z -> pmem_state -> pmem_cell

val api_pmem_write :
  base_id -> Zarith_shim.z -> Zarith_shim.z -> pmem_cell -> pmem_state ->
  pmem_state

val api_gm_join : garbled_mix -> garbled_mix -> garbled_mix

val api_gm_narrow : garbled_mix -> garbled_mix -> garbled_mix

val api_gm_is_included : garbled_mix -> garbled_mix -> bool

val api_ptr_is_aligned : Zarith_shim.z -> cval -> bool

val api_ival_assume_aligned : Zarith_shim.z -> Zarith_shim.z -> ival -> ival

val api_bits_convert_absolute :
  Zarith_shim.z -> abs_range list -> cval -> cval

val api_bits_remove_absolute : Zarith_shim.z -> abs_range list -> cval -> cval

val api_final_empty_struct : ctype_shape -> bool

val api_valid_offset :
  bool -> base_validity_ext -> access_kind -> Zarith_shim.z -> bool

val api_int_set_periodic :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int_set

val api_int_set_fuse : int_set -> (Zarith_shim.z * Zarith_shim.z) list

val api_bm_forward : bit_op -> bit_mask -> bit_mask -> bit_mask

val api_bm_to_rem_modu : bit_mask -> Zarith_shim.z * Zarith_shim.z

val api_ov_join : offsm_val -> offsm_val -> offsm_val

val api_ov_narrow : offsm_val -> offsm_val -> offsm_val option

val api_ov_is_included : offsm_val -> offsm_val -> bool

val api_ov_inject_int : Zarith_shim.z -> Zarith_shim.z -> offsm_val

val api_ov_forward_unop : unop -> offsm_val -> offsm_val

val api_ov_forward_binop : binop -> offsm_val -> offsm_val -> offsm_val

val api_ov_shift : bool -> bool -> Zarith_shim.z -> offsm_val -> offsm_val

val api_ov_forward_cast :
  Zarith_shim.z -> Zarith_shim.z -> bool -> offsm_val -> offsm_val

val api_ov_backward_binop :
  binop -> offsm_val -> offsm_val -> offsm_val -> (offsm_val * offsm_val)
  option

val api_co_mutual_reduce :
  Zarith_shim.z -> cval_offsm_prod -> cval_offsm_prod option

val api_amq_send : Zarith_shim.z -> pmem_cell -> abs_mqueue -> abs_mqueue

val api_amq_recv : abs_mqueue -> pmem_cell * abs_mqueue

val api_irq_lock : irq_state -> irq_state

val api_irq_unlock : irq_state -> irq_state

val api_irq_can_preempt : irq_state -> Zarith_shim.z -> bool

val api_pthread_mutex_lock :
  thread_id -> mutex_state -> Zarith_shim.z * mutex_state

val api_pthread_mutex_unlock :
  thread_id -> mutex_state -> Zarith_shim.z * mutex_state

val api_pthread_mutex_trylock : bool -> mutex_state -> Zarith_shim.z list

val api_pthread_join_ret : cval -> cval

val api_apply_interferences_multi :
  Zarith_shim.z -> thread_id -> mutex_id list -> base_id -> Zarith_shim.z ->
  interf_chunk list -> pmem_cell -> pmem_cell

val api_mt_fp_join : mt_fp_state -> mt_fp_state -> mt_fp_state

val api_mt_fp_leb : mt_fp_state -> mt_fp_state -> bool

val api_apply_spec_cell :
  Zarith_shim.z -> base_id -> spec_assigns -> pmem_cell -> pmem_cell ->
  pmem_cell

val api_merge_call_status : call_status -> call_status -> call_status

val api_recursion_decide : Zarith_shim.z -> Zarith_shim.z -> rec_action

val api_recursion_check_spec : bool -> rec_req_status -> rec_req_status

val api_signal_async_merge :
  Zarith_shim.z -> pmem_cell -> pmem_cell -> pmem_cell

val api_inout_join : inout_state -> inout_state -> inout_state

val api_inout_seq : inout_state -> inout_state -> inout_state

val api_inout_assign :
  bool -> bool -> Zarith_shim.z -> inout_state -> inout_state

val api_inout_overwrite : int_set -> int_set -> inout_state -> inout_state

val api_sm_find : base_id -> sm_map -> pmem_cell

val api_sm_join : Zarith_shim.z -> sm_map -> sm_map -> sm_map

val api_sm_narrow : sm_map -> sm_map -> sm_map

val api_sm_is_included : sm_map -> sm_map -> bool

val api_sm_remove : sm_remove_target -> sm_map -> sm_remove_res

val api_domain_mode_pretty : domain_mode -> pretty_res

val api_hce_of_exp : sexp -> hce_key

val api_sexp_replace :
  hce_kill_kind -> Zarith_shim.z -> sexp -> sexp -> sexp option

val api_split_ival_states : Zarith_shim.z -> ival -> ival list

val api_watch_triggers : watch_spec -> cval -> bool

val api_cell_make_escaping : int_set -> pmem_cell -> pmem_cell

val api_auto_unroll_bound :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z option

val api_assign_unroll_bucket : int -> int -> unroll_bucket

val api_split_return_classify :
  split_return_mode -> Zarith_shim.z -> split_bucket

val api_split_return_abstract : split_return_mode -> z_itv -> z_itv list

val api_slevel_step :
  Zarith_shim.z list -> slevel_dir -> ((Zarith_shim.z
  list * Zarith_shim.z) * bool) option

val api_partition_insert_budgeted : int -> z_itv list -> z_itv -> z_itv list

val api_pph_apply_decision : bool -> z_itv -> z_itv -> z_itv list

val api_pt_lookup : basic_loc -> pt_map -> basic_loc list

val api_pt_join : pt_map -> pt_map -> pt_map

val api_pt_included : pt_map -> pt_map -> bool

val api_pt_widen_is_fixpoint : pt_map -> pt_map -> bool

val api_pt_do_assignment :
  Zarith_shim.z option -> bool -> basic_loc list -> basic_loc -> pt_map ->
  pt_map

val api_recursive_locs_fuel :
  int -> pt_map -> basic_loc list -> basic_loc list

val api_basic_edge_accesses :
  basic_loc list -> bool -> basic_loc list -> basic_access list

val api_eva_wto_priority : eva_vertex_kind -> Zarith_shim.z

val api_wto_flatten : wto -> Zarith_shim.z list

val api_wto_heads : wto -> Zarith_shim.z list

val api_wto_index_of : wto -> Zarith_shim.z -> Zarith_shim.z list option

val api_wh_join : widen_hints -> widen_hints -> widen_hints

val api_find_upper_hint : widen_hints -> Zarith_shim.z -> Zarith_shim.z option

val api_widen_upper_with_hints :
  widen_hints -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_glue_fix_49 :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val api_glue_fix_55 :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val api_glue_fix_68 :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val api_glue_fix_69 : bool -> bool -> bool -> bool

val api_glue_fix_69_v2 :
  bool -> bool -> bool -> bool -> bool * vertex_rationing_mode

val api_glue_fix_70 :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) ->
  bool * (Zarith_shim.z * Zarith_shim.z) list

val api_glue_fix_71 : Zarith_shim.z option list -> Zarith_shim.z list

val api_glue_fix_72 :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val api_glue_fix_73 : bool -> bool -> bool -> bool

val api_glue_fix_74 : bool -> bool -> bool

val api_glue_fix_74_join :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
  list

val api_glue_fix_75 :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) list

val api_glue_fix_77 :
  Zarith_shim.z list -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list

val api_glue_fix_78 :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val api_glue_fix_79 :
  bool -> Zarith_shim.z -> Zarith_shim.z -> bool * Zarith_shim.z

val api_glue_fix_83 : bool -> bool -> bool

val api_glue_fix_87 : bool -> bool -> bool -> bool

val api_glue_fix_87_v2 :
  bool -> logic_scalar_kind -> logic_scalar_kind -> bool

val api_glue_fix_87_norm_bool : Zarith_shim.z -> Zarith_shim.z

val api_glue_fix_87_norm_bool_v2 : bool_cast_input -> Zarith_shim.z list

val api_glue_fix_88 : bool -> bool -> bool

val api_glue_fix_90 : bool -> bool -> bool

val api_glue_fix_94 : bool -> bool -> bool * bool

val api_glue_fix_95 :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_glue_fix_96 : bool -> bool -> Zarith_shim.z -> Zarith_shim.z

val api_glue_fix_100 : bool -> bool -> bool -> bool -> bool

val api_glue_fix_101 : Zarith_shim.z list -> bool -> Zarith_shim.z list

val api_glue_fix_103 :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val api_glue_fix_124 : bool -> bool -> bool -> Zarith_shim.z

val api_glue_fix_124_v2 : postcond_kf_kind -> bool -> bool -> Zarith_shim.z

val api_sl_extract_with_alarms :
  sl_state -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option * bool

val api_sl_remove_bases : Zarith_shim.z list -> sl_state -> sl_state

val api_sl_free_dispatch : Zarith_shim.z list option -> sl_state -> sl_state

val api_sl_leave_scope : Zarith_shim.z list -> sl_state -> sl_state

val api_encode_eqk_expr : eqk_expr -> Zarith_shim.z list

val api_encode_eqk_lval : eqk_lval -> Zarith_shim.z list

val api_encode_eqk_offset : eqk_offset -> Zarith_shim.z list

val api_eqk_expr_key_eqb : eqk_expr -> eqk_expr -> bool

val api_numerors_classify_str_bytes : Zarith_shim.z list -> Zarith_shim.z

val api_num_literal_to_q : num_literal -> q option

val api_numerors_rational_of_string_guard : num_literal -> (q * q) option

val api_numerors_eval_constant : numerors_const_input -> numerors_const_res

val api_rational_of_string : rat_str_lit -> q option

val api_fi_between : ext_q -> ext_q -> field_itv

val api_fi_is_included : field_itv -> field_itv -> bool

val api_fi_join : field_itv -> field_itv -> field_itv

val api_fi_narrow : field_itv -> field_itv -> field_itv option

val api_fi_neg : field_itv -> field_itv

val api_fi_add : field_itv -> field_itv -> field_itv

val api_fi_sub : field_itv -> field_itv -> field_itv

val api_fi_mul : field_itv -> field_itv -> field_itv

val api_fi_div : field_itv -> field_itv -> field_itv

val api_fi_sqrt : field_itv -> field_itv

val api_fi_backward_lt : field_itv -> field_itv -> field_itv option

val api_fi_backward_gt : field_itv -> field_itv -> field_itv option

val api_base_alignof_abs_upstream : Zarith_shim.z -> Zarith_shim.z

val api_final_empty_struct_upstream : ctype_shape -> bool

val api_convert_abs_targets_upstream :
  abs_range list -> Zarith_shim.z -> (base_id * Zarith_shim.z) list

val api_int_set_complement_under_upstream :
  Zarith_shim.z -> Zarith_shim.z -> int_set -> (Zarith_shim.z * Zarith_shim.z)
  option

val api_int_set_scale_upstream : Zarith_shim.z -> int_set -> int_set

val api_pthread_mutex_trylock_upstream : mutex_state -> Zarith_shim.z list

val api_pthread_join_ret_upstream : cval -> cval -> cval

val api_recursion_check_spec_upstream :
  bool -> rec_req_status -> rec_req_status

val api_inout_assign_upstream :
  bool -> bool -> Zarith_shim.z -> inout_state -> inout_state

val api_inout_overwrite_upstream :
  int_set -> int_set -> inout_state -> inout_state

val api_sm_remove_upstream : sm_remove_target -> sm_map -> sm_remove_res

val api_domain_mode_pretty_upstream : domain_mode -> pretty_res

val api_rational_of_string_upstream : rat_str_lit -> q option
