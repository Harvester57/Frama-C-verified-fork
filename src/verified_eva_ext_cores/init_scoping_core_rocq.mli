
val implb : bool -> bool -> bool

val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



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
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val concat : 'a1 list list -> 'a1 list

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

val min_le_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val max_ge_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val min_is_lower : Zarith_shim.z option -> Zarith_shim.z option -> bool

val max_is_greater : Zarith_shim.z option -> Zarith_shim.z option -> bool

val min_min :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val max_max :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val top : itv

val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val mem : Zarith_shim.z -> itv -> bool

val rem_is_included :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val is_included : itv -> itv -> bool

type flt = float

val flt_pos_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_min_fin : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

type fval =
| FNaN
| FItv of flt * flt * bool

val top0 : Zarith_shim.z -> Zarith_shim.z -> fval

val top_finite : Zarith_shim.z -> Zarith_shim.z -> fval

val join : itv -> itv -> itv

val is_included0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool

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

type v_flags = { v_init : bool; v_esc : bool }

val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool

val sorted_insert : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_remove : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_union :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_subset_b : Zarith_shim.z list -> Zarith_shim.z list -> bool

val bs_subset_b : base_set -> base_set -> bool

val bs_union : base_set -> base_set -> base_set

val cv_map_bases_list : (base_id * ival) list -> base_id list

val cv_map_bases : (base_id * ival) list -> base_set

val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val int_set_to_itv : int_set -> itv

val cv_bottom : cval

val cv_top : cval

val cv_singleton_zero : cval

val iv_is_included : ival -> ival -> bool

val cv_lat_iv_join : Zarith_shim.z -> ival -> ival -> ival option

val cv_map_is_included :
  (base_id * ival) list -> (base_id * ival) list -> bool

val cv_map_merge_opt :
  (ival -> ival -> ival option) -> (base_id * ival) list -> (base_id * ival)
  list -> (base_id * ival) list option

val cv_is_included : cval -> cval -> bool

val cv_join : Zarith_shim.z -> cval -> cval -> cval

type cval_or_uninit = { cvou_flags : v_flags; cvou_val : cval }

val cvou_bottom : cval_or_uninit

val cvou_uninitialized : cval_or_uninit

val cvou_zero : cval_or_uninit

val cvou_top : cval_or_uninit

val flags_is_included : v_flags -> v_flags -> bool

val flags_join : v_flags -> v_flags -> v_flags

val cvou_is_included : cval_or_uninit -> cval_or_uninit -> bool

val cvou_join :
  Zarith_shim.z -> cval_or_uninit -> cval_or_uninit -> cval_or_uninit

val am_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

val am_add :
  Zarith_shim.z -> 'a1 -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1)
  list

val am_remove :
  Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

val am_filter_map :
  (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list

val am_map :
  (Zarith_shim.z -> 'a1 -> 'a2) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list

val init_sc : Zarith_shim.z

type base_id0 = base_id

val base_null0 : base_id0

type base_set0 = base_set

val bs_empty : base_set0

val bs_singleton : base_id0 -> base_set0

val bs_mem_b : base_id0 -> base_set0 -> bool

val bs_union0 : base_set0 -> base_set0 -> base_set0

val bs_add : base_id0 -> base_set0 -> base_set0

val bs_remove_list : base_id0 list -> base_set0 -> base_set0

val bs_of_list : base_id0 list -> base_set0

type abs_cell = cval_or_uninit

val cell_bottom : abs_cell

val cell_uninit : abs_cell

val cell_zero : abs_cell

val cell_top : abs_cell

val cell_byte : Zarith_shim.z -> abs_cell

val cell_byte_range : Zarith_shim.z -> Zarith_shim.z -> abs_cell

val cell_top_byte : abs_cell

val cell_ptr : base_id0 -> Zarith_shim.z -> abs_cell

val cell_garbled : base_set0 -> abs_cell

val cell_join : abs_cell -> abs_cell -> abs_cell

val cval_mentions_base : base_id0 -> cval -> bool

val cell_mentions_base : base_id0 -> abs_cell -> bool

val cval_mentions_any : base_id0 list -> cval -> bool

val cell_mentions_any : base_id0 list -> abs_cell -> bool

val cval_remove_base : base_id0 -> cval -> cval

val cval_remove_bases : base_id0 list -> cval -> cval

val cell_mark_escaping : base_id0 list -> abs_cell -> abs_cell

type c_type =
| CTScalar of Zarith_shim.z * bool
| CTFloat of Zarith_shim.z
| CTPtr of c_type * bool
| CTVoidPtr
| CTFunPtr
| CTArray of c_type * Zarith_shim.z
| CTStruct of Zarith_shim.z * c_field_list
| CTUnion of Zarith_shim.z * c_member_list
| CTQual of bool * bool * c_type
and c_field_list =
| CFNil
| CFCons of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * bool * c_type
   * c_field_list
and c_member_list =
| CMNil
| CMCons of Zarith_shim.z * c_type * c_member_list

val c_type_size : Zarith_shim.z -> c_type -> Zarith_shim.z

val c_type_is_volatile : c_type -> bool

val c_type_has_volatile : c_type -> bool

val c_fields_have_volatile : c_field_list -> bool

val c_members_have_volatile : c_member_list -> bool

val c_type_is_fully_arithmetic : c_type -> bool

val c_fields_fully_arith : c_field_list -> bool

val c_members_fully_arith : c_member_list -> bool

val c_type_is_const : c_type -> bool

val c_type_unqual : c_type -> c_type

type c_init =
| CIZero
| CIPadding
| CIInt of Zarith_shim.z * Zarith_shim.z
| CIBitfield of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| CIPtr of base_id0 * Zarith_shim.z * Zarith_shim.z
| CIString of Zarith_shim.z list * Zarith_shim.z
| CICompound of c_init_list
| CIUnion of Zarith_shim.z * Zarith_shim.z * c_init * bool
| CIOpaque of abs_cell * Zarith_shim.z
and c_init_list =
| CINil
| CICons of Zarith_shim.z * c_init * c_init_list

type glob_decl = { gd_base : base_id0; gd_size : Zarith_shim.z;
                   gd_type : c_type; gd_readonly : bool; gd_volatile : 
                   bool; gd_extern : bool; gd_fc_mutable : bool;
                   gd_init : c_init option; gd_has_explicit_init : bool }

type padding_mode =
| PadInit
| PadUninit
| PadMaybeInit

type special_float_mode =
| SFAll
| SFNoNan
| SFFinite

type init_cfg = { ic_le : bool; ic_ptr_size : Zarith_shim.z;
                  ic_context_depth : Zarith_shim.z;
                  ic_context_width : Zarith_shim.z; ic_valid_pointers : 
                  bool; ic_alloc_returns_null : bool;
                  ic_padding_mode : padding_mode;
                  ic_special_float : special_float_mode;
                  ic_initialized_locals : bool }

val default_init_cfg : init_cfg

type base_kind =
| BKGlobal
| BKFormal
| BKLibTarget
| BKLocal of Zarith_shim.z
| BKDynamic

type block_mem = { bm_size : Zarith_shim.z; bm_default : abs_cell;
                   bm_bytes : (Zarith_shim.z * abs_cell) list;
                   bm_readonly : bool; bm_volatile : bool;
                   bm_kind : base_kind; bm_live : bool }

type call_frame = { cf_id : Zarith_shim.z;
                    cf_formals : (base_id0 * Zarith_shim.z) list;
                    cf_blocks : (base_id0 * Zarith_shim.z) list list }

type init_state = { st_next_base : Zarith_shim.z;
                    st_blocks : (base_id0 * block_mem) list;
                    st_frames : call_frame list; st_clob : base_set0;
                    st_bottom : bool }

val empty_init_state : init_state

val block_raw_byte : block_mem -> Zarith_shim.z -> abs_cell

val block_read_byte : block_mem -> Zarith_shim.z -> abs_cell

val block_write_byte_strong :
  Zarith_shim.z -> abs_cell -> block_mem -> block_mem

val block_write_byte_weak :
  Zarith_shim.z -> abs_cell -> block_mem -> block_mem

val state_find_block : base_id0 -> init_state -> block_mem option

val state_read_raw : init_state -> base_id0 -> Zarith_shim.z -> abs_cell

val state_read_byte : init_state -> base_id0 -> Zarith_shim.z -> abs_cell

val frame_local_ids : call_frame -> base_id0 list

val all_active_locals : init_state -> base_id0 list

val byte_of_int_le : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val byte_of_int_be :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val encode_int_bytes_aux :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int ->
  Zarith_shim.z list

val encode_int_bytes :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val block_write_bytes_list :
  Zarith_shim.z -> Zarith_shim.z list -> block_mem -> block_mem

val block_fill_cells_nat :
  Zarith_shim.z -> abs_cell -> int -> block_mem -> block_mem

val block_fill_cells :
  Zarith_shim.z -> Zarith_shim.z -> abs_cell -> block_mem -> block_mem

val byte_set_bit : Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z

val cell_set_bit : abs_cell -> Zarith_shim.z -> bool -> abs_cell

val write_bitfield_aux :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  int -> block_mem -> block_mem

val write_bitfield :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  block_mem -> block_mem

val padding_default_cell : padding_mode -> abs_cell

val apply_volatile_overlay :
  Zarith_shim.z -> Zarith_shim.z -> c_type -> block_mem -> block_mem

val apply_volatile_fields :
  Zarith_shim.z -> Zarith_shim.z -> c_field_list -> block_mem -> block_mem

val apply_volatile_members :
  Zarith_shim.z -> Zarith_shim.z -> c_member_list -> block_mem -> block_mem

val apply_c_init :
  init_cfg -> Zarith_shim.z -> c_init -> block_mem -> block_mem

val apply_c_init_list :
  init_cfg -> Zarith_shim.z -> c_init_list -> block_mem -> block_mem

val init_global_block : init_cfg -> glob_decl -> block_mem

val init_global : init_cfg -> glob_decl -> init_state -> init_state

val init_globals : init_cfg -> glob_decl list -> init_state -> init_state

val init_program : init_cfg -> glob_decl list -> init_state

val lib_entry_fval32 : special_float_mode -> fval

val lib_entry_fval64 : special_float_mode -> fval

val lib_entry_float_cell : special_float_mode -> Zarith_shim.z -> abs_cell

val is_fully_const : glob_decl -> bool

val lib_entry_padding_cell : padding_mode -> abs_cell

val state_alloc_lib_target : block_mem -> init_state -> base_id0 * init_state

val lib_entry_summary_cell : init_cfg -> c_type -> abs_cell

val iter_idx_nat :
  (Zarith_shim.z -> block_mem -> init_state -> block_mem * init_state) ->
  Zarith_shim.z -> int -> block_mem -> init_state -> block_mem * init_state

val lib_entry_init_type_rec :
  (c_type -> Zarith_shim.z -> block_mem -> init_state ->
  block_mem * init_state) option -> init_cfg -> c_type -> Zarith_shim.z ->
  block_mem -> init_state -> block_mem * init_state

val lib_entry_init_fields_rec :
  (c_type -> Zarith_shim.z -> block_mem -> init_state ->
  block_mem * init_state) option -> init_cfg -> c_field_list -> Zarith_shim.z
  -> block_mem -> init_state -> block_mem * init_state

val lib_entry_init_type :
  int -> init_cfg -> c_type -> Zarith_shim.z -> block_mem -> init_state ->
  block_mem * init_state

val lib_entry_depth_fuel : init_cfg -> int

val lib_entry_init_global : init_cfg -> glob_decl -> init_state -> init_state

val lib_entry_init_globals :
  init_cfg -> glob_decl list -> init_state -> init_state

type formal_decl = { fd_base : base_id0; fd_size : Zarith_shim.z;
                     fd_type : c_type }

val lib_entry_init_formal :
  init_cfg -> formal_decl -> init_state -> init_state

val lib_entry_init_formals :
  init_cfg -> formal_decl list -> init_state -> init_state

val lib_entry_program :
  init_cfg -> glob_decl list -> formal_decl list -> init_state

val cell_is_top_bs : abs_cell -> bool

val remember_bases_with_locals :
  base_set0 -> abs_cell -> init_state -> base_set0

val write_byte_strong :
  base_id0 -> Zarith_shim.z -> abs_cell -> init_state -> init_state

val write_byte_weak :
  base_set0 -> Zarith_shim.z -> abs_cell -> init_state -> init_state

val write_range_strong :
  base_id0 -> Zarith_shim.z -> Zarith_shim.z -> abs_cell -> init_state ->
  init_state

val block_fill_cells_weak_nat :
  Zarith_shim.z -> abs_cell -> int -> block_mem -> block_mem

val block_fill_cells_weak :
  Zarith_shim.z -> Zarith_shim.z -> abs_cell -> block_mem -> block_mem

val memset_bytes :
  base_set0 -> Zarith_shim.z -> Zarith_shim.z -> abs_cell -> bool ->
  init_state -> init_state

val block_copy_nat :
  block_mem -> Zarith_shim.z -> Zarith_shim.z -> int -> bool -> block_mem ->
  block_mem

val copy_bytes :
  base_id0 -> Zarith_shim.z -> base_set0 -> Zarith_shim.z -> Zarith_shim.z ->
  bool -> init_state -> init_state

val in_list_b : base_id0 -> base_id0 list -> bool

val block_mark_escaping : base_id0 list -> block_mem -> block_mem

val block_kill : block_mem -> block_mem

val top_addresses_of_locals : base_id0 list -> init_state -> init_state

val alloc_locals_list :
  init_cfg -> Zarith_shim.z -> Zarith_shim.z list -> init_state ->
  (base_id0 * Zarith_shim.z) list * init_state

val current_frame_id : init_state -> Zarith_shim.z

val enter_block_scope :
  init_cfg -> Zarith_shim.z list -> init_state -> (base_id0 * Zarith_shim.z)
  list * init_state

val leave_block_scope : init_state -> init_state

val unwind_blocks : int -> init_state -> init_state

val enter_call_frame :
  init_cfg -> Zarith_shim.z -> Zarith_shim.z list -> init_state ->
  (base_id0 * Zarith_shim.z) list * init_state

val leave_call_frame : init_state -> init_state

val subst_base : (base_id0 * base_id0) list -> base_id0 -> base_id0

val invert_subst : (base_id0 * base_id0) list -> (base_id0 * base_id0) list

val subst_base_set : (base_id0 * base_id0) list -> base_set0 -> base_set0

val cval_subst_bases : (base_id0 * base_id0) list -> cval -> cval

val cell_subst_bases : (base_id0 * base_id0) list -> abs_cell -> abs_cell

val block_subst_bases : (base_id0 * base_id0) list -> block_mem -> block_mem

val finalize_recursive_call :
  (base_id0 * base_id0) list -> base_set0 -> init_state -> init_state

val api_default_cfg : init_cfg

val api_empty_state : init_state

val api_encode_int_bytes :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val api_cell_byte : Zarith_shim.z -> abs_cell

val api_cell_zero : abs_cell

val api_cell_uninit : abs_cell

val api_cell_top_byte : abs_cell

val api_cell_ptr : base_id0 -> Zarith_shim.z -> abs_cell

val api_cell_garbled : base_set0 -> abs_cell

val api_bs_singleton : base_id0 -> base_set0

val api_bs_of_list : base_id0 list -> base_set0

val api_init_global : init_cfg -> glob_decl -> init_state -> init_state

val api_init_program : init_cfg -> glob_decl list -> init_state

val api_lib_entry_global : init_cfg -> glob_decl -> init_state -> init_state

val api_lib_entry_program :
  init_cfg -> glob_decl list -> formal_decl list -> init_state

val api_lib_entry_float64 : special_float_mode -> fval

val api_lib_entry_float32 : special_float_mode -> fval

val api_float64_allows_nan : fval -> bool

val api_float64_allows_inf : fval -> bool

val api_enter_block :
  init_cfg -> Zarith_shim.z list -> init_state -> (base_id0 * Zarith_shim.z)
  list * init_state

val api_leave_block : init_state -> init_state

val api_unwind_blocks : int -> init_state -> init_state

val api_enter_call :
  init_cfg -> Zarith_shim.z -> Zarith_shim.z list -> init_state ->
  (base_id0 * Zarith_shim.z) list * init_state

val api_leave_call : init_state -> init_state

val api_write_byte_strong :
  base_id0 -> Zarith_shim.z -> abs_cell -> init_state -> init_state

val api_write_byte_weak :
  base_set0 -> Zarith_shim.z -> abs_cell -> init_state -> init_state

val api_write_range_strong :
  base_id0 -> Zarith_shim.z -> Zarith_shim.z -> abs_cell -> init_state ->
  init_state

val api_memset_bytes :
  base_set0 -> Zarith_shim.z -> Zarith_shim.z -> abs_cell -> bool ->
  init_state -> init_state

val api_copy_bytes :
  base_id0 -> Zarith_shim.z -> base_set0 -> Zarith_shim.z -> Zarith_shim.z ->
  bool -> init_state -> init_state

val api_top_addresses_of_locals : base_id0 list -> init_state -> init_state

val api_finalize_recursive_call :
  (base_id0 * base_id0) list -> base_set0 -> init_state -> init_state

val api_read_byte : init_state -> base_id0 -> Zarith_shim.z -> abs_cell

val api_read_raw : init_state -> base_id0 -> Zarith_shim.z -> abs_cell

val api_is_bottom : init_state -> bool

val api_block_is_live : init_state -> base_id0 -> bool

val api_block_is_readonly : init_state -> base_id0 -> bool

val api_block_is_volatile : init_state -> base_id0 -> bool

val api_is_clobbered : init_state -> base_id0 -> bool

val api_cell_is_init : abs_cell -> bool

val api_cell_is_escaping : abs_cell -> bool

val api_cell_mentions_base : base_id0 -> abs_cell -> bool

val api_cell_singleton_byte : abs_cell -> Zarith_shim.z option

val api_cell_is_top_byte : abs_cell -> bool

val init_scoping_exported_ops : Zarith_shim.z
