
val implb : bool -> bool -> bool

val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



module Nat :
 sig
  val eqb : int -> int -> bool

  val leb : int -> int -> bool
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

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

  val to_nat : Zarith_shim.z -> int

  val of_succ_nat : int -> Zarith_shim.z
 end

module N :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Z :
 sig
  val to_nat : Zarith_shim.z -> int

  val of_nat : int -> Zarith_shim.z

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val seq : int -> int -> int list

val repeat : 'a1 -> int -> 'a1 list

val nth : int -> 'a1 list -> 'a1 -> 'a1

val firstn : int -> 'a1 list -> 'a1 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

type contract_assumes = bool list

val contract_get_assumes : contract_assumes -> int -> bool

val list_set_bool : bool list -> int -> bool -> bool list

val contract_set_assumes : contract_assumes -> int -> bool -> contract_assumes

val partial_count_aux :
  contract_assumes -> int list -> Zarith_shim.z -> Zarith_shim.z

val partial_count_behaviors : contract_assumes -> int list -> Zarith_shim.z

val partial_count_behaviors_upstream :
  contract_assumes -> int list -> Zarith_shim.z

val check_complete_with :
  (contract_assumes -> int list -> Zarith_shim.z) -> contract_assumes -> int
  list -> bool

val check_disjoint_with :
  (contract_assumes -> int list -> Zarith_shim.z) -> contract_assumes -> int
  list -> bool

val check_complete : contract_assumes -> int list -> bool

val check_disjoint : contract_assumes -> int list -> bool

type behavior_eval = { bhv_assumes : bool; bhv_requires : bool;
                       bhv_ensures : bool }

val eval_contract_pre :
  bool -> behavior_eval list -> int list list -> int list list -> bool

val eval_contract_post : bool -> behavior_eval list -> bool

type at_entry = { at_occ : int; at_syn : int; at_pre_val : bool }

val at_lookup_by_occ : at_entry list -> int -> bool option

val at_eval_verified : at_entry list -> int -> int -> bool -> bool

val at_last_occ_for_syn : at_entry list -> int -> (int * bool) option

val at_eval_upstream : at_entry list -> int -> int -> bool -> bool

val at_flat_index :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val at_flat_write_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val at_multivar_roundtrip_ok :
  (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z) -> (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z) -> Zarith_shim.z -> Zarith_shim.z -> bool

val gmp_old_verified : (int * Zarith_shim.z) list -> Zarith_shim.z list

val assoc_nat_z : (int * Zarith_shim.z) list -> int -> Zarith_shim.z option

val gmp_old_upstream_aux :
  (int * Zarith_shim.z) list -> (int * Zarith_shim.z) list -> Zarith_shim.z
  list

val gmp_old_upstream : (int * Zarith_shim.z) list -> Zarith_shim.z list

type ctrl_frame =
| FLoop of int list
| FSwitch of int list

val frame_locals : ctrl_frame -> int list

val continue_delete_vars : ctrl_frame list -> int list

val continue_delete_vars_upstream : ctrl_frame list -> int list

val call_callee_sees_init : bool -> bool -> bool

val call_after_init : bool -> bool -> bool

val call_init_verified : bool -> bool * bool

val call_init_upstream : bool -> bool * bool

type c_arith_ty =
| TyU32
| TyI32
| TyI64
| TyGmp

val c_arith_ty_eqb : c_arith_ty -> c_arith_ty -> bool

val ty_fits : c_arith_ty -> Zarith_shim.z -> Zarith_shim.z -> bool

val select_body_ty :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> c_arith_ty

val eval_add_in_ty :
  c_arith_ty -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val eval_pred_add_lt :
  c_arith_ty -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val logic_fn_body_ty_verified :
  c_arith_ty -> Zarith_shim.z -> Zarith_shim.z -> c_arith_ty -> Zarith_shim.z
  -> Zarith_shim.z -> Zarith_shim.z -> c_arith_ty

val logic_fn_body_ty_upstream :
  c_arith_ty -> Zarith_shim.z -> Zarith_shim.z -> c_arith_ty -> Zarith_shim.z
  -> Zarith_shim.z -> Zarith_shim.z -> c_arith_ty

val spec_half_odd_b : Zarith_shim.z -> bool

type inv_op =
| InvAdd
| InvSub
| InvDiv

val mode_invert_complete_verified :
  inv_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val mode_invert_complete_upstream :
  inv_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val half_odd_upstream : Zarith_shim.z -> bool

type eval_res =
| RTrue
| RFalse
| RRteDiv0

val eval_ctor_verified : Zarith_shim.z -> Zarith_shim.z -> eval_res

val eval_ctor_upstream : Zarith_shim.z -> Zarith_shim.z -> eval_res

type lterm =
| LTConst of Zarith_shim.z
| LTNumof of Zarith_shim.z * Zarith_shim.z
| LTSum of Zarith_shim.z * Zarith_shim.z
| LTCall of int

val has_numof : lterm -> bool

val normalize_lterm : lterm -> lterm

type logic_prog = { lp_funs : (int * lterm) list; lp_annots : lterm list }

val prog_has_numof : logic_prog -> bool

val normalize_prog_verified : logic_prog -> logic_prog

val normalize_prog_upstream : logic_prog -> logic_prog

type array_cmp_plan = (c_arith_ty * c_arith_ty) * c_arith_ty

val array_cmp_type_safe : array_cmp_plan -> bool

val array_cmp_plan_verified :
  bool -> c_arith_ty -> c_arith_ty -> array_cmp_plan

val array_cmp_plan_upstream :
  bool -> c_arith_ty -> c_arith_ty -> array_cmp_plan

type il_exp =
| ILConst of c_arith_ty * Zarith_shim.z
| ILVar of c_arith_ty * Zarith_shim.z
| ILCoerce of c_arith_ty * il_exp
| ILIf of il_exp * il_exp * il_exp

val il_typeof : il_exp -> c_arith_ty

val il_strip_coerce : il_exp -> il_exp

val il_opt_verified : il_exp -> il_exp

val il_opt_upstream : il_exp -> il_exp

val il_eval_raw : il_exp -> Zarith_shim.z

val c_convert_pair :
  c_arith_ty -> c_arith_ty -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val il_eval_eq : il_exp -> il_exp -> bool

val nat_mem : int -> int list -> bool

val back_step : (int * int) list -> int list -> int list

val back_iter : int -> (int * int) list -> int list -> int list

val rot_edges : (int * int) list

val mtrack_rec_verified : int -> bool

val mtrack_rec_upstream : int -> bool

val mtrack_seed_contract_verified : bool -> bool -> bool

val mtrack_seed_contract_upstream : bool -> bool -> bool

val global_mark_ro_verified : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val global_mark_ro_upstream : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type rte_outcome =
| RtePass
| RteCleanAbort
| RteRawUb

val rte_array_cmp_verified : Zarith_shim.z -> rte_outcome

val rte_array_cmp_upstream : Zarith_shim.z -> rte_outcome

type tblock = { tb_base : Zarith_shim.z; tb_size : Zarith_shim.z;
                tb_origin_ts : Zarith_shim.z; tb_alive : bool }

type tstate = { ts_clock : Zarith_shim.z; ts_blocks : tblock list }

val tstate_origin_ts : tblock list -> Zarith_shim.z -> Zarith_shim.z

val tstate_alloc :
  tstate -> Zarith_shim.z -> Zarith_shim.z -> tstate * Zarith_shim.z

val tblocks_free : tblock list -> Zarith_shim.z -> tblock list

val tstate_free : tstate -> Zarith_shim.z -> tstate

val temporal_valid : tstate -> Zarith_shim.z -> Zarith_shim.z -> bool

val temporal_assign_end_verified :
  tstate -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val temporal_assign_end_upstream :
  tstate -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val temporal_vla_init_verified :
  tstate -> Zarith_shim.z -> Zarith_shim.z -> bool

val temporal_vla_init_upstream :
  tstate -> Zarith_shim.z -> Zarith_shim.z -> bool

val temporal_fp_call_verified :
  tstate -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val temporal_fp_call_upstream :
  tstate -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type bt_block = { bt_ptr : Zarith_shim.z; bt_size : Zarith_shim.z;
                  bt_readonly : bool; bt_freeable : bool;
                  bt_init_bits : bool list }

val bt_contains_ptr : bt_block -> Zarith_shim.z -> bool

type pt_tree =
| PTEmpty
| PTLeaf of bt_block
| PTNode of Zarith_shim.z * pt_tree * pt_tree

val pt_insert : pt_tree -> bt_block -> pt_tree

val pt_lookup : pt_tree -> Zarith_shim.z -> bt_block option

val pt_lookup_upstream : pt_tree -> Zarith_shim.z -> bt_block option

val pt_find : pt_tree -> Zarith_shim.z -> bt_block option

type safe_loc = { sl_addr : Zarith_shim.z; sl_size : Zarith_shim.z;
                  sl_writeable : bool; sl_freeable : bool;
                  sl_initialized : bool }

type bt_state = { bs_trie : pt_tree; bs_safelocs : safe_loc list }

val find_safeloc :
  safe_loc list -> Zarith_shim.z -> Zarith_shim.z -> safe_loc option

val bt_valid : bt_state -> Zarith_shim.z -> Zarith_shim.z -> bool

val bt_valid_read : bt_state -> Zarith_shim.z -> Zarith_shim.z -> bool

val range_all_init : bool list -> int -> int -> bool

val block_all_init : bt_block -> bool

val bt_initialized : bt_state -> Zarith_shim.z -> Zarith_shim.z -> bool

val bt_initialized_upstream :
  bt_state -> Zarith_shim.z -> Zarith_shim.z -> bool

val stdout_safeloc : Zarith_shim.z -> safe_loc

val bt_memory_init_verified : Zarith_shim.z -> bt_state

val bt_memory_init_upstream : Zarith_shim.z -> bt_state

val bt_freeable_with :
  (pt_tree -> Zarith_shim.z -> bt_block option) -> bool -> bt_state ->
  Zarith_shim.z -> bool

val bt_freeable_verified : bt_state -> Zarith_shim.z -> bool

val seg_freeable_upstream : bt_state -> Zarith_shim.z -> bool

val bt_separated :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val bt_block_length : bt_state -> Zarith_shim.z -> Zarith_shim.z option

val bt_base_addr : bt_state -> Zarith_shim.z -> Zarith_shim.z option

val bt_offset : bt_state -> Zarith_shim.z -> Zarith_shim.z option

val object_pointer_verified :
  bt_state -> Zarith_shim.z -> Zarith_shim.z -> bool

val object_pointer_upstream :
  bt_state -> Zarith_shim.z -> Zarith_shim.z -> bool

val libc_memcpy_init_verified : bool list -> int -> bool list

val libc_memcpy_init_upstream : bool list -> int -> bool list

val has_nul_within : Zarith_shim.z list -> int -> bool

val has_nul_any : Zarith_shim.z list -> bool

val libc_strncat_src_ok_verified : Zarith_shim.z list -> int -> bool

val libc_strncat_src_ok_upstream : Zarith_shim.z list -> int -> bool

val stdio_argno_verified : Zarith_shim.z -> bool -> Zarith_shim.z

val stdio_argno_upstream : Zarith_shim.z -> bool -> Zarith_shim.z

val string_memcmp_ok_verified :
  bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val string_memcmp_ok_upstream :
  bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val ty_of_z : Zarith_shim.z -> c_arith_ty

val inv_op_of_z : Zarith_shim.z -> inv_op

val z_of_eval_res : eval_res -> Zarith_shim.z

val z_of_rte_outcome : rte_outcome -> Zarith_shim.z

val lterm_of_z : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> lterm

val build_trie :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  pt_tree

val build_bt_state :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list -> bt_state

val api_contract_get_assumes : bool list -> int -> bool

val api_contract_set_assumes : bool list -> int -> bool -> bool list

val api_partial_count_behaviors : bool list -> int list -> Zarith_shim.z

val api_partial_count_behaviors_upstream :
  bool list -> int list -> Zarith_shim.z

val api_check_complete : bool list -> int list -> bool

val api_check_disjoint : bool list -> int list -> bool

val api_eval_contract_pre :
  bool -> ((bool * bool) * bool) list -> int list list -> int list list ->
  bool

val api_eval_contract_post : bool -> ((bool * bool) * bool) list -> bool

val api_at_eval : ((int * int) * bool) list -> int -> int -> bool -> bool

val api_at_eval_upstream :
  ((int * int) * bool) list -> int -> int -> bool -> bool

val api_at_multivar_ok : Zarith_shim.z -> Zarith_shim.z -> bool

val api_at_multivar_ok_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_at_gmp_old : (int * Zarith_shim.z) list -> Zarith_shim.z list

val api_at_gmp_old_upstream : (int * Zarith_shim.z) list -> Zarith_shim.z list

val api_continue_delete_vars : int list -> int list -> int list

val api_continue_delete_vars_upstream : int list -> int list -> int list

val api_call_init : bool -> bool * bool

val api_call_init_upstream : bool -> bool * bool

val api_logic_fn_eval :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val api_logic_fn_eval_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val api_inductive_invert :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_inductive_invert_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_half_odd_spec : Zarith_shim.z -> bool

val api_half_odd_upstream : Zarith_shim.z -> bool

val api_inductive_ctor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_inductive_ctor_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_normalize_prog_has_numof :
  (int * ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z)) list ->
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool

val api_normalize_prog_has_numof_upstream :
  (int * ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z)) list ->
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool

val api_array_cmp_safe : bool -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_array_cmp_safe_upstream :
  bool -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_interlang_if_eq :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_interlang_if_eq_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_relevance_back_iter : int -> (int * int) list -> int list -> int list

val api_mtrack_rec : int -> bool

val api_mtrack_rec_upstream : int -> bool

val api_mtrack_seed_contract : bool -> bool -> bool

val api_mtrack_seed_contract_upstream : bool -> bool -> bool

val api_global_mark_ro : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_global_mark_ro_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_rte_array_cmp : Zarith_shim.z -> Zarith_shim.z

val api_rte_array_cmp_upstream : Zarith_shim.z -> Zarith_shim.z

val api_temporal_uaf_reuse :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool * bool

val api_temporal_one_past_end :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_temporal_one_past_end_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_temporal_vla_init :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_temporal_vla_init_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_temporal_fp_call :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_temporal_fp_call_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_pt_lookup :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  Zarith_shim.z -> Zarith_shim.z option

val api_pt_lookup_upstream :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  Zarith_shim.z -> Zarith_shim.z option

val api_pt_find :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  Zarith_shim.z -> Zarith_shim.z option

val api_bt_valid :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_bt_valid_read :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_bt_initialized :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_bt_initialized_upstream :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_bt_safeloc_valid : Zarith_shim.z -> bool

val api_bt_safeloc_valid_upstream : Zarith_shim.z -> bool

val api_freeable_safeloc : Zarith_shim.z -> bool

val api_freeable_safeloc_upstream : Zarith_shim.z -> bool

val api_bt_separated :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_bt_block_length :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
  Zarith_shim.z -> Zarith_shim.z option

val api_bt_offset :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
  Zarith_shim.z -> Zarith_shim.z option

val api_object_pointer :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_object_pointer_upstream :
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool list) list ->
  ((((Zarith_shim.z * Zarith_shim.z) * bool) * bool) * bool) list ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_libc_memcpy_init : bool list -> int -> bool list

val api_libc_memcpy_init_upstream : bool list -> int -> bool list

val api_libc_strncat_src_ok : Zarith_shim.z list -> int -> bool

val api_libc_strncat_src_ok_upstream : Zarith_shim.z list -> int -> bool

val api_stdio_argno : Zarith_shim.z -> bool -> Zarith_shim.z

val api_stdio_argno_upstream : Zarith_shim.z -> bool -> Zarith_shim.z

val api_string_memcmp_ok :
  bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_string_memcmp_ok_upstream :
  bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool
