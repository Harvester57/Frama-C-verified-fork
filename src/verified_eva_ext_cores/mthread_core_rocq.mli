
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int



module Nat :
 sig
  val leb : int -> int -> bool
 end

module Pos :
 sig
  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Z :
 sig
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

val itv_top : int_intervals

val itv_is_bottom : int_intervals -> bool

val insert_itv :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_contained_in_list :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  bool

val itv_list_included :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_is_included : int_intervals -> int_intervals -> bool

val itv_list_union :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_join : int_intervals -> int_intervals -> int_intervals

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

val am_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

val am_add :
  Zarith_shim.z -> 'a1 -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1)
  list

val am_remove :
  Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

val am_filter_map :
  (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list

val am_filter :
  (Zarith_shim.z -> 'a1 -> bool) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a1) list

val opt_cons :
  Zarith_shim.z -> 'a1 option -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a1) list

val am_merge :
  (Zarith_shim.z -> 'a1 -> 'a2 -> 'a3 option) -> (Zarith_shim.z -> 'a1 -> 'a3
  option) -> (Zarith_shim.z -> 'a2 -> 'a3 option) -> (Zarith_shim.z * 'a1)
  list -> (Zarith_shim.z * 'a2) list -> (Zarith_shim.z * 'a3) list

val am_forall2 :
  (Zarith_shim.z -> 'a1 -> 'a2 -> bool) -> (Zarith_shim.z -> 'a1 -> bool) ->
  (Zarith_shim.z -> 'a2 -> bool) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list -> bool

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list

val ls_union : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val ls_inter : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val ls_add : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val ls_remove : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val ls_filter :
  (Zarith_shim.z -> bool) -> Zarith_shim.z list -> Zarith_shim.z list

val bs_union : base_set0 -> base_set0 -> base_set0

val bs_included : base_set0 -> base_set0 -> bool

val z_bottom : zone

val z_top : zone

val z_inject : base_id0 -> int_intervals -> zone

val z_get_bases : zone -> base_set0

val z_is_included : zone -> zone -> bool

val z_join_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_join : zone -> zone -> zone

val z_filter_base : (base_id0 -> bool) -> zone -> zone

type thread_id = Zarith_shim.z

type mutex_id = Zarith_shim.z

type pos_id = Zarith_shim.z

type var_id = Zarith_shim.z

val main_thread_id : thread_id

type zset = Zarith_shim.z list

val zset_empty : zset

val zset_singleton : Zarith_shim.z -> zset

val zset_memb : Zarith_shim.z -> zset -> bool

val zset_add : Zarith_shim.z -> zset -> zset

val zset_remove : Zarith_shim.z -> zset -> zset

val zset_union : zset -> zset -> zset

val zset_inter : zset -> zset -> zset

val zset_is_empty : zset -> bool

val zset_disjoint : zset -> zset -> bool

val zset_subset : zset -> zset -> bool

val zset_eqb : zset -> zset -> bool

type trilean =
| TTrue
| TFalse
| TUnknown

val tri_eqb : trilean -> trilean -> bool

val tri_leb : trilean -> trilean -> bool

val tri_join : trilean -> trilean -> trilean

val tri_maybe_true : trilean -> bool

val tri_maybe_false : trilean -> bool

type thread_mult =
| MUnique
| MReplicated

val mult_leb : thread_mult -> thread_mult -> bool

val mult_join : thread_mult -> thread_mult -> thread_mult

val mult_is_replicated : thread_mult -> bool

type thread_status = { ts_running : trilean; ts_canceled : trilean;
                       ts_mult : thread_mult }

val ts_default : thread_status

val ts_top : thread_status

val ts_leb : thread_status -> thread_status -> bool

val ts_join : thread_status -> thread_status -> thread_status

type mutex_status =
| MLocked
| MUnlocked

val ms_eqb : mutex_status -> mutex_status -> bool

val ms_leb : mutex_status -> mutex_status -> bool

val ms_join : mutex_status -> mutex_status -> mutex_status

type aval =
| ATop
| ASet of zset

val aval_bot : aval

val aval_singleton : Zarith_shim.z -> aval

val aval_is_included : aval -> aval -> bool

val aval_join : aval -> aval -> aval

val aval_narrow : aval -> aval -> aval

val aval_widen : int -> aval -> aval -> aval

type abs_mem =
| MTop
| MMap of (base_id0 * aval) list

val am_get : base_id0 -> abs_mem -> aval

val am_set : base_id0 -> aval -> abs_mem -> abs_mem

val am_join : abs_mem -> abs_mem -> abs_mem

val am_widen : int -> abs_mem -> abs_mem -> abs_mem

val am_is_included : abs_mem -> abs_mem -> bool

val am_overwrite_bases : zset -> abs_mem -> abs_mem -> abs_mem

val am_project_bases : zset -> abs_mem -> abs_mem

type access_fp = { acc_read : zone; acc_write : zone }

val access_bottom : access_fp

val access_join : access_fp -> access_fp -> access_fp

val access_write_bases : zset -> access_fp -> zset

val access_touches_shared : zset -> access_fp -> bool

type thread_reg = (thread_id * thread_status) list

val tr_top : thread_reg

val tr_empty : thread_reg

val tr_find : thread_id -> thread_reg -> thread_status option

val tr_status : thread_id -> thread_reg -> thread_status

val tr_is_included : thread_reg -> thread_reg -> bool

val tr_join : thread_reg -> thread_reg -> thread_reg

val tr_narrow : thread_reg -> thread_reg -> thread_reg

val tr_register_one : thread_id -> thread_reg -> thread_reg

val tr_register_list : thread_id list -> thread_reg -> thread_reg

val ts_on_start : thread_status -> thread_status

val ts_on_suspend : thread_status -> thread_status

val ts_on_cancel : thread_status -> thread_status

val tr_weak_update_list :
  (thread_status -> thread_status) -> thread_id list -> thread_reg ->
  thread_reg

val tr_update :
  (thread_status -> thread_status) -> zset option -> thread_reg -> thread_reg

val tr_start : zset option -> thread_reg -> thread_reg

val tr_suspend : zset option -> thread_reg -> thread_reg

val tr_cancel : zset option -> thread_reg -> thread_reg

type mutex_reg = (mutex_id * mutex_status) list

val mr_top : mutex_reg

val mr_empty : mutex_reg

val mr_find : mutex_id -> mutex_reg -> mutex_status option

val mr_status : mutex_id -> mutex_reg -> mutex_status

val mr_is_included : mutex_reg -> mutex_reg -> bool

val mr_join : mutex_reg -> mutex_reg -> mutex_reg

val mr_narrow : mutex_reg -> mutex_reg -> mutex_reg

val mr_locked_mutexes : mutex_reg -> zset

val mr_weak_update_list :
  (mutex_status -> mutex_status) -> mutex_id list -> mutex_reg -> mutex_reg

val mr_update :
  (mutex_status -> mutex_status) -> zset option -> mutex_reg -> mutex_reg

val mr_register_one : mutex_id -> mutex_reg -> mutex_reg

val mr_lock : zset option -> mutex_reg -> mutex_reg

val mr_unlock : zset option -> mutex_reg -> mutex_reg

val locksets_protect : zset -> zset -> bool

type res_map = (var_id * aval) list

val rm_read : var_id -> res_map -> aval

val rm_join : res_map -> res_map -> res_map

val rm_widen : int -> res_map -> res_map -> res_map

val rm_is_included : res_map -> res_map -> bool

type mt_domain_state = { mt_threads : thread_reg; mt_mutexes : mutex_reg;
                         mt_return : aval; mt_results : res_map }

val mt_top : mt_domain_state

val mt_default : mt_domain_state

val mt_empty : thread_id list -> mt_domain_state

val mt_is_included : mt_domain_state -> mt_domain_state -> bool

val mt_join : mt_domain_state -> mt_domain_state -> mt_domain_state

val mt_widen : int -> mt_domain_state -> mt_domain_state -> mt_domain_state

val mt_narrow : mt_domain_state -> mt_domain_state -> mt_domain_state

val mt_locked_mutexes : mt_domain_state -> zset

val mt_filter_memexec : zset -> mt_domain_state -> mt_domain_state

val mt_reuse_memexec :
  zset -> mt_domain_state -> mt_domain_state -> mt_domain_state

type interference = { if_mem : abs_mem; if_locks : zset; if_access : access_fp }

val interf_is_included : interference -> interference -> bool

val interf_join : interference -> interference -> interference

val interf_widen : int -> interference -> interference -> interference

type pos_entry = { pe_interf : interference; pe_counter : int }

type by_pos_map = (pos_id * pos_entry) list

val by_pos_add_and_widen :
  int -> int -> int -> pos_id -> interference -> by_pos_map -> by_pos_map

type interf_table = { it_entries : (thread_id * interference) list;
                      it_shared : zset }

val can_thread_interfere : thread_id -> thread_id -> thread_reg -> bool

val applicable_fold :
  thread_id -> thread_reg -> zset -> (thread_id * interference) list ->
  interference option -> interference option

val applicable_interferences :
  thread_id -> mt_domain_state -> interf_table -> interference option

val inject_interferences :
  thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem

val inject_after_change :
  thread_id -> mt_domain_state -> interf_table -> access_fp -> abs_mem ->
  abs_mem

val inject_after_unlock :
  thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem

type thread_base_access = { tba_thread : thread_id; tba_reads : zset;
                            tba_writes : zset }

val tba_all : thread_base_access -> zset

val pair_shared_bases :
  thread_reg -> thread_base_access -> thread_base_access -> zset

val compute_shared_bases_aux :
  thread_reg -> thread_base_access list -> thread_base_access list -> zset

val compute_shared_bases : thread_reg -> thread_base_access list -> zset

val mt_write_summary_widen : int -> abs_mem -> abs_mem -> abs_mem

val fixpoint_inject_iter :
  int -> thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem

val api_zset_empty : zset

val api_zset_singleton : Zarith_shim.z -> zset

val api_zset_add : Zarith_shim.z -> zset -> zset

val api_zset_remove : Zarith_shim.z -> zset -> zset

val api_zset_union : zset -> zset -> zset

val api_zset_inter : zset -> zset -> zset

val api_zset_memb : Zarith_shim.z -> zset -> bool

val api_zset_disjoint : zset -> zset -> bool

val api_zset_subset : zset -> zset -> bool

val api_zset_eqb : zset -> zset -> bool

val api_tri_true : trilean

val api_tri_false : trilean

val api_tri_unknown : trilean

val api_tri_eqb : trilean -> trilean -> bool

val api_tri_leb : trilean -> trilean -> bool

val api_tri_join : trilean -> trilean -> trilean

val api_tri_maybe_true : trilean -> bool

val api_tri_maybe_false : trilean -> bool

val api_mult_unique : thread_mult

val api_mult_replicated : thread_mult

val api_mult_join : thread_mult -> thread_mult -> thread_mult

val api_mult_is_replicated : thread_mult -> bool

val api_ts_default : thread_status

val api_ts_top : thread_status

val api_ts_make : trilean -> trilean -> thread_mult -> thread_status

val api_ts_join : thread_status -> thread_status -> thread_status

val api_ts_leb : thread_status -> thread_status -> bool

val api_ms_locked : mutex_status

val api_ms_unlocked : mutex_status

val api_ms_join : mutex_status -> mutex_status -> mutex_status

val api_ms_leb : mutex_status -> mutex_status -> bool

val api_aval_top : aval

val api_aval_bot : aval

val api_aval_singleton : Zarith_shim.z -> aval

val api_aval_join : aval -> aval -> aval

val api_aval_widen : int -> aval -> aval -> aval

val api_aval_is_included : aval -> aval -> bool

val api_mem_top : abs_mem

val api_mem_empty : abs_mem

val api_mem_get : base_id0 -> abs_mem -> aval

val api_mem_set : base_id0 -> aval -> abs_mem -> abs_mem

val api_mem_join : abs_mem -> abs_mem -> abs_mem

val api_mem_widen : int -> abs_mem -> abs_mem -> abs_mem

val api_mem_is_included : abs_mem -> abs_mem -> bool

val api_mem_overwrite : zset -> abs_mem -> abs_mem -> abs_mem

val api_mem_project : zset -> abs_mem -> abs_mem

val api_zone_bottom : zone

val api_zone_top : zone

val api_zone_base : base_id0 -> zone

val api_zone_join : zone -> zone -> zone

val api_zone_is_included : zone -> zone -> bool

val api_access_bottom : access_fp

val api_access_make : zone -> zone -> access_fp

val api_access_join : access_fp -> access_fp -> access_fp

val api_access_write_bases : zset -> access_fp -> zset

val api_tr_top : thread_reg

val api_tr_register : thread_id -> thread_reg -> thread_reg

val api_tr_start : zset option -> thread_reg -> thread_reg

val api_tr_suspend : zset option -> thread_reg -> thread_reg

val api_tr_cancel : zset option -> thread_reg -> thread_reg

val api_tr_join : thread_reg -> thread_reg -> thread_reg

val api_tr_is_included : thread_reg -> thread_reg -> bool

val api_tr_status : thread_id -> thread_reg -> thread_status

val api_mr_top : mutex_reg

val api_mr_register : mutex_id -> mutex_reg -> mutex_reg

val api_mr_lock : zset option -> mutex_reg -> mutex_reg

val api_mr_unlock : zset option -> mutex_reg -> mutex_reg

val api_mr_join : mutex_reg -> mutex_reg -> mutex_reg

val api_mr_is_included : mutex_reg -> mutex_reg -> bool

val api_mr_locked : mutex_reg -> zset

val api_mt_top : mt_domain_state

val api_mt_default : mt_domain_state

val api_mt_empty : thread_id list -> mt_domain_state

val api_mt_make :
  thread_reg -> mutex_reg -> aval -> res_map -> mt_domain_state

val api_mt_join : mt_domain_state -> mt_domain_state -> mt_domain_state

val api_mt_widen :
  int -> mt_domain_state -> mt_domain_state -> mt_domain_state

val api_mt_narrow : mt_domain_state -> mt_domain_state -> mt_domain_state

val api_mt_is_included : mt_domain_state -> mt_domain_state -> bool

val api_mt_locked : mt_domain_state -> zset

val api_mt_filter_memexec : zset -> mt_domain_state -> mt_domain_state

val api_mt_reuse_memexec :
  zset -> mt_domain_state -> mt_domain_state -> mt_domain_state

val api_locksets_protect : zset -> zset -> bool

val api_cfg_locks_pre : zset -> zset -> zset

val api_interf_make : abs_mem -> zset -> access_fp -> interference

val api_interf_is_included : interference -> interference -> bool

val api_interf_join : interference -> interference -> interference

val api_interf_widen : int -> interference -> interference -> interference

val api_by_pos_add_and_widen :
  int -> int -> int -> pos_id -> interference -> by_pos_map -> by_pos_map

val api_itbl_make : (thread_id * interference) list -> zset -> interf_table

val api_can_thread_interfere : thread_id -> thread_id -> thread_reg -> bool

val api_applicable :
  thread_id -> mt_domain_state -> interf_table -> interference option

val api_inject :
  thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem

val api_inject_after_change :
  thread_id -> mt_domain_state -> interf_table -> access_fp -> abs_mem ->
  abs_mem

val api_inject_after_unlock :
  thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem

val api_tba_make : thread_id -> zset -> zset -> thread_base_access

val api_compute_shared_bases : thread_reg -> thread_base_access list -> zset

val api_write_summary_widen : int -> abs_mem -> abs_mem -> abs_mem

val api_fixpoint_inject_iter :
  int -> thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem

val mr_strong_fold_upstream :
  (mutex_status -> mutex_status) -> mutex_id list -> mutex_reg -> mutex_reg

val api_mr_lock_upstream : zset option -> mutex_reg -> mutex_reg

val tr_strong_fold_upstream :
  (thread_status -> thread_status) -> thread_id list -> thread_reg ->
  thread_reg

val api_tr_suspend_upstream : zset option -> thread_reg -> thread_reg

val api_mr_unlock_upstream : zset option -> mutex_reg -> mutex_reg

val api_can_thread_interfere_upstream :
  thread_id -> thread_id -> thread_reg -> bool

val api_interf_is_included_upstream : interference -> interference -> bool

val api_by_pos_add_upstream :
  int -> int -> int -> pos_id -> interference -> by_pos_map -> by_pos_map

val pair_shared_upstream :
  bool -> thread_base_access -> thread_base_access -> zset

val api_compute_shared_bases_upstream :
  bool -> thread_base_access -> thread_base_access -> zset

val api_inject_after_change_upstream :
  (base_id0 -> bool) -> thread_id -> mt_domain_state -> interf_table ->
  access_fp -> abs_mem -> abs_mem

val api_inject_after_unlock_upstream :
  thread_id -> mt_domain_state -> interf_table -> abs_mem -> abs_mem

val api_cfg_locks_upstream : zset -> zset -> zset

val api_tr_start_upstream : zset option -> thread_reg -> thread_reg

val api_mr_narrow_upstream : mutex_reg -> mutex_reg -> mutex_reg

val api_mt_widen_upstream :
  int -> mt_domain_state -> mt_domain_state -> mt_domain_state
