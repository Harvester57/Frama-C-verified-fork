
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Pos :
 sig
  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Coq_Pos :
 sig
  val pred_N : Zarith_shim.z -> Zarith_shim.z

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module N :
 sig
 end

module Coq_N :
 sig
  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module Z :
 sig
  val odd : Zarith_shim.z -> bool

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val encode_key : Zarith_shim.z -> Zarith_shim.z

val mask_prefix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val match_prefix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val branch_bit : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type 'v ptree =
| Empty
| Leaf of Zarith_shim.z * 'v
| Branch of Zarith_shim.z * Zarith_shim.z * 'v ptree * 'v ptree

val pt_find_aux : Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree -> 'a1 option

val pt_find : Zarith_shim.z -> 'a1 ptree -> 'a1 option

val pt_mem : Zarith_shim.z -> 'a1 ptree -> bool

val pt_empty : 'a1 ptree

val pt_is_empty : 'a1 ptree -> bool

val pt_singleton_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 -> 'a1 ptree

val mk_branch_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree ->
  'a1 ptree -> 'a1 ptree

val join_ne_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> Zarith_shim.z ->
  'a1 ptree -> 'a1 ptree

val join_opt_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> Zarith_shim.z ->
  'a1 ptree -> 'a1 ptree

val pt_add_aux :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1
  ptree -> 'a1 ptree

val pt_add_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 -> 'a1 ptree -> 'a1 ptree

val pt_remove_aux :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree ->
  'a1 ptree

val pt_remove_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> 'a1 ptree

val pt_filter_map_hc :
  ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2 option) -> 'a1
  ptree -> 'a2 ptree

val pt_filter_hc :
  ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z -> 'a1 -> bool) -> 'a1 ptree ->
  'a1 ptree

val pt_mapi_hc :
  ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2) -> 'a1 ptree ->
  'a2 ptree

val pt_map_hc :
  ('a2 ptree -> 'a2 ptree) -> ('a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree

val pt_to_list_acc :
  'a1 ptree -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

val pt_to_list : 'a1 ptree -> (Zarith_shim.z * 'a1) list

val pt_generic_merge_hc :
  ('a3 ptree -> 'a3 ptree) -> ('a1 ptree -> 'a2 ptree -> 'a3 ptree option) ->
  ('a1 ptree -> 'a3 ptree) -> ('a2 ptree -> 'a3 ptree) -> (Zarith_shim.z ->
  'a1 -> 'a2 -> 'a3 option) -> 'a1 ptree -> 'a2 ptree -> 'a3 ptree

val pt_join_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1
  -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1 ptree
  -> 'a1 ptree

val pt_inter_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1
  -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option) -> 'a1 ptree -> 'a1
  ptree -> 'a1 ptree

val pt_inter_with_shape_hc :
  ('a2 ptree -> 'a2 ptree) -> 'a1 ptree -> 'a2 ptree -> 'a2 ptree

val pt_diff_with_shape_hc :
  ('a2 ptree -> 'a2 ptree) -> 'a1 ptree -> 'a2 ptree -> 'a2 ptree

type pred_mode =
| Pred_Universal
| Pred_Existential

type fast_decision =
| FD_True
| FD_False
| FD_Unknown

val combine_mode : pred_mode -> bool -> bool -> bool

val pt_binary_predicate :
  pred_mode -> ('a1 ptree -> 'a2 ptree -> fast_decision) -> (Zarith_shim.z ->
  'a1 -> 'a2 -> bool) -> ('a1 ptree -> bool) -> ('a2 ptree -> bool) -> 'a1
  ptree -> 'a2 ptree -> bool

val decide_fast_inclusion :
  ('a1 ptree -> 'a1 ptree -> bool) -> 'a1 ptree -> 'a1 ptree -> fast_decision

val pt_is_included :
  ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 ->
  bool) -> 'a1 ptree -> 'a1 ptree -> bool

type pset = unit ptree

val ps_empty : pset

val ps_is_empty : pset -> bool

val ps_mem : Zarith_shim.z -> pset -> bool

val ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset

val ps_union_hc :
  (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset

val ps_inter_hc :
  (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset

val ps_subset : (pset -> pset -> bool) -> pset -> pset -> bool

val ps_filter_hc : (pset -> pset) -> (Zarith_shim.z -> bool) -> pset -> pset

val ps_elements : pset -> Zarith_shim.z list

val ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset

val ps_of_list : Zarith_shim.z list -> pset

type 'a or_bottom =
| Bottom
| Value of 'a

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

val itv_is_bottom : int_intervals -> bool

val insert_itv :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_of_list : (Zarith_shim.z * Zarith_shim.z) list -> int_intervals

val itv_contained_in_list :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  bool

val itv_list_included :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_is_included : int_intervals -> int_intervals -> bool

val itv_list_intersects :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_intersects : int_intervals -> int_intervals -> bool

val itv_list_union :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_join : int_intervals -> int_intervals -> int_intervals

val intersect_one :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_list_inter :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_narrow : int_intervals -> int_intervals -> int_intervals

val diff_one :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_list_diff :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_diff : int_intervals -> int_intervals -> int_intervals

type base_validity =
| VInvalid
| VEmpty
| VKnown of Zarith_shim.z * Zarith_shim.z
| VUnknown of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| VVariable of bool * Zarith_shim.z * Zarith_shim.z

val size_from_validity : base_validity -> Zarith_shim.z or_bottom

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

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

type base_kind =
| BKNull
| BKGlobal
| BKLocal
| BKFormal
| BKLogic
| BKAllocated
| BKAbsolute

type base_info = { bi_kind : base_kind; bi_validity : base_validity;
                   bi_read_only : bool }

type model_env = base_id0 -> base_info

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

val bs_inter : base_set0 -> base_set0 -> base_set0

val bs_included : base_set0 -> base_set0 -> bool

val bs_intersects : base_set0 -> base_set0 -> bool

val itv_nonbot : int_intervals -> int_intervals option

val base_bits : model_env -> base_id0 -> int_intervals option

val zob : model_env -> base_id0 list -> (base_id0 * int_intervals) list

val z_of_bases : model_env -> base_id0 list -> zone

val itv_list_eqb :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_eqb : int_intervals -> int_intervals -> bool

val ls_of_list : Zarith_shim.z list -> Zarith_shim.z list

val bs_of_ptree : 'a1 ptree -> base_set0

type tzone =
| TZTop of base_set0 * origin0
| TZMap of int_intervals ptree

val itv_memb : Zarith_shim.z -> int_intervals -> bool

val tzone_memb : tzone -> base_id0 -> Zarith_shim.z -> bool

val zone_to_tzone_hc :
  (int_intervals ptree -> int_intervals ptree) -> zone -> tzone

val tz_bottom : tzone

val tz_top : tzone

val tz_is_bottom : tzone -> bool

val tz_inject_hc :
  (int_intervals ptree -> int_intervals ptree) -> base_id0 -> int_intervals ->
  tzone

val tz_inject : base_id0 -> int_intervals -> tzone

val tz_add_hc :
  (int_intervals ptree -> int_intervals ptree) -> base_id0 -> int_intervals ->
  tzone -> tzone

val tz_find : base_id0 -> tzone -> int_intervals

val itv_join_op : int_intervals -> int_intervals -> int_intervals

val itv_narrow_op : int_intervals -> int_intervals -> int_intervals option

val itv_diff_op : int_intervals -> int_intervals -> int_intervals option

val itv_intersects_op : int_intervals -> int_intervals -> bool

val tz_join_hc :
  (int_intervals ptree -> int_intervals ptree) -> (int_intervals ptree ->
  int_intervals ptree -> bool) -> (int_intervals -> int_intervals -> bool) ->
  tzone -> tzone -> tzone

val tz_join : tzone -> tzone -> tzone

val tz_narrow_hc :
  (int_intervals ptree -> int_intervals ptree) -> (int_intervals ptree ->
  int_intervals ptree -> bool) -> (int_intervals -> int_intervals -> bool) ->
  tzone -> tzone -> tzone

val tz_diff_hc :
  (int_intervals ptree -> int_intervals ptree) -> (int_intervals ptree ->
  int_intervals ptree -> bool) -> (int_intervals -> int_intervals -> bool) ->
  tzone -> tzone -> tzone

val tz_is_included_hc :
  (int_intervals ptree -> int_intervals ptree -> bool) -> (int_intervals ->
  int_intervals -> bool) -> tzone -> tzone -> bool

val tz_intersects_hc :
  (int_intervals ptree -> int_intervals ptree -> bool) -> (int_intervals ->
  int_intervals -> bool) -> tzone -> tzone -> bool

val tz_intersects : tzone -> tzone -> bool

val tz_filter_base_hc :
  (int_intervals ptree -> int_intervals ptree) -> (base_id0 -> bool) -> tzone
  -> tzone

val tz_filter_base : (base_id0 -> bool) -> tzone -> tzone

val tz_filter_pset_hc :
  (int_intervals ptree -> int_intervals ptree) -> pset -> tzone -> tzone

val tz_remove_pset_hc :
  (int_intervals ptree -> int_intervals ptree) -> pset -> tzone -> tzone

val tz_of_bases_hc :
  (int_intervals ptree -> int_intervals ptree) -> model_env -> base_id0 list
  -> tzone

type stmt_id = Zarith_shim.z

type taint_ns = Zarith_shim.z

val ns_private : taint_ns

type stmt_set = pset

val ss_empty : stmt_set

val ss_is_empty : stmt_set -> bool

val ss_elements : stmt_set -> stmt_id list

val ss_add_hc : (stmt_set -> stmt_set) -> stmt_id -> stmt_set -> stmt_set

val ss_union_hc :
  (stmt_set -> stmt_set) -> (stmt_set -> stmt_set -> bool) -> stmt_set ->
  stmt_set -> stmt_set

val ss_inter_hc :
  (stmt_set -> stmt_set) -> (stmt_set -> stmt_set -> bool) -> stmt_set ->
  stmt_set -> stmt_set

val ss_filter_hc :
  (stmt_set -> stmt_set) -> (stmt_id -> bool) -> stmt_set -> stmt_set

val ss_included_hc :
  (stmt_set -> stmt_set -> bool) -> stmt_set -> stmt_set -> bool

type single_taint_state = { ts_data : tzone; ts_control : tzone;
                            ts_assumes : stmt_set; ts_tainted_call : 
                            bool }

val ts_is_in_tainted_scope : single_taint_state -> bool

type multi_taint_state =
| MTTop
| MTMap of single_taint_state ptree

type taint_hc_hooks = { thc_intern_tz : (int_intervals ptree -> int_intervals
                                        ptree);
                        thc_fast_eq_tz : (int_intervals ptree -> int_intervals
                                         ptree -> bool);
                        thc_val_eq_itv : (int_intervals -> int_intervals ->
                                         bool);
                        thc_intern_ss : (stmt_set -> stmt_set);
                        thc_fast_eq_ss : (stmt_set -> stmt_set -> bool);
                        thc_intern_mt : (single_taint_state ptree ->
                                        single_taint_state ptree);
                        thc_fast_eq_mt : (single_taint_state ptree ->
                                         single_taint_state ptree -> bool);
                        thc_val_eq_ts : (single_taint_state ->
                                        single_taint_state -> bool) }

val ts_empty : single_taint_state

val mt_find_or_empty :
  taint_ns -> single_taint_state ptree -> single_taint_state

val ts_top : single_taint_state

val ts_join_hc :
  taint_hc_hooks -> single_taint_state -> single_taint_state ->
  single_taint_state

val ts_narrow_hc :
  taint_hc_hooks -> single_taint_state -> single_taint_state ->
  single_taint_state

val ts_is_included_hc :
  taint_hc_hooks -> single_taint_state -> single_taint_state -> bool

val ts_intersects_hc : taint_hc_hooks -> single_taint_state -> tzone -> bool

val ts_intersects : single_taint_state -> tzone -> bool

val ts_is_empty : single_taint_state -> bool

val ts_update_zone_hc :
  taint_hc_hooks -> bool -> bool -> tzone -> tzone -> tzone

val ts_write_hc :
  taint_hc_hooks -> bool -> bool -> bool -> tzone -> single_taint_state ->
  single_taint_state

val base_in_list : base_id0 list -> base_id0 -> bool

val ts_remove_bases_hc :
  taint_hc_hooks -> base_id0 list -> single_taint_state -> single_taint_state

val ts_remove_bases :
  base_id0 list -> single_taint_state -> single_taint_state

val ts_filter_memexec_hc :
  taint_hc_hooks -> base_id0 list -> single_taint_state -> single_taint_state

val ts_filter_memexec :
  base_id0 list -> single_taint_state -> single_taint_state

val ts_reuse_memexec_hc :
  taint_hc_hooks -> base_id0 list -> single_taint_state -> single_taint_state
  -> single_taint_state

val ts_reuse_memexec :
  base_id0 list -> single_taint_state -> single_taint_state ->
  single_taint_state

val mt_empty : multi_taint_state

val mt_top : multi_taint_state

val mt_join_map_hc :
  taint_hc_hooks -> single_taint_state ptree -> single_taint_state ptree ->
  single_taint_state ptree

val mt_join_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val mt_widen_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val mt_narrow_map_hc :
  taint_hc_hooks -> single_taint_state ptree -> single_taint_state ptree ->
  single_taint_state ptree

val mt_narrow_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val mt_is_included_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state -> bool

val mt_relate : base_id0 list -> multi_taint_state -> base_set0

val mt_remove_bases_hc :
  taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state

val mt_filter_hc :
  taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state

val mt_reuse_hc :
  taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

type deps = { deps_data : tzone; deps_indirect : tzone }

type eval_taint = { et_data : bool; et_ctrl : bool }

type lval_info = { lv_data : tzone; lv_indirect : tzone;
                   lv_is_singleton : bool }

val ts_finalize_call :
  single_taint_state -> single_taint_state -> single_taint_state

val mt_merge_opt_hc :
  ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option) ->
  (Zarith_shim.z -> 'a1 -> 'a1 option) -> (Zarith_shim.z -> 'a1 -> 'a1 option)
  -> 'a1 ptree -> 'a1 ptree -> 'a1 ptree

type acsl_taint_kind =
| ATBoth
| ATDirect
| ATIndirect

val memexec_extend_bases : base_id0 list -> base_id0 list -> base_id0 list

val ss_scope_closes_at_list :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_id list -> bool

val partitions_must_merge :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_id list list -> bool

val ts_eval_deps_hc :
  taint_hc_hooks -> single_taint_state -> deps -> eval_taint

val ts_filter_assumes_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id ->
  single_taint_state -> single_taint_state

val ts_assume_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  single_taint_state -> single_taint_state

val ts_assign_aux_hc :
  taint_hc_hooks -> lval_info -> deps -> single_taint_state ->
  single_taint_state

val ts_assign_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info ->
  deps -> single_taint_state -> single_taint_state

val ts_start_call_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  (tzone * deps) list -> single_taint_state -> single_taint_state

val z_rename_bases_hc :
  taint_hc_hooks -> (base_id0 * base_id0) list -> tzone -> tzone

val ts_rename_bases_hc :
  taint_hc_hooks -> (base_id0 * base_id0) list -> single_taint_state ->
  single_taint_state

val ts_bind_evaled_args_hc :
  taint_hc_hooks -> bool -> (tzone * eval_taint) list -> single_taint_state ->
  single_taint_state

val ts_start_recursive_call_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  (base_id0 * base_id0) list -> (tzone * deps) list -> single_taint_state ->
  single_taint_state

val ts_finalize_recursive_call_hc :
  taint_hc_hooks -> (base_id0 * base_id0) list -> base_id0 list ->
  single_taint_state -> single_taint_state -> single_taint_state

val ts_acsl_taint_hc :
  taint_hc_hooks -> acsl_taint_kind -> tzone -> single_taint_state ->
  single_taint_state

val ts_acsl_untaint_hc :
  taint_hc_hooks -> acsl_taint_kind -> tzone -> single_taint_state ->
  single_taint_state

val ts_logic_assign_hc :
  taint_hc_hooks -> tzone list -> tzone -> tzone -> single_taint_state ->
  single_taint_state -> single_taint_state

val mt_assign_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info ->
  deps -> multi_taint_state -> multi_taint_state

val mt_assume_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  multi_taint_state -> multi_taint_state

val mt_start_call_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  (tzone * deps) list -> multi_taint_state -> multi_taint_state

val mt_finalize_call_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val mt_start_recursive_call_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  (base_id0 * base_id0) list -> (tzone * deps) list -> multi_taint_state ->
  multi_taint_state

val mt_finalize_recursive_call_hc :
  taint_hc_hooks -> (base_id0 * base_id0) list -> base_id0 list ->
  multi_taint_state -> multi_taint_state -> multi_taint_state

val mt_enter_scope_hc :
  taint_hc_hooks -> bool -> tzone list -> multi_taint_state ->
  multi_taint_state

val mt_leave_scope_hc :
  taint_hc_hooks -> bool -> base_id0 list -> multi_taint_state ->
  multi_taint_state

val mt_acsl_taint_hc :
  taint_hc_hooks -> taint_ns list -> acsl_taint_kind -> tzone ->
  multi_taint_state -> multi_taint_state

val mt_acsl_untaint_hc :
  taint_hc_hooks -> taint_ns list -> acsl_taint_kind -> tzone ->
  multi_taint_state -> multi_taint_state

val mt_logic_assign_hc :
  taint_hc_hooks -> tzone list -> tzone -> tzone -> multi_taint_state ->
  multi_taint_state -> multi_taint_state

val mt_auto_taint_buf_hc :
  taint_hc_hooks -> model_env -> taint_ns -> base_id0 list ->
  multi_taint_state -> multi_taint_state

val mt_all_assumes : multi_taint_state -> stmt_id list list

val mt_bindings :
  multi_taint_state -> (taint_ns * single_taint_state) list option

val mt_find_ns : taint_ns -> multi_taint_state -> single_taint_state

val mt_assign_interference_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  lval_info -> deps -> multi_taint_state -> bool * bool

val mt_assume_interference_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  multi_taint_state -> bool

type logic_dep_item =
| LDAddress
| LDDirect of tzone
| LDIndirect of tzone

val collect_logic_deps_hc :
  taint_hc_hooks -> logic_dep_item list -> tzone list -> tzone -> tzone
  list * tzone

val mt_logic_assign_deps_hc :
  taint_hc_hooks -> logic_dep_item list -> tzone option -> tzone ->
  multi_taint_state -> multi_taint_state -> multi_taint_state

type auto_target =
| AutoNone
| AutoTop
| AutoBases of base_id0 list

val join_auto_target : auto_target -> auto_target -> auto_target

val mt_apply_auto_taint_hc :
  taint_hc_hooks -> model_env -> taint_ns -> auto_target -> multi_taint_state
  -> multi_taint_state

type taint_truth =
| TTrue
| TFalse
| TUnknown

val inv_taint_truth : taint_truth -> taint_truth

type taint_pred =
| TPTrue
| TPFalse
| TPUnknown
| TPNot of taint_pred
| TPAnd of taint_pred * taint_pred
| TPOr of taint_pred * taint_pred
| TPLeaf of bool * taint_ns list * acsl_taint_kind * tzone * tzone

val eval_taint_leaf_hc :
  taint_hc_hooks -> multi_taint_state -> bool -> taint_ns list ->
  acsl_taint_kind -> tzone -> taint_truth

val eval_taint_pred_hc :
  taint_hc_hooks -> multi_taint_state -> taint_pred -> taint_truth

val reduce_taint_pred_hc :
  taint_hc_hooks -> bool -> taint_pred -> multi_taint_state ->
  multi_taint_state

val api_z_bottom : tzone

val api_z_top : tzone

val api_z_inject : base_id0 -> int_intervals -> tzone

val api_zone_memb : tzone -> base_id0 -> Zarith_shim.z -> bool

val api_ss_empty : stmt_set

val api_ts_empty : single_taint_state

val api_ts_intersects : single_taint_state -> tzone -> bool

val api_ts_filter_memexec :
  base_id0 list -> single_taint_state -> single_taint_state

val api_ts_reuse_memexec :
  base_id0 list -> single_taint_state -> single_taint_state ->
  single_taint_state

val api_mt_empty : multi_taint_state

val api_mt_top : multi_taint_state

val api_mt_relate : base_id0 list -> multi_taint_state -> base_set0

val api_memexec_extend_bases : base_id0 list -> base_id0 list -> base_id0 list

val api_partitions_must_merge :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_id list list -> bool

val api_tz_add_hc :
  taint_hc_hooks -> base_id0 -> int_intervals -> tzone -> tzone

val api_tz_to_list : tzone -> (base_id0 * int_intervals) list option

val api_ss_elements : stmt_set -> stmt_id list

val api_mt_all_assumes : multi_taint_state -> stmt_id list list

val api_mt_bindings :
  multi_taint_state -> (taint_ns * single_taint_state) list option

val api_mt_join_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val api_mt_widen_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val api_mt_narrow_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val api_mt_is_included_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state -> bool

val api_mt_filter_hc :
  taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state

val api_mt_reuse_hc :
  taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val api_mt_start_call_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  (tzone * deps) list -> multi_taint_state -> multi_taint_state

val api_mt_finalize_call_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val api_mt_start_recursive_call_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  (base_id0 * base_id0) list -> (tzone * deps) list -> multi_taint_state ->
  multi_taint_state

val api_mt_finalize_recursive_call_hc :
  taint_hc_hooks -> (base_id0 * base_id0) list -> base_id0 list ->
  multi_taint_state -> multi_taint_state -> multi_taint_state

val api_mt_enter_scope_hc :
  taint_hc_hooks -> bool -> tzone list -> multi_taint_state ->
  multi_taint_state

val api_mt_leave_scope_hc :
  taint_hc_hooks -> bool -> base_id0 list -> multi_taint_state ->
  multi_taint_state

val api_mt_acsl_taint_hc :
  taint_hc_hooks -> taint_ns list -> acsl_taint_kind -> tzone ->
  multi_taint_state -> multi_taint_state

val api_mt_assign_interference_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  lval_info -> deps -> multi_taint_state -> bool * bool

val api_mt_assume_interference_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  multi_taint_state -> bool

val api_join_auto_target : auto_target -> auto_target -> auto_target

val api_mt_apply_auto_taint_hc :
  taint_hc_hooks -> model_env -> taint_ns -> auto_target -> multi_taint_state
  -> multi_taint_state

val api_eval_taint_pred_hc :
  taint_hc_hooks -> multi_taint_state -> taint_pred -> taint_truth

val api_reduce_taint_pred_hc :
  taint_hc_hooks -> bool -> taint_pred -> multi_taint_state ->
  multi_taint_state

val api_mt_assign_hc_opt :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) ->
  ((stmt_id * lval_info) * deps) option -> multi_taint_state ->
  multi_taint_state

val api_mt_assume_hc_opt :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> (stmt_id * tzone) option
  -> multi_taint_state -> multi_taint_state

val api_mt_logic_assign_deps_hc_opt :
  taint_hc_hooks -> (((logic_dep_item list * tzone
  option) * tzone) * multi_taint_state) option -> multi_taint_state ->
  multi_taint_state
