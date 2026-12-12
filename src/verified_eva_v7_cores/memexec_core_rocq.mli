
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val app : 'a1 list -> 'a1 list -> 'a1 list



module Pos :
 sig
  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Z :
 sig
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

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

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

val am_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

val am_add :
  Zarith_shim.z -> 'a1 -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1)
  list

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

val ls_add : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val ls_filter :
  (Zarith_shim.z -> bool) -> Zarith_shim.z list -> Zarith_shim.z list

val bs_union : base_set0 -> base_set0 -> base_set0

val bs_included : base_set0 -> base_set0 -> bool

val z_bottom : zone

val z_is_bottom : zone -> bool

val z_inject : base_id0 -> int_intervals -> zone

val z_is_included : zone -> zone -> bool

val z_join_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_join : zone -> zone -> zone

val z_filter_base : (base_id0 -> bool) -> zone -> zone

type 'v store = base_id0 -> 'v

val mem_list_b : base_id0 list -> base_id0 -> bool

type base_set_lat =
| BSLTop
| BSLSet of base_id0 list

val bsl_empty : base_set_lat

val bsl_join : base_set_lat -> base_set_lat -> base_set_lat

val bsl_is_included : base_set_lat -> base_set_lat -> bool

type ('d, 'v) memexec_domain = { md_relate : (base_id0 list -> 'd ->
                                             base_set_lat);
                                 md_filter : (base_id0 list -> 'd -> 'd);
                                 md_reuse : (base_id0 list -> 'd -> 'd -> 'd);
                                 md_eqb : ('d -> 'd -> bool) }

val prod_relate :
  ('a1, 'a3) memexec_domain -> ('a2, 'a3) memexec_domain -> base_id0 list ->
  ('a1 * 'a2) -> base_set_lat

val prod_filter :
  ('a1, 'a3) memexec_domain -> ('a2, 'a3) memexec_domain -> base_id0 list ->
  ('a1 * 'a2) -> 'a1 * 'a2

val prod_reuse :
  ('a1, 'a3) memexec_domain -> ('a2, 'a3) memexec_domain -> base_id0 list ->
  ('a1 * 'a2) -> ('a1 * 'a2) -> 'a1 * 'a2

val prod_eqb :
  ('a1, 'a3) memexec_domain -> ('a2, 'a3) memexec_domain -> ('a1 * 'a2) ->
  ('a1 * 'a2) -> bool

val product_domain :
  ('a1, 'a3) memexec_domain -> ('a2, 'a3) memexec_domain -> ('a1 * 'a2, 'a3)
  memexec_domain

type base_validity =
| BVEmpty
| BVVariable
| BVKnown of Zarith_shim.z * Zarith_shim.z
| BVUnknown of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z

val zone_bases : zone -> base_id0 list option

val int_itvs_project_singleton :
  int_intervals -> (Zarith_shim.z * Zarith_shim.z) option

val keep_uncertain_base :
  (base_id0 -> base_validity) -> (base_id0 * int_intervals) list -> base_id0
  -> bool

val diff_base_full_zone :
  (base_id0 -> base_validity) -> base_id0 list -> zone -> base_id0 list

val expand_inputs_with_relations :
  ('a1, 'a2) memexec_domain -> int -> base_id0 list -> 'a1 -> base_set_lat

type kf_id = Zarith_shim.z

type inout_summary = { io_over_inputs : zone; io_over_logic_inputs : 
                       zone; io_over_outputs : zone; io_under_outputs : 
                       zone }

type ('d, 'k, 'a) cache_entry = { ce_kf : kf_id; ce_args : 'a list;
                                  ce_input_bases : base_id0 list;
                                  ce_filtered_input : 'd;
                                  ce_all_output_bases : base_id0 list;
                                  ce_outputs : ('k * 'd) list;
                                  ce_call_id : Zarith_shim.z }

type ('d, 'k, 'a) memexec_cache = ('d, 'k, 'a) cache_entry list

val add_opt_base : base_id0 option -> base_id0 list -> base_id0 list

val store_computed_call :
  ('a1, 'a4) memexec_domain -> bool -> (base_id0 -> base_validity) -> int ->
  kf_id -> 'a3 list -> inout_summary -> base_id0 option -> 'a1 -> ('a2 * 'a1)
  list -> Zarith_shim.z -> ('a1, 'a2, 'a3) memexec_cache -> ('a1, 'a2, 'a3)
  memexec_cache

val args_eqb : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list -> bool

val find_match_in_cache :
  ('a1, 'a4) memexec_domain -> ('a3 -> 'a3 -> bool) -> kf_id -> 'a3 list ->
  'a1 -> ('a1, 'a2, 'a3) memexec_cache -> (('a2 * 'a1) list * Zarith_shim.z)
  option

val reuse_previous_call :
  ('a1, 'a4) memexec_domain -> ('a3 -> 'a3 -> bool) -> kf_id -> 'a3 list ->
  'a1 -> ('a1, 'a2, 'a3) memexec_cache -> (('a2 * 'a1) list * Zarith_shim.z)
  option

type access = { acc_read : zone; acc_write : zone }

val acc_bottom : access

val acc_is_bottom : access -> bool

val acc_is_included : access -> access -> bool

val acc_join : access -> access -> access

val acc_make : zone -> zone -> access

val acc_add_read : zone -> access -> access

val acc_add_write : zone -> access -> access

val acc_mk_filter : (base_id0 -> bool) -> access -> access

val acc_keep_globals_only : (base_id0 -> bool) -> access -> access

type imp_stmt =
| ISkip
| IAssign of base_id0 * base_id0 list
| IPtrAssign of base_id0 list * base_id0 list * base_id0 list
| ISeq of imp_stmt * imp_stmt
| IIf of base_id0 list * imp_stmt * imp_stmt
| IWhile of base_id0 list * imp_stmt
| ICall of base_id0 list * access

val zone_of_base_list : base_id0 list -> zone

val stmt_access : imp_stmt -> access

type analysis_target =
| ATBuiltin of Zarith_shim.z
| ATSpec
| ATBody of bool

type result_kind =
| RKComplete
| RKPartial
| RKNoResults

type analysis_status =
| ASUnreachable
| ASSpecUsed
| ASBuiltin of Zarith_shim.z
| ASAnalyzed of result_kind

val use_spec_instead_of_def :
  bool -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool

val analysis_target_dispatch :
  Zarith_shim.z option -> bool -> bool -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> analysis_target

val merge_status : analysis_status -> analysis_status -> analysis_status

type rec_info = { rec_depth : Zarith_shim.z;
                  rec_subst : (base_id0 * base_id0) list;
                  rec_withdrawal : base_id0 list }

val rec_make :
  Zarith_shim.z -> ((base_id0 * base_id0) * bool) list -> rec_info option

val rec_revert : rec_info -> rec_info

val subst_base : (base_id0 * base_id0) list -> base_id0 -> base_id0

type rval =
| RVInt of Zarith_shim.z
| RVPtr of base_id0 * Zarith_shim.z

val subst_rval : (base_id0 * base_id0) list -> rval -> rval

val inverse_subst_base : (base_id0 * base_id0) list -> base_id0 -> base_id0

val start_recursive_mem : rec_info -> rval store -> rval store

val finalize_recursive_mem :
  rec_info -> rval store -> rval store -> rval store

val subst_base_list :
  (base_id0 * base_id0) list -> base_id0 list -> base_id0 list

val subst_zone : (base_id0 * base_id0) list -> zone -> zone

type val_mem_state = (base_id0 * (Zarith_shim.z * Zarith_shim.z)) list

val vm_relate : base_id0 list -> val_mem_state -> base_set_lat

val vm_filter : base_id0 list -> val_mem_state -> val_mem_state

val vm_reuse :
  base_id0 list -> val_mem_state -> val_mem_state -> val_mem_state

val pair_eqb :
  (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) -> bool

val vm_eqb : val_mem_state -> val_mem_state -> bool

val vm_domain : (val_mem_state, Zarith_shim.z) memexec_domain

type rel_pair = { rp_x : base_id0; rp_y : base_id0; rp_lo : Zarith_shim.z;
                  rp_hi : Zarith_shim.z }

type rel_state = { rs_pairs : rel_pair list; rs_modified : base_id0 list }

val rp_eqb : rel_pair -> rel_pair -> bool

val rs_relate_list : base_id0 list -> rel_pair list -> base_id0 list

val rs_relate : base_id0 list -> rel_state -> base_set_lat

val rs_filter : base_id0 list -> rel_state -> rel_state

val rs_reuse : base_id0 list -> rel_state -> rel_state -> rel_state

val list_eqb : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list -> bool

val rs_eqb : rel_state -> rel_state -> bool

val rs_domain : (rel_state, Zarith_shim.z) memexec_domain

type prod_state = val_mem_state * rel_state

val prod_vm_rs_domain : (prod_state, Zarith_shim.z) memexec_domain

type taint_state = { ts_data : zone; ts_ctrl : zone; ts_tainted_call : 
                     bool; ts_acsl_written : base_id0 list }

val taint_start_recursive_fixed : rec_info -> taint_state -> taint_state

val taint_finalize_recursive_fixed :
  rec_info -> taint_state -> taint_state -> taint_state

val taint_finalize_recursive_upstream :
  base_id0 list -> taint_state -> taint_state -> taint_state

val oct_finalize_call_upstream : rel_state -> rel_state -> rel_state

val oct_finalize_call_fixed :
  rec_info option -> rel_state -> rel_state -> rel_state

val taint_memexec_output_bases_fixed :
  base_id0 list -> taint_state -> base_id0 list

val taint_filter : base_id0 list -> taint_state -> taint_state

val taint_reuse : base_id0 list -> taint_state -> taint_state -> taint_state

val api_val_validity_empty : base_validity

val api_val_validity_var : base_validity

val api_val_validity_known : Zarith_shim.z -> Zarith_shim.z -> base_validity

val api_diff_base_full_zone :
  (base_id0 -> base_validity) -> base_id0 list -> zone -> base_id0 list

val api_expand_relations_vm :
  int -> base_id0 list -> val_mem_state -> base_set_lat

val api_expand_relations_rs :
  int -> base_id0 list -> rel_state -> base_set_lat

val api_expand_relations_prod :
  int -> base_id0 list -> prod_state -> base_set_lat

val api_cache_empty :
  (prod_state, Zarith_shim.z, Zarith_shim.z option) memexec_cache

val opt_z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val api_store_call_prod :
  bool -> (base_id0 -> base_validity) -> int -> kf_id -> Zarith_shim.z option
  list -> inout_summary -> base_id0 option -> prod_state ->
  (Zarith_shim.z * prod_state) list -> Zarith_shim.z -> (prod_state,
  Zarith_shim.z, Zarith_shim.z option) memexec_cache -> (prod_state,
  Zarith_shim.z, Zarith_shim.z option) memexec_cache

val api_reuse_call_prod :
  kf_id -> Zarith_shim.z option list -> prod_state -> (prod_state,
  Zarith_shim.z, Zarith_shim.z option) memexec_cache ->
  ((Zarith_shim.z * prod_state) list * Zarith_shim.z) option

val api_acc_bottom : access

val api_acc_is_bottom : access -> bool

val api_acc_is_included : access -> access -> bool

val api_acc_join : access -> access -> access

val api_acc_make : zone -> zone -> access

val api_acc_add_read : zone -> access -> access

val api_acc_add_write : zone -> access -> access

val api_acc_keep_globals : (base_id0 -> bool) -> access -> access

val api_stmt_access : imp_stmt -> access

val api_use_spec :
  bool -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_analysis_target :
  Zarith_shim.z option -> bool -> bool -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> analysis_target

val api_merge_status : analysis_status -> analysis_status -> analysis_status

val api_rec_make :
  Zarith_shim.z -> ((base_id0 * base_id0) * bool) list -> rec_info option

val api_rec_revert : rec_info -> rec_info

val api_rec_start_mem : rec_info -> rval store -> rval store

val api_rec_finalize_mem : rec_info -> rval store -> rval store -> rval store

val api_rec_finalize_oct_fixed :
  rec_info option -> rel_state -> rel_state -> rel_state

val api_rec_finalize_oct_upstream : rel_state -> rel_state -> rel_state

val api_rec_start_taint_fixed : rec_info -> taint_state -> taint_state

val api_rec_finalize_taint_fixed :
  rec_info -> taint_state -> taint_state -> taint_state

val api_rec_finalize_taint_upstream :
  base_id0 list -> taint_state -> taint_state -> taint_state

val api_taint_memexec_store_fixed :
  base_id0 list -> taint_state -> taint_state

val api_taint_memexec_store_upstream :
  base_id0 list -> taint_state -> taint_state

val api_taint_memexec_reuse :
  base_id0 list -> taint_state -> taint_state -> taint_state

val memexec_exported_ops : Zarith_shim.z
