
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val app : 'a1 list -> 'a1 list -> 'a1 list



module Pos :
 sig
  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val of_succ_nat : int -> Zarith_shim.z
 end

module Z :
 sig
  val of_nat : int -> Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val rev : 'a1 list -> 'a1 list

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val find : ('a1 -> bool) -> 'a1 list -> 'a1 option

val combine : 'a1 list -> 'a2 list -> ('a1 * 'a2) list

type loc = Zarith_shim.z

type zone = loc list

type stmt_id = Zarith_shim.z

type fun_id = Zarith_shim.z

val z_mem : loc -> zone -> bool

val z_add : loc -> zone -> zone

val z_union : zone -> zone -> zone

val z_inter : zone -> zone -> zone

val z_diff : zone -> zone -> zone

val z_subset : zone -> zone -> bool

val z_intersects : zone -> zone -> bool

val z_eqb : zone -> zone -> bool

val z_empty : zone

val z_singleton : loc -> zone

val z_range : loc -> int -> zone

type store = loc -> Zarith_shim.z

val store_upd : store -> loc -> Zarith_shim.z -> store

type binop =
| BAdd
| BSub
| BMul
| BEq
| BLt

type expr =
| EConst of Zarith_shim.z
| EVar of loc
| ELoad of expr * zone
| EBinop of binop * expr * expr

val eval_binop : binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val read_loc : (loc -> bool) -> store -> store -> loc -> Zarith_shim.z

val eval_expr : (loc -> bool) -> store -> store -> expr -> Zarith_shim.z

val expr_direct_deps : expr -> zone

val expr_addr_deps : expr -> zone

val expr_all_deps : expr -> zone

type stmt =
| SSkip
| SAssign of loc * expr
| SStore of expr * expr * zone
| SArrayInit of loc * int * (int * expr) list
| SSeq of stmt * stmt
| SIf of expr * stmt * stmt
| SWhile of expr * stmt
| SAsm of zone * Zarith_shim.z

val store_zero_range : store -> loc -> int -> store

val exec_array_inits :
  (loc -> bool) -> store -> loc -> (int * expr) list -> store -> store

val exec_asm_outs : zone -> Zarith_shim.z -> store -> store

val exec_stmt : int -> (loc -> bool) -> store -> store -> stmt -> store option

type deps = { d_data : zone; d_indirect : zone }

val deps_bot : deps

val deps_direct : zone -> deps

val deps_indirect : zone -> deps

val deps_to_zone : deps -> zone

val deps_join : deps -> deps -> deps

val deps_add_indirect : deps -> zone -> deps

val deps_is_bot : deps -> bool

val deps_sub : deps -> deps -> bool

type dou =
| Unassigned
| AssignedFrom of deps
| MaybeAssignedFrom of deps

val dou_join : dou -> dou -> dou

val dou_deps_for : loc -> dou -> deps

val dou_zone_for : loc -> dou -> zone

type fm_assoc = (loc * dou) list

type from_mem =
| FM_Bottom
| FM_Top
| FM_Map of fm_assoc

val fm_empty : from_mem

val assoc_find : fm_assoc -> loc -> dou

val assoc_set : fm_assoc -> loc -> dou -> fm_assoc

val assoc_keys : fm_assoc -> zone

val assoc_join_at : fm_assoc -> fm_assoc -> zone -> fm_assoc

val fm_join : from_mem -> from_mem -> from_mem

val fm_find_zone_assoc : (loc -> bool) -> fm_assoc -> zone -> deps

val fm_substitute : (loc -> bool) -> from_mem -> deps -> deps option

val fm_compose : (loc -> bool) -> from_mem -> from_mem -> from_mem

val assoc_bind_one :
  (loc -> bool) -> bool -> fm_assoc -> loc -> deps -> fm_assoc

val assoc_bind_zone :
  (loc -> bool) -> bool -> fm_assoc -> zone -> deps -> fm_assoc

val fm_bind : (loc -> bool) -> bool -> from_mem -> zone -> deps -> from_mem

val fm_eval_expr_deps : (loc -> bool) -> from_mem -> expr -> deps option

val fm_fold_array_inits :
  (loc -> bool) -> zone -> loc -> (int * expr) list -> from_mem -> from_mem

val assoc_zero_range :
  (loc -> bool) -> zone -> fm_assoc -> loc -> int -> fm_assoc

val fm_array_init :
  (loc -> bool) -> zone -> loc -> int -> (int * expr) list -> from_mem ->
  from_mem

type assigns_clause = { ac_over : zone; ac_under : zone; ac_from : zone }

val proto_collect_deps : assigns_clause list -> loc -> deps

val proto_sure_overwrite : assigns_clause list -> loc -> bool

val proto_all_targets : assigns_clause list -> zone

val fm_from_prototype : (loc -> bool) -> assigns_clause list -> from_mem

val dou_le : dou -> dou -> bool

val fm_le_sound : from_mem -> from_mem -> bool

val wloop_iter :
  (loc -> bool) -> zone -> expr -> (zone -> from_mem -> from_mem) -> int ->
  from_mem -> from_mem

val from_stmt_clean :
  int -> (loc -> bool) -> zone -> stmt -> from_mem -> from_mem

type fun_summary = { fs_mem : from_mem; fs_ret : deps }

val from_recursive_summary : bool -> fun_summary -> fun_summary

val substitute_formals_deps : (loc * deps) list -> deps -> deps

val callwise_indirect_merge : ((loc * deps) list * deps) list -> deps

val callwise_return_summary : bool -> from_mem -> deps -> fun_summary

val fm_dep_zone : (loc -> bool) -> fm_assoc -> loc -> zone

type node_id = Zarith_shim.z

type node_set = node_id list

type cfg = { cfg_nodes : node_set; cfg_exit : node_id;
             cfg_edges : (node_id * node_id) list }

val cfg_succs : cfg -> node_id -> node_set

val cfg_preds : cfg -> node_id -> node_set

type pdom_map = (node_id * node_set) list

val pdom_get : pdom_map -> node_set -> node_id -> node_set

val z_inter_all : node_set -> node_set list -> node_set

val pdom_step_node : cfg -> pdom_map -> node_id -> node_set

val pdom_step : cfg -> pdom_map -> pdom_map

val pdom_init : cfg -> pdom_map

val pdom_iter : cfg -> int -> pdom_map -> pdom_map

val pdom_compute : cfg -> int -> pdom_map

val ctrl_dpd_of : cfg -> pdom_map -> node_id -> node_set

type loc_info_map = (loc * node_set) list

type pdg_state =
| PS_Bottom
| PS_Top
| PS_State of loc_info_map * zone

val li_find : loc_info_map -> loc -> node_set

val li_set : loc_info_map -> loc -> node_set -> loc_info_map

val li_keys : loc_info_map -> zone

val pdg_state_le : pdg_state -> pdg_state -> bool

val pdg_state_test_and_merge : pdg_state -> pdg_state -> bool * pdg_state

val pdg_state_write_one :
  (loc -> bool) -> bool -> node_id -> loc -> pdg_state -> pdg_state

val pdg_state_write_range :
  (loc -> bool) -> node_id -> loc -> int -> pdg_state -> pdg_state

type dpd_kind =
| DData
| DAddr
| DCtrl

type pdg_edge = { pe_src : node_id; pe_dst : node_id; pe_kind : dpd_kind;
                  pe_zone : zone option }

type pdg_graph = { pg_nodes : node_set; pg_edges : pdg_edge list }

val pdg_direct_dpds : pdg_graph -> node_id -> node_set

val pdg_direct_codpds : pdg_graph -> node_id -> node_set

val pdg_backward_step : pdg_graph -> node_set -> node_set

val pdg_backward_slice : pdg_graph -> int -> node_set -> node_set

val pdg_forward_step : pdg_graph -> node_set -> node_set

val pdg_forward_impact : pdg_graph -> int -> node_set -> node_set

val pdg_build_call_ctrl_edges :
  node_id -> node_set -> node_set -> pdg_edge list

val pdg_spec_ret_deps : pdg_state -> pdg_state -> zone -> node_set * zone

val pdg_nodes_at_stmt : bool -> pdg_state -> pdg_state list -> loc -> node_set

type 'a pdg_sig = { ps_in_params : (Zarith_shim.z * 'a) list;
                    ps_outputs : (zone * 'a) list;
                    ps_implicit_inputs : (zone * 'a) list }

val merge_zone_alist :
  ('a1 -> 'a1 -> 'a1) -> (zone * 'a1) list -> (zone * 'a1) list ->
  (zone * 'a1) list

val pdg_sig_merge :
  ('a1 -> 'a1 -> 'a1) -> 'a1 pdg_sig -> 'a1 pdg_sig -> 'a1 pdg_sig

type slice_mark =
| MBot
| MSpare
| MCav of bool * bool * bool

val mark_make : bool -> bool -> bool -> slice_mark

val mark_is_addr : slice_mark -> bool

val mark_is_data : slice_mark -> bool

val bool_le : bool -> bool -> bool

val mark_le : slice_mark -> slice_mark -> bool

val mark_merge : slice_mark -> slice_mark -> slice_mark

val mark_minus : slice_mark -> slice_mark -> slice_mark

val stmt_may_write : stmt -> zone

val array_inits_deps : (int * expr) list -> zone

val stmt_all_reads : stmt -> zone

val needed_vars : (loc -> bool) -> stmt -> zone -> zone

val slice_stmt : (loc -> bool) -> stmt -> zone -> stmt

type fun_sig_flags = { fsf_addr_taken : bool; fsf_is_extern : bool;
                       fsf_is_main : bool; fsf_use_spec : bool }

val can_prune_params : fun_sig_flags -> bool

val prune_call_params :
  fun_sig_flags -> bool list -> Zarith_shim.z list -> Zarith_shim.z list

val prune_globals : zone -> zone -> zone -> zone

val sparecode_annot_visible : bool -> bool -> bool -> bool

val slicing_propagate_inimpl : zone -> zone -> zone

type rw_stmt_kind =
| RW_Assign of zone * zone
| RW_Return of zone option
| RW_Other

val slice_rd_zone : rw_stmt_kind -> zone

val postcond_visible : node_set option -> (node_id -> bool) -> bool

type impact_node_kind =
| INK_Stmt of stmt_id
| INK_InCtrl of fun_id
| INK_InParam of fun_id * Zarith_shim.z
| INK_InImpl of fun_id * zone
| INK_CallOut of stmt_id * zone

val impact_filter : impact_node_kind -> zone -> bool

type todo_entry = { te_init : bool; te_zone : zone }

type todo_map = (node_id * todo_entry) list

val todo_find : todo_map -> node_id -> todo_entry option

val todo_set : todo_map -> node_id -> todo_entry -> todo_map

val impact_add_todo : todo_map -> node_id -> bool -> zone -> todo_map

val impact_downward_inimpl : zone -> zone -> zone

val impact_call_out_safe : pdg_state option -> zone -> node_set

val impact_outputs : (loc -> bool) -> fm_assoc -> zone -> zone -> zone

type ds_state =
| DS_NotSeen
| DS_SameVal
| DS_Modif
| DS_Start

val ds_transfer : bool -> ds_state -> ds_state

val ds_stmt_modifies : stmt -> zone -> bool

val beh_implies : Zarith_shim.z option -> Zarith_shim.z option -> bool

val datascope_can_prove_assert :
  (loc -> bool) -> stmt -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val zones_compound_init_bw : loc -> (int * expr) list -> zone -> zone

val zones_process_one_call :
  zone -> loc option -> zone -> (zone -> zone) -> zone

val zones_combine_stmt_data : zone -> zone -> zone option

type call_graph_defs = { cgd_intra_defs : (fun_id -> zone -> node_set * zone);
                         cgd_callers : (fun_id -> fun_id list) }

val defs_ascend_callers :
  call_graph_defs -> int -> fun_id list -> fun_id -> zone -> node_set * zone

val no_vol : loc -> bool

val fm_array_init_upstream :
  (loc -> bool) -> zone -> loc -> int -> (int * expr) list -> from_mem ->
  from_mem

val fm_from_prototype_upstream_fold :
  assigns_clause list -> fm_assoc -> fm_assoc

val fm_from_prototype_upstream : assigns_clause list -> from_mem

val from_recursive_summary_upstream : bool -> fun_summary -> fun_summary

val fm_bind_upstream : bool -> from_mem -> loc -> deps -> from_mem

val callwise_indirect_merge_upstream : ((loc * deps) list * deps) list -> deps

val callwise_return_summary_upstream :
  bool -> bool -> from_mem -> deps -> fun_summary

val cfg_preds_upstream :
  (node_id -> bool) -> (node_id -> node_set) -> cfg -> node_id -> node_set

val pdg_init_upstream :
  (loc -> bool) -> node_id -> loc -> int list -> pdg_state -> pdg_state

val pdg_build_call_ctrl_edges_upstream :
  node_id -> node_set -> node_set -> pdg_edge list

val pdg_spec_ret_deps_upstream :
  pdg_state -> pdg_state -> zone -> node_set * zone

val pdg_nodes_at_stmt_upstream :
  bool -> pdg_state -> pdg_state list -> loc -> node_set

val pdg_sig_merge_upstream :
  ('a1 -> 'a1 -> 'a1) -> 'a1 pdg_sig -> 'a1 pdg_sig -> 'a1 pdg_sig option

val prune_call_params_upstream :
  fun_sig_flags -> bool list -> Zarith_shim.z list -> Zarith_shim.z list

val sparecode_annot_visible_upstream : bool -> bool -> bool -> bool

val slicing_propagate_inimpl_upstream : zone -> zone -> zone

val slice_rd_zone_upstream : rw_stmt_kind -> zone

val postcond_visible_upstream : node_set option -> (node_id -> bool) -> bool

val mark_is_data_upstream : slice_mark -> bool

val mark_is_addr_upstream : slice_mark -> bool

val impact_filter_upstream : impact_node_kind -> zone -> bool

val impact_downward_inimpl_upstream : bool -> zone -> zone -> zone

val impact_add_todo_upstream : todo_map -> node_id -> bool -> zone -> todo_map

val impact_call_out_upstream : pdg_state option -> zone -> node_set option

val ds_stmt_modifies_upstream : stmt -> zone -> bool

val datascope_can_prove_assert_upstream :
  (loc -> bool) -> stmt -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val ds_bw_transfer_upstream : bool -> bool -> ds_state -> ds_state

val zones_compound_init_bw_upstream :
  loc -> zone -> (int * expr) list -> zone -> zone

val zones_process_one_call_upstream :
  zone -> loc option -> zone -> (zone -> zone) -> zone

val zones_combine_upstream : zone -> zone -> zone option

val api_eval_expr : (loc -> bool) -> store -> store -> expr -> Zarith_shim.z

val api_exec_stmt :
  int -> (loc -> bool) -> store -> store -> stmt -> store option

val api_from_stmt : int -> (loc -> bool) -> stmt -> from_mem

val api_from_dep_zone : (loc -> bool) -> fm_assoc -> loc -> zone

val api_from_array_init :
  (loc -> bool) -> zone -> loc -> int -> (int * expr) list -> from_mem ->
  from_mem

val api_from_prototype : (loc -> bool) -> assigns_clause list -> from_mem

val api_from_compose : (loc -> bool) -> from_mem -> from_mem -> from_mem

val api_from_substitute : (loc -> bool) -> from_mem -> deps -> deps option

val api_from_bind :
  (loc -> bool) -> bool -> from_mem -> zone -> deps -> from_mem

val api_from_recursive : bool -> fun_summary -> fun_summary

val api_callwise_indirect_merge : ((loc * deps) list * deps) list -> deps

val api_callwise_return : bool -> from_mem -> deps -> fun_summary

val api_cfg_preds : cfg -> node_id -> node_set

val api_pdom_compute : cfg -> int -> pdom_map

val api_ctrl_dpd : cfg -> pdom_map -> node_id -> node_set

val api_pdg_state_merge : pdg_state -> pdg_state -> bool * pdg_state

val api_pdg_write_range :
  (loc -> bool) -> node_id -> loc -> int -> pdg_state -> pdg_state

val api_pdg_backward_slice : pdg_graph -> int -> node_set -> node_set

val api_pdg_forward_impact : pdg_graph -> int -> node_set -> node_set

val api_pdg_call_ctrl_edges : node_id -> node_set -> node_set -> pdg_edge list

val api_pdg_spec_ret_deps : pdg_state -> pdg_state -> zone -> node_set * zone

val api_pdg_nodes_at_stmt :
  bool -> pdg_state -> pdg_state list -> loc -> node_set

val api_pdg_sig_merge : bool pdg_sig -> bool pdg_sig -> bool pdg_sig

val api_mark_make : bool -> bool -> bool -> slice_mark

val api_mark_is_data : slice_mark -> bool

val api_mark_is_addr : slice_mark -> bool

val api_mark_merge : slice_mark -> slice_mark -> slice_mark

val api_mark_minus : slice_mark -> slice_mark -> slice_mark

val api_slice_stmt : (loc -> bool) -> stmt -> zone -> stmt

val api_needed_vars : (loc -> bool) -> stmt -> zone -> zone

val api_prune_call_params :
  fun_sig_flags -> bool list -> Zarith_shim.z list -> Zarith_shim.z list

val api_prune_globals : zone -> zone -> zone -> zone

val api_sparecode_annot_visible : bool -> bool -> bool -> bool

val api_slicing_propagate_inimpl : zone -> zone -> zone

val api_slice_rd_zone : rw_stmt_kind -> zone

val api_postcond_visible : node_set option -> (node_id -> bool) -> bool

val api_impact_filter : impact_node_kind -> zone -> bool

val api_impact_add_todo : todo_map -> node_id -> bool -> zone -> todo_map

val api_impact_downward_inimpl : zone -> zone -> zone

val api_impact_call_out : pdg_state option -> zone -> node_set

val api_impact_outputs : (loc -> bool) -> fm_assoc -> zone -> zone -> zone

val api_datascope_transfer : bool -> ds_state -> ds_state

val api_datascope_rm_asserts :
  (loc -> bool) -> stmt -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val api_zones_compound_init : loc -> (int * expr) list -> zone -> zone

val api_zones_process_call :
  zone -> loc option -> zone -> (zone -> zone) -> zone

val api_zones_combine : zone -> zone -> zone option

val api_defs_ascend :
  call_graph_defs -> int -> fun_id list -> fun_id -> zone -> node_set * zone

val api_from_array_init_upstream :
  (loc -> bool) -> zone -> loc -> int -> (int * expr) list -> from_mem ->
  from_mem

val api_from_prototype_upstream : assigns_clause list -> from_mem

val api_from_recursive_upstream : bool -> fun_summary -> fun_summary

val api_from_bind_upstream : bool -> from_mem -> loc -> deps -> from_mem

val api_callwise_indirect_merge_upstream :
  ((loc * deps) list * deps) list -> deps

val api_callwise_return_upstream :
  bool -> bool -> from_mem -> deps -> fun_summary

val api_cfg_preds_upstream :
  (node_id -> bool) -> (node_id -> node_set) -> cfg -> node_id -> node_set

val api_pdg_init_upstream :
  (loc -> bool) -> node_id -> loc -> int list -> pdg_state -> pdg_state

val api_pdg_call_ctrl_edges_upstream :
  node_id -> node_set -> node_set -> pdg_edge list

val api_pdg_spec_ret_deps_upstream :
  pdg_state -> pdg_state -> zone -> node_set * zone

val api_pdg_nodes_at_stmt_upstream :
  bool -> pdg_state -> pdg_state list -> loc -> node_set

val api_pdg_sig_merge_upstream :
  bool pdg_sig -> bool pdg_sig -> bool pdg_sig option

val api_prune_call_params_upstream :
  fun_sig_flags -> bool list -> Zarith_shim.z list -> Zarith_shim.z list

val api_sparecode_annot_visible_upstream : bool -> bool -> bool -> bool

val api_slicing_propagate_inimpl_upstream : zone -> zone -> zone

val api_slice_rd_zone_upstream : rw_stmt_kind -> zone

val api_postcond_visible_upstream :
  node_set option -> (node_id -> bool) -> bool

val api_mark_is_data_upstream : slice_mark -> bool

val api_mark_is_addr_upstream : slice_mark -> bool

val api_impact_filter_upstream : impact_node_kind -> zone -> bool

val api_impact_downward_inimpl_upstream : bool -> zone -> zone -> zone

val api_impact_add_todo_upstream :
  todo_map -> node_id -> bool -> zone -> todo_map

val api_impact_call_out_upstream : pdg_state option -> zone -> node_set option

val api_datascope_rm_asserts_upstream :
  (loc -> bool) -> stmt -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val api_datascope_bw_transfer_upstream : bool -> bool -> ds_state -> ds_state

val api_zones_compound_init_upstream :
  loc -> zone -> (int * expr) list -> zone -> zone

val api_zones_process_call_upstream :
  zone -> loc option -> zone -> (zone -> zone) -> zone

val api_zones_combine_upstream : zone -> zone -> zone option
