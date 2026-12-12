
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Nat :
 sig
  val leb : int -> int -> bool

  val ltb : int -> int -> bool

  val max : int -> int -> int
 end

module Pos :
 sig
  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Z :
 sig
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type node = Zarith_shim.z

val node_start : node

val node_dumb : node

val msg_join : Zarith_shim.z

val msg_enter_loop : Zarith_shim.z

val msg_leave_loop : Zarith_shim.z

val msg_start_call : Zarith_shim.z

val msg_finalize_call : Zarith_shim.z

val msg_init_var : Zarith_shim.z

val msg_init_var_type : Zarith_shim.z

val msg_logic_assign : Zarith_shim.z

val msg_builtin : Zarith_shim.z

val msg_spec : Zarith_shim.z

type trace_event =
| EvAssign of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| EvAssume of Zarith_shim.z * Zarith_shim.z * bool
| EvEnterScope of Zarith_shim.z * Zarith_shim.z list
| EvLeaveScope of Zarith_shim.z * Zarith_shim.z list
| EvCallDeclared of Zarith_shim.z * Zarith_shim.z list * Zarith_shim.z option
| EvMsg of Zarith_shim.z

type concrete_trace = trace_event list

val zlist_eqb : Zarith_shim.z list -> Zarith_shim.z list -> bool

val zopt_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val trace_event_eqb : trace_event -> trace_event -> bool

type transition =
| TrEvent of trace_event
| TrEps
| TrLoop of Zarith_shim.z * node * ((node * transition) * node) list

type graph_edge = (node * transition) * node

type graph = graph_edge list

val transition_eqb : transition -> transition -> bool

val edge_eqb : graph_edge -> graph_edge -> bool

val edge_mem : graph_edge -> graph -> bool

type loops =
| LBase of node * graph
| LOpenLoop of Zarith_shim.z * node * graph * node * graph * loops
| LUnrollLoop of Zarith_shim.z * loops

type scope_kind =
| SkGlobal
| SkFormal of Zarith_shim.z * bool
| SkLocal of Zarith_shim.z
| SkResult of Zarith_shim.z

type trace_record = { tr_start : node; tr_current : loops; tr_next_id : 
                      node; tr_call_declared : bool;
                      tr_globals : Zarith_shim.z list;
                      tr_main_formals : Zarith_shim.z list }

type trace_state =
| TsBottom
| TsGraph of trace_record
| TsTop

val graph_eqb : graph -> graph -> bool

val loops_eqb : loops -> loops -> bool

val trace_record_eqb : trace_record -> trace_record -> bool

val trace_state_eqb : trace_state -> trace_state -> bool

val graph_empty : graph

val graph_singleton : node -> transition -> node -> graph

val graph_is_empty : graph -> bool

val graph_add_edge : node -> transition -> node -> graph -> graph

val graph_join : graph -> graph -> graph

val graph_diff : graph -> graph -> graph

val graph_is_included : graph -> graph -> bool

val graph_succs : node -> graph -> graph_edge list

val graph_max_node : graph -> node

val graph_shift : Zarith_shim.z -> graph -> graph

val node_mem : node -> node list -> bool

val eps_step_frontier : graph -> node list -> node list

val eps_closure_iter : int -> graph -> node list -> node list

val graph_epsilon_path : node -> node -> graph -> bool

val all_step_frontier : graph -> node list -> node list

val all_closure_iter : int -> graph -> node list -> node list

val graph_reachable_nodes : node -> graph -> node list

val graph_prune : node -> graph -> graph

val join_path : node -> graph -> node -> node -> (node * graph) * node

val loops_is_included : loops -> loops -> bool

val loops_join : node -> loops -> loops -> (loops * node) option

val loops_map_base :
  ((node * graph) -> (node * graph) * node) -> loops -> loops * node

val loops_get_current : loops -> node * graph

val loops_add_trans : node -> transition -> loops -> loops * node

val loops_append_subgraph :
  node -> node -> node -> graph -> loops -> loops * node

val list_splits : 'a1 list -> ('a1 list * 'a1 list) list

val trace_accept_graph :
  int -> graph -> node -> node -> concrete_trace -> bool

val trace_accept_loops : int -> node -> loops -> concrete_trace -> bool

val trace_accept_state : int -> trace_state -> concrete_trace -> bool

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type base_set0 = base_set

val traces_bottom : trace_state

val traces_top : trace_state

val traces_empty : trace_state

val is_declared_call : trace_state -> bool

val traces_is_included : trace_state -> trace_state -> bool

val traces_join : trace_state -> trace_state -> trace_state

val add_loop_to_record :
  Zarith_shim.z -> trace_record -> loops -> trace_record

val traces_widen :
  bool -> Zarith_shim.z -> trace_state -> trace_state -> trace_state

val traces_narrow : trace_state -> trace_state -> trace_state

val traces_add_trans : transition -> trace_state -> trace_state

val traces_add_event : trace_event -> trace_state -> trace_state

val traces_assign :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  trace_state -> trace_state

val traces_assume :
  Zarith_shim.z -> Zarith_shim.z -> bool -> trace_state -> trace_state

val traces_enter_scope :
  scope_kind -> Zarith_shim.z list -> trace_state -> trace_state

val traces_leave_scope :
  Zarith_shim.z -> Zarith_shim.z list -> trace_state -> trace_state

val traces_logic_assign : trace_state -> trace_state

val traces_init_var : trace_state -> trace_state

val traces_init_var_type : trace_state -> trace_state

val traces_builtin : trace_state -> trace_state

val traces_spec : trace_state -> trace_state

type call_arg = (Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z

val fold_arg_assigns :
  Zarith_shim.z -> call_arg list -> trace_state -> trace_state

val set_call_declared : bool -> trace_state -> trace_state

val traces_start_call :
  bool -> Zarith_shim.z -> Zarith_shim.z -> call_arg list -> Zarith_shim.z
  option -> bool -> trace_state -> trace_state

val traces_finalize_call :
  Zarith_shim.z -> bool -> trace_state -> trace_state -> trace_state

val traces_enter_loop : bool -> Zarith_shim.z -> trace_state -> trace_state

val traces_incr_loop_counter : Zarith_shim.z -> trace_state -> trace_state

val traces_leave_loop : Zarith_shim.z -> trace_state -> trace_state

val traces_relate : base_set0 -> trace_state -> base_set0

val traces_filter : base_set0 -> trace_state -> trace_state

val traces_reuse : base_set0 -> trace_state -> trace_state -> trace_state

val traces_overwrite : base_set0 -> trace_state -> trace_state -> trace_state

val graph_epsilon_path_upstream_aux : int -> node -> node -> graph -> bool

val graph_epsilon_path_upstream : node -> node -> graph -> bool

val loops_is_included_upstream : loops -> loops -> bool

val traces_top_sentinel_loops : loops

val loops_of_state_upstream : trace_state -> node * loops

val traces_is_included_upstream : trace_state -> trace_state -> bool

val loops_join_upstream : node -> loops -> loops -> (loops * node) option

val traces_join_upstream : trace_state -> trace_state -> trace_state option

val traces_widen_upstream :
  bool -> Zarith_shim.z -> trace_state -> trace_state -> trace_state option

val traces_narrow_upstream : trace_state -> trace_state -> trace_state

val traces_incr_loop_counter_upstream : trace_state -> trace_state option

val has_edge_to : node -> graph -> bool

val traces_leave_loop_upstream :
  Zarith_shim.z -> trace_state -> trace_state option

val traces_enter_loop_upstream :
  bool -> Zarith_shim.z -> trace_state -> trace_state

val traces_reuse_upstream :
  base_set0 -> trace_state -> trace_state -> trace_state

val transition_loop_depth : transition -> int

val graph_loop_depth : graph -> int

val loops_loop_depth : loops -> int

val state_loop_depth : trace_state -> int

val traces_widen_bounded :
  int -> bool -> Zarith_shim.z -> trace_state -> trace_state -> trace_state

val traces_widen_unify_upstream :
  Zarith_shim.z -> trace_state -> trace_state -> trace_state

val traces_start_call_safe :
  bool -> Zarith_shim.z -> Zarith_shim.z -> call_arg list -> Zarith_shim.z
  option -> bool -> trace_state -> trace_state

val traces_start_call_upstream :
  bool -> Zarith_shim.z -> Zarith_shim.z -> call_arg list -> Zarith_shim.z
  option -> bool -> trace_state -> trace_state

type post_analysis_result =
| PaOk of graph
| PaSkipped
| PaFatalCrash

val traces_post_analysis : bool -> trace_state -> post_analysis_result

val traces_post_analysis_upstream :
  bool -> trace_state -> post_analysis_result

val traces_assume_opt :
  Zarith_shim.z option -> Zarith_shim.z -> bool -> trace_state -> trace_state

val traces_assume_upstream :
  Zarith_shim.z option -> Zarith_shim.z -> bool -> trace_state -> trace_state
  option

val traces_overwrite_join :
  base_set0 -> trace_state -> trace_state -> trace_state

val traces_overwrite_upstream :
  base_set0 -> trace_state -> trace_state -> trace_state

val api_node_start : node

val api_node_dumb : node

val api_msg_join : Zarith_shim.z

val api_msg_enter_loop : Zarith_shim.z

val api_msg_leave_loop : Zarith_shim.z

val api_msg_start_call : Zarith_shim.z

val api_msg_finalize_call : Zarith_shim.z

val api_msg_init_var : Zarith_shim.z

val api_msg_init_var_type : Zarith_shim.z

val api_msg_logic_assign : Zarith_shim.z

val api_msg_builtin : Zarith_shim.z

val api_msg_spec : Zarith_shim.z

val api_ev_assign :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  trace_event

val api_ev_assume : Zarith_shim.z -> Zarith_shim.z -> bool -> trace_event

val api_ev_enter_scope : Zarith_shim.z -> Zarith_shim.z list -> trace_event

val api_ev_leave_scope : Zarith_shim.z -> Zarith_shim.z list -> trace_event

val api_ev_call_declared :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option -> trace_event

val api_ev_msg : Zarith_shim.z -> trace_event

val api_sk_global : scope_kind

val api_sk_formal : Zarith_shim.z -> bool -> scope_kind

val api_sk_local : Zarith_shim.z -> scope_kind

val api_sk_result : Zarith_shim.z -> scope_kind

val api_tr_event : trace_event -> transition

val api_tr_eps : transition

val api_tr_loop : Zarith_shim.z -> node -> graph -> transition

val api_lbase : node -> graph -> loops

val api_lopen_loop :
  Zarith_shim.z -> node -> graph -> node -> graph -> loops -> loops

val api_lunroll_loop : Zarith_shim.z -> loops -> loops

val api_mk_graph_state :
  node -> loops -> node -> bool -> Zarith_shim.z list -> Zarith_shim.z list ->
  trace_state

val api_event_eqb : trace_event -> trace_event -> bool

val api_transition_eqb : transition -> transition -> bool

val api_edge_eqb : graph_edge -> graph_edge -> bool

val api_loops_eqb : loops -> loops -> bool

val api_state_eqb : trace_state -> trace_state -> bool

val api_is_bottom : trace_state -> bool

val api_is_top : trace_state -> bool

val api_is_declared_call : trace_state -> bool

val api_state_start : trace_state -> node option

val api_state_loops : trace_state -> loops option

val api_state_globals : trace_state -> Zarith_shim.z list

val api_state_main_formals : trace_state -> Zarith_shim.z list

val api_loops_current_node : loops -> node

val api_loops_current_graph : loops -> graph

val api_graph_empty : graph

val api_graph_singleton : node -> transition -> node -> graph

val api_graph_add_edge : node -> transition -> node -> graph -> graph

val api_graph_join : graph -> graph -> graph

val api_graph_diff : graph -> graph -> graph

val api_graph_is_included : graph -> graph -> bool

val api_graph_succs : node -> graph -> graph_edge list

val api_graph_is_empty : graph -> bool

val api_graph_max_node : graph -> node

val api_graph_shift : Zarith_shim.z -> graph -> graph

val api_graph_epsilon_path : node -> node -> graph -> bool

val api_graph_reachable_nodes : node -> graph -> node list

val api_graph_prune : node -> graph -> graph

val api_join_path : node -> graph -> node -> node -> (node * graph) * node

val api_accepts_graph : int -> graph -> node -> node -> concrete_trace -> bool

val api_accepts_loops : int -> node -> loops -> concrete_trace -> bool

val api_accepts_trace : int -> trace_state -> concrete_trace -> bool

val api_bottom : trace_state

val api_top : trace_state

val api_empty : trace_state

val api_is_included : trace_state -> trace_state -> bool

val api_join : trace_state -> trace_state -> trace_state

val api_widen :
  bool -> Zarith_shim.z -> trace_state -> trace_state -> trace_state

val api_narrow : trace_state -> trace_state -> trace_state

val api_add_event : trace_event -> trace_state -> trace_state

val api_assign :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  trace_state -> trace_state

val api_assume :
  Zarith_shim.z -> Zarith_shim.z -> bool -> trace_state -> trace_state

val api_enter_scope :
  scope_kind -> Zarith_shim.z list -> trace_state -> trace_state

val api_leave_scope :
  Zarith_shim.z -> Zarith_shim.z list -> trace_state -> trace_state

val api_logic_assign : trace_state -> trace_state

val api_init_var : trace_state -> trace_state

val api_init_var_type : trace_state -> trace_state

val api_builtin : trace_state -> trace_state

val api_spec : trace_state -> trace_state

val api_start_call :
  bool -> Zarith_shim.z -> Zarith_shim.z -> call_arg list -> Zarith_shim.z
  option -> bool -> trace_state -> trace_state

val api_finalize_call :
  Zarith_shim.z -> bool -> trace_state -> trace_state -> trace_state

val api_enter_loop : bool -> Zarith_shim.z -> trace_state -> trace_state

val api_incr_loop_counter : Zarith_shim.z -> trace_state -> trace_state

val api_leave_loop : Zarith_shim.z -> trace_state -> trace_state

val api_bs_bottom : base_set0

val api_bs_fin : Zarith_shim.z list -> base_set0

val api_bs_top : base_set0

val api_relate : base_set0 -> trace_state -> base_set0

val api_filter : base_set0 -> trace_state -> trace_state

val api_reuse : base_set0 -> trace_state -> trace_state -> trace_state

val api_overwrite : base_set0 -> trace_state -> trace_state -> trace_state

val api_graph_epsilon_path_upstream : node -> node -> graph -> bool

val api_loops_is_included_upstream : loops -> loops -> bool

val api_is_included_upstream : trace_state -> trace_state -> bool

val api_loops_join_upstream : node -> loops -> loops -> (loops * node) option

val api_join_upstream : trace_state -> trace_state -> trace_state option

val api_widen_upstream :
  bool -> Zarith_shim.z -> trace_state -> trace_state -> trace_state option

val api_narrow_upstream : trace_state -> trace_state -> trace_state

val api_incr_loop_counter_upstream : trace_state -> trace_state option

val api_leave_loop_upstream :
  Zarith_shim.z -> trace_state -> trace_state option

val api_enter_loop_upstream :
  bool -> Zarith_shim.z -> trace_state -> trace_state

val api_reuse_upstream :
  base_set0 -> trace_state -> trace_state -> trace_state

val api_state_loop_depth : trace_state -> int

val api_widen_bounded :
  int -> bool -> Zarith_shim.z -> trace_state -> trace_state -> trace_state

val api_widen_unify_upstream :
  Zarith_shim.z -> trace_state -> trace_state -> trace_state

val api_start_call_safe :
  bool -> Zarith_shim.z -> Zarith_shim.z -> call_arg list -> Zarith_shim.z
  option -> bool -> trace_state -> trace_state

val api_start_call_upstream :
  bool -> Zarith_shim.z -> Zarith_shim.z -> call_arg list -> Zarith_shim.z
  option -> bool -> trace_state -> trace_state

val api_post_analysis : bool -> trace_state -> post_analysis_result

val api_post_analysis_upstream : bool -> trace_state -> post_analysis_result

val api_assume_opt :
  Zarith_shim.z option -> Zarith_shim.z -> bool -> trace_state -> trace_state

val api_assume_upstream :
  Zarith_shim.z option -> Zarith_shim.z -> bool -> trace_state -> trace_state
  option

val api_overwrite_join :
  base_set0 -> trace_state -> trace_state -> trace_state

val api_overwrite_upstream :
  base_set0 -> trace_state -> trace_state -> trace_state
