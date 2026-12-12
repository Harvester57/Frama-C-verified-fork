
val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Nat :
 sig
  val eqb : int -> int -> bool

  val divmod : int -> int -> int -> int -> int * int

  val div : int -> int -> int
 end

module Pos :
 sig
  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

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

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type loc = Zarith_shim.z

type zone = loc list

type stmt_id = Zarith_shim.z

type fun_id = Zarith_shim.z

type state_id = Zarith_shim.z

type bhv_id = Zarith_shim.z

type tu_id = Zarith_shim.z

val z_mem : loc -> zone -> bool

val z_add : loc -> zone -> zone

val z_union : zone -> zone -> zone

val z_inter : zone -> zone -> zone

val z_diff : zone -> zone -> zone

val z_subset : zone -> zone -> bool

val z_empty : zone

val z_singleton : loc -> zone

val z_range : loc -> int -> zone

type store = loc -> Zarith_shim.z

val store_upd : store -> loc -> Zarith_shim.z -> store

type bmem = Zarith_shim.z -> Zarith_shim.z

type rel_op =
| RLt
| RLe
| RGt
| RGe
| REq
| RNe

val rel_op_eqb : rel_op -> rel_op -> bool

val eval_rel : rel_op -> Zarith_shim.z -> Zarith_shim.z -> bool

val sym_rel : rel_op -> rel_op

val neg_rel : rel_op -> rel_op

type bool3 =
| B3True
| B3False
| B3Undef

val b3_of_bool : bool -> bool3

val b3_not : bool3 -> bool3

val b3_and : bool3 -> bool3 -> bool3

val b3_or : bool3 -> bool3 -> bool3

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

type dgraph = { dg_nodes : zone;
                dg_edges : (Zarith_shim.z * Zarith_shim.z) list }

val dg_succs : dgraph -> Zarith_shim.z -> zone

val dg_preds : dgraph -> Zarith_shim.z -> zone

val dg_step : dgraph -> zone -> zone

val dg_reach_fuel : int -> dgraph -> zone -> zone

val dg_reach : dgraph -> zone -> zone

type aorai_event =
| EvCall of fun_id * bhv_id list
| EvRet of fun_id

type aorai_term =
| ATConst of Zarith_shim.z
| ATVar of loc
| ATAdd of aorai_term * aorai_term
| ATSub of aorai_term * aorai_term

val eval_aorai_term : store -> aorai_term -> Zarith_shim.z

val aorai_term_eqb : aorai_term -> aorai_term -> bool

val aorai_term_vars : aorai_term -> zone

type aorai_cond =
| ACTrue
| ACFalse
| ACCall of fun_id * bhv_id option
| ACRet of fun_id
| ACRel of rel_op * aorai_term * aorai_term
| ACNot of aorai_cond
| ACAnd of aorai_cond * aorai_cond
| ACOr of aorai_cond * aorai_cond

val eval_aorai_cond : aorai_event -> store -> aorai_cond -> bool

type rel_atom = (rel_op * aorai_term) * aorai_term

val rel_atom_eqb : rel_atom -> rel_atom -> bool

val aorai_swap_rel : rel_atom -> rel_atom

val aorai_swap_rel_upstream : rel_atom -> rel_atom

val aorai_contradict_rel : rel_atom -> rel_atom -> bool

val aorai_contradict_rel_upstream : rel_atom -> rel_atom -> bool

type aorai_lit =
| LitCall of fun_id * bhv_id option
| LitNotCall of fun_id * bhv_id option
| LitRet of fun_id
| LitNotRet of fun_id
| LitRel of rel_op * aorai_term * aorai_term

type aorai_clause = aorai_lit list

type aorai_dnf = aorai_clause list

val option_z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val aorai_lit_eqb : aorai_lit -> aorai_lit -> bool

val aorai_clause_eqb : aorai_clause -> aorai_clause -> bool

val aorai_neg_lit : aorai_lit -> aorai_lit

val dnf_and_clause : aorai_clause -> aorai_dnf -> aorai_dnf

val dnf_and : aorai_dnf -> aorai_dnf -> aorai_dnf

val aorai_to_dnf_pol : bool -> aorai_cond -> aorai_dnf

val aorai_to_dnf : aorai_cond -> aorai_dnf

type pos_ev_acc =
| PEvNone
| PEvCall of fun_id * bhv_id list
| PEvRet of fun_id

val pos_ev_to_lits : pos_ev_acc -> aorai_clause

val collect_pos_ev : pos_ev_acc -> aorai_clause -> pos_ev_acc option

val filter_non_pos_lits : pos_ev_acc -> aorai_clause -> aorai_clause option

val aorai_positive_call_ret : aorai_clause -> aorai_clause option

type pos_ev_up =
| PEvUpNone
| PEvUpCall of fun_id * bhv_id option
| PEvUpRet of fun_id

val collect_pos_ev_upstream : pos_ev_up -> aorai_clause -> pos_ev_up option

val filter_non_pos_upstream : pos_ev_up -> aorai_clause -> aorai_clause option

val aorai_positive_call_ret_upstream : aorai_clause -> aorai_clause option

val lit_contradicts_rel : rel_atom -> aorai_clause -> bool

val aorai_clause_has_rel_contra : aorai_clause -> bool

val aorai_simplify_clause : aorai_clause -> aorai_clause option

val aorai_simplify_clauses_acc : aorai_dnf -> aorai_dnf -> aorai_dnf

val aorai_simplify_clauses : aorai_dnf -> aorai_dnf

val aorai_negative_clause : aorai_clause -> aorai_clause

val aorai_simplify_clauses_upstream_acc : aorai_dnf -> aorai_dnf -> aorai_dnf

val aorai_simplify_clauses_upstream : aorai_dnf -> aorai_dnf

val aorai_cond_of_lit : aorai_lit -> aorai_cond

val aorai_cond_of_clause : aorai_clause -> aorai_cond

val aorai_cond_of_dnf : aorai_dnf -> aorai_cond

val aorai_simplify_cond : aorai_cond -> aorai_cond

val aorai_cmp_to_Z : int -> Zarith_shim.z

val aorai_eval_rel_val : rel_op -> Zarith_shim.z -> Zarith_shim.z -> bool

val aorai_eval_rel_val_upstream :
  rel_op -> Zarith_shim.z -> Zarith_shim.z -> bool

type init_var_info = { ivi_init : Zarith_shim.z option; ivi_volatile : 
                       bool; ivi_extern : bool }

type init_env = { ie_lib_entry : bool; ie_vars : (loc * init_var_info) list }

val lookup_init_var :
  (loc * init_var_info) list -> loc -> init_var_info option

val aorai_eval_var_init : init_env -> loc -> Zarith_shim.z option

val aorai_eval_var_init_upstream : init_env -> loc -> Zarith_shim.z option

val aorai_eval_term_init : init_env -> aorai_term -> Zarith_shim.z option

val aorai_eval_term_init_upstream :
  init_env -> aorai_term -> Zarith_shim.z option

val aorai_eval_rel_init : init_env -> fun_id -> aorai_cond -> bool3

val aorai_eval_rel_init_upstream : init_env -> fun_id -> aorai_cond -> bool3

type aorai_range =
| RFixed of Zarith_shim.z
| RInterval of Zarith_shim.z * Zarith_shim.z
| RUnbounded of Zarith_shim.z
| RUnknown

val aorai_included_range : aorai_range -> aorai_range -> bool

val aorai_included_range_upstream : aorai_range -> aorai_range -> bool

val aorai_merge_range : aorai_range -> aorai_range -> aorai_range

val aorai_compose_range : aorai_range -> aorai_range -> aorai_range

val aorai_join_range : aorai_range -> aorai_range -> aorai_range

val aorai_join_range_upstream : aorai_range -> aorai_range -> aorai_range

type state_rel = (state_id * state_id) list

val compose_state_rel : state_rel -> state_rel -> state_rel

val aorai_exit_loops : state_rel list -> state_rel -> state_rel

val aorai_exit_loops_upstream : state_rel list -> state_rel -> state_rel

type aorai_action = { act_var : loc; act_rhs : aorai_term }

val exec_aorai_action : store -> aorai_action -> store

val exec_aorai_actions : store -> aorai_action list -> store

val action_written_locs : aorai_action list -> zone

val action_read_locs : aorai_action list -> zone

type state_label =
| LblPre
| LblLoopEntry
| LblHere

type post_guard_spec = { pg_label : state_label; pg_cond : aorai_cond }

val aorai_post_guard : aorai_cond -> aorai_action list -> post_guard_spec

val aorai_post_guard_upstream :
  aorai_cond -> aorai_action list -> post_guard_spec

type loop_inv_eq = { li_lhs_var : loc; li_rhs_label : state_label;
                     li_rhs_var : loc; li_offset : Zarith_shim.z }

val aorai_loop_inv_label : state_label -> state_label

val aorai_loop_inv_label_upstream : state_label -> state_label

val mk_loop_inv_eq : state_label -> loc -> loc -> Zarith_shim.z -> loop_inv_eq

val mk_loop_inv_eq_upstream :
  state_label -> loc -> loc -> Zarith_shim.z -> loop_inv_eq

type aorai_trans = { tr_src : state_id; tr_dst : state_id;
                     tr_guard : aorai_cond; tr_actions : aorai_action list }

val aorai_other_guard : aorai_cond list -> aorai_cond

val aorai_default_trans :
  state_id -> state_id -> aorai_cond list -> aorai_action list -> aorai_trans

val aorai_default_trans_upstream :
  state_id -> state_id -> aorai_cond list -> aorai_action list -> aorai_trans

val aorai_parse_sub_left_aux : aorai_term -> aorai_term list -> aorai_term

val aorai_parse_sub_left : aorai_term -> aorai_term list -> aorai_term

val aorai_parse_sub_right_upstream :
  aorai_term -> aorai_term list -> aorai_term

type aorai_automaton = { aa_states : state_id list; aa_reject : state_id;
                         aa_cur_state_loc : loc; aa_history_locs : loc list;
                         aa_bhv_reads : (bhv_id * zone) list;
                         aa_trans : aorai_trans list }

val lookup_bhv_reads : (bhv_id * zone) list -> bhv_id -> zone

val aorai_cond_read_locs : (bhv_id * zone) list -> aorai_cond -> zone

val aorai_cond_read_locs_upstream : aorai_cond -> zone

val find_enabled_trans :
  aorai_trans list -> state_id -> aorai_event -> store -> aorai_trans option

val shift_history : loc list -> Zarith_shim.z -> store -> store

val aorai_all_action_writes : aorai_automaton -> zone

val aorai_all_trans_reads : aorai_automaton -> zone

val aorai_all_trans_reads_upstream : aorai_automaton -> zone

val aorai_sync_assigns : aorai_automaton -> zone

val aorai_sync_assigns_upstream : aorai_automaton -> zone

val aorai_sync_from : aorai_automaton -> zone

val aorai_sync_from_upstream : aorai_automaton -> zone

val effective_reach :
  aorai_automaton -> bool -> state_id list -> state_id list

val effective_reach_upstream : bool -> state_id list -> state_id list

val filter_reach_trans : state_id list -> aorai_trans list -> aorai_trans list

type sync_result = { sr_state : state_id; sr_store : store; sr_assigns : 
                     zone; sr_from : zone }

val aorai_sync_step :
  aorai_automaton -> bool -> state_id list -> state_id -> aorai_event -> store
  -> sync_result

val aorai_sync_step_upstream :
  aorai_automaton -> bool -> state_id list -> state_id -> aorai_event -> store
  -> sync_result

type sp_ctype =
| CTChar
| CTInt
| CTBool
| CTBitfield of Zarith_shim.z
| CTFloat
| CTStruct of Zarith_shim.z * bool * bool
| CTUnion of Zarith_shim.z
| CTArray of Zarith_shim.z * Zarith_shim.z option
| CTFun
| CTVoid

val ct_sizeof : sp_ctype -> Zarith_shim.z

val ct_has_unique_repr : sp_ctype -> bool

val ct_all_ones_valid : sp_ctype -> bool

val ct_is_union : sp_ctype -> bool

val ct_is_char_composed : sp_ctype -> bool

val ct_is_complete_non_void : sp_ctype -> bool

val ct_supported_inst : sp_ctype -> bool

val bmem_slice_eqb :
  bmem -> bmem -> Zarith_shim.z -> Zarith_shim.z -> int -> bool

val bmem_elems_eqb :
  bmem -> bmem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int ->
  bool

val inst_memmove_post :
  bmem -> bmem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val inst_memmove_post_upstream :
  bmem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val inst_memset_aligned : sp_ctype -> Zarith_shim.z -> bool

val inst_memset_aligned_upstream : sp_ctype -> Zarith_shim.z -> bool

val inst_memset_assigns_bytes : sp_ctype -> Zarith_shim.z -> Zarith_shim.z

val inst_memset_byte_val : sp_ctype -> Zarith_shim.z -> Zarith_shim.z option

val inst_memset_byte_val_upstream :
  sp_ctype -> Zarith_shim.z -> Zarith_shim.z option

val inst_memcmp_iff_admissible : sp_ctype -> bool

val inst_memcmp_iff_upstream : sp_ctype -> bool

val inst_calloc_count :
  sp_ctype -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val inst_calloc_count_upstream :
  sp_ctype -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val inst_never_allocable : Zarith_shim.z -> Zarith_shim.z -> bool

val inst_never_allocable_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

type sp_arg_kind =
| ArgValueOf of sp_ctype
| ArgOfNull of sp_ctype

type sp_stdlib_op =
| OpMemcpy
| OpMemmove
| OpMemset
| OpMemcmp
| OpMalloc
| OpCalloc
| OpFree

type sp_callee = { sc_op : sp_stdlib_op; sc_has_body : bool;
                   sc_key_arg : sp_arg_kind }

val inst_can_specialize : sp_callee -> bool

val inst_can_specialize_upstream : sp_callee -> bool

type loop_stmt =
| SSkip
| SAssign of loc * expr
| SSeq of loop_stmt * loop_stmt
| SIf of expr * loop_stmt * loop_stmt
| SContinue
| SBreak
| SFor of loop_stmt * expr * loop_stmt * loop_stmt
| SDoWhile of loop_stmt * expr

val stmt_is_simple : loop_stmt -> bool

val rewrite_continue : loop_stmt -> loop_stmt -> loop_stmt

val acsl_unroll_for : loop_stmt -> loop_stmt

val acsl_unroll_for_upstream : loop_stmt -> loop_stmt

type var_name = Zarith_shim.z

type var_id = Zarith_shim.z

type acsl_label =
| LblInit
| LblPre0
| LblHere0
| LblOld
| LblPost
| LblCStmt of stmt_id

type acsl_linkage =
| LinkStatic
| LinkExtern

type acsl_global = { ag_tu : tu_id; ag_name : var_name;
                     ag_link : acsl_linkage; ag_vid : var_id }

type acsl_local = { al_name : var_name; al_vid : var_id }

type acsl_fun_env = { af_tu : tu_id; af_formals : acsl_local list;
                      af_locals : acsl_local list; af_c_labels : stmt_id list }

val lookup_local : acsl_local list -> var_name -> var_id option

val lookup_static_tu : acsl_global list -> tu_id -> var_name -> var_id option

val lookup_extern : acsl_global list -> var_name -> var_id option

val lookup_global_tu : acsl_global list -> tu_id -> var_name -> var_id option

val lookup_global_any_upstream : acsl_global list -> var_name -> var_id option

val acsl_resolve_var :
  bool -> acsl_global list -> acsl_fun_env -> acsl_label -> var_name -> var_id
  option

val acsl_resolve_var_upstream :
  bool -> acsl_global list -> acsl_fun_env -> acsl_label -> var_name -> var_id
  option

type acsl_error =
| ErrDuplicateTerminates
| ErrDuplicateDecreases
| ErrBodyLabelInFunspec of stmt_id
| ErrIncludeCycle of Zarith_shim.z
| ErrInvalidCallIndex of Zarith_shim.z
| ErrEmptyMarkupTarget

type 'a acsl_result =
| AcslOk of 'a
| AcslErr of acsl_error

type 'a acsl_upstream_outcome =
| UpOk of 'a
| UpCrash
| UpDiverge

type acsl_funspec = { fs_terminates : Zarith_shim.z option;
                      fs_decreases : Zarith_shim.z option;
                      fs_labels_used : acsl_label list; fs_assigns : 
                      zone }

val acsl_first_bad_funspec_label : acsl_label list -> stmt_id option

val opt_merge_clause :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val acsl_merge_funspec :
  acsl_funspec -> acsl_funspec -> acsl_funspec acsl_result

val acsl_merge_funspec_upstream :
  acsl_funspec -> acsl_funspec -> acsl_funspec acsl_upstream_outcome

val lookup_inc :
  (Zarith_shim.z * Zarith_shim.z list) list -> Zarith_shim.z -> Zarith_shim.z
  list

val acsl_resolve_list :
  (Zarith_shim.z -> Zarith_shim.z list acsl_result) -> Zarith_shim.z list ->
  Zarith_shim.z list acsl_result

val acsl_resolve_includes_aux :
  int -> (Zarith_shim.z * Zarith_shim.z list) list -> zone -> Zarith_shim.z ->
  Zarith_shim.z list acsl_result

val acsl_resolve_includes :
  (Zarith_shim.z * Zarith_shim.z list) list -> Zarith_shim.z -> Zarith_shim.z
  list acsl_result

val acsl_resolve_includes_upstream :
  int -> (Zarith_shim.z * Zarith_shim.z list) list -> Zarith_shim.z ->
  Zarith_shim.z list acsl_upstream_outcome

type acsl_markup =
| MkCall of Zarith_shim.z
| MkIndirectCall
| MkStmtLabel of stmt_id

type acsl_call_table = { ct_direct_calls : (Zarith_shim.z * stmt_id) list;
                         ct_indirect_calls : stmt_id list;
                         ct_labeled_stmts : stmt_id list }

val lookup_direct_calls :
  (Zarith_shim.z * stmt_id) list -> Zarith_shim.z -> stmt_id list

val acsl_resolve_markup :
  acsl_call_table -> acsl_markup -> stmt_id list acsl_result

val acsl_resolve_markup_upstream :
  acsl_call_table -> acsl_markup -> stmt_id list acsl_result

type op_state = { os_over_in : zone; os_under_out : zone; os_over_out : 
                  zone; os_nonterm_in : zone }

val op_state_join : op_state -> op_state -> op_state

val inout_nonterm_subcall : op_state -> zone -> op_state

val inout_nonterm_subcall_upstream : op_state -> zone -> op_state

val inout_add_read : zone -> op_state -> op_state

val inout_add_out :
  zone -> zone -> bool -> zone -> zone -> op_state -> op_state

val inout_add_out_upstream : bool -> zone -> zone -> op_state -> op_state

type init_field = { if_target : zone; if_deps : zone; if_exact : bool }

val fold_init_fields : zone -> zone -> init_field list -> op_state -> op_state

val inout_compound_init :
  zone -> zone -> bool -> zone -> init_field list -> op_state -> op_state

val inout_compound_init_upstream :
  zone -> zone -> bool -> zone -> init_field list -> op_state -> op_state

type deref_stmt =
| DSReadMem of loc * Zarith_shim.z * int
| DSAddrOfMem of loc * Zarith_shim.z * int
| DSSizeOfMem of loc * Zarith_shim.z * int
| DSCall of fun_id
| DSSeq of deref_stmt * deref_stmt

val lookup_fun_zone : (fun_id * zone) list -> fun_id -> zone

val inout_derefs : (fun_id * zone) list -> deref_stmt -> zone

val inout_derefs_upstream : deref_stmt -> zone

type asm_instr = { asm_outs : zone; asm_ins : zone; asm_exact_outs : bool }

val inout_asm : zone -> zone -> asm_instr -> op_state -> op_state

val inout_asm_upstream : op_state -> asm_instr -> op_state

val inout_asm_raw_inputs : asm_instr -> zone

val inout_asm_raw_inputs_upstream : asm_instr -> zone

type inout_stmt =
| ISkip
| IRead of zone
| IAssign of zone * zone * bool
| IAsm of asm_instr
| ICallNonterm of zone
| ISeq of inout_stmt * inout_stmt
| IIf of zone * inout_stmt * inout_stmt

val inout_eval : zone -> zone -> inout_stmt -> op_state -> op_state

val cg_subgraph : dgraph -> zone -> dgraph

val edge_endpoints : (Zarith_shim.z * Zarith_shim.z) list -> zone

val cg_subgraph_upstream : dgraph -> zone -> dgraph option

val cg_service_roots : dgraph -> zone -> zone

val cg_service_roots_upstream : dgraph -> zone -> zone option

val cg_in_degree : dgraph -> Zarith_shim.z -> int

val cg_out_degree : dgraph -> Zarith_shim.z -> int

val cg_is_uncalled_leaf : dgraph -> Zarith_shim.z -> Zarith_shim.z -> bool

val cg_is_uncalled_leaf_upstream :
  (Zarith_shim.z -> bool) -> dgraph -> Zarith_shim.z -> Zarith_shim.z -> bool

val cg_prune_uncalled : dgraph -> fun_id -> dgraph

val cg_prune_uncalled_upstream : dgraph -> fun_id -> dgraph

val edge_mem :
  (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) list ->
  bool

val dedup_edges :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list

val cg_nb_calls : dgraph -> int

val cg_nb_calls_upstream : dgraph -> int

type c_int_width =
| W8
| W16
| W32
| W64

val int_modulus : c_int_width -> Zarith_shim.z

val int_half_modulus : c_int_width -> Zarith_shim.z

val int_min : c_int_width -> bool -> Zarith_shim.z

val int_max : c_int_width -> bool -> Zarith_shim.z

val loop_not_cond : rel_op -> rel_op

val loop_not_cond_upstream : rel_op -> rel_op

type var_info = { vi_id : loc; vi_addrof : bool; vi_glob : bool;
                  vi_volatile : bool }

type loop_instr =
| LISetAffine of loc * loc * Zarith_shim.z
| LISetUnknown of loc
| LICall of loc option * bool
| LIAsm of zone

type abs_counter =
| ACAffine of loc * Zarith_shim.z
| ACUnknown

val loop_store_transfer : var_info -> loop_instr -> abs_counter -> abs_counter

val loop_store_transfer_upstream :
  var_info -> loop_instr -> abs_counter -> abs_counter

val loop_no_wrap_check :
  c_int_width -> bool -> (c_int_width * bool) option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val loop_no_wrap_check_upstream :
  c_int_width -> bool -> (c_int_width * bool) option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

type loop_spec = { ls_width : c_int_width; ls_signed : bool;
                   ls_cast : (c_int_width * bool) option;
                   ls_init : Zarith_shim.z; ls_inc : Zarith_shim.z;
                   ls_offset : Zarith_shim.z; ls_bound : Zarith_shim.z;
                   ls_rel : rel_op; ls_do_while : bool;
                   ls_counter_clean : bool }

val raw_guard_iters :
  rel_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val loop_bound_compute : loop_spec -> Zarith_shim.z option

val loop_bound_compute_upstream : loop_spec -> bool -> Zarith_shim.z option

val region_compile_preds :
  dgraph -> zone -> (Zarith_shim.z -> Zarith_shim.z -> bool) -> Zarith_shim.z
  -> zone

val region_compile_preds_upstream :
  dgraph -> zone -> (Zarith_shim.z -> Zarith_shim.z -> bool) -> Zarith_shim.z
  -> zone

val region_compile_list_fuel :
  (Zarith_shim.z -> zone) -> int -> zone -> zone option

val region_compile_fuel :
  (Zarith_shim.z -> zone) -> int -> Zarith_shim.z -> zone option

val region_step_upstream :
  dgraph -> zone -> (Zarith_shim.z -> Zarith_shim.z -> bool) -> Zarith_shim.z
  -> zone

type nt_stmt_kind =
| NTLoop
| NTGoto
| NTRet
| NTCall of bool * bool * bool * bool
| NTOther

type nt_node = { ntn_id : stmt_id; ntn_kind : nt_stmt_kind;
                 ntn_eva_before : bool; ntn_eva_after_empty : bool;
                 ntn_has_ub_alarm : bool; ntn_syntactic_dead : bool }

type nt_cfg = { nt_nodes : nt_node list; nt_edges : (stmt_id * stmt_id) list;
                nt_entry : stmt_id; nt_ret : stmt_id }

val nt_node_ids : nt_cfg -> zone

val nt_graph : nt_cfg -> dgraph

val nt_reach_from : nt_cfg -> stmt_id -> zone

val nt_reach_plus : nt_cfg -> stmt_id -> zone

val nt_node_is_exit_or_ub : nt_node -> bool

val nt_no_ub_or_exit_in : nt_cfg -> zone -> bool

val nt_is_closed_cycle : nt_cfg -> stmt_id -> bool

type nt_call_outcome =
| NTCTerminates
| NTCNonTerm
| NTCUbAlarm
| NTCExitIgnored

val nonterm_call_status :
  bool -> bool -> bool -> bool -> bool -> bool -> nt_call_outcome

val nonterm_call_status_upstream :
  bool -> bool -> bool -> bool -> bool -> bool -> nt_call_outcome

type nt_warning =
| NTWarnCycle of stmt_id
| NTWarnCall of stmt_id
| NTWarnStmt of stmt_id
| NTWarnUnreachReturn of stmt_id
| NTWarnDeadStmt of stmt_id

val nonterm_node_warns : nt_cfg -> nt_node -> nt_warning list

val nt_ret_reachable : nt_cfg -> bool

val nt_has_reachable_exit : nt_cfg -> bool

val nonterm_stmt_warns : nt_cfg -> nt_warning list

val nonterm_unreach_ret_warns : nt_cfg -> nt_warning list

val nonterm_dead_warns : nt_cfg -> nt_warning list

val nonterm_analyze : nt_cfg -> bool -> nt_warning list

val nonterm_node_warns_upstream : nt_cfg -> nt_node -> nt_warning list

val nonterm_analyze_upstream : nt_cfg -> bool -> nt_warning list

type vpath =
| VPVar of Zarith_shim.z
| VPDeref of vpath
| VPField of vpath * Zarith_shim.z
| VPIndex of vpath * Zarith_shim.z option

val opt_Z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val vpath_eqb : vpath -> vpath -> bool

type vbase_type =
| VBTInt
| VBTUint
| VBTPtr of bool * bool * vbase_type

val vbase_type_eqb : vbase_type -> vbase_type -> bool

type vqual_type = { vqt_const : bool; vqt_vol : bool; vqt_base : vbase_type }

val vol_type_compat : bool -> vqual_type -> vqual_type -> bool

type vol_binding = { vb_path : vpath; vb_type : vqual_type;
                     vb_read_hook : fun_id option;
                     vb_write_hook : fun_id option }

val vol_match_lpath : bool -> vpath -> vqual_type -> vol_binding -> bool

val vol_norm_upstream : vpath -> vpath

val vol_match_lpath_upstream : vpath -> vol_binding -> bool

val vol_lookup_hook :
  bool -> vpath -> vqual_type -> vol_binding list -> fun_id option

val vol_lookup_hook_upstream :
  bool -> vpath -> vol_binding list -> fun_id option

type stub_sig = { ss_first_is_fun_ptr : bool; ss_expected_arity : int;
                  ss_actual_args : int }

val stub_arity_wf : stub_sig -> bool

type vol_instr =
| VISet of vpath * vqual_type * bool * Zarith_shim.z
| VIRead of vpath * vqual_type * bool
| VILocalInitAssign of vpath * vqual_type * bool * Zarith_shim.z
| VILocalInitCons of vpath * vqual_type * bool * fun_id
| VICallPtr of stub_sig * fun_id

type vol_rewrite_res =
| VRHookWrite of fun_id * vpath * vqual_type * Zarith_shim.z
| VRHookRead of fun_id * vpath * vqual_type
| VRHookConsWrite of fun_id * fun_id * vpath * vqual_type
| VRStubCall of fun_id * int
| VRKeep of vol_instr
| VRReject of Zarith_shim.z
| VRCrash

val vol_rewrite_instr : vol_binding list -> vol_instr -> vol_rewrite_res

val vol_rewrite_instr_upstream :
  vol_binding list -> vol_instr -> vol_rewrite_res

type ipdg_edge_kind =
| EDData
| EDAddr
| EDCtrl
| EDInCtrl

type ipdg_edge = { ie_src : stmt_id; ie_dst : stmt_id;
                   ie_kind : ipdg_edge_kind }

type pdg_status =
| PdgExact of ipdg_edge list
| PdgTop
| PdgBottom

type ipdg = { ipdg_nodes : zone; ipdg_status : pdg_status }

val ipdg_fwd_edges : ipdg_edge list -> (Zarith_shim.z * Zarith_shim.z) list

val ipdg_bwd_edges : ipdg_edge list -> (Zarith_shim.z * Zarith_shim.z) list

val ipdg_edge_kept_upstream : ipdg_edge -> bool

val sec_slice_bwd : ipdg -> zone -> zone

val sec_slice_fwd : ipdg -> zone -> zone

val sec_slice_upstream : bool -> ipdg -> zone -> zone

type sec_top_res =
| SecSlice of zone
| SecCrashTop

val sec_handle_top : ipdg -> bool -> zone -> sec_top_res

val sec_handle_top_upstream : ipdg -> bool -> zone -> sec_top_res

type cp_val =
| CPInt of Zarith_shim.z
| CPFloatBits of Zarith_shim.z * bool
| CPPtr of bool * Zarith_shim.z * Zarith_shim.z

type cp_binop =
| CPBAdd
| CPBSub
| CPBMul
| CPBDiv

type cp_expr =
| CPEConst of cp_val
| CPEVar of loc * bool
| CPEDeref of cp_expr * bool * loc
| CPEBinop of cp_binop * cp_expr * cp_expr

val cp_has_volatile : cp_expr -> bool

val cp_fold_expr : cp_expr -> cp_val option -> cp_expr

val cp_fold_expr_upstream : cp_expr -> cp_val option -> cp_expr

type cp_float_lit =
| CFLHexExact of Zarith_shim.z
| CFLDecTrunc of Zarith_shim.z
| CFLInvalidInf

val cp_format_float : Zarith_shim.z -> bool -> cp_float_lit option

val cp_format_float_upstream : Zarith_shim.z -> bool -> cp_float_lit option

val cp_parse_float : cp_float_lit -> cp_val option

type cp_guard_res =
| CPFoldVal of cp_val
| CPFoldPtrIndex of Zarith_shim.z * Zarith_shim.z
| CPNoFold
| CPCrashDivZero

val cp_guard_fold : bool -> cp_val -> cp_guard_res

val cp_guard_fold_upstream : bool -> bool -> cp_val -> cp_guard_res

val cp_fold_verified : cp_expr -> bool -> cp_val option -> cp_expr

val api_b3_and : bool3 -> bool3 -> bool3

val api_b3_or : bool3 -> bool3 -> bool3

val api_b3_not : bool3 -> bool3

val api_aorai_swap_rel : rel_atom -> rel_atom

val api_aorai_contradict_rel : rel_atom -> rel_atom -> bool

val api_aorai_simplify_clauses : aorai_dnf -> aorai_dnf

val api_aorai_positive_call_ret : aorai_clause -> aorai_clause option

val api_aorai_simplify_cond : aorai_cond -> aorai_cond

val api_aorai_eval_rel_init : init_env -> fun_id -> aorai_cond -> bool3

val api_aorai_included_range : aorai_range -> aorai_range -> bool

val api_aorai_merge_range : aorai_range -> aorai_range -> aorai_range

val api_aorai_join_range : aorai_range -> aorai_range -> aorai_range

val api_aorai_compose_range : aorai_range -> aorai_range -> aorai_range

val api_aorai_exit_loops : state_rel list -> state_rel -> state_rel

val api_aorai_post_guard : aorai_cond -> aorai_action list -> post_guard_spec

val api_aorai_loop_inv_label : state_label -> state_label

val api_aorai_mk_loop_inv_eq :
  state_label -> loc -> loc -> Zarith_shim.z -> loop_inv_eq

val api_aorai_default_trans :
  state_id -> state_id -> aorai_cond list -> aorai_action list -> aorai_trans

val api_aorai_parse_sub_left : aorai_term -> aorai_term list -> aorai_term

val api_aorai_sync_step :
  aorai_automaton -> bool -> state_id list -> state_id -> aorai_event -> store
  -> sync_result

val api_inst_memmove_post :
  bmem -> bmem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val api_inst_memset_aligned : sp_ctype -> Zarith_shim.z -> bool

val api_inst_memset_assigns_bytes : sp_ctype -> Zarith_shim.z -> Zarith_shim.z

val api_inst_memset_byte_val :
  sp_ctype -> Zarith_shim.z -> Zarith_shim.z option

val api_inst_memcmp_iff : sp_ctype -> bool

val api_inst_calloc_count :
  sp_ctype -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_inst_never_allocable : Zarith_shim.z -> Zarith_shim.z -> bool

val api_inst_can_specialize : sp_callee -> bool

val api_acsl_unroll_for : loop_stmt -> loop_stmt

val api_acsl_resolve_var :
  bool -> acsl_global list -> acsl_fun_env -> acsl_label -> var_name -> var_id
  option

val api_acsl_merge_funspec :
  acsl_funspec -> acsl_funspec -> acsl_funspec acsl_result

val api_acsl_resolve_includes :
  (Zarith_shim.z * Zarith_shim.z list) list -> Zarith_shim.z -> Zarith_shim.z
  list acsl_result

val api_acsl_resolve_markup :
  acsl_call_table -> acsl_markup -> stmt_id list acsl_result

val api_inout_nonterm_subcall : op_state -> zone -> op_state

val api_inout_compound_init :
  zone -> zone -> bool -> zone -> init_field list -> op_state -> op_state

val api_inout_add_read : zone -> op_state -> op_state

val api_inout_add_out :
  zone -> zone -> bool -> zone -> zone -> op_state -> op_state

val api_inout_derefs : (fun_id * zone) list -> deref_stmt -> zone

val api_inout_asm : zone -> zone -> asm_instr -> op_state -> op_state

val api_inout_asm_raw_inputs : asm_instr -> zone

val api_inout_eval : zone -> zone -> inout_stmt -> op_state -> op_state

val api_cg_subgraph : dgraph -> zone -> dgraph

val api_cg_service_roots : dgraph -> zone -> zone

val api_cg_is_uncalled_leaf : dgraph -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_cg_prune_uncalled : dgraph -> fun_id -> dgraph

val api_cg_nb_calls : dgraph -> int

val api_loop_not_cond : rel_op -> rel_op

val api_loop_store_transfer :
  var_info -> loop_instr -> abs_counter -> abs_counter

val api_loop_no_wrap_check :
  c_int_width -> bool -> (c_int_width * bool) option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_loop_bound_compute : loop_spec -> Zarith_shim.z option

val api_region_compile_preds :
  dgraph -> zone -> (Zarith_shim.z -> Zarith_shim.z -> bool) -> Zarith_shim.z
  -> zone

val api_region_compile_fuel :
  (Zarith_shim.z -> zone) -> int -> Zarith_shim.z -> zone option

val api_nonterm_analyze : nt_cfg -> bool -> nt_warning list

val api_nonterm_call_status :
  bool -> bool -> bool -> bool -> bool -> bool -> nt_call_outcome

val api_vol_match_lpath : bool -> vpath -> vqual_type -> vol_binding -> bool

val api_vol_rewrite_instr : vol_binding list -> vol_instr -> vol_rewrite_res

val api_sec_slice_bwd : ipdg -> zone -> zone

val api_sec_slice_fwd : ipdg -> zone -> zone

val api_sec_handle_top : ipdg -> bool -> zone -> sec_top_res

val api_cp_fold_expr : cp_expr -> cp_val option -> cp_expr

val api_cp_format_float : Zarith_shim.z -> bool -> cp_float_lit option

val api_cp_parse_float : cp_float_lit -> cp_val option

val api_cp_guard_fold : bool -> cp_val -> cp_guard_res

val api_cp_fold_verified : cp_expr -> bool -> cp_val option -> cp_expr

val api_aorai_swap_rel_upstream : rel_atom -> rel_atom

val api_aorai_contradict_rel_upstream : rel_atom -> rel_atom -> bool

val api_aorai_simplify_clauses_upstream : aorai_dnf -> aorai_dnf

val api_aorai_positive_call_ret_upstream : aorai_clause -> aorai_clause option

val api_aorai_eval_rel_init_upstream :
  init_env -> fun_id -> aorai_cond -> bool3

val api_aorai_included_range_upstream : aorai_range -> aorai_range -> bool

val api_aorai_join_range_upstream : aorai_range -> aorai_range -> aorai_range

val api_aorai_exit_loops_upstream : state_rel list -> state_rel -> state_rel

val api_aorai_post_guard_upstream :
  aorai_cond -> aorai_action list -> post_guard_spec

val api_aorai_loop_inv_label_upstream : state_label -> state_label

val api_aorai_mk_loop_inv_eq_upstream :
  state_label -> loc -> loc -> Zarith_shim.z -> loop_inv_eq

val api_aorai_default_trans_upstream :
  state_id -> state_id -> aorai_cond list -> aorai_action list -> aorai_trans

val api_aorai_parse_sub_right_upstream :
  aorai_term -> aorai_term list -> aorai_term

val api_aorai_sync_step_upstream :
  aorai_automaton -> bool -> state_id list -> state_id -> aorai_event -> store
  -> sync_result

val api_inst_memmove_post_upstream :
  bmem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val api_inst_memset_aligned_upstream : sp_ctype -> Zarith_shim.z -> bool

val api_inst_memset_byte_val_upstream :
  sp_ctype -> Zarith_shim.z -> Zarith_shim.z option

val api_inst_memcmp_iff_upstream : sp_ctype -> bool

val api_inst_calloc_count_upstream :
  sp_ctype -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_inst_never_allocable_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_inst_can_specialize_upstream : sp_callee -> bool

val api_acsl_unroll_for_upstream : loop_stmt -> loop_stmt

val api_acsl_resolve_var_upstream :
  bool -> acsl_global list -> acsl_fun_env -> acsl_label -> var_name -> var_id
  option

val api_acsl_merge_funspec_upstream :
  acsl_funspec -> acsl_funspec -> acsl_funspec acsl_upstream_outcome

val api_acsl_resolve_includes_upstream :
  int -> (Zarith_shim.z * Zarith_shim.z list) list -> Zarith_shim.z ->
  Zarith_shim.z list acsl_upstream_outcome

val api_acsl_resolve_markup_upstream :
  acsl_call_table -> acsl_markup -> stmt_id list acsl_result

val api_inout_nonterm_subcall_upstream : op_state -> zone -> op_state

val api_inout_compound_init_upstream :
  zone -> zone -> bool -> zone -> init_field list -> op_state -> op_state

val api_inout_add_out_upstream : bool -> zone -> zone -> op_state -> op_state

val api_inout_derefs_upstream : deref_stmt -> zone

val api_inout_asm_upstream : op_state -> asm_instr -> op_state

val api_inout_asm_raw_inputs_upstream : asm_instr -> zone

val api_cg_subgraph_upstream : dgraph -> zone -> dgraph option

val api_cg_service_roots_upstream : dgraph -> zone -> zone option

val api_cg_is_uncalled_leaf_upstream :
  (Zarith_shim.z -> bool) -> dgraph -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_cg_prune_uncalled_upstream : dgraph -> fun_id -> dgraph

val api_cg_nb_calls_upstream : dgraph -> int

val api_loop_not_cond_upstream : rel_op -> rel_op

val api_loop_store_transfer_upstream :
  var_info -> loop_instr -> abs_counter -> abs_counter

val api_loop_no_wrap_check_upstream :
  c_int_width -> bool -> (c_int_width * bool) option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_loop_bound_compute_upstream :
  loop_spec -> bool -> Zarith_shim.z option

val api_region_compile_preds_upstream :
  dgraph -> zone -> (Zarith_shim.z -> Zarith_shim.z -> bool) -> Zarith_shim.z
  -> zone

val api_region_step_upstream :
  dgraph -> zone -> (Zarith_shim.z -> Zarith_shim.z -> bool) -> Zarith_shim.z
  -> zone

val api_nonterm_analyze_upstream : nt_cfg -> bool -> nt_warning list

val api_nonterm_call_status_upstream :
  bool -> bool -> bool -> bool -> bool -> bool -> nt_call_outcome

val api_vol_match_lpath_upstream : vpath -> vol_binding -> bool

val api_vol_rewrite_instr_upstream :
  vol_binding list -> vol_instr -> vol_rewrite_res

val api_sec_slice_upstream : bool -> ipdg -> zone -> zone

val api_sec_handle_top_upstream : ipdg -> bool -> zone -> sec_top_res

val api_cp_fold_expr_upstream : cp_expr -> cp_val option -> cp_expr

val api_cp_format_float_upstream :
  Zarith_shim.z -> bool -> cp_float_lit option

val api_cp_guard_fold_upstream : bool -> bool -> cp_val -> cp_guard_res
