
val negb : bool -> bool

type ('a, 'b) sum =
| Inl of 'a
| Inr of 'b

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Pos :
 sig
  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val of_succ_nat : int -> Zarith_shim.z
 end

module Coq_Pos :
 sig
 end

module Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val rev : 'a1 list -> 'a1 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type ikind =
| IBool
| IChar of bool
| IInt of Zarith_shim.z * bool

type fkind =
| FFloat
| FDouble

type quals = { q_const : bool; q_volatile : bool }

val quals_none : quals

val quals_const : quals

val quals_eqb : quals -> quals -> bool

val quals_join : quals -> quals -> quals

type ctyp =
| CTInt of ikind * quals
| CTFloat of fkind * quals
| CTPtr of Zarith_shim.z * quals
| CTComp of Zarith_shim.z * quals
| CTNamed of Zarith_shim.z * ctyp * quals
| CTFun of Zarith_shim.z * Zarith_shim.z * bool
| CTVoid

val ikind_eqb : ikind -> ikind -> bool

val fkind_eqb : fkind -> fkind -> bool

val ctyp_eqb : ctyp -> ctyp -> bool

val add_quals : quals -> ctyp -> ctyp

val unroll_typ : ctyp -> ctyp

val remove_qualifiers : ctyp -> ctyp

val is_float_typ : ctyp -> bool

val c_int_typ : ctyp

val c_float_typ : ctyp

val c_double_typ : ctyp

type eva_rel =
| RLe
| RNe
| REq
| RGt
| RLt
| RGe

val invert_relation : eva_rel -> eva_rel

val is_order_rel : eva_rel -> bool

type eva_binop =
| BPlusA
| BMinusA
| BMult
| BRel of eva_rel
| BLAnd
| BLOr

type eva_unop =
| UNeg
| ULNot

type eva_const =
| ECInt of Zarith_shim.z * ikind
| ECFloat32 of Zarith_shim.z
| ECFloat64 of Zarith_shim.z

type field_desc = { fd_id : Zarith_shim.z; fd_comp : Zarith_shim.z;
                    fd_typ : ctyp }

type eva_lval =
| LVVar of Zarith_shim.z * ctyp
| LVField of eva_lval * field_desc

val lval_typ : eva_lval -> ctyp

val field_belongs_upstream : field_desc -> ctyp -> bool

val build_field_upstream : eva_lval -> field_desc -> eva_lval option

val field_belongs : field_desc -> ctyp -> bool

val build_field : eva_lval -> field_desc -> eva_lval option

type eva_exp_node =
| ENConst of eva_const
| ENLval of eva_lval
| ENUnOp of eva_unop * eva_exp * ctyp
| ENBinOp of eva_binop * eva_exp * eva_exp * ctyp
| ENCast of ctyp * eva_exp
| ENAddrOf of eva_lval
and eva_exp =
| Mk_eva_exp of eva_exp_node * ctyp

val exp_node : eva_exp -> eva_exp_node

val exp_typ : eva_exp -> ctyp

val type_of_exp_node : eva_exp_node -> ctyp

val mk_exp : eva_exp_node -> eva_exp

val build_lval_upstream : eva_lval -> eva_exp

val build_lval : eva_lval -> eva_exp

type fclass =
| FNaN
| FReal of Zarith_shim.z

val eval_float_rel : eva_rel -> fclass -> fclass -> bool

val zero_const_for : ctyp -> eva_exp

val normalize_condition_upstream : eva_exp -> bool -> eva_exp

val normalize_condition : eva_exp -> bool -> eva_exp

val eval_fcond : (Zarith_shim.z -> fclass) -> eva_exp -> bool option

val shift_round_even : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_to_prec : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val int_to_f32_single : Zarith_shim.z -> Zarith_shim.z

val int_to_f32_double_upstream : Zarith_shim.z -> Zarith_shim.z

val to_integer : eva_exp -> Zarith_shim.z option

val const_zero : eva_exp

val const_one : eva_exp

val const_fold_land_lor_upstream : eva_binop -> eva_exp -> eva_exp -> eva_exp

val const_fold_land_lor : eva_binop -> eva_exp -> eva_exp -> eva_exp

type vertex_info =
| VLoopHead of Zarith_shim.z
| VNoneInfo

type vertex = { v_key : Zarith_shim.z; v_start_of : Zarith_shim.z option;
                v_info : vertex_info; v_wto_index : Zarith_shim.z list }

val wto_priority_upstream : vertex -> Zarith_shim.z

val wto_priority : vertex -> Zarith_shim.z

val loop_stmt : vertex -> Zarith_shim.z option

val is_wto_head : vertex -> bool

val is_back_edge : vertex -> vertex -> bool

val strip_common_prefix :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z
  list * Zarith_shim.z list

val wto_index_diff :
  vertex -> vertex -> Zarith_shim.z list * Zarith_shim.z list

type integer_range = { i_bits : Zarith_shim.z; i_signed : bool }

val range_eqb : integer_range -> integer_range -> bool

val range_lower_bound_opt : integer_range -> Zarith_shim.z option

val range_upper_bound_opt : integer_range -> Zarith_shim.z option

val ik_attrs_range_upstream : ikind -> Zarith_shim.z option -> integer_range

val ik_base_bits : ikind -> Zarith_shim.z

val ik_signed : ikind -> bool

val ik_attrs_range : ikind -> Zarith_shim.z option -> integer_range option

val range_inclusion : integer_range -> integer_range -> bool

type scalar_typ =
| TSInt of integer_range
| TSPtr of integer_range * Zarith_shim.z
| TSFloat of fkind

val ptr_range_64 : integer_range

val classify_as_scalar : ctyp -> scalar_typ option

val need_cast_upstream : ctyp -> ctyp -> bool

val need_cast : ctyp -> ctyp -> bool

val refine_fun_ptr : ctyp -> Zarith_shim.z -> ctyp option

val compatible_functions :
  ctyp -> Zarith_shim.z -> (Zarith_shim.z * ctyp) list -> Zarith_shim.z list

val insert_sorted_Z :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val next_upper_threshold :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option

type addr_bits_abs =
| ABTop
| ABFin of Zarith_shim.z list

val dynamic_bases_of_lval_upstream :
  addr_bits_abs -> Zarith_shim.z list option

val dynamic_bases_of_lval : addr_bits_abs -> Zarith_shim.z list

type split_term =
| STTermVar of Zarith_shim.z
| STTermStr of Zarith_shim.z
| STPred of Zarith_shim.z
| STConditionalCases

type ext_payload_upstream =
| UExtTermVar of Zarith_shim.z
| UExtTermStr of Zarith_shim.z
| UExtPred of Zarith_shim.z

val export_split_upstream : split_term -> ext_payload_upstream

val import_split_upstream : ext_payload_upstream -> split_term

type ext_payload =
| VExtTermVar of Zarith_shim.z
| VExtTermStr of Zarith_shim.z
| VExtPred of Zarith_shim.z
| VExtCases

val export_split : split_term -> ext_payload

val import_split : ext_payload -> split_term

type res_error =
| ErrBottom
| ErrTop
| ErrDisabled

type 'a response =
| RConsolidated of 'a
| RByCallstack of (Zarith_shim.z * 'a) list
| RTop
| RBottom

type 'a point_state =
| PSBottom
| PSTop
| PSVal of 'a

type 'a request =
| ReqPoint of 'a point_state * (Zarith_shim.z * 'a) list option
| ReqCvalue of bool * 'a

val consolidated : 'a1 point_state -> 'a1 response

val req_response : 'a1 request -> 'a1 response

val req_callstacks : 'a1 request -> Zarith_shim.z list

val res_is_empty_upstream : 'a1 request -> bool

val response_is_bottom : 'a1 response -> bool

val res_is_empty : 'a1 request -> bool

val res_by_callstack_upstream :
  'a1 request -> (Zarith_shim.z * 'a1) list option

val res_by_callstack : 'a1 request -> (Zarith_shim.z * 'a1) list

type 'v eval_outcome =
| EBot
| EVal of 'v

val res_is_bottom_upstream : 'a1 eval_outcome response -> bool

val outcome_is_bot : 'a1 eval_outcome -> bool

val res_is_bottom : 'a1 eval_outcome response -> bool

val callee_upstream :
  ((Zarith_shim.z * Zarith_shim.z) list, res_error) sum -> Zarith_shim.z list

val callee_verified :
  Zarith_shim.z -> ((Zarith_shim.z * Zarith_shim.z) list, res_error) sum ->
  (Zarith_shim.z list, res_error) sum

type prop_emitted =
| PETrue
| PEFalseIfReachable
| PEDontKnow

type prop_consolidated =
| PCValid
| PCValidButDead
| PCInvalid
| PCUnknown

type prop_entry = { pe_id : Zarith_shim.z; pe_status : prop_emitted;
                    pe_reachable : bool }

val consolidate_prop : prop_entry -> prop_consolidated

val eva_results_roundtrip_upstream : prop_entry list -> prop_entry list

val eva_results_roundtrip : prop_entry list -> prop_entry list

type kinstr =
| KGlobal
| KStmt of Zarith_shim.z

val kinstr_eqb : kinstr -> kinstr -> bool

type red_record = { rr_ki : kinstr; rr_pid : Zarith_shim.z }

type red_table = red_record list

val red_mem : kinstr -> Zarith_shim.z -> red_table -> bool

val red_is_red_upstream :
  Zarith_shim.z -> kinstr -> Zarith_shim.z -> red_table -> bool

val red_is_red : Zarith_shim.z -> kinstr -> Zarith_shim.z -> red_table -> bool

val add_red : kinstr -> Zarith_shim.z -> red_table -> red_table

type byte_cell = Zarith_shim.z option

type struct_elem = byte_cell list

val find_conflate_bottom : struct_elem -> Zarith_shim.z list option

val find_aggregate_vals : struct_elem -> Zarith_shim.z list

val list_intersects : Zarith_shim.z list -> Zarith_shim.z list -> bool

val backward_location_upstream :
  bool -> (Zarith_shim.z * struct_elem) list -> Zarith_shim.z list ->
  Zarith_shim.z list

val backward_location :
  bool -> (Zarith_shim.z * struct_elem) list -> Zarith_shim.z list ->
  Zarith_shim.z list

type builtin_sig = { bs_ret_id : Zarith_shim.z; bs_arity : Zarith_shim.z;
                     bs_variadic : bool }

val inconsistent_builtin_typ_upstream : ctyp -> builtin_sig -> bool option

val inconsistent_builtin_typ : ctyp -> builtin_sig -> bool

type 'a dispatch_outcome =
| DOk of 'a
| DAbortInvalidArgs of Zarith_shim.z * Zarith_shim.z

val dispatch_args_upstream :
  Zarith_shim.z -> bool -> Zarith_shim.z list -> Zarith_shim.z list ->
  Zarith_shim.z list dispatch_outcome

val dispatch_args :
  Zarith_shim.z -> bool -> Zarith_shim.z list -> Zarith_shim.z list ->
  Zarith_shim.z list dispatch_outcome

type cval_state = { cs_reachable : bool; cs_ret_val : Zarith_shim.z option;
                    cs_clobbered : Zarith_shim.z list }

type builtin_call_result =
| BStates of cval_state list
| BResult of Zarith_shim.z list
| BFull of (Zarith_shim.z option * cval_state) list * Zarith_shim.z list

val process_result_upstream :
  cval_state -> builtin_call_result -> cval_state list

val process_result : cval_state -> builtin_call_result -> cval_state list

type assert_arg =
| AABottom
| AAZero
| AAMayZero of bool
| AANonZero

type assert_verdict =
| AVTrue
| AVUnknown
| AVFalseBottom
| AVTypeError
| AVFatalCrash

val frama_c_assert_upstream : bool -> assert_arg -> assert_verdict

val frama_c_assert : bool -> assert_arg -> assert_verdict

type abs_query_val =
| AQVIntRange of Zarith_shim.z * Zarith_shim.z
| AQVTopInt
| AQVFloat
| AQVPointer

val abstract_cardinal : abs_query_val -> Zarith_shim.z

val abstract_min : abs_query_val -> Zarith_shim.z option

val abstract_max : abs_query_val -> Zarith_shim.z option

val api_rel_of_code : Zarith_shim.z -> eva_rel

val api_rel_to_code : eva_rel -> Zarith_shim.z

val api_invert_relation : Zarith_shim.z -> Zarith_shim.z

val api_eval_norm_float_cond_upstream :
  Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> bool -> Zarith_shim.z ->
  bool option

val api_eval_norm_float_cond :
  Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> bool -> Zarith_shim.z ->
  bool option

val api_const_fold_land_val_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * bool

val api_const_fold_land_val :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * bool

val api_int_to_f32_double_upstream : Zarith_shim.z -> Zarith_shim.z

val api_int_to_f32_single : Zarith_shim.z -> Zarith_shim.z

val api_build_field_typedef_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_build_field_typedef : Zarith_shim.z -> Zarith_shim.z -> bool

val api_build_lval_const_typ_match_upstream : bool

val api_build_lval_const_typ_match : bool

val api_wto_priority_upstream : bool -> bool -> Zarith_shim.z

val api_wto_priority : bool -> bool -> Zarith_shim.z

val api_is_back_edge :
  Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z list -> bool

val api_wto_index_diff :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z
  list * Zarith_shim.z list

val api_loop_stmt :
  bool -> Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option

val api_range_lower_bound_opt : Zarith_shim.z -> bool -> Zarith_shim.z option

val api_range_upper_bound_opt : Zarith_shim.z -> bool -> Zarith_shim.z option

val api_range_inclusion :
  Zarith_shim.z -> bool -> Zarith_shim.z -> bool -> bool

val api_ik_attrs_range_upstream :
  Zarith_shim.z -> bool -> Zarith_shim.z option -> Zarith_shim.z

val api_ik_attrs_range :
  Zarith_shim.z -> bool -> Zarith_shim.z option -> Zarith_shim.z option

val api_need_cast_ptr_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_need_cast_ptr : Zarith_shim.z -> Zarith_shim.z -> bool

val api_need_cast_ulong_to_ptr_upstream : Zarith_shim.z -> bool

val api_need_cast_ulong_to_ptr : Zarith_shim.z -> bool

val api_compatible_functions_nonfun_safe : Zarith_shim.z -> Zarith_shim.z list

val api_insert_sorted_z :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val api_next_upper_threshold :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option

val api_dynamic_bases_top_upstream : Zarith_shim.z list option

val api_dynamic_bases_top : Zarith_shim.z list

val api_split_roundtrip_str0_is_cases_upstream : bool

val api_split_roundtrip_str0_is_cases : bool

val api_res_top_is_empty_upstream : bool

val api_res_top_is_empty : bool

val api_res_cvalue_is_empty_upstream : bool

val api_res_cvalue_is_empty : bool

val api_res_by_callstack_cvalue_upstream :
  (Zarith_shim.z * Zarith_shim.z) list option

val api_res_by_callstack_cvalue : (Zarith_shim.z * Zarith_shim.z) list

val api_res_eval_bot_is_bottom_upstream : bool

val api_res_eval_bot_is_bottom : bool

val api_res_callee_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val api_res_callee :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list option

val api_eva_results_preserves_dead_upstream : bool

val api_eva_results_preserves_dead : bool

val api_red_kglobal_is_red_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_red_kglobal_is_red : Zarith_shim.z -> Zarith_shim.z -> bool

val api_backward_padded_struct_upstream : Zarith_shim.z -> Zarith_shim.z list

val api_backward_padded_struct : Zarith_shim.z -> Zarith_shim.z list

val api_inconsistent_typedef_fn_upstream :
  Zarith_shim.z -> Zarith_shim.z -> bool option

val api_inconsistent_typedef_fn : Zarith_shim.z -> Zarith_shim.z -> bool

val api_dispatch_extra_args_ok_upstream :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list -> bool

val api_dispatch_extra_args_ok :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list -> bool

val api_result_preserves_clobbered_upstream :
  Zarith_shim.z -> Zarith_shim.z list

val api_result_preserves_clobbered : Zarith_shim.z -> Zarith_shim.z list

val api_assert_verdict_code : assert_verdict -> Zarith_shim.z

val api_assert_arg_of_code : Zarith_shim.z -> assert_arg

val api_frama_c_assert_upstream : bool -> Zarith_shim.z -> Zarith_shim.z

val api_frama_c_assert : bool -> Zarith_shim.z -> Zarith_shim.z

val api_abstract_cardinal_range :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_abstract_min_range :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_abstract_max_range :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option
