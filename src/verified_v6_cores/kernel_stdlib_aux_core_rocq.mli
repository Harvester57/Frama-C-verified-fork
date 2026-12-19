
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val mul : int -> int -> int

val sub : int -> int -> int

val eqb : bool -> bool -> bool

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

  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val of_succ_nat : int -> Zarith_shim.z
 end

module Coq_Pos :
 sig
  val pred_N : Zarith_shim.z -> Zarith_shim.z

  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool

  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module N :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Coq_N :
 sig
  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module Z :
 sig
  val of_nat : int -> Zarith_shim.z

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val iter : Zarith_shim.z -> ('a1 -> 'a1) -> 'a1 -> 'a1

  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool
 end

val z_lt_dec : Zarith_shim.z -> Zarith_shim.z -> bool

val z_le_dec : Zarith_shim.z -> Zarith_shim.z -> bool

val z_le_gt_dec : Zarith_shim.z -> Zarith_shim.z -> bool

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val seq : int -> int -> int list

val repeat : 'a1 -> int -> 'a1 list

val firstn : int -> 'a1 list -> 'a1 list

val skipn : int -> 'a1 list -> 'a1 list

val nth_error : 'a1 list -> int -> 'a1 option

val rev : 'a1 list -> 'a1 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val shift_nat : int -> Zarith_shim.z -> Zarith_shim.z

val shift_pos : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val two_power_nat : int -> Zarith_shim.z

val two_power_pos : Zarith_shim.z -> Zarith_shim.z

val two_p : Zarith_shim.z -> Zarith_shim.z

type ksa_err =
| KErrNone
| KErrInvalidFormat
| KErrNotAscii
| KErrTypeMismatch
| KErrMissingVar
| KErrOutOfBounds
| KErrContractUnsound
| KErrCrash
| KErrParse
| KErrSyntax
| KErrDomain

type 'a ksa_res =
| KOk of 'a
| KErr of ksa_err

type bstring = Zarith_shim.z list

val bstring_eqb : bstring -> bstring -> bool

val z_mem : Zarith_shim.z -> Zarith_shim.z list -> bool

type loc_id = Zarith_shim.z

val lOC_ERRNO : loc_id

val lOC_OPTARG : loc_id

val lOC_GLOBAL_HEAP : loc_id

type byte_range = { br_base : loc_id; br_lo : Zarith_shim.z;
                    br_hi : Zarith_shim.z }

val in_byte_range : Zarith_shim.z -> Zarith_shim.z -> byte_range -> bool

type zone = byte_range list

val zone_mem : Zarith_shim.z -> Zarith_shim.z -> zone -> bool

type c_int_kind =
| CIKBool
| CIKChar
| CIKSChar
| CIKUChar
| CIKShort
| CIKUShort
| CIKInt
| CIKUInt
| CIKLong
| CIKULong
| CIKLongLong
| CIKULongLong
| CIKInt128
| CIKUInt128

val c_int_signed : c_int_kind -> bool

val c_int_size : c_int_kind -> Zarith_shim.z

val c_int_bits : c_int_kind -> Zarith_shim.z

val c_int_min : c_int_kind -> Zarith_shim.z

val c_int_max : c_int_kind -> Zarith_shim.z

val c_int_in_range : c_int_kind -> Zarith_shim.z -> bool

val c_int_promote : c_int_kind -> c_int_kind

type c_float_kind =
| CFKFloat
| CFKDouble
| CFKLongDouble

val c_float_size : c_float_kind -> Zarith_shim.z

type c_qual = { cq_const : bool; cq_volatile : bool }

type node_id = Zarith_shim.z

type cfg_edge = node_id * node_id

type length_modifier =
| LMNone
| LMhh
| LMh
| LMl
| LMll
| LMj
| LMz
| LMt
| LML

type precision_spec =
| PNone
| PInt of Zarith_shim.z
| PStar

type scanf_conv =
| SC_d
| SC_i
| SC_u
| SC_o
| SC_x
| SC_f
| SC_f64
| SC_c
| SC_s
| SC_brackets of bstring
| SC_p
| SC_n

type printf_conv =
| PC_d
| PC_i
| PC_u
| PC_o
| PC_x
| PC_f
| PC_f64
| PC_c
| PC_s
| PC_p
| PC_n

type scanf_spec = { ss_suppress : bool; ss_width : Zarith_shim.z option;
                    ss_lm : length_modifier; ss_conv : scanf_conv }

type arg_dir =
| ArgIn
| ArgInArray of precision_spec option
| ArgOut
| ArgOutArray
| ArgInOut

type c_signedness =
| CSigned
| CUnsigned

type var_ctype =
| VTInt of c_int_kind
| VTFloat of c_float_kind
| VTPtr of var_ctype
| VTVoid

type var_fun_sig = { vfs_fixed : var_ctype list; vfs_variadic : bool;
                     vfs_ret : var_ctype }

val scanf_arg_dir_upstream : scanf_spec -> arg_dir

val scanf_arg_dir : scanf_spec -> arg_dir

val type_scanf_format : scanf_spec list -> (scanf_spec * arg_dir) list

val infer_scanf_spec_from_arg_upstream :
  var_ctype -> (var_ctype * arg_dir) ksa_res

val infer_scanf_spec_from_arg : var_ctype -> (var_ctype * arg_dir) ksa_res

type global_format_var = { gfv_qual : c_qual; gfv_init : bstring option }

val static_string_upstream : global_format_var -> bstring option

val static_string : global_format_var -> bstring option

type c_str_buf = { csb_non_null : bool; csb_readable_len : Zarith_shim.z;
                   csb_nul_pos : Zarith_shim.z option }

val valid_read_string_b : c_str_buf -> bool

val valid_read_range_b : c_str_buf -> Zarith_shim.z -> bool

val valid_read_nstring_acsl : c_str_buf -> Zarith_shim.z -> bool

val printf_s_precond_upstream : c_str_buf -> Zarith_shim.z option -> bool

val printf_s_precond : c_str_buf -> Zarith_shim.z option -> bool

val parse_precision_literal_upstream : Zarith_shim.z -> precision_spec ksa_res

val parse_precision_literal : Zarith_shim.z -> precision_spec ksa_res

val scanf_ensures_init_upstream_b : bool -> bool

val scanf_ensures_init_b : Zarith_shim.z -> Zarith_shim.z -> bool -> bool

type var_acsl_plan =
| VPlanTrue
| VPlanValidReadString
| VPlanValidReadNStringConst of Zarith_shim.z
| VPlanValidReadNStringDyn
| VPlanPrecLtZero
| VPlanPrecGeZero
| VPlanResLe of Zarith_shim.z
| VPlanInitialized
| VPlanAnd of var_acsl_plan * var_acsl_plan
| VPlanOr of var_acsl_plan * var_acsl_plan

val printf_s_precond_plan : precision_spec -> var_acsl_plan

val scanf_init_plan :
  bool -> bool -> bool -> Zarith_shim.z -> var_acsl_plan
  option * Zarith_shim.z

val cHAR_NUL : Zarith_shim.z

val cHAR_SUB : Zarith_shim.z

val cHAR_RBRACKET : Zarith_shim.z

val buffer_get_upstream : bstring -> int -> Zarith_shim.z * int

val buffer_get : bstring -> int -> Zarith_shim.z * int

val scan_brackets_upstream_aux :
  bstring -> int -> bstring -> (bstring * int) ksa_res

val parse_scanset_upstream : bstring -> int -> (bstring * int) ksa_res

val scan_brackets_aux : bstring -> int -> bstring -> (bstring * int) ksa_res

val parse_scanset : bstring -> int -> (bstring * int) ksa_res

val parse_uint_aux : bstring -> Zarith_shim.z -> Zarith_shim.z * bstring

val parse_opt_width : bstring -> Zarith_shim.z option * bstring

val parse_length_mod : bstring -> length_modifier * bstring

val parse_scanf_spec : bstring -> (scanf_spec * bstring) ksa_res

val format_of_ikind : c_int_kind -> (length_modifier * printf_conv) ksa_res

val format_of_ikind_upstream :
  c_int_kind -> (length_modifier * printf_conv) ksa_res

val vPAR_ID : Zarith_shim.z

val vPAR_TYPE : var_ctype

type va_formal = { vf_id : Zarith_shim.z; vf_is_ghost : bool;
                   vf_ty : var_ctype }

val list_last_opt : 'a1 list -> 'a1 option

val va_start_find_vpar_upstream : va_formal list -> va_formal ksa_res

val va_start_find_vpar : va_formal list -> va_formal ksa_res

val int_conv_signedness : scanf_conv -> c_signedness option

val type_int_lm : length_modifier -> scanf_conv -> c_int_kind option

val type_int_lm_upstream : length_modifier -> scanf_conv -> c_int_kind option

type vf_class =
| VFGeneric
| VFBuiltin
| VFFormatFun
| VFOverload
| VFMisc

val translate_fun_sig : var_fun_sig -> var_fun_sig

val funptr_compat_upstream :
  vf_class -> var_ctype list -> var_ctype -> (var_fun_sig * var_fun_sig)
  ksa_res

val funptr_compat :
  vf_class -> var_ctype list -> var_ctype -> (var_fun_sig * var_fun_sig)
  ksa_res

val default_arg_promote : var_ctype -> var_ctype

type overload_fun =
| OvfOpen
| OvfOpenAt
| OvfFcntl
| OvfIoctl

type overload_variant =
| OvOpen2
| OvOpen3
| OvOpenAt3
| OvOpenAt4
| OvFcntl2
| OvFcntl3Int
| OvFcntl3Ptr
| OvIoctl2
| OvIoctl3Int
| OvIoctl3Ptr

val is_char_ptr : var_ctype -> bool

val is_int_type : var_ctype -> bool

val is_ptr_type : var_ctype -> bool

val dispatch_overload :
  overload_fun -> var_ctype list -> overload_variant ksa_res

type stmt_id = Zarith_shim.z

type stmt_label =
| LCase of Zarith_shim.z
| LDefault
| LNamed of Zarith_shim.z

type stmt_kind =
| SKJump of stmt_id
| SKDestructor of Zarith_shim.z
| SKAssign of Zarith_shim.z
| SKSwitch of stmt_id list * stmt_id

type cfg_stmt = { st_id : stmt_id; st_labels : stmt_label list;
                  st_kind : stmt_kind }

type prog_stmts = cfg_stmt list

val has_case_val : Zarith_shim.z -> stmt_label list -> bool

val has_default : stmt_label list -> bool

val lookup_stmt : prog_stmts -> stmt_id -> cfg_stmt option

val find_case_target :
  prog_stmts -> stmt_id list -> Zarith_shim.z -> stmt_id option

val find_default_target : prog_stmts -> stmt_id list -> stmt_id option

val switch_dispatch :
  prog_stmts -> stmt_id list -> stmt_id -> Zarith_shim.z -> stmt_id

val clear_stmt_labels : stmt_id -> cfg_stmt -> cfg_stmt

val remap_sid : stmt_id -> stmt_id -> stmt_id -> stmt_id

val expand_prog :
  prog_stmts -> cfg_stmt -> stmt_id -> stmt_id -> stmt_id -> prog_stmts

val expand_destructors_upstream :
  prog_stmts -> stmt_id list -> stmt_id -> stmt_id -> stmt_id ->
  prog_stmts * stmt_id list

val expand_destructors_verified :
  prog_stmts -> stmt_id list -> stmt_id -> stmt_id -> stmt_id ->
  prog_stmts * stmt_id list

type var_id = Zarith_shim.z

type field_id = Zarith_shim.z

type lval_offset =
| ONoOffset
| OField of field_id * bool * bool * bool * lval_offset
| OIndex of Zarith_shim.z * lval_offset

type lval =
| LVar of var_id * bool * lval_offset
| LMem of Zarith_shim.z * lval_offset

type access_kind =
| ARead
| AWrite

type mem_access = { ma_lval : lval; ma_kind : access_kind;
                    ma_val : Zarith_shim.z }

val may_overlap_offset : lval_offset -> lval_offset -> bool

val offset_addr_taken : lval_offset -> bool

val may_overlap_lval_upstream : lval -> lval -> bool

val may_overlap_lval_verified : lval -> lval -> bool

val is_write : access_kind -> bool

val has_unseq_conflict_fn :
  (lval -> lval -> bool) -> mem_access -> mem_access -> bool

val has_unseq_conflict_upstream : mem_access -> mem_access -> bool

val has_unseq_conflict_verified : mem_access -> mem_access -> bool

type bit_field_desc = { bf_id : Zarith_shim.z; bf_off : Zarith_shim.z;
                        bf_width : Zarith_shim.z; bf_typ_bits : Zarith_shim.z;
                        bf_is_bitfield : bool; bf_volatile : bool;
                        bf_elem_bits : Zarith_shim.z;
                        bf_array_len : Zarith_shim.z }

type matched_offset =
| MField of Zarith_shim.z * bool
| MFieldIndex of Zarith_shim.z * Zarith_shim.z * bool

val offset_matches_upstream : Zarith_shim.z -> bit_field_desc -> bool

val offset_matches_verified : Zarith_shim.z -> bit_field_desc -> bool

val find_offset_upstream :
  bit_field_desc list -> Zarith_shim.z -> Zarith_shim.z -> matched_offset
  option

val find_offset_verified :
  bit_field_desc list -> Zarith_shim.z -> Zarith_shim.z -> matched_offset
  option

val align_up : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val struct_layout_acc :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  Zarith_shim.z * Zarith_shim.z

val struct_size_aligned :
  (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z * Zarith_shim.z

type sg_status = { sg_is_root : bool; sg_root : node_id }

type sg_state = node_id -> sg_status

val sg_upd : sg_state -> node_id -> sg_status -> sg_state

val has_diff_pred_root : cfg_edge list -> sg_state -> node_id -> bool

val sg_update_vertex : cfg_edge list -> sg_state -> node_id -> sg_state * bool

val sg_pass : cfg_edge list -> node_id list -> sg_state -> sg_state * bool

val service_graph_compute_upstream :
  cfg_edge list -> node_id list -> sg_state -> sg_state

val sg_fixpoint : int -> cfg_edge list -> node_id list -> sg_state -> sg_state

val service_graph_compute_verified :
  cfg_edge list -> node_id list -> sg_state -> sg_state

type exn_ty = Zarith_shim.z

type handler_lbl = Zarith_shim.z

val tY_EXN_STRUCT : exn_ty

val lBL_RET : handler_lbl

type catch_frame = { cf_typed : (exn_ty * handler_lbl) list;
                     cf_catch_all : handler_lbl option }

type handler_stack = catch_frame list

type throw_stmt =
| ThrowVal of exn_ty
| ThrowRethrow

val assoc_exn : exn_ty -> (exn_ty * handler_lbl) list -> handler_lbl option

val flat_typed_lookup : exn_ty -> handler_stack -> handler_lbl option

val innermost_catch_all : handler_stack -> handler_lbl option

val exn_dispatch_upstream :
  handler_stack -> exn_ty -> throw_stmt -> handler_lbl

val effective_exn_ty : exn_ty -> throw_stmt -> exn_ty

val exn_dispatch_stack : handler_stack -> exn_ty -> handler_lbl

val exn_dispatch_verified :
  handler_stack -> exn_ty -> throw_stmt -> handler_lbl

type dep_zone =
| DepZone of zone
| DepTop

val dep_zone_join : dep_zone -> dep_zone -> dep_zone

type dep_summary = { ds_zone : dep_zone; ds_alloc : bool }

val dep_empty : dep_summary

val dep_join : dep_summary -> dep_summary -> dep_summary

type logic_label =
| LHere
| LPre
| LPost
| LOld
| LStmt of Zarith_shim.z

type acsl_term =
| ATConst of Zarith_shim.z
| ATLval of loc_id * Zarith_shim.z
| ATAdd of acsl_term * acsl_term
| ATApp of logic_label list * acsl_term_list
and acsl_term_list =
| ATNil
| ATCons of acsl_term * acsl_term_list

type acsl_pred =
| APEq of acsl_term * acsl_term
| APAnd of acsl_pred * acsl_pred
| APValid of logic_label * acsl_term

val logic_deps_term_upstream : acsl_term -> dep_summary

val logic_deps_terms_upstream : acsl_term_list -> dep_summary

val logic_deps_pred_upstream : acsl_pred -> dep_summary

val logic_deps_term_verified : acsl_term -> dep_summary

val logic_deps_terms_verified : acsl_term_list -> dep_summary

val logic_deps_pred_verified : acsl_pred -> dep_summary

val loop_annot_target_upstream :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z ksa_res

val loop_annot_target_verified :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z ksa_res

val resolve_contract_label_upstream :
  bool -> logic_label -> logic_label ksa_res

val resolve_contract_label_verified :
  bool -> logic_label -> logic_label ksa_res

type fc_typ =
| FCVoid
| FCInt of c_int_kind
| FCPtr of fc_typ

val c_int_kind_eqb : c_int_kind -> c_int_kind -> bool

val fc_typ_eqb : fc_typ -> fc_typ -> bool

type fc_expr =
| FCEConst of c_int_kind * Zarith_shim.z
| FCEVar of Zarith_shim.z
| FCEAdd of fc_expr * fc_expr
| FCEDeref of fc_expr

type fc_stmt =
| FCSAssign of Zarith_shim.z * fc_expr
| FCSSeq of fc_stmt * fc_stmt
| FCSReturn of fc_expr option

type fc_env = (Zarith_shim.z * fc_typ) list

val fc_env_lookup : fc_env -> Zarith_shim.z -> fc_typ option

val filecheck_expr : fc_env -> fc_expr -> fc_typ option

val filecheck_stmt : fc_env -> fc_typ -> fc_stmt -> bool

type c_stmt =
| CSAssign of Zarith_shim.z
| CSBreak
| CSGoto of Zarith_shim.z
| CSBlock of c_block
| CSIf of Zarith_shim.z * c_block * c_block
| CSIfGhostElse of Zarith_shim.z * c_block * c_block
| CSLoop of bool * Zarith_shim.z * c_block
and c_block =
| CBNil
| CBCons of c_stmt * c_block

val block_has_dangling_else_upstream : c_block -> bool

val stmt_has_dangling_else_upstream : c_stmt -> bool

val block_has_dangling_else : c_block -> bool

val stmt_has_dangling_else : c_stmt -> bool

type c_tok =
| CTAssign of Zarith_shim.z
| CTBreak
| CTGoto of Zarith_shim.z
| CTLBrace
| CTRBrace
| CTIf of Zarith_shim.z
| CTElse
| CTGhostElse
| CTLoop of bool * Zarith_shim.z

val print_c_stmt_with : (c_block -> bool) -> c_stmt -> c_tok list

val print_c_stmts_with : (c_block -> bool) -> c_block -> c_tok list

val print_c_branch_with : (c_block -> bool) -> bool -> c_block -> c_tok list

val print_c_stmt : c_stmt -> c_tok list

val print_c_stmt_upstream : c_stmt -> c_tok list

val parse_c_stmt_k : int -> c_tok list -> (c_stmt * c_tok list) ksa_res

val parse_c_branch_k : int -> c_tok list -> (c_block * c_tok list) ksa_res

val parse_c_stmts_k : int -> c_tok list -> (c_block * c_tok list) ksa_res

val parse_c_stmt : c_tok list -> c_stmt ksa_res

type ltype =
| LTInt
| LTInteger
| LTReal
| LTBool
| LTSet

val ltype_eqb : ltype -> ltype -> bool

val is_plain_arithmetic : ltype -> bool

val is_plain_integral : ltype -> bool

val no_op_coerce_upstream : ltype -> ltype -> bool

val should_print_coerce_upstream : bool -> ltype -> ltype -> bool

val should_print_coerce : bool -> ltype -> ltype -> bool

type lt_binop =
| LBAdd
| LBDiv
| LBBitOr

type lterm =
| LTConst of Zarith_shim.z
| LTVar of Zarith_shim.z * ltype
| LTBin of lt_binop * lterm * lterm
| LTApp of bool * Zarith_shim.z * lterm
| LTCoerce of ltype * lterm

val lterm_type : lterm -> ltype

val lterm_well_typed : lterm -> bool

val rat_add :
  (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) ->
  Zarith_shim.z * Zarith_shim.z

val rat_div :
  (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) ->
  Zarith_shim.z * Zarith_shim.z

val eval_lterm :
  (Zarith_shim.z -> Zarith_shim.z) -> lterm -> Zarith_shim.z * Zarith_shim.z

val lPREC_ATOM : Zarith_shim.z

val lPREC_CAST : Zarith_shim.z

val lPREC_DIV : Zarith_shim.z

val lPREC_ADD : Zarith_shim.z

val lPREC_COMP : Zarith_shim.z

val lPREC_BITOR : Zarith_shim.z

val lPREC_MAX : Zarith_shim.z

val lt_binop_prec : lt_binop -> Zarith_shim.z

val lterm_prec : lterm -> Zarith_shim.z

val lterm_printed_prec : bool -> lterm -> Zarith_shim.z

val tcast_prec_upstream : lterm -> Zarith_shim.z

type lt_tok =
| LTTConst of Zarith_shim.z
| LTTVar of Zarith_shim.z
| LTTApp of bool * Zarith_shim.z
| LTTCast of ltype
| LTTBin of lt_binop
| LTTLParen
| LTTRParen

val wrap_lt_parens : bool -> lt_tok list -> lt_tok list

val print_lterm_raw : bool -> lterm -> lt_tok list

val print_lterm_upstream_raw : bool -> lterm -> lt_tok list

val parse_lterm_prec :
  (Zarith_shim.z -> ltype) -> int -> Zarith_shim.z -> lt_tok list ->
  (lterm * lt_tok list) ksa_res

val parse_lterm_primary :
  (Zarith_shim.z -> ltype) -> int -> lt_tok list -> (lterm * lt_tok list)
  ksa_res

val parse_lterm_infix :
  (Zarith_shim.z -> ltype) -> int -> Zarith_shim.z -> lterm -> lt_tok list ->
  (lterm * lt_tok list) ksa_res

val parse_lterm : (Zarith_shim.z -> ltype) -> lt_tok list -> lterm ksa_res

type stmt_meta = { sm_labels : Zarith_shim.z list;
                   sm_attrs : Zarith_shim.z list; sm_has_code_annot : 
                   bool; sm_has_contract : bool; sm_is_ghost : bool }

type annot_stmt =
| ASGoto of stmt_meta * Zarith_shim.z
| ASAssign of stmt_meta * Zarith_shim.z
| ASIf of stmt_meta * Zarith_shim.z * annot_block * annot_block * bool
and annot_block =
| ABNil
| ABCons of annot_stmt * annot_block

val annot_stmt_meta : annot_stmt -> stmt_meta

val meta_has_spec : stmt_meta -> bool

val may_be_skipped : annot_stmt -> bool

val is_elidable_goto_upstream : Zarith_shim.z -> bool -> annot_block -> bool

val is_elidable_goto : Zarith_shim.z -> bool -> annot_block -> bool

val elide_if_goto_with :
  (Zarith_shim.z -> bool -> annot_block -> bool) -> Zarith_shim.z -> bool ->
  annot_stmt -> annot_stmt

val elide_if_goto : Zarith_shim.z -> bool -> annot_stmt -> annot_stmt

val elide_if_goto_upstream : Zarith_shim.z -> bool -> annot_stmt -> annot_stmt

val is_octal_digit : Zarith_shim.z -> bool

val is_printable_c_char : Zarith_shim.z -> bool

val encode_c_byte_octal : Zarith_shim.z -> bstring

val encode_c_string : bstring -> bstring

val encode_ocaml_byte_upstream : Zarith_shim.z -> bstring

val encode_asm_string_upstream : bstring -> bstring

val ksa_cons : Zarith_shim.z -> bstring ksa_res -> bstring ksa_res

val decode_c_string : bstring -> bstring ksa_res

val display_comment : bool -> bool -> bool

val tok_unspec_comment : bstring

val tok_lbrace : bstring

val unspec_seq_open_upstream : bool -> bool -> bool -> bstring

val unspec_seq_open : bool -> bool -> bool -> bstring

val scan_ghost_comment : bstring -> (bstring * bstring) ksa_res

type acsl_compound_kind =
| ACKUnion
| ACKUpdate
| ACKComp

val needs_lexpr_inner_parens : Zarith_shim.z -> bool

val needs_lexpr_inner_parens_upstream :
  acsl_compound_kind -> Zarith_shim.z -> bool

val is_ascii_alpha : Zarith_shim.z -> bool

val is_ascii_digit : Zarith_shim.z -> bool

val is_ident_start : Zarith_shim.z -> bool

val is_ident_cont : Zarith_shim.z -> bool

val is_valid_acsl_ident : bstring -> bool

val needs_quote_upstream : bstring -> bool

val needs_quote : bstring -> bool

val print_acsl_label_with : (bstring -> bool) -> bstring -> bstring

val print_acsl_label : bstring -> bstring

val print_acsl_label_upstream : bstring -> bstring

val strip_trailing_quote : bstring -> bstring option

val parse_acsl_label : bstring -> bstring ksa_res

type named_pred =
| NPRel of Zarith_shim.z list * Zarith_shim.z * Zarith_shim.z
| NPAnd of Zarith_shim.z list * named_pred * named_pred
| NPChain of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z

val fold_pand_chain_upstream : named_pred -> named_pred

val fold_pand_chain : named_pred -> named_pred

type attrparam =
| APInt of Zarith_shim.z
| APId of Zarith_shim.z
| APCons of Zarith_shim.z * attrparam_list
and attrparam_list =
| APLNil
| APLCons of attrparam * attrparam_list

type ap_tok =
| APTInt of Zarith_shim.z
| APTId of Zarith_shim.z
| APTLParen
| APTRParen
| APTComma

val print_attrparam_with : bool -> attrparam -> ap_tok list

val print_attrparam_list_with : bool -> attrparam_list -> ap_tok list

val print_attrparam : attrparam -> ap_tok list

val print_attrparam_upstream : attrparam -> ap_tok list

val parse_attrparam_k :
  int -> ap_tok list -> (attrparam * ap_tok list) ksa_res

val parse_attrparam_list_k :
  int -> ap_tok list -> (attrparam_list * ap_tok list) ksa_res

val parse_attrparam : ap_tok list -> attrparam ksa_res

type c_unop =
| CUNeg
| CUNot
| CUBitNot

type c_binop =
| CBMul
| CBAdd
| CBLt
| CBAnd
| CBComma

type c_expr =
| CEVar of Zarith_shim.z
| CEInt of Zarith_shim.z * c_int_kind
| CEUnary of c_unop * c_expr
| CEBin of c_binop * c_expr * c_expr
| CETernary of c_expr * c_expr * c_expr

val c_binop_prec : c_binop -> Zarith_shim.z

val c_expr_prec : c_expr -> Zarith_shim.z

type ce_tok =
| CETVar of Zarith_shim.z
| CETInt of Zarith_shim.z * c_int_kind
| CETUnop of c_unop
| CETBin of c_binop
| CETQMark
| CETColon
| CETLParen
| CETRParen

val wrap_ce_parens : bool -> ce_tok list -> ce_tok list

val print_c_expr_raw : c_expr -> ce_tok list

val print_c_expr : c_expr -> ce_tok list

val parse_c_expr_prec :
  int -> Zarith_shim.z -> ce_tok list -> (c_expr * ce_tok list) ksa_res

val parse_c_expr_primary :
  int -> ce_tok list -> (c_expr * ce_tok list) ksa_res

val parse_c_expr_infix :
  int -> Zarith_shim.z -> c_expr -> ce_tok list -> (c_expr * ce_tok list)
  ksa_res

val parse_c_expr : ce_tok list -> c_expr ksa_res

type acsl_binop =
| ABAnd
| ABXor
| ABOr
| ABImplies
| ABIff

type acsl_pred0 =
| APAtom of Zarith_shim.z
| APNot of acsl_pred0
| APBin of acsl_binop * acsl_pred0 * acsl_pred0

val acsl_binop_prec : acsl_binop -> Zarith_shim.z

val acsl_binop_right_assoc : acsl_binop -> bool

val acsl_pred_prec : acsl_pred0 -> Zarith_shim.z

type apred_tok =
| APTAtom of Zarith_shim.z
| APTNot
| APTBin of acsl_binop
| APTLP
| APTRP

val wrap_ap_parens : bool -> apred_tok list -> apred_tok list

val print_acsl_pred_raw : acsl_pred0 -> apred_tok list

val print_acsl_pred : acsl_pred0 -> apred_tok list

val parse_acsl_pred_prec :
  int -> Zarith_shim.z -> apred_tok list -> (acsl_pred0 * apred_tok list)
  ksa_res

val parse_acsl_pred_primary :
  int -> apred_tok list -> (acsl_pred0 * apred_tok list) ksa_res

val parse_acsl_pred_infix :
  int -> Zarith_shim.z -> acsl_pred0 -> apred_tok list ->
  (acsl_pred0 * apred_tok list) ksa_res

val parse_acsl_pred : apred_tok list -> acsl_pred0 ksa_res

val zeq : Zarith_shim.z -> Zarith_shim.z -> bool

val zlt : Zarith_shim.z -> Zarith_shim.z -> bool

val zle : Zarith_shim.z -> Zarith_shim.z -> bool

val proj_sumbool : bool -> bool

val p_mod_two_p : Zarith_shim.z -> int -> Zarith_shim.z

val zshiftin : bool -> Zarith_shim.z -> Zarith_shim.z

val zzero_ext : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val zsign_ext : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val z_one_bits : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val p_is_power2 : Zarith_shim.z -> bool

val z_is_power2 : Zarith_shim.z -> Zarith_shim.z option

val zsize : Zarith_shim.z -> Zarith_shim.z

type comparison0 =
| Ceq
| Cne
| Clt
| Cle
| Cgt
| Cge

module type WORDSIZE =
 sig
  val wordsize : int
 end

module Make :
 functor (WS:WORDSIZE) ->
 sig
  val wordsize : int

  val zwordsize : Zarith_shim.z

  val modulus : Zarith_shim.z

  val half_modulus : Zarith_shim.z

  val max_unsigned : Zarith_shim.z

  val max_signed : Zarith_shim.z

  val min_signed : Zarith_shim.z

  type int =
    Zarith_shim.z
    (* singleton inductive, whose constructor was mkint *)

  val intval : int -> Zarith_shim.z

  val coq_Z_mod_modulus : Zarith_shim.z -> Zarith_shim.z

  val unsigned : int -> Zarith_shim.z

  val signed : int -> Zarith_shim.z

  val repr : Zarith_shim.z -> int

  val zero : int

  val one : int

  val mone : int

  val iwordsize : int

  val eq_dec : int -> int -> bool

  val eq : int -> int -> bool

  val lt : int -> int -> bool

  val ltu : int -> int -> bool

  val neg : int -> int

  val add : int -> int -> int

  val sub : int -> int -> int

  val mul : int -> int -> int

  val divs : int -> int -> int

  val mods : int -> int -> int

  val divu : int -> int -> int

  val modu : int -> int -> int

  val coq_and : int -> int -> int

  val coq_or : int -> int -> int

  val xor : int -> int -> int

  val not : int -> int

  val shl : int -> int -> int

  val shru : int -> int -> int

  val shr : int -> int -> int

  val rol : int -> int -> int

  val ror : int -> int -> int

  val rolm : int -> int -> int -> int

  val shrx : int -> int -> int

  val mulhu : int -> int -> int

  val mulhs : int -> int -> int

  val negative : int -> int

  val add_carry : int -> int -> int -> int

  val add_overflow : int -> int -> int -> int

  val sub_borrow : int -> int -> int -> int

  val sub_overflow : int -> int -> int -> int

  val shr_carry : int -> int -> int

  val zero_ext : Zarith_shim.z -> int -> int

  val sign_ext : Zarith_shim.z -> int -> int

  val one_bits : int -> int list

  val is_power2 : int -> int option

  val cmp : comparison0 -> int -> int -> bool

  val cmpu : comparison0 -> int -> int -> bool

  val notbool : int -> int

  val divmodu2 : int -> int -> int -> (int * int) option

  val divmods2 : int -> int -> int -> (int * int) option

  val testbit : int -> Zarith_shim.z -> bool

  val int_of_one_bits : int list -> int

  val no_overlap : int -> Zarith_shim.z -> int -> Zarith_shim.z -> bool

  val size : int -> Zarith_shim.z

  val unsigned_bitfield_extract : Zarith_shim.z -> Zarith_shim.z -> int -> int

  val signed_bitfield_extract : Zarith_shim.z -> Zarith_shim.z -> int -> int

  val bitfield_insert : Zarith_shim.z -> Zarith_shim.z -> int -> int -> int
 end

module Wordsize_8 :
 sig
  val wordsize : int
 end

module Byte :
 sig
  val wordsize : int

  val zwordsize : Zarith_shim.z

  val modulus : Zarith_shim.z

  val half_modulus : Zarith_shim.z

  val max_unsigned : Zarith_shim.z

  val max_signed : Zarith_shim.z

  val min_signed : Zarith_shim.z

  type int =
    Zarith_shim.z
    (* singleton inductive, whose constructor was mkint *)

  val intval : int -> Zarith_shim.z

  val coq_Z_mod_modulus : Zarith_shim.z -> Zarith_shim.z

  val unsigned : int -> Zarith_shim.z

  val signed : int -> Zarith_shim.z

  val repr : Zarith_shim.z -> int

  val zero : int

  val one : int

  val mone : int

  val iwordsize : int

  val eq_dec : int -> int -> bool

  val eq : int -> int -> bool

  val lt : int -> int -> bool

  val ltu : int -> int -> bool

  val neg : int -> int

  val add : int -> int -> int

  val sub : int -> int -> int

  val mul : int -> int -> int

  val divs : int -> int -> int

  val mods : int -> int -> int

  val divu : int -> int -> int

  val modu : int -> int -> int

  val coq_and : int -> int -> int

  val coq_or : int -> int -> int

  val xor : int -> int -> int

  val not : int -> int

  val shl : int -> int -> int

  val shru : int -> int -> int

  val shr : int -> int -> int

  val rol : int -> int -> int

  val ror : int -> int -> int

  val rolm : int -> int -> int -> int

  val shrx : int -> int -> int

  val mulhu : int -> int -> int

  val mulhs : int -> int -> int

  val negative : int -> int

  val add_carry : int -> int -> int -> int

  val add_overflow : int -> int -> int -> int

  val sub_borrow : int -> int -> int -> int

  val sub_overflow : int -> int -> int -> int

  val shr_carry : int -> int -> int

  val zero_ext : Zarith_shim.z -> int -> int

  val sign_ext : Zarith_shim.z -> int -> int

  val one_bits : int -> int list

  val is_power2 : int -> int option

  val cmp : comparison0 -> int -> int -> bool

  val cmpu : comparison0 -> int -> int -> bool

  val notbool : int -> int

  val divmodu2 : int -> int -> int -> (int * int) option

  val divmods2 : int -> int -> int -> (int * int) option

  val testbit : int -> Zarith_shim.z -> bool

  val int_of_one_bits : int list -> int

  val no_overlap : int -> Zarith_shim.z -> int -> Zarith_shim.z -> bool

  val size : int -> Zarith_shim.z

  val unsigned_bitfield_extract : Zarith_shim.z -> Zarith_shim.z -> int -> int

  val signed_bitfield_extract : Zarith_shim.z -> Zarith_shim.z -> int -> int

  val bitfield_insert : Zarith_shim.z -> Zarith_shim.z -> int -> int -> int
 end

module Wordsize_64 :
 sig
  val wordsize : int
 end

module Int64 :
 sig
  val wordsize : int

  val modulus : Zarith_shim.z

  val half_modulus : Zarith_shim.z

  val min_signed : Zarith_shim.z

  type int =
    Zarith_shim.z
    (* singleton inductive, whose constructor was mkint *)

  val intval : int -> Zarith_shim.z

  val coq_Z_mod_modulus : Zarith_shim.z -> Zarith_shim.z

  val unsigned : int -> Zarith_shim.z

  val signed : int -> Zarith_shim.z

  val repr : Zarith_shim.z -> int

  val neg : int -> int
 end

val eRRNO_EBADF : Zarith_shim.z

val eRRNO_EINVAL : Zarith_shim.z

val eRRNO_ESPIPE : Zarith_shim.z

val eRRNO_EOVERFLOW : Zarith_shim.z

val eOF_VAL : Zarith_shim.z

val aT_FDCWD : Zarith_shim.z

val fC_MAX_OPEN_FILES : Zarith_shim.z

val lOC_RANDOM48_COUNTER : loc_id

val lOC_XSUBI : loc_id

val lOC_MEMPTR : loc_id

val lOC_STRINGP : loc_id

val lOC_STRINGP_BUF : loc_id

val lOC_FC_STRERROR : loc_id

val lOC_FC_STRSIGNAL : loc_id

val lOC_CTERMID_BUF : loc_id

val lOC_MBS_DST : loc_id

val lOC_MBS_SRC_PTR : loc_id

val lOC_WCSXFRM_DST : loc_id

val lOC_ARGZ_PTR : loc_id

val lOC_ARGZ_LEN : loc_id

val lOC_ARGZ_ARGV : loc_id

val lOC_ENDPTR : loc_id

val slot_range : loc_id -> byte_range

val span_range : loc_id -> Zarith_shim.z -> byte_range

val c99_uchar_of_int : Zarith_shim.z -> Zarith_shim.z

val c99_schar_of_int : Zarith_shim.z -> Zarith_shim.z

val is_signed_char_byte : Zarith_shim.z -> bool

val memset_verified : int -> Zarith_shim.z -> Zarith_shim.z list

val memset_post_upstream : Zarith_shim.z list -> Zarith_shim.z -> bool

val memset_post_verified : Zarith_shim.z list -> Zarith_shim.z -> bool

val memchr_idx_upstream_aux :
  int -> Zarith_shim.z list -> Zarith_shim.z -> int option

val memchr_idx_upstream : Zarith_shim.z list -> Zarith_shim.z -> int option

val memchr_idx_verified_aux :
  int -> Zarith_shim.z list -> Zarith_shim.z -> int option

val memchr_idx_verified : Zarith_shim.z list -> Zarith_shim.z -> int option

val ftell_errno_set : Zarith_shim.z list

val ftell_post_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val ftell_post_verified :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val ungetc_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val ungetc_post_verified : Zarith_shim.z -> Zarith_shim.z -> bool

val fgetpos_post_upstream : Zarith_shim.z -> bool -> bool

val fgetpos_post_verified : Zarith_shim.z -> bool -> bool

val strnlen_upstream : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val strnlen_verified : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val strncat_len_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val strncat_len_verified :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val strtod_assigns_upstream : bool -> zone

val strtod_assigns_verified : bool -> zone

val strtol_cannot_convert_post_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val strtol_cannot_convert_post_verified :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> bool

type libc5_fn =
| FnRand48
| FnPosixMemalign
| FnUnsetenv
| FnMkstemp
| FnStrsep
| FnCtermid
| FnStrerror
| FnStrsignal

val libc5_assigns_upstream : libc5_fn -> Zarith_shim.z -> zone

val libc5_assigns_verified : libc5_fn -> Zarith_shim.z -> zone

type libc6_fn =
| FnMbsrtowcs
| FnWcsrtombs
| FnWcsxfrm
| FnArgzMutate
| FnArgzExtract

val libc6_assigns_upstream : libc6_fn -> Zarith_shim.z -> zone

val libc6_assigns_verified : libc6_fn -> Zarith_shim.z -> zone

val ascii_tolower : Zarith_shim.z -> Zarith_shim.z

val strcasecmp_upstream : bstring -> bstring -> Zarith_shim.z

val strcasecmp_verified : bstring -> bstring -> Zarith_shim.z

val isspace_c99 : Zarith_shim.z -> bool

val isblank_upstream : Zarith_shim.z -> Zarith_shim.z

val isblank_verified : Zarith_shim.z -> Zarith_shim.z

type scanf_arg_type =
| SATIntPtr
| SATFloatPtr
| SATDoublePtr

type scanf_spec0 =
| SSpecPercent
| SSpecInt of bool
| SSpecFloat of bool
| SSpecDouble of bool

type scanf_outcome =
| ScanfOk of Zarith_shim.z * int * Zarith_shim.z list
| ScanfUB of ksa_err

val scanf_exec_upstream_aux :
  scanf_spec0 list -> scanf_arg_type list -> Zarith_shim.z -> int ->
  Zarith_shim.z list -> scanf_outcome

val scanf_exec_upstream :
  scanf_spec0 list -> scanf_arg_type list -> int -> scanf_outcome

val scanf_exec_verified_aux :
  scanf_spec0 list -> scanf_arg_type list -> int -> Zarith_shim.z -> int ->
  Zarith_shim.z list -> scanf_outcome

val scanf_exec_verified :
  scanf_spec0 list -> scanf_arg_type list -> int -> scanf_outcome

val imaxdiv_pre_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val imaxdiv_pre_verified : Zarith_shim.z -> Zarith_shim.z -> bool

val imaxdiv_exec_verified :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) ksa_res

val valid_dirfd : Zarith_shim.z -> bool

val renameat_pre_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val renameat_pre_verified : Zarith_shim.z -> Zarith_shim.z -> bool

val perror_pre_upstream : bstring option -> bool

val perror_pre_verified : bstring option -> bool

type fp_class =
| FPZero
| FPSubnormal
| FPNormal
| FPInf
| FPNaN

val fp_is_finite_cls : fp_class -> bool

val fp_is_inf_cls : fp_class -> bool

val fp_is_nan_cls : fp_class -> bool

val fp_is_zero_cls : fp_class -> bool

val f64_sign : Zarith_shim.z -> bool

val f64_exp : Zarith_shim.z -> Zarith_shim.z

val f64_mant : Zarith_shim.z -> Zarith_shim.z

val f64_classify : Zarith_shim.z -> fp_class

val f32_sign : Zarith_shim.z -> bool

val f32_exp : Zarith_shim.z -> Zarith_shim.z

val f32_mant : Zarith_shim.z -> Zarith_shim.z

val f32_classify : Zarith_shim.z -> fp_class

val f32_EXPF_LO_UP : Zarith_shim.z

val f32_EXPF_LO_VER : Zarith_shim.z

val f32_EXPF_HI : Zarith_shim.z

val frexp_check_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val frexp_check_post_verified : Zarith_shim.z -> Zarith_shim.z -> bool

val frexp_b64_normal_bits : Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

type fmod_behavior =
| FmodNormal
| FmodDomainError
| FmodNanArg

val fmod_behaviors_upstream : fp_class -> fp_class -> fmod_behavior list

val fmod_behaviors_verified : fp_class -> fp_class -> fmod_behavior list

val sqrt_exact_eq_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val sqrt_rounded_post_verified :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val atan2_assigns_upstream : zone

val atan2_assigns_verified : zone

val f32_ordered_key : Zarith_shim.z -> Zarith_shim.z

val expf_no_error_guard_upstream : Zarith_shim.z -> bool

val expf_no_error_guard_verified : Zarith_shim.z -> bool

val powf_finite_guard_upstream : Zarith_shim.z -> bool

val powf_finite_guard_verified : Zarith_shim.z -> bool

val finite_double_upstream : Zarith_shim.z -> bool

val finite_double_verified : Zarith_shim.z -> bool

type float_macro_id =
| FM_FLT_MAX
| FM_FLT_MIN
| FM_FLT_EPSILON
| FM_FLT_TRUE_MIN
| FM_DBL_MAX

val float_macro_kind_upstream : float_macro_id -> c_float_kind

val float_macro_kind_verified : float_macro_id -> c_float_kind

val fE_ALL_EXCEPT : Zarith_shim.z

val fE_DEFAULT_STATE : Zarith_shim.z

type fenv_ptr =
| FenvDflSentinel
| FenvValidPtr of Zarith_shim.z
| FenvNullPtr

val fesetenv_upstream : fenv_ptr -> Zarith_shim.z ksa_res

val fesetenv_verified : fenv_ptr -> Zarith_shim.z ksa_res

val feupdateenv_upstream : Zarith_shim.z -> fenv_ptr -> Zarith_shim.z ksa_res

val feupdateenv_verified : Zarith_shim.z -> fenv_ptr -> Zarith_shim.z ksa_res

val fetestexcept_upstream : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val fetestexcept_verified : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val atomic_load_upstream : c_int_kind -> Zarith_shim.z -> Zarith_shim.z

val atomic_load_verified : c_int_kind -> Zarith_shim.z -> Zarith_shim.z

val atomic_store_size_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val atomic_store_size_verified :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val atomic_store_postinc_upstream :
  Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val atomic_store_postinc_verified :
  Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val u64_byte : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val u64_to_be_bytes : Zarith_shim.z -> Zarith_shim.z list

val be_bytes_to_z_acc : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val be_bytes_to_z : Zarith_shim.z list -> Zarith_shim.z

val be_cas_desired_bytes_upstream : Zarith_shim.z -> int -> Zarith_shim.z list

val be_cas_desired_bytes_verified : Zarith_shim.z -> int -> Zarith_shim.z list

val sym_atomic_fetch_sub_8_expected : bstring

val sym_atomic_fetch_sub_8_upstream : bstring

val gcc_atomic_fetch_sub_syms_upstream : bstring list

val gcc_atomic_fetch_sub_syms_verified : bstring list

val bstring_mem : bstring -> bstring list -> bool

val resolve_gcc_atomic_symbol_upstream : bstring -> bool

val resolve_gcc_atomic_symbol_verified : bstring -> bool

val ePERM : Zarith_shim.z

val eAGAIN : Zarith_shim.z

val eINVAL : Zarith_shim.z

val eDEADLK : Zarith_shim.z

val eOWNERDEAD : Zarith_shim.z

val eNOTRECOVERABLE : Zarith_shim.z

val cLOCK_REALTIME : Zarith_shim.z

val cLOCK_MONOTONIC : Zarith_shim.z

val cLOCK_PROCESS_CPUTIME_ID : Zarith_shim.z

val cLOCK_THREAD_CPUTIME_ID : Zarith_shim.z

val cLOCK_MONOTONIC_RAW : Zarith_shim.z

val cLOCK_REALTIME_COARSE : Zarith_shim.z

val cLOCK_MONOTONIC_COARSE : Zarith_shim.z

val cLOCK_BOOTTIME : Zarith_shim.z

val mSG_TRUNC : Zarith_shim.z

val eAI_BADFLAGS : Zarith_shim.z

val eAI_NONAME : Zarith_shim.z

val eAI_AGAIN : Zarith_shim.z

val eAI_FAIL : Zarith_shim.z

val eAI_FAMILY : Zarith_shim.z

val eAI_SOCKTYPE : Zarith_shim.z

val eAI_SERVICE : Zarith_shim.z

val eAI_MEMORY : Zarith_shim.z

val eAI_SYSTEM : Zarith_shim.z

val eAI_OVERFLOW : Zarith_shim.z

val fC_MAX_OPEN_FILES0 : Zarith_shim.z

val lOC_OPTARG_DEREF : loc_id

val lOC_OPTIND : loc_id

val lOC_OPTERR : loc_id

val lOC_OPTOPT : loc_id

val has_flag : Zarith_shim.z -> Zarith_shim.z -> bool

val strftime_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val strftime_post_verified : Zarith_shim.z -> Zarith_shim.z -> bool

val clock_supported_upstream : Zarith_shim.z -> bool

val clock_supported_verified : Zarith_shim.z -> bool

val clock_gettime_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val clock_gettime_post_verified :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val timegm_post_upstream : Zarith_shim.z -> bool

val timegm_post_verified : Zarith_shim.z -> bool

val ctime_r_assigns_upstream : loc_id -> zone

val ctime_r_assigns_verified : loc_id -> zone

val setitimer_post_upstream : bool -> bool -> bool

val setitimer_post_verified : bool -> bool -> bool

val iov_total_bytes : Zarith_shim.z list -> Zarith_shim.z

val recvmsg_post_upstream : Zarith_shim.z list -> Zarith_shim.z -> bool

val recvmsg_post_verified :
  Zarith_shim.z list -> bool -> Zarith_shim.z -> bool

val accept_assigns_upstream : loc_id -> loc_id -> Zarith_shim.z -> zone

val accept_assigns_verified :
  loc_id -> loc_id -> loc_id -> Zarith_shim.z -> bool -> zone

val getsockname_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val getsockname_post_verified :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val recv_post_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val recv_post_verified :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val getaddrinfo_errors_upstream : Zarith_shim.z list

val getaddrinfo_errors_verified : Zarith_shim.z list

val getaddrinfo_post_upstream : Zarith_shim.z -> bool

val getaddrinfo_post_verified : Zarith_shim.z -> bool

val dup_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val dup_post_verified : Zarith_shim.z -> bool

val getgroups_assigns_upstream : zone

val getgroups_assigns_verified : loc_id -> Zarith_shim.z -> zone

val getopt_assigns_upstream : zone

val getopt_assigns_verified : zone

val getopt_long_longopts_pre_upstream : c_qual -> bool -> bool

val getopt_long_longopts_pre_verified : c_qual -> bool -> bool

val pthread_cond_wait_post_upstream : Zarith_shim.z -> bool

val pthread_cond_wait_errors_verified : Zarith_shim.z list

val pthread_cond_wait_post_verified : Zarith_shim.z -> bool

val pthread_mutex_lock_errors_upstream : Zarith_shim.z list

val pthread_mutex_lock_errors_verified : Zarith_shim.z list

val pthread_mutex_lock_post_upstream : Zarith_shim.z -> bool

val pthread_mutex_lock_post_verified : Zarith_shim.z -> bool

val pthread_once_assigns_upstream : loc_id -> zone

val pthread_once_assigns_verified : loc_id -> zone -> zone

val pthread_sigmask_post_upstream : Zarith_shim.z -> bool

val pthread_sigmask_errors_verified : Zarith_shim.z list

val pthread_sigmask_post_verified : Zarith_shim.z -> bool

val msgrcv_assigns_upstream : loc_id -> Zarith_shim.z -> zone

val msgrcv_assigns_verified : loc_id -> Zarith_shim.z -> zone

val utimensat_assigns_upstream : loc_id -> zone

val utimensat_assigns_verified : loc_id -> zone

val waitpid_post_upstream : Zarith_shim.z -> bool -> bool -> bool

val waitpid_post_verified : Zarith_shim.z -> bool -> bool -> bool

val sendfile_post_upstream : bool -> bool -> bool

val sendfile_post_verified : bool -> bool -> bool

val pselect_const_pre_upstream : c_qual -> c_qual -> bool -> bool -> bool

val pselect_const_pre_verified : c_qual -> c_qual -> bool -> bool -> bool

val setrlimit_assigns_upstream : loc_id -> loc_id -> zone

val setrlimit_assigns_verified : loc_id -> zone

val lOC_PIPE_STATUS : loc_id

val lOC_FC_FOPEN_ARR : loc_id

val lOC_ICONV_OUTBUF : loc_id

val lOC_ICONV_INBUF_PTR : loc_id

val lOC_ICONV_OUTBUF_PTR : loc_id

val lOC_ICONV_INLEFT : loc_id

val lOC_ICONV_OUTLEFT : loc_id

val strlcat_post_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val strlcat_post_verified :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val pclose_assigns_upstream : zone

val pclose_assigns_verified : zone

val realpath_bhv_active_upstream :
  Zarith_shim.z -> bool -> bool -> bool -> bool

val realpath_bhv_active_verified :
  Zarith_shim.z -> bool -> bool -> bool -> bool

val count_active :
  (Zarith_shim.z -> bool -> bool -> bool -> bool) -> int -> bool -> bool ->
  bool -> Zarith_shim.z

val realpath_disjoint_ok_upstream : bool -> bool -> bool -> bool

val realpath_disjoint_ok_verified : bool -> bool -> bool -> bool

val freopen_post_upstream : loc_id -> loc_id -> bool

val freopen_post_verified : loc_id -> loc_id -> bool

val iconv_written_c99 : Zarith_shim.z -> zone

val iconv_assigns_upstream : Zarith_shim.z -> zone

val iconv_assigns_verified : Zarith_shim.z -> zone

val format_length_reads_upstream : loc_id -> Zarith_shim.z -> zone

val format_length_reads_verified : loc_id -> Zarith_shim.z -> zone

val wformat_length_reads_upstream : loc_id -> Zarith_shim.z -> zone

val wformat_length_reads_verified : loc_id -> Zarith_shim.z -> zone

val assoc_z_lookup :
  Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z

val assoc_ltype_lookup :
  Zarith_shim.z -> (Zarith_shim.z * ltype) list -> ltype

val assoc_sg_lookup : node_id -> (node_id * sg_status) list -> sg_status

val api_zone_mem : Zarith_shim.z -> Zarith_shim.z -> zone -> bool

val api_c_int_in_range : c_int_kind -> Zarith_shim.z -> bool

val api_var_scanf_arg_dir : scanf_spec -> arg_dir

val api_var_scanf_arg_dir_upstream : scanf_spec -> arg_dir

val api_var_type_scanf_format : scanf_spec list -> (scanf_spec * arg_dir) list

val api_var_infer_scanf_spec : var_ctype -> (var_ctype * arg_dir) ksa_res

val api_var_infer_scanf_spec_upstream :
  var_ctype -> (var_ctype * arg_dir) ksa_res

val api_var_static_string : global_format_var -> bstring option

val api_var_static_string_upstream : global_format_var -> bstring option

val api_var_printf_s_precond : c_str_buf -> Zarith_shim.z option -> bool

val api_var_printf_s_precond_upstream :
  c_str_buf -> Zarith_shim.z option -> bool

val api_var_printf_s_precond_plan : precision_spec -> var_acsl_plan

val api_var_parse_precision_literal : Zarith_shim.z -> precision_spec ksa_res

val api_var_parse_precision_literal_upstream :
  Zarith_shim.z -> precision_spec ksa_res

val api_var_scanf_ensures_init :
  Zarith_shim.z -> Zarith_shim.z -> bool -> bool

val api_var_scanf_ensures_init_upstream : bool -> bool

val api_var_scanf_init_plan :
  bool -> bool -> bool -> Zarith_shim.z -> var_acsl_plan
  option * Zarith_shim.z

val api_var_buffer_get : bstring -> int -> Zarith_shim.z * int

val api_var_buffer_get_upstream : bstring -> int -> Zarith_shim.z * int

val api_var_parse_scanset : bstring -> int -> (bstring * int) ksa_res

val api_var_parse_scanset_upstream : bstring -> int -> (bstring * int) ksa_res

val api_var_parse_scanf_spec : bstring -> (scanf_spec * bstring) ksa_res

val api_var_format_of_ikind :
  c_int_kind -> (length_modifier * printf_conv) ksa_res

val api_var_format_of_ikind_upstream :
  c_int_kind -> (length_modifier * printf_conv) ksa_res

val api_var_va_start_find_vpar : va_formal list -> va_formal ksa_res

val api_var_va_start_find_vpar_upstream : va_formal list -> va_formal ksa_res

val api_var_type_int_lm : length_modifier -> scanf_conv -> c_int_kind option

val api_var_type_int_lm_upstream :
  length_modifier -> scanf_conv -> c_int_kind option

val api_var_funptr_compat :
  vf_class -> var_ctype list -> var_ctype -> (var_fun_sig * var_fun_sig)
  ksa_res

val api_var_funptr_compat_upstream :
  vf_class -> var_ctype list -> var_ctype -> (var_fun_sig * var_fun_sig)
  ksa_res

val api_var_default_arg_promote : var_ctype -> var_ctype

val api_var_dispatch_overload :
  overload_fun -> var_ctype list -> overload_variant ksa_res

val api_ana_expand_destructors :
  prog_stmts -> stmt_id list -> stmt_id -> stmt_id -> stmt_id ->
  prog_stmts * stmt_id list

val api_ana_expand_destructors_upstream :
  prog_stmts -> stmt_id list -> stmt_id -> stmt_id -> stmt_id ->
  prog_stmts * stmt_id list

val api_ana_switch_dispatch :
  prog_stmts -> stmt_id list -> stmt_id -> Zarith_shim.z -> stmt_id

val api_ana_may_overlap_lval : lval -> lval -> bool

val api_ana_may_overlap_lval_upstream : lval -> lval -> bool

val api_ana_has_unseq_conflict : mem_access -> mem_access -> bool

val api_ana_has_unseq_conflict_upstream : mem_access -> mem_access -> bool

val api_ana_find_offset :
  bit_field_desc list -> Zarith_shim.z -> Zarith_shim.z -> matched_offset
  option

val api_ana_find_offset_upstream :
  bit_field_desc list -> Zarith_shim.z -> Zarith_shim.z -> matched_offset
  option

val api_ana_struct_size_aligned :
  (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z * Zarith_shim.z

val api_ana_service_graph_compute :
  cfg_edge list -> node_id list -> (node_id * sg_status) list -> node_id ->
  sg_status

val api_ana_service_graph_compute_upstream :
  cfg_edge list -> node_id list -> (node_id * sg_status) list -> node_id ->
  sg_status

val api_ana_exn_dispatch :
  handler_stack -> exn_ty -> throw_stmt -> handler_lbl

val api_ana_exn_dispatch_upstream :
  handler_stack -> exn_ty -> throw_stmt -> handler_lbl

val api_ana_logic_deps_pred : acsl_pred -> dep_summary

val api_ana_logic_deps_pred_upstream : acsl_pred -> dep_summary

val api_ana_loop_annot_target :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z ksa_res

val api_ana_loop_annot_target_upstream :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z ksa_res

val api_ana_resolve_contract_label :
  bool -> logic_label -> logic_label ksa_res

val api_ana_resolve_contract_label_upstream :
  bool -> logic_label -> logic_label ksa_res

val api_ana_filecheck_expr : fc_env -> fc_expr -> fc_typ option

val api_ana_filecheck_stmt : fc_env -> fc_typ -> fc_stmt -> bool

val api_print_c_stmt : c_stmt -> c_tok list

val api_print_c_stmt_upstream : c_stmt -> c_tok list

val api_parse_c_stmt : c_tok list -> c_stmt ksa_res

val api_print_lterm : bool -> lterm -> lt_tok list

val api_print_lterm_upstream : bool -> lterm -> lt_tok list

val api_parse_lterm :
  (Zarith_shim.z * ltype) list -> lt_tok list -> lterm ksa_res

val api_eval_lterm :
  (Zarith_shim.z * Zarith_shim.z) list -> lterm ->
  Zarith_shim.z * Zarith_shim.z

val api_elide_if_goto : Zarith_shim.z -> bool -> annot_stmt -> annot_stmt

val api_elide_if_goto_upstream :
  Zarith_shim.z -> bool -> annot_stmt -> annot_stmt

val api_encode_c_string : bstring -> bstring

val api_encode_asm_string_upstream : bstring -> bstring

val api_decode_c_string : bstring -> bstring ksa_res

val api_unspec_seq_open : bool -> bool -> bool -> bstring

val api_unspec_seq_open_upstream : bool -> bool -> bool -> bstring

val api_scan_ghost_comment : bstring -> (bstring * bstring) ksa_res

val api_needs_lexpr_inner_parens : Zarith_shim.z -> bool

val api_needs_lexpr_inner_parens_upstream :
  acsl_compound_kind -> Zarith_shim.z -> bool

val api_print_acsl_label : bstring -> bstring

val api_print_acsl_label_upstream : bstring -> bstring

val api_parse_acsl_label : bstring -> bstring ksa_res

val api_fold_pand_chain : named_pred -> named_pred

val api_fold_pand_chain_upstream : named_pred -> named_pred

val api_print_attrparam : attrparam -> ap_tok list

val api_print_attrparam_upstream : attrparam -> ap_tok list

val api_parse_attrparam : ap_tok list -> attrparam ksa_res

val api_print_c_expr : c_expr -> ce_tok list

val api_parse_c_expr : ce_tok list -> c_expr ksa_res

val api_print_acsl_pred : acsl_pred0 -> apred_tok list

val api_parse_acsl_pred : apred_tok list -> acsl_pred0 ksa_res

val api_libc_memset : int -> Zarith_shim.z -> Zarith_shim.z list

val api_libc_memset_post : Zarith_shim.z list -> Zarith_shim.z -> bool

val api_libc_memset_post_upstream :
  Zarith_shim.z list -> Zarith_shim.z -> bool

val api_libc_memchr_idx : Zarith_shim.z list -> Zarith_shim.z -> int option

val api_libc_memchr_idx_upstream :
  Zarith_shim.z list -> Zarith_shim.z -> int option

val api_libc_ftell_post :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_libc_ftell_post_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_libc_ungetc_post : Zarith_shim.z -> Zarith_shim.z -> bool

val api_libc_ungetc_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_libc_fgetpos_post : Zarith_shim.z -> bool -> bool

val api_libc_fgetpos_post_upstream : Zarith_shim.z -> bool -> bool

val api_libc_strnlen : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_libc_strnlen_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_libc_strncat_len :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_libc_strncat_len_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_libc_strtod_assigns : bool -> zone

val api_libc_strtod_assigns_upstream : bool -> zone

val api_libc_strtol_cannot_convert_post :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val api_libc_strtol_cannot_convert_post_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_libc5_assigns : libc5_fn -> Zarith_shim.z -> zone

val api_libc5_assigns_upstream : libc5_fn -> Zarith_shim.z -> zone

val api_libc6_assigns : libc6_fn -> Zarith_shim.z -> zone

val api_libc6_assigns_upstream : libc6_fn -> Zarith_shim.z -> zone

val api_libc_strcasecmp : bstring -> bstring -> Zarith_shim.z

val api_libc_strcasecmp_upstream : bstring -> bstring -> Zarith_shim.z

val api_libc_isblank : Zarith_shim.z -> Zarith_shim.z

val api_libc_isblank_upstream : Zarith_shim.z -> Zarith_shim.z

val api_libc_scanf_exec :
  scanf_spec0 list -> scanf_arg_type list -> int -> scanf_outcome

val api_libc_scanf_exec_upstream :
  scanf_spec0 list -> scanf_arg_type list -> int -> scanf_outcome

val api_libc_imaxdiv_pre : Zarith_shim.z -> Zarith_shim.z -> bool

val api_libc_imaxdiv_pre_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_libc_imaxdiv_exec :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) ksa_res

val api_libc_renameat_pre : Zarith_shim.z -> Zarith_shim.z -> bool

val api_libc_renameat_pre_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_libc_perror_pre : bstring option -> bool

val api_libc_perror_pre_upstream : bstring option -> bool

val api_math_f64_classify : Zarith_shim.z -> fp_class

val api_math_f32_classify : Zarith_shim.z -> fp_class

val api_math_frexp_check_post : Zarith_shim.z -> Zarith_shim.z -> bool

val api_math_frexp_check_post_upstream :
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_math_frexp_b64_normal_bits :
  Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val api_math_fmod_behaviors : fp_class -> fp_class -> fmod_behavior list

val api_math_fmod_behaviors_upstream :
  fp_class -> fp_class -> fmod_behavior list

val api_math_sqrt_rounded_post :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_math_sqrt_exact_eq_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_math_atan2_assigns : zone

val api_math_atan2_assigns_upstream : zone

val api_math_expf_no_error_guard : Zarith_shim.z -> bool

val api_math_expf_no_error_guard_upstream : Zarith_shim.z -> bool

val api_math_powf_finite_guard : Zarith_shim.z -> bool

val api_math_powf_finite_guard_upstream : Zarith_shim.z -> bool

val api_math_finite_double : Zarith_shim.z -> bool

val api_math_finite_double_upstream : Zarith_shim.z -> bool

val api_math_float_macro_kind : float_macro_id -> c_float_kind

val api_math_float_macro_kind_upstream : float_macro_id -> c_float_kind

val api_fenv_fesetenv : fenv_ptr -> Zarith_shim.z ksa_res

val api_fenv_fesetenv_upstream : fenv_ptr -> Zarith_shim.z ksa_res

val api_fenv_feupdateenv : Zarith_shim.z -> fenv_ptr -> Zarith_shim.z ksa_res

val api_fenv_feupdateenv_upstream :
  Zarith_shim.z -> fenv_ptr -> Zarith_shim.z ksa_res

val api_fenv_fetestexcept : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_fenv_fetestexcept_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_atomic_load : c_int_kind -> Zarith_shim.z -> Zarith_shim.z

val api_atomic_load_upstream : c_int_kind -> Zarith_shim.z -> Zarith_shim.z

val api_atomic_store_size : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_atomic_store_size_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_atomic_store_postinc : Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val api_atomic_store_postinc_upstream :
  Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val api_atomic_be_cas_bytes : Zarith_shim.z -> int -> Zarith_shim.z list

val api_atomic_be_cas_bytes_upstream :
  Zarith_shim.z -> int -> Zarith_shim.z list

val api_atomic_be_bytes_to_z : Zarith_shim.z list -> Zarith_shim.z

val api_atomic_resolve_gcc_sym : bstring -> bool

val api_atomic_resolve_gcc_sym_upstream : bstring -> bool

val api_posix_strftime_post : Zarith_shim.z -> Zarith_shim.z -> bool

val api_posix_strftime_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_posix_clock_gettime_post :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_posix_clock_gettime_post_upstream :
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_posix_timegm_post : Zarith_shim.z -> bool

val api_posix_timegm_post_upstream : Zarith_shim.z -> bool

val api_posix_ctime_r_assigns : loc_id -> zone

val api_posix_ctime_r_assigns_upstream : loc_id -> zone

val api_posix_setitimer_post : bool -> bool -> bool

val api_posix_setitimer_post_upstream : bool -> bool -> bool

val api_posix_recvmsg_post :
  Zarith_shim.z list -> bool -> Zarith_shim.z -> bool

val api_posix_recvmsg_post_upstream :
  Zarith_shim.z list -> Zarith_shim.z -> bool

val api_posix_accept_assigns :
  loc_id -> loc_id -> loc_id -> Zarith_shim.z -> bool -> zone

val api_posix_accept_assigns_upstream :
  loc_id -> loc_id -> Zarith_shim.z -> zone

val api_posix_getsockname_post :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_posix_getsockname_post_upstream :
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_posix_recv_post :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_posix_recv_post_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_posix_getaddrinfo_post : Zarith_shim.z -> bool

val api_posix_getaddrinfo_post_upstream : Zarith_shim.z -> bool

val api_posix_dup_post : Zarith_shim.z -> bool

val api_posix_dup_post_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_posix_getgroups_assigns : loc_id -> Zarith_shim.z -> zone

val api_posix_getgroups_assigns_upstream : zone

val api_posix_getopt_assigns : zone

val api_posix_getopt_assigns_upstream : zone

val api_posix_getopt_long_pre : c_qual -> bool -> bool

val api_posix_getopt_long_pre_upstream : c_qual -> bool -> bool

val api_posix_pthread_cond_wait_post : Zarith_shim.z -> bool

val api_posix_pthread_cond_wait_post_upstream : Zarith_shim.z -> bool

val api_posix_pthread_mutex_lock_post : Zarith_shim.z -> bool

val api_posix_pthread_mutex_lock_post_upstream : Zarith_shim.z -> bool

val api_posix_pthread_once_assigns : loc_id -> zone -> zone

val api_posix_pthread_once_assigns_upstream : loc_id -> zone

val api_posix_pthread_sigmask_post : Zarith_shim.z -> bool

val api_posix_pthread_sigmask_post_upstream : Zarith_shim.z -> bool

val api_posix_msgrcv_assigns : loc_id -> Zarith_shim.z -> zone

val api_posix_msgrcv_assigns_upstream : loc_id -> Zarith_shim.z -> zone

val api_posix_utimensat_assigns : loc_id -> zone

val api_posix_utimensat_assigns_upstream : loc_id -> zone

val api_posix_waitpid_post : Zarith_shim.z -> bool -> bool -> bool

val api_posix_waitpid_post_upstream : Zarith_shim.z -> bool -> bool -> bool

val api_posix_sendfile_post : bool -> bool -> bool

val api_posix_sendfile_post_upstream : bool -> bool -> bool

val api_posix_pselect_const_pre : c_qual -> c_qual -> bool -> bool -> bool

val api_posix_pselect_const_pre_upstream :
  c_qual -> c_qual -> bool -> bool -> bool

val api_posix_setrlimit_assigns : loc_id -> zone

val api_posix_setrlimit_assigns_upstream : loc_id -> loc_id -> zone

val api_libc_strlcat_post :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val api_libc_strlcat_post_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val api_libc_pclose_assigns : zone

val api_libc_pclose_assigns_upstream : zone

val api_libc_realpath_disjoint_ok : bool -> bool -> bool -> bool

val api_libc_realpath_disjoint_ok_upstream : bool -> bool -> bool -> bool

val api_libc_freopen_post : loc_id -> loc_id -> bool

val api_libc_freopen_post_upstream : loc_id -> loc_id -> bool

val api_libc_iconv_assigns : Zarith_shim.z -> zone

val api_libc_iconv_assigns_upstream : Zarith_shim.z -> zone

val api_libc_format_length_reads : loc_id -> Zarith_shim.z -> zone

val api_libc_format_length_reads_upstream : loc_id -> Zarith_shim.z -> zone

val api_libc_wformat_length_reads : loc_id -> Zarith_shim.z -> zone

val api_libc_wformat_length_reads_upstream : loc_id -> Zarith_shim.z -> zone
