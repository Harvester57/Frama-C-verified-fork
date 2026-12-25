
val negb : bool -> bool

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



module Pos :
 sig
  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val skipn : int -> 'a1 list -> 'a1 list

val nth_error : 'a1 list -> int -> 'a1 option

val rev : 'a1 list -> 'a1 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val forallb : ('a1 -> bool) -> 'a1 list -> bool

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

type loc_id = Zarith_shim.z

type byte_range = { br_base : loc_id; br_lo : Zarith_shim.z;
                    br_hi : Zarith_shim.z }

type zone = byte_range list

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

type c_float_kind =
| CFKFloat
| CFKDouble
| CFKLongDouble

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

val scanf_arg_dir : scanf_spec -> arg_dir

val infer_scanf_spec_from_arg : var_ctype -> (var_ctype * arg_dir) ksa_res

type global_format_var = { gfv_qual : c_qual; gfv_init : bstring option }

val static_string : global_format_var -> bstring option

val parse_precision_literal : Zarith_shim.z -> precision_spec ksa_res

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

val buffer_get : bstring -> int -> Zarith_shim.z * int

val scan_brackets_aux : bstring -> int -> bstring -> (bstring * int) ksa_res

val parse_scanset : bstring -> int -> (bstring * int) ksa_res

val format_of_ikind : c_int_kind -> (length_modifier * printf_conv) ksa_res

val vPAR_ID : Zarith_shim.z

val vPAR_TYPE : var_ctype

type va_formal = { vf_id : Zarith_shim.z; vf_is_ghost : bool;
                   vf_ty : var_ctype }

val va_start_find_vpar : va_formal list -> va_formal ksa_res

val int_conv_signedness : scanf_conv -> c_signedness option

val type_int_lm : length_modifier -> scanf_conv -> c_int_kind option

type vf_class =
| VFGeneric
| VFBuiltin
| VFFormatFun
| VFOverload
| VFMisc

val translate_fun_sig : var_fun_sig -> var_fun_sig

val funptr_compat :
  vf_class -> var_ctype list -> var_ctype -> (var_fun_sig * var_fun_sig)
  ksa_res

type var_id = Zarith_shim.z

type field_id = Zarith_shim.z

type lval_offset =
| ONoOffset
| OField of field_id * bool * bool * bool * lval_offset
| OIndex of Zarith_shim.z * lval_offset

type lval =
| LVar of var_id * bool * lval_offset
| LMem of Zarith_shim.z * lval_offset

val may_overlap_offset : lval_offset -> lval_offset -> bool

val offset_addr_taken : lval_offset -> bool

val may_overlap_lval_verified : lval -> lval -> bool

type bit_field_desc = { bf_id : Zarith_shim.z; bf_off : Zarith_shim.z;
                        bf_width : Zarith_shim.z; bf_typ_bits : Zarith_shim.z;
                        bf_is_bitfield : bool; bf_volatile : bool;
                        bf_elem_bits : Zarith_shim.z;
                        bf_array_len : Zarith_shim.z }

type matched_offset =
| MField of Zarith_shim.z * bool
| MFieldIndex of Zarith_shim.z * Zarith_shim.z * bool

val offset_matches_verified : Zarith_shim.z -> bit_field_desc -> bool

val find_offset_verified :
  bit_field_desc list -> Zarith_shim.z -> Zarith_shim.z -> matched_offset
  option

type sg_status = { sg_is_root : bool; sg_root : node_id }

type sg_state = node_id -> sg_status

val sg_upd : sg_state -> node_id -> sg_status -> sg_state

val has_diff_pred_root : cfg_edge list -> sg_state -> node_id -> bool

val sg_update_vertex : cfg_edge list -> sg_state -> node_id -> sg_state * bool

val sg_pass : cfg_edge list -> node_id list -> sg_state -> sg_state * bool

val sg_fixpoint : int -> cfg_edge list -> node_id list -> sg_state -> sg_state

val service_graph_compute_verified :
  cfg_edge list -> node_id list -> sg_state -> sg_state

type exn_ty = Zarith_shim.z

type handler_lbl = Zarith_shim.z

val lBL_RET : handler_lbl

type catch_frame = { cf_typed : (exn_ty * handler_lbl) list;
                     cf_catch_all : handler_lbl option }

type handler_stack = catch_frame list

type throw_stmt =
| ThrowVal of exn_ty
| ThrowRethrow

val assoc_exn : exn_ty -> (exn_ty * handler_lbl) list -> handler_lbl option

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

val logic_deps_term_verified : acsl_term -> dep_summary

val logic_deps_terms_verified : acsl_term_list -> dep_summary

val logic_deps_pred_verified : acsl_pred -> dep_summary

val loop_annot_target_verified :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z ksa_res

val resolve_contract_label_verified :
  bool -> logic_label -> logic_label ksa_res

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

type ltype =
| LTInt
| LTInteger
| LTReal
| LTBool
| LTSet

val ltype_eqb : ltype -> ltype -> bool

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

val lPREC_ATOM : Zarith_shim.z

val lPREC_CAST : Zarith_shim.z

val lPREC_DIV : Zarith_shim.z

val lPREC_ADD : Zarith_shim.z

val lPREC_COMP : Zarith_shim.z

val lPREC_BITOR : Zarith_shim.z

val lt_binop_prec : lt_binop -> Zarith_shim.z

val lterm_prec : lterm -> Zarith_shim.z

val lterm_printed_prec : bool -> lterm -> Zarith_shim.z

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

val is_elidable_goto : Zarith_shim.z -> bool -> annot_block -> bool

val elide_if_goto_with :
  (Zarith_shim.z -> bool -> annot_block -> bool) -> Zarith_shim.z -> bool ->
  annot_stmt -> annot_stmt

val elide_if_goto : Zarith_shim.z -> bool -> annot_stmt -> annot_stmt

val is_printable_c_char : Zarith_shim.z -> bool

val encode_c_byte_octal : Zarith_shim.z -> bstring

val encode_c_string : bstring -> bstring

val display_comment : bool -> bool -> bool

val tok_unspec_comment : bstring

val tok_lbrace : bstring

val unspec_seq_open : bool -> bool -> bool -> bstring

val needs_lexpr_inner_parens : Zarith_shim.z -> bool

val is_ascii_alpha : Zarith_shim.z -> bool

val is_ascii_digit : Zarith_shim.z -> bool

val is_ident_start : Zarith_shim.z -> bool

val is_ident_cont : Zarith_shim.z -> bool

val is_valid_acsl_ident : bstring -> bool

val needs_quote : bstring -> bool

val print_acsl_label_with : (bstring -> bool) -> bstring -> bstring

val print_acsl_label : bstring -> bstring

type named_pred =
| NPRel of Zarith_shim.z list * Zarith_shim.z * Zarith_shim.z
| NPAnd of Zarith_shim.z list * named_pred * named_pred
| NPChain of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z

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

val assoc_sg_lookup : node_id -> (node_id * sg_status) list -> sg_status

val api_var_scanf_arg_dir : scanf_spec -> arg_dir

val api_var_infer_scanf_spec : var_ctype -> (var_ctype * arg_dir) ksa_res

val api_var_static_string : global_format_var -> bstring option

val api_var_printf_s_precond_plan : precision_spec -> var_acsl_plan

val api_var_parse_precision_literal : Zarith_shim.z -> precision_spec ksa_res

val api_var_scanf_init_plan :
  bool -> bool -> bool -> Zarith_shim.z -> var_acsl_plan
  option * Zarith_shim.z

val api_var_buffer_get : bstring -> int -> Zarith_shim.z * int

val api_var_parse_scanset : bstring -> int -> (bstring * int) ksa_res

val api_var_format_of_ikind :
  c_int_kind -> (length_modifier * printf_conv) ksa_res

val api_var_va_start_find_vpar : va_formal list -> va_formal ksa_res

val api_var_type_int_lm : length_modifier -> scanf_conv -> c_int_kind option

val api_var_funptr_compat :
  vf_class -> var_ctype list -> var_ctype -> (var_fun_sig * var_fun_sig)
  ksa_res

val api_ana_may_overlap_lval : lval -> lval -> bool

val api_ana_find_offset :
  bit_field_desc list -> Zarith_shim.z -> Zarith_shim.z -> matched_offset
  option

val api_ana_service_graph_compute :
  cfg_edge list -> node_id list -> (node_id * sg_status) list -> node_id ->
  sg_status

val api_ana_exn_dispatch :
  handler_stack -> exn_ty -> throw_stmt -> handler_lbl

val api_ana_logic_deps_pred : acsl_pred -> dep_summary

val api_ana_loop_annot_target :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z ksa_res

val api_ana_resolve_contract_label :
  bool -> logic_label -> logic_label ksa_res

val api_print_c_stmt : c_stmt -> c_tok list

val api_print_lterm : bool -> lterm -> lt_tok list

val api_elide_if_goto : Zarith_shim.z -> bool -> annot_stmt -> annot_stmt

val api_encode_c_string : bstring -> bstring

val api_unspec_seq_open : bool -> bool -> bool -> bstring

val api_needs_lexpr_inner_parens : Zarith_shim.z -> bool

val api_print_acsl_label : bstring -> bstring

val api_fold_pand_chain : named_pred -> named_pred

val api_print_attrparam : attrparam -> ap_tok list
