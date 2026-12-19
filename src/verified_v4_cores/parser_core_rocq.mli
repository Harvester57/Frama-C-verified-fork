
val implb : bool -> bool -> bool

val xorb : bool -> bool -> bool

val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val mul : int -> int -> int

val eqb : bool -> bool -> bool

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

  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module N :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val rev : 'a1 list -> 'a1 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type bstring = Zarith_shim.z list

val bstring_prefixb : bstring -> bstring -> bool

val bstring_containsb : bstring -> bstring -> bool

val ch_tab : Zarith_shim.z

val ch_nl : Zarith_shim.z

val ch_vt : Zarith_shim.z

val ch_ff : Zarith_shim.z

val ch_cr : Zarith_shim.z

val ch_space : Zarith_shim.z

val ch_dquote : Zarith_shim.z

val ch_hash : Zarith_shim.z

val ch_squote : Zarith_shim.z

val ch_star : Zarith_shim.z

val ch_slash : Zarith_shim.z

val ch_0 : Zarith_shim.z

val ch_7 : Zarith_shim.z

val ch_9 : Zarith_shim.z

val ch_qmark : Zarith_shim.z

val ch_at : Zarith_shim.z

val ch_A : Zarith_shim.z

val ch_F : Zarith_shim.z

val ch_U : Zarith_shim.z

val ch_X : Zarith_shim.z

val ch_Z : Zarith_shim.z

val ch_bslash : Zarith_shim.z

val ch_under : Zarith_shim.z

val ch_a : Zarith_shim.z

val ch_f : Zarith_shim.z

val ch_u : Zarith_shim.z

val ch_x : Zarith_shim.z

val ch_z : Zarith_shim.z

val ch_lbrace : Zarith_shim.z

val ch_rbrace : Zarith_shim.z

val is_dec_digit : Zarith_shim.z -> bool

val is_oct_digit : Zarith_shim.z -> bool

val hex_digit_val : Zarith_shim.z -> Zarith_shim.z option

val is_ident_char : Zarith_shim.z -> bool

val is_c_blank : Zarith_shim.z -> bool

type parse_err =
| ErrUnterminatedComment
| ErrUnterminatedString
| ErrInvalidEscape
| ErrHexOverflow
| ErrOctalOverflow
| ErrInvalidUCN
| ErrEmptyChar
| ErrUnexpectedEOF
| ErrUnexpectedToken
| ErrInconsistentRelChain
| ErrDroppedSpec
| ErrMalformedLineDir
| ErrCrash
| ErrSyntax

type 'a res =
| Ok of 'a
| Err of parse_err

type c_int_base =
| BaseDec
| BaseOct
| BaseHex
| BaseBin

type c_int_suffix =
| SufNone
| SufU
| SufL
| SufUL
| SufLL
| SufULL

type c_int_lit = { cil_base : c_int_base; cil_val : Zarith_shim.z;
                   cil_suf : c_int_suffix }

type c_int_kind =
| CIKChar
| CIKUChar
| CIKInt
| CIKUInt
| CIKLong
| CIKULong

type c_type =
| CTInt of c_int_kind
| CTPtr of c_type
| CTFn of c_type * c_type list

type c_param_decl =
| ParamNamed of Zarith_shim.z * c_type
| ParamAbstract of c_type

type c_unop =
| CUPlus
| CUMinus
| CUNot
| CUBNot

type c_binop =
| CBAdd
| CBSub
| CBMul
| CBDiv
| CBMod
| CBShl
| CBShr
| CBLt
| CBLe
| CBGt
| CBGe
| CBEq
| CBNe
| CBAnd
| CBXor
| CBOr
| CBLAnd
| CBLOr

type c_expr =
| CEConst of Zarith_shim.z
| CEVar of Zarith_shim.z
| CEUnop of c_unop * c_expr
| CEBinop of c_binop * c_expr * c_expr
| CETernary of c_expr * c_expr * c_expr

type c_tok =
| CTokInt of Zarith_shim.z
| CTokIdent of Zarith_shim.z
| CTokNamedType of Zarith_shim.z
| CTokLParen
| CTokRParen
| CTokPlus
| CTokMinus
| CTokStar
| CTokSlash
| CTokPercent
| CTokShl
| CTokShr
| CTokLt
| CTokLe
| CTokGt
| CTokGe
| CTokEqEq
| CTokNe
| CTokAmp
| CTokCaret
| CTokPipe
| CTokAmpAmp
| CTokPipePipe
| CTokBang
| CTokTilde
| CTokQMark
| CTokColon

type sym_class =
| SymIdent
| SymType

type acsl_polarity =
| PAssert
| PCheck
| PAdmit

type acsl_rel =
| ARLt
| ARLe
| ARGt
| ARGe
| AREq
| ARNe

type acsl_unop =
| AUPlus
| AUMinus
| AUNot
| AUBNot

type acsl_binop =
| ABAdd
| ABSub
| ABMul
| ABDiv
| ABMod
| ABShl
| ABShr
| ABBitAnd
| ABBitXor
| ABBitOr
| ABLAnd
| ABLXor
| ABLOr
| ABImp
| ABIff

type acsl_expr =
| AEInt of Zarith_shim.z
| AEVar of Zarith_shim.z
| AEUnop of acsl_unop * acsl_expr
| AEBinop of acsl_binop * acsl_expr * acsl_expr
| AERel of acsl_rel * acsl_expr * acsl_expr
| AEIte of acsl_expr * acsl_expr * acsl_expr
| AESizeof of acsl_expr
| AEForall of Zarith_shim.z * acsl_expr
| AEExists of Zarith_shim.z * acsl_expr
| AELet of Zarith_shim.z * acsl_expr * acsl_expr

type acsl_lex_state =
| STNormal
| STTest

type acsl_tok =
| ATokInt of Zarith_shim.z
| ATokIdent of Zarith_shim.z
| ATokCheck
| ATokAdmit
| ATokRequires
| ATokEnsures
| ATokAssert
| ATokInvariant
| ATokCheckRequires
| ATokAdmitRequires
| ATokIdentExt of Zarith_shim.z
| ATokQMark
| ATokColon
| ATokColon2
| ATokSemi
| ATokLParen
| ATokRParen
| ATokPlus
| ATokMinus
| ATokStar
| ATokSlash
| ATokPercent
| ATokBang
| ATokTilde
| ATokLt
| ATokLe
| ATokGt
| ATokGe
| ATokEqEq
| ATokNe
| ATokAmpAmp
| ATokHatHat
| ATokPipePipe
| ATokImp
| ATokIff
| ATokForall
| ATokExists
| ATokLet
| ATokEOF

type loop_clause_kind =
| LCInvariant of Zarith_shim.z
| LCAssigns of Zarith_shim.z list
| LCAllocates of Zarith_shim.z list
| LCVariant of Zarith_shim.z

type loop_annot = { la_bhvs : Zarith_shim.z list; la_kind : loop_clause_kind }

type spec_clause =
| SCRequires of Zarith_shim.z
| SCEnsures of Zarith_shim.z
| SCAssigns of Zarith_shim.z
| SCExt of Zarith_shim.z

type acsl_annot_kind =
| AKSpec of spec_clause list
| AKCodeAnnot of acsl_polarity * Zarith_shim.z
| AKDropped

val z_mem : Zarith_shim.z -> Zarith_shim.z list -> bool

val ch_1 : Zarith_shim.z

val ch_B : Zarith_shim.z

val ch_L : Zarith_shim.z

val ch_b : Zarith_shim.z

val ch_e : Zarith_shim.z

val ch_l : Zarith_shim.z

val ch_s : Zarith_shim.z

val c_int_max_u64 : Zarith_shim.z

val u64_modulus : Zarith_shim.z

val is_u_char : Zarith_shim.z -> bool

val is_l_char : Zarith_shim.z -> bool

val digit_val_base : c_int_base -> Zarith_shim.z -> Zarith_shim.z option

val base_radix : c_int_base -> Zarith_shim.z

val split_digits : c_int_base -> bstring -> Zarith_shim.z list * bstring

val eval_digits_acc :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val eval_digits : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val parse_int_suffix : bstring -> c_int_suffix option

val finish_c_int :
  c_int_base -> Zarith_shim.z list -> bstring -> c_int_lit res

val lex_c_int : bstring -> c_int_lit res

val scan_until_star_slash : bstring -> bstring -> (bstring * bstring) res

val scan_comment_or_annot : bstring -> ((bool * bstring) * bstring) res

val scan_comment_or_annot_upstream :
  bstring -> ((bool * bstring) * bstring) res

val scan_linedir_body : bstring -> bstring -> (bstring * bstring) res

val scan_linedir_filename : bstring -> (bstring * bstring) res

val scan_linedir_body_upstream : bstring -> bstring -> (bstring * bstring) res

val scan_linedir_filename_upstream : bstring -> (bstring * bstring) res

val skip_ghost_sep : bool -> bool -> bstring -> (bool * bstring) res

val starts_with_else_kw : bstring -> bool

val scan_ghost_else : bstring -> bool res

val scan_ghost_else_upstream : bstring -> bool res

val step_oneline_ghost : bool -> bool -> bool

val step_oneline_ghost_upstream : bool -> bool -> bool

val is_utf8_cont : Zarith_shim.z -> bool

val decode_utf8_codepoints : bstring -> Zarith_shim.z list res

val decode_utf8_bytes_upstream : bstring -> Zarith_shim.z list res

val eval_hex_digits_res : Zarith_shim.z -> bstring -> Zarith_shim.z res

val decode_c_hex_escape :
  Zarith_shim.z -> bstring -> Zarith_shim.z -> Zarith_shim.z res

val eval_hex_digits_u64_res : Zarith_shim.z -> bstring -> Zarith_shim.z res

val decode_c_hex_escape_upstream :
  Zarith_shim.z -> bstring -> Zarith_shim.z -> Zarith_shim.z res

type lh_env = { lh_frames : (Zarith_shim.z * sym_class) list list;
                lh_typedef_stack : bool list }

val lh_empty : lh_env

val lh_push : lh_env -> lh_env

val lh_pop : lh_env -> lh_env

val lh_bind : Zarith_shim.z -> sym_class -> lh_env -> lh_env

val lh_add_type : Zarith_shim.z -> lh_env -> lh_env

val lh_add_ident : Zarith_shim.z -> lh_env -> lh_env

val frame_lookup :
  Zarith_shim.z -> (Zarith_shim.z * sym_class) list -> sym_class option

val frames_lookup :
  Zarith_shim.z -> (Zarith_shim.z * sym_class) list list -> sym_class

val lh_classify : lh_env -> Zarith_shim.z -> sym_class

val lh_enter_typedef : lh_env -> bool -> lh_env

val lh_exit_typedef : lh_env -> lh_env

val lh_is_typedef : lh_env -> bool

val lh_eval_for_scope : lh_env -> Zarith_shim.z -> lh_env

val lh_eval_ghost_proto : lh_env -> Zarith_shim.z list -> lh_env

type lh_env_upstream = { lhu_table : (Zarith_shim.z * sym_class) list;
                         lhu_undo : (Zarith_shim.z * sym_class option) list
                                    list;
                         lhu_typedef_decl : bool }

val lh_empty_upstream : lh_env_upstream

val assoc_lookup :
  Zarith_shim.z -> (Zarith_shim.z * sym_class) list -> sym_class option

val assoc_remove :
  Zarith_shim.z -> (Zarith_shim.z * sym_class) list ->
  (Zarith_shim.z * sym_class) list

val assoc_set :
  Zarith_shim.z -> sym_class -> (Zarith_shim.z * sym_class) list ->
  (Zarith_shim.z * sym_class) list

val assoc_restore_one :
  (Zarith_shim.z * sym_class) list -> (Zarith_shim.z * sym_class option) ->
  (Zarith_shim.z * sym_class) list

val lh_classify_upstream : lh_env_upstream -> Zarith_shim.z -> sym_class

val lh_push_upstream : lh_env_upstream -> lh_env_upstream

val lh_pop_upstream : lh_env_upstream -> lh_env_upstream

val lh_add_type_upstream : Zarith_shim.z -> lh_env_upstream -> lh_env_upstream

val lh_add_ident_upstream :
  Zarith_shim.z -> lh_env_upstream -> lh_env_upstream

val lh_typedef_nested_upstream : lh_env_upstream -> lh_env_upstream

val lh_ghost_proto_upstream :
  lh_env_upstream -> Zarith_shim.z list -> lh_env_upstream

val lh_for_init_upstream : lh_env_upstream -> Zarith_shim.z -> lh_env_upstream

val ch_i : Zarith_shim.z

val ch_l_lc : Zarith_shim.z

val ch_n : Zarith_shim.z

val ch_e_lc : Zarith_shim.z

val is_hblank : Zarith_shim.z -> bool

val skip_hblanks : bstring -> bstring

val skip_dec_digits : bstring -> int * bstring

val strip_trailing_cr_rev : bstring -> bstring

val strip_trailing_cr : bstring -> bstring

val scan_ref_quoted : bstring -> bstring -> (bstring * bstring) option

val check_trailing_flags_aux : int -> bstring -> bool

val check_trailing_flags : bstring -> bool

val skip_optional_line_kw : bstring -> bstring

val scan_line_ref : bstring -> bstring option

val scan_ref_quoted_raw : bstring -> bstring -> (bstring * bstring) option

val check_single_flag_upstream : bstring -> bool

val scan_line_ref_upstream : bstring -> bstring option

val c_binop_info : c_tok -> (c_binop * int) option

val c_unop_info : c_tok -> c_unop option

val parse_c_prec : int -> int -> c_tok list -> (c_expr * c_tok list) res

val parse_c_unary : int -> c_tok list -> (c_expr * c_tok list) res

val parse_c_loop :
  int -> int -> c_expr -> c_tok list -> (c_expr * c_tok list) res

val parse_c_expr : c_tok list -> c_expr res

val eval_c_unop : c_unop -> Zarith_shim.z -> Zarith_shim.z

val eval_c_binop_strict :
  c_binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val eval_c_expr :
  (Zarith_shim.z -> Zarith_shim.z) -> c_expr -> Zarith_shim.z option

val parse_param_paren : lh_env -> c_type -> Zarith_shim.z -> c_param_decl

val parse_param_paren_upstream :
  lh_env -> c_type -> Zarith_shim.z -> c_param_decl

type c_decl_kind =
| DeclFun
| DeclTypedef
| DeclOnlyTypedef
| DeclLocalUninit

type c_stmt_item =
| StmtAssign of Zarith_shim.z
| StmtLabel of Zarith_shim.z * c_stmt_item
| StmtGhostSeq of c_stmt_item list
| StmtBlock of c_stmt_item list
| StmtContract of Zarith_shim.z * c_stmt_item

val attach_decl_spec :
  c_decl_kind -> Zarith_shim.z option -> Zarith_shim.z option res

val attach_decl_spec_upstream :
  c_decl_kind -> Zarith_shim.z option -> Zarith_shim.z option res

val attach_ghost_spec : Zarith_shim.z -> c_stmt_item list -> c_stmt_item

val attach_ghost_spec_upstream :
  Zarith_shim.z -> c_stmt_item list -> c_stmt_item

val attach_label_spec :
  Zarith_shim.z -> Zarith_shim.z -> c_stmt_item -> c_stmt_item

val attach_label_spec_upstream :
  Zarith_shim.z -> Zarith_shim.z -> c_stmt_item -> c_stmt_item

val stmts_inside_contract : Zarith_shim.z -> c_stmt_item -> c_stmt_item list

val jump_target_stmt : Zarith_shim.z -> c_stmt_item -> c_stmt_item option

val ch_8 : Zarith_shim.z

val ch_C : Zarith_shim.z

val ch_T : Zarith_shim.z

val ch_tilde : Zarith_shim.z

type pp_state =
| PPMain
| PPCComment
| PPCOneLine
| PPCString
| PPCChar
| PPBlockAnnot
| PPOneLineAnnot

val is_doxygen_brace : Zarith_shim.z -> bool

val pp_scan_go : pp_state -> bstring -> bstring -> (bool * bstring) list

val pp_scan_annotations : bstring -> (bool * bstring) list

val strip_newlines : bstring -> bstring

val pp_emit_oneline : bstring -> bstring

val pp_emit_oneline_upstream : bstring -> bstring

val strip_trailing_block_close : bstring -> bstring

val has_premature_close : bstring -> bool

val hex_digit_char : Zarith_shim.z -> Zarith_shim.z

val pp_encode_byte : Zarith_shim.z -> bstring

val pp_encode_utf8 : bstring -> bstring

val pp_decode_utf8 : bstring -> bstring res

val fc_utf8_prefix : bstring

val dec_digits_of_byte : Zarith_shim.z -> bstring

val pp_encode_utf8_upstream : bstring -> bstring

val take_dec_digits : bstring -> bstring * bstring

val parse_dec_digits_go : Zarith_shim.z -> bstring -> Zarith_shim.z

val drop_bytes : int -> bstring -> bstring

val pp_decode_utf8_upstream_fuel : int -> bstring -> bstring res

val pp_decode_utf8_upstream : bstring -> bstring res

val pp_strip_line_directive : bstring list -> bstring list

val pp_strip_line_directive_upstream : bstring list -> bstring list

val last_byte : bstring -> Zarith_shim.z option

val ends_with_bslash : bstring -> bool

val ends_with_pair : Zarith_shim.z -> Zarith_shim.z -> bstring -> bool

val ends_with_line_splice : bstring -> bool

val pp_close_annot_comment : bstring -> bstring

val pp_close_annot_comment_upstream : bstring -> bstring

val ch_bel : Zarith_shim.z

val ch_bs : Zarith_shim.z

val ch_b0 : Zarith_shim.z

val ch_n0 : Zarith_shim.z

val ch_r : Zarith_shim.z

val ch_t : Zarith_shim.z

val ch_v : Zarith_shim.z

val max_hex_val : bool -> Zarith_shim.z

val parse_hex_digits_go : Zarith_shim.z -> bstring -> Zarith_shim.z option

val lex_acsl_hex_escape : bstring -> bool -> Zarith_shim.z list res

val lex_acsl_hex_chunks_upstream : bstring -> Zarith_shim.z list res

val lex_acsl_hex_escape_upstream : bstring -> bool -> Zarith_shim.z list res

val acsl_char_shift : bool -> Zarith_shim.z

val acsl_char_list_value_go :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val acsl_char_list_value : bool -> Zarith_shim.z list -> Zarith_shim.z

val parse_oct_digits_go : Zarith_shim.z -> bstring -> Zarith_shim.z option

val lex_acsl_oct_escape : bstring -> Zarith_shim.z res

val lex_acsl_oct_escape_upstream : bstring -> Zarith_shim.z res

val lex_acsl_hex_code : bstring -> Zarith_shim.z -> Zarith_shim.z res

val lex_acsl_oct_code : bstring -> Zarith_shim.z -> Zarith_shim.z res

val acsl_char_code_in_range : bool -> Zarith_shim.z -> bool

val acsl_wchar_trunc_value :
  bool -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val lex_acsl_simple_escape_opt : Zarith_shim.z -> Zarith_shim.z option

val lex_acsl_simple_escape : Zarith_shim.z -> Zarith_shim.z res

val lex_acsl_simple_escape_upstream : Zarith_shim.z -> Zarith_shim.z list res

val is_valid_unicode_scalar : Zarith_shim.z -> bool

val lex_acsl_ucn : Zarith_shim.z -> Zarith_shim.z res

val lex_acsl_ucn_upstream : Zarith_shim.z -> Zarith_shim.z res

val is_utf8_cont0 : Zarith_shim.z -> bool

val lex_utf8_step : bstring -> (bstring * bstring) res

val take_high_bytes : bstring -> bstring * bstring

val lex_utf8_greedy_upstream : bstring -> (bstring * bstring) res

val pop_lex_state : acsl_lex_state list -> acsl_lex_state list

val is_expr_continuation : acsl_tok -> bool

val can_merge_polarity_requires : bool -> acsl_tok list -> bool

val step_state_verified :
  acsl_lex_state list -> acsl_tok -> (acsl_lex_state list * acsl_tok) * bool

val lex_acsl_stream_go :
  acsl_lex_state list -> bool -> acsl_tok list -> acsl_lex_state
  list * acsl_tok list

val lex_acsl_stream_with_state :
  acsl_tok list -> acsl_lex_state list * acsl_tok list

val lex_acsl_stream : acsl_tok list -> acsl_tok list

val step_state_upstream :
  acsl_lex_state list -> acsl_tok -> acsl_lex_state list * acsl_tok

val lex_acsl_stream_upstream :
  acsl_lex_state list -> acsl_tok list -> acsl_lex_state list * acsl_tok list

type rel_sense =
| RSNone
| RSLt
| RSGt
| RSEq

val step_rel_sense : rel_sense -> acsl_rel -> rel_sense option

val desugar_rel_chain_go :
  acsl_expr -> acsl_expr -> rel_sense -> (acsl_rel * acsl_expr) list ->
  acsl_expr res

val desugar_rel_chain :
  acsl_expr -> (acsl_rel * acsl_expr) list -> acsl_expr res

val mk_unary_plus : acsl_expr -> acsl_expr

val mk_unary_plus_upstream : acsl_expr -> acsl_expr

type pstate = (acsl_expr * acsl_tok list) res

val match_mul_op : acsl_tok -> acsl_binop option

val match_add_op : acsl_tok -> acsl_binop option

val match_rel_op : acsl_tok -> acsl_rel option

val match_land_op : acsl_tok -> acsl_binop option

val match_lxor_op : acsl_tok -> acsl_binop option

val match_lor_op : acsl_tok -> acsl_binop option

val match_iff_op : acsl_tok -> acsl_binop option

val parse_primary : (acsl_tok list -> pstate) -> acsl_tok list -> pstate

val parse_unary :
  (acsl_expr -> acsl_expr) -> int -> (acsl_tok list -> pstate) -> acsl_tok
  list -> pstate

val parse_lassoc_loop :
  int -> (acsl_tok -> acsl_binop option) -> (acsl_tok list -> pstate) ->
  acsl_expr -> acsl_tok list -> pstate

val parse_rel_steps :
  int -> (acsl_tok list -> pstate) -> acsl_tok list -> ((acsl_rel * acsl_expr)
  list * acsl_tok list) res

val parse_imp : int -> (acsl_tok list -> pstate) -> acsl_tok list -> pstate

val parse_ternary :
  (acsl_tok list -> pstate) -> (acsl_tok list -> pstate) -> acsl_tok list ->
  pstate

val parse_top_f : (acsl_expr -> acsl_expr) -> int -> acsl_tok list -> pstate

val parse_acsl_expr_with :
  (acsl_expr -> acsl_expr) -> acsl_tok list -> acsl_expr res

val parse_acsl_expr : acsl_tok list -> acsl_expr res

val parse_acsl_unary_plus_upstream : acsl_tok list -> acsl_expr res

val c_int_kind_sizeof : c_int_kind -> Zarith_shim.z

val c_int_promote : c_int_kind -> c_int_kind

val c_int_rank : c_int_kind -> Zarith_shim.z

val c_usual_arith_conv : c_int_kind -> c_int_kind -> c_int_kind

val acsl_expr_type : (Zarith_shim.z -> c_int_kind) -> acsl_expr -> c_int_kind

val acsl_sizeof_expr :
  (Zarith_shim.z -> c_int_kind) -> acsl_expr -> Zarith_shim.z

val erase_unary_plus : acsl_expr -> acsl_expr

val acsl_sizeof_expr_upstream :
  (Zarith_shim.z -> c_int_kind) -> acsl_expr -> Zarith_shim.z

val z_to_bool : Zarith_shim.z -> bool

val bool_to_z : bool -> Zarith_shim.z

val eval_acsl_rel :
  acsl_rel -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val eval_acsl_unop : acsl_unop -> Zarith_shim.z -> Zarith_shim.z

val eval_acsl_binop :
  acsl_binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val eval_acsl_expr :
  (Zarith_shim.z -> Zarith_shim.z) -> acsl_expr -> Zarith_shim.z option

val z_inter : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val z_diff : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val has_loop_assigns_for : Zarith_shim.z -> loop_annot list -> bool

val has_loop_alloc_for : Zarith_shim.z -> loop_annot list -> bool

val mk_opt_loop_annot :
  Zarith_shim.z list -> loop_clause_kind -> loop_annot list

val merge_loop_annots_verified :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list option ->
  Zarith_shim.z list option -> loop_annot list -> (loop_annot
  list * Zarith_shim.z list) * Zarith_shim.z list

val concat_loop_assigns_alloc :
  Zarith_shim.z list -> Zarith_shim.z list option -> Zarith_shim.z list option
  -> loop_annot list -> loop_annot list

val merge_loop_annots_upstream :
  Zarith_shim.z list -> Zarith_shim.z list option -> Zarith_shim.z list option
  -> loop_annot list -> loop_annot list * Zarith_shim.z list

val concat_loop_assigns_alloc_upstream :
  Zarith_shim.z list -> Zarith_shim.z list option -> Zarith_shim.z list option
  -> loop_annot list -> loop_annot list

val is_non_ext_clause : spec_clause -> bool

val filter_non_ext_clauses : spec_clause list -> spec_clause list

val classify_acsl_annot : spec_clause list -> acsl_annot_kind

val classify_acsl_annot_upstream : spec_clause list -> acsl_annot_kind

val ch_3 : Zarith_shim.z

val escape_acsl_label : bstring -> bstring

val escape_acsl_label_upstream : bstring -> bstring

type tvar_env = Zarith_shim.z list list

val tvar_in_env : Zarith_shim.z -> tvar_env -> bool

val check_case_tvars : tvar_env -> Zarith_shim.z list -> bool

val check_all_cases_tvars : tvar_env -> Zarith_shim.z list list -> bool

val parse_inductive_cases_in_env :
  tvar_env -> Zarith_shim.z list -> Zarith_shim.z list list -> Zarith_shim.z
  list res * tvar_env

val parse_inductive_cases :
  Zarith_shim.z list -> Zarith_shim.z list list -> Zarith_shim.z list res

val parse_inductive_cases_upstream_in_env :
  tvar_env -> Zarith_shim.z list -> Zarith_shim.z list list -> Zarith_shim.z
  list res * tvar_env

val parse_inductive_cases_upstream :
  Zarith_shim.z list -> Zarith_shim.z list list -> Zarith_shim.z list res

val assoc_z_lookup :
  Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z

val assoc_ty_lookup :
  Zarith_shim.z -> (Zarith_shim.z * c_int_kind) list -> c_int_kind

val api_env_of_list :
  (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> Zarith_shim.z

val api_ty_of_list :
  (Zarith_shim.z * c_int_kind) list -> Zarith_shim.z -> c_int_kind

val api_lex_c_int : bstring -> c_int_lit res

val api_scan_comment_or_annot : bstring -> ((bool * bstring) * bstring) res

val api_scan_comment_or_annot_upstream :
  bstring -> ((bool * bstring) * bstring) res

val api_scan_linedir_filename : bstring -> (bstring * bstring) res

val api_scan_linedir_filename_upstream : bstring -> (bstring * bstring) res

val api_scan_ghost_else : bstring -> bool res

val api_scan_ghost_else_upstream : bstring -> bool res

val api_step_oneline_ghost : bool -> bool -> bool

val api_step_oneline_ghost_upstream : bool -> bool -> bool

val api_decode_utf8_codepoints : bstring -> Zarith_shim.z list res

val api_decode_utf8_bytes_upstream : bstring -> Zarith_shim.z list res

val api_decode_c_hex_escape :
  Zarith_shim.z -> bstring -> Zarith_shim.z -> Zarith_shim.z res

val api_decode_c_hex_escape_upstream :
  Zarith_shim.z -> bstring -> Zarith_shim.z -> Zarith_shim.z res

val api_lh_empty : lh_env

val api_lh_push : lh_env -> lh_env

val api_lh_pop : lh_env -> lh_env

val api_lh_add_type : Zarith_shim.z -> lh_env -> lh_env

val api_lh_add_ident : Zarith_shim.z -> lh_env -> lh_env

val api_lh_classify : lh_env -> Zarith_shim.z -> sym_class

val api_lh_enter_typedef : lh_env -> bool -> lh_env

val api_lh_exit_typedef : lh_env -> lh_env

val api_lh_is_typedef : lh_env -> bool

val api_lh_eval_for_scope : lh_env -> Zarith_shim.z -> lh_env

val api_lh_eval_ghost_proto : lh_env -> Zarith_shim.z list -> lh_env

val api_scan_line_ref : bstring -> bstring option

val api_lh_empty_upstream : lh_env_upstream

val api_lh_push_upstream : lh_env_upstream -> lh_env_upstream

val api_lh_pop_upstream : lh_env_upstream -> lh_env_upstream

val api_lh_add_type_upstream :
  Zarith_shim.z -> lh_env_upstream -> lh_env_upstream

val api_lh_add_ident_upstream :
  Zarith_shim.z -> lh_env_upstream -> lh_env_upstream

val api_lh_classify_upstream : lh_env_upstream -> Zarith_shim.z -> sym_class

val api_lh_typedef_nested_upstream : lh_env_upstream -> lh_env_upstream

val api_lh_ghost_proto_upstream :
  lh_env_upstream -> Zarith_shim.z list -> lh_env_upstream

val api_lh_for_init_upstream :
  lh_env_upstream -> Zarith_shim.z -> lh_env_upstream

val api_scan_line_ref_upstream : bstring -> bstring option

val api_parse_c_expr : c_tok list -> c_expr res

val api_eval_c_expr :
  (Zarith_shim.z -> Zarith_shim.z) -> c_expr -> Zarith_shim.z option

val api_parse_param_paren : lh_env -> c_type -> Zarith_shim.z -> c_param_decl

val api_parse_param_paren_upstream :
  lh_env -> c_type -> Zarith_shim.z -> c_param_decl

val api_attach_decl_spec :
  c_decl_kind -> Zarith_shim.z option -> Zarith_shim.z option res

val api_attach_decl_spec_upstream :
  c_decl_kind -> Zarith_shim.z option -> Zarith_shim.z option res

val api_attach_ghost_spec : Zarith_shim.z -> c_stmt_item list -> c_stmt_item

val api_attach_ghost_spec_upstream :
  Zarith_shim.z -> c_stmt_item list -> c_stmt_item

val api_attach_label_spec :
  Zarith_shim.z -> Zarith_shim.z -> c_stmt_item -> c_stmt_item

val api_attach_label_spec_upstream :
  Zarith_shim.z -> Zarith_shim.z -> c_stmt_item -> c_stmt_item

val api_stmts_inside_contract :
  Zarith_shim.z -> c_stmt_item -> c_stmt_item list

val api_jump_target_stmt : Zarith_shim.z -> c_stmt_item -> c_stmt_item option

val api_pp_scan_annotations : bstring -> (bool * bstring) list

val api_pp_emit_oneline : bstring -> bstring

val api_pp_emit_oneline_upstream : bstring -> bstring

val api_has_premature_close : bstring -> bool

val api_pp_encode_utf8 : bstring -> bstring

val api_pp_encode_utf8_upstream : bstring -> bstring

val api_pp_decode_utf8 : bstring -> bstring res

val api_pp_decode_utf8_upstream : bstring -> bstring res

val api_pp_strip_line_directive : bstring list -> bstring list

val api_pp_strip_line_directive_upstream : bstring list -> bstring list

val api_pp_close_annot_comment : bstring -> bstring

val api_pp_close_annot_comment_upstream : bstring -> bstring

val api_ends_with_line_splice : bstring -> bool

val api_lex_acsl_hex_escape : bstring -> bool -> Zarith_shim.z list res

val api_lex_acsl_hex_escape_upstream :
  bstring -> bool -> Zarith_shim.z list res

val api_acsl_char_list_value : bool -> Zarith_shim.z list -> Zarith_shim.z

val api_lex_acsl_oct_escape : bstring -> Zarith_shim.z res

val api_lex_acsl_oct_escape_upstream : bstring -> Zarith_shim.z res

val api_lex_acsl_hex_code : bstring -> Zarith_shim.z -> Zarith_shim.z res

val api_lex_acsl_oct_code : bstring -> Zarith_shim.z -> Zarith_shim.z res

val api_acsl_char_code_in_range : bool -> Zarith_shim.z -> bool

val api_acsl_wchar_trunc_value :
  bool -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val api_lex_acsl_simple_escape : Zarith_shim.z -> Zarith_shim.z res

val api_lex_acsl_simple_escape_upstream :
  Zarith_shim.z -> Zarith_shim.z list res

val api_lex_acsl_ucn : Zarith_shim.z -> Zarith_shim.z res

val api_lex_acsl_ucn_upstream : Zarith_shim.z -> Zarith_shim.z res

val api_lex_utf8_step : bstring -> (bstring * bstring) res

val api_lex_utf8_greedy_upstream : bstring -> (bstring * bstring) res

val api_lex_acsl_stream_with_state :
  acsl_tok list -> acsl_lex_state list * acsl_tok list

val api_lex_acsl_stream : acsl_tok list -> acsl_tok list

val api_lex_acsl_stream_upstream :
  acsl_lex_state list -> acsl_tok list -> acsl_lex_state list * acsl_tok list

val api_desugar_rel_chain :
  acsl_expr -> (acsl_rel * acsl_expr) list -> acsl_expr res

val api_parse_acsl_expr : acsl_tok list -> acsl_expr res

val api_parse_acsl_unary_plus_upstream : acsl_tok list -> acsl_expr res

val api_eval_acsl_expr :
  (Zarith_shim.z -> Zarith_shim.z) -> acsl_expr -> Zarith_shim.z option

val api_acsl_expr_type :
  (Zarith_shim.z -> c_int_kind) -> acsl_expr -> c_int_kind

val api_acsl_sizeof_expr :
  (Zarith_shim.z -> c_int_kind) -> acsl_expr -> Zarith_shim.z

val api_acsl_sizeof_expr_upstream :
  (Zarith_shim.z -> c_int_kind) -> acsl_expr -> Zarith_shim.z

val api_has_loop_assigns_for : Zarith_shim.z -> loop_annot list -> bool

val api_has_loop_alloc_for : Zarith_shim.z -> loop_annot list -> bool

val api_concat_loop_assigns_alloc :
  Zarith_shim.z list -> Zarith_shim.z list option -> Zarith_shim.z list option
  -> loop_annot list -> loop_annot list

val api_concat_loop_assigns_alloc_upstream :
  Zarith_shim.z list -> Zarith_shim.z list option -> Zarith_shim.z list option
  -> loop_annot list -> loop_annot list

val api_classify_acsl_annot : spec_clause list -> acsl_annot_kind

val api_classify_acsl_annot_upstream : spec_clause list -> acsl_annot_kind

val api_escape_acsl_label : bstring -> bstring

val api_escape_acsl_label_upstream : bstring -> bstring

val api_parse_inductive_cases :
  Zarith_shim.z list -> Zarith_shim.z list list -> Zarith_shim.z list res

val api_parse_inductive_cases_upstream :
  Zarith_shim.z list -> Zarith_shim.z list list -> Zarith_shim.z list res
