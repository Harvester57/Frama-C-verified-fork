
type __ = Obj.t

val negb : bool -> bool

val fst : __ -> __ -> ('a1 * 'a2) -> 'a1

val snd : __ -> __ -> ('a1 * 'a2) -> 'a2

val app : __ -> 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Pos :
 sig
  val add_carry : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val pred_double : Zarith_shim.z -> Zarith_shim.z

  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  val succ_double_mask : mask -> mask

  val double_mask : mask -> mask

  val double_pred_mask : Zarith_shim.z -> mask

  val sub_mask : Zarith_shim.z -> Zarith_shim.z -> mask

  val sub_mask_carry : Zarith_shim.z -> Zarith_shim.z -> mask

  val iter : __ -> ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val div2 : Zarith_shim.z -> Zarith_shim.z

  val div2_up : Zarith_shim.z -> Zarith_shim.z

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Coq_Pos :
 sig
  val eqb : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module N :
 sig
  val succ_double : Zarith_shim.z -> Zarith_shim.z

  val double : Zarith_shim.z -> Zarith_shim.z

  val sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val compare : Zarith_shim.z -> Zarith_shim.z -> int

  val leb : Zarith_shim.z -> Zarith_shim.z -> bool

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Z :
 sig
 end

val map : __ -> __ -> ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val flat_map : __ -> __ -> ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val forallb : __ -> ('a1 -> bool) -> 'a1 list -> bool

type bridge_error =
| MachdepMismatch of Zarith_shim.z
| TypeOrSignednessMismatch of Zarith_shim.z
| ImplicitCastMismatch of Zarith_shim.z
| VolatileMismatch of Zarith_shim.z
| BitfieldUnsupported of Zarith_shim.z
| EvalOrderSideEffectHazard of Zarith_shim.z
| FloatLiteralMismatch of Zarith_shim.z
| UnsupportedAsmOrGnuExt of Zarith_shim.z
| ControlFlowMismatch of Zarith_shim.z
| GlobalInitMismatch of Zarith_shim.z
| DuplicateStrongSymbol of Zarith_shim.z
| CrossTuInterfaceMismatch of Zarith_shim.z
| UnresolvedExtern of Zarith_shim.z
| CrossTuCompositeMismatch of Zarith_shim.z

type 'a validation_result =
| VOk of 'a
| VErr of bridge_error

val vbind :
  __ -> __ -> 'a1 validation_result -> ('a1 -> 'a2 validation_result) -> 'a2
  validation_result

val bridge_error_code : bridge_error -> Zarith_shim.z

val bridge_error_detail : bridge_error -> Zarith_shim.z

type bsignedness =
| BSigned
| BUnsigned

type bintsize =
| BI8
| BI16
| BI32
| BIBool

type bfloatsize =
| BF32
| BF64

type btype =
| BTvoid
| BTint of bintsize * bsignedness * bool
| BTlong of bsignedness * bool
| BTfloat of bfloatsize * bool
| BTpointer of btype * bool
| BTarray of btype * Zarith_shim.z * bool
| BTstruct of Zarith_shim.z * bool
| BTunion of Zarith_shim.z * bool
| BTfunction of btype list * btype

val bsignedness_eqb : bsignedness -> bsignedness -> bool

val bintsize_eqb : bintsize -> bintsize -> bool

val bfloatsize_eqb : bfloatsize -> bfloatsize -> bool

val btype_volatile : btype -> bool

val btype_strip_volatile : btype -> btype

val btype_eqb : btype -> btype -> bool

type cil_machdep =
| Mk_cil_machdep of Zarith_shim.z * bool * bool * Zarith_shim.z
   * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
   * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
   * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z

val md_ptr_size : cil_machdep -> Zarith_shim.z

val md_big_endian : cil_machdep -> bool

val md_char_signed : cil_machdep -> bool

val md_sizeof_short : cil_machdep -> Zarith_shim.z

val md_sizeof_int : cil_machdep -> Zarith_shim.z

val md_sizeof_long : cil_machdep -> Zarith_shim.z

val md_sizeof_longlong : cil_machdep -> Zarith_shim.z

val md_sizeof_float : cil_machdep -> Zarith_shim.z

val md_sizeof_double : cil_machdep -> Zarith_shim.z

val md_alignof_short : cil_machdep -> Zarith_shim.z

val md_alignof_int : cil_machdep -> Zarith_shim.z

val md_alignof_long : cil_machdep -> Zarith_shim.z

val md_alignof_longlong : cil_machdep -> Zarith_shim.z

val md_alignof_float : cil_machdep -> Zarith_shim.z

val md_alignof_double : cil_machdep -> Zarith_shim.z

val md_alignof_ptr : cil_machdep -> Zarith_shim.z

type compcert_target_cfg =
| Mk_compcert_target_cfg of bool * bool * bool * Zarith_shim.z * Zarith_shim.z

val cc_ptr64 : compcert_target_cfg -> bool

val cc_big_endian : compcert_target_cfg -> bool

val cc_char_signed : compcert_target_cfg -> bool

val cc_align_int64 : compcert_target_cfg -> Zarith_shim.z

val cc_align_float64 : compcert_target_cfg -> Zarith_shim.z

val cil_machdep_eqb : cil_machdep -> cil_machdep -> bool

val compcert_target_cfg_eqb :
  compcert_target_cfg -> compcert_target_cfg -> bool

type field_desc =
| Mk_field_desc of Zarith_shim.z * btype * Zarith_shim.z * bool

val fd_id : field_desc -> Zarith_shim.z

val fd_type : field_desc -> btype

val fd_offset : field_desc -> Zarith_shim.z

val fd_is_bitfield : field_desc -> bool

type comp_desc =
| Mk_comp_desc of Zarith_shim.z * bool * bool * Zarith_shim.z * Zarith_shim.z
   * field_desc list

val cd_id : comp_desc -> Zarith_shim.z

val cd_is_struct : comp_desc -> bool

val cd_packed : comp_desc -> bool

val cd_sizeof : comp_desc -> Zarith_shim.z

val cd_alignof : comp_desc -> Zarith_shim.z

val cd_fields : comp_desc -> field_desc list

type bunop =
| BNotbool
| BNotint
| BNeg
| BAbsfloat

type bbinop =
| BAdd
| BSub
| BMul
| BDiv
| BMod
| BAnd
| BOr
| BXor
| BShl
| BShr
| BEq
| BNe
| BLt
| BGt
| BLe
| BGe

val bunop_eqb : bunop -> bunop -> bool

val bbinop_eqb : bbinop -> bbinop -> bool

type cil_expr =
| CEConstInt of Zarith_shim.z * btype
| CEConstLong of Zarith_shim.z * btype
| CEConstFloat32 of Zarith_shim.z * btype
| CEConstFloat64 of Zarith_shim.z * btype
| CEVar of Zarith_shim.z * btype
| CETemp of Zarith_shim.z * btype
| CEDeref of cil_expr * btype
| CEAddrof of cil_expr * btype
| CEUnop of bunop * cil_expr * btype
| CEBinop of bbinop * cil_expr * cil_expr * btype
| CECast of cil_expr * btype
| CEField of cil_expr * Zarith_shim.z * btype
| CESizeof of btype * btype
| CEAlignof of btype * btype
| CECond of cil_expr * cil_expr * cil_expr * btype
| CEBitfield of cil_expr * Zarith_shim.z * btype
| CESideEffectHazard of Zarith_shim.z * btype

type cil_lval =
| CLVar of Zarith_shim.z * btype
| CLDeref of cil_expr * btype
| CLField of cil_lval * Zarith_shim.z * btype
| CLBitfield of cil_lval * Zarith_shim.z * btype

val cil_typeof : cil_expr -> btype

val cil_lval_typeof : cil_lval -> btype

val cil_lval_to_expr : cil_lval -> cil_expr

type cil_stmt =
| CSSkip
| CSAssign of cil_lval * cil_expr
| CSSetTemp of Zarith_shim.z * cil_expr
| CSCall of Zarith_shim.z option * cil_expr * cil_expr list
| CSVolatileLoad of Zarith_shim.z * cil_expr * btype
| CSVolatileStore of cil_expr * cil_expr * btype
| CSSeq of cil_stmt * cil_stmt
| CSIf of cil_expr * cil_stmt * cil_stmt
| CSLoop of cil_stmt * cil_stmt
| CSSwitch of cil_expr * (Zarith_shim.z option * cil_stmt) list
| CSBreak
| CSContinue
| CSReturn of cil_expr option
| CSAsm of Zarith_shim.z
| CSGoto of Zarith_shim.z
| CSGnuExt of Zarith_shim.z

type clight_expr =
| KEConstInt of Zarith_shim.z * btype
| KEConstLong of Zarith_shim.z * btype
| KEConstFloat32 of Zarith_shim.z * btype
| KEConstFloat64 of Zarith_shim.z * btype
| KEVar of Zarith_shim.z * btype
| KETemp of Zarith_shim.z * btype
| KEDeref of clight_expr * btype
| KEAddrof of clight_expr * btype
| KEUnop of bunop * clight_expr * btype
| KEBinop of bbinop * clight_expr * clight_expr * btype
| KECast of clight_expr * btype
| KEField of clight_expr * Zarith_shim.z * btype
| KESizeof of btype * btype
| KEAlignof of btype * btype

val clight_typeof : clight_expr -> btype

type clight_stmt =
| KSSkip
| KSAssign of clight_expr * clight_expr
| KSSet of Zarith_shim.z * clight_expr
| KSCall of Zarith_shim.z option * clight_expr * clight_expr list
| KSVolatileLoad of Zarith_shim.z * clight_expr * btype
| KSVolatileStore of clight_expr * clight_expr * btype
| KSSeq of clight_stmt * clight_stmt
| KSIf of clight_expr * clight_stmt * clight_stmt
| KSLoop of clight_stmt * clight_stmt
| KSSwitch of clight_expr * (Zarith_shim.z option * clight_stmt) list
| KSBreak
| KSContinue
| KSReturn of clight_expr option
| KSAsm of Zarith_shim.z
| KSGoto of Zarith_shim.z

type init_datum =
| IDInt8 of Zarith_shim.z
| IDInt16 of Zarith_shim.z
| IDInt32 of Zarith_shim.z
| IDInt64 of Zarith_shim.z
| IDFloat32 of Zarith_shim.z
| IDFloat64 of Zarith_shim.z
| IDSpace of Zarith_shim.z
| IDAddrof of Zarith_shim.z * Zarith_shim.z

val init_datum_eqb : init_datum -> init_datum -> bool

val init_list_eqb : init_datum list -> init_datum list -> bool

type global_var_desc =
| Mk_global_var_desc of Zarith_shim.z * btype * bool * bool * init_datum list

val gv_id : global_var_desc -> Zarith_shim.z

val gv_type : global_var_desc -> btype

val gv_readonly : global_var_desc -> bool

val gv_volatile : global_var_desc -> bool

val gv_init : global_var_desc -> init_datum list

type cil_function =
| Mk_cil_function of Zarith_shim.z * btype * (Zarith_shim.z * btype) list
   * (Zarith_shim.z * btype) list * cil_stmt

val cf_id : cil_function -> Zarith_shim.z

val cf_return : cil_function -> btype

val cf_params : cil_function -> (Zarith_shim.z * btype) list

val cf_vars : cil_function -> (Zarith_shim.z * btype) list

val cf_body : cil_function -> cil_stmt

type clight_function =
| Mk_clight_function of Zarith_shim.z * btype * (Zarith_shim.z * btype) list
   * (Zarith_shim.z * btype) list * (Zarith_shim.z * btype) list * clight_stmt

val kf_id : clight_function -> Zarith_shim.z

val kf_return : clight_function -> btype

val kf_params : clight_function -> (Zarith_shim.z * btype) list

val kf_vars : clight_function -> (Zarith_shim.z * btype) list

val kf_body : clight_function -> clight_stmt

type cil_program =
| Mk_cil_program of cil_machdep * comp_desc list * global_var_desc list
   * cil_function list * Zarith_shim.z

val cp_machdep : cil_program -> cil_machdep

val cp_composites : cil_program -> comp_desc list

val cp_globals : cil_program -> global_var_desc list

val cp_functions : cil_program -> cil_function list

val cp_main : cil_program -> Zarith_shim.z

type clight_program =
| Mk_clight_program of compcert_target_cfg * comp_desc list
   * global_var_desc list * clight_function list * Zarith_shim.z

val kp_target : clight_program -> compcert_target_cfg

val kp_composites : clight_program -> comp_desc list

val kp_globals : clight_program -> global_var_desc list

val kp_functions : clight_program -> clight_function list

val kp_main : clight_program -> Zarith_shim.z

val ptr64 : bool

val big_endian : bool

val align_int64 : Zarith_shim.z

val align_float64 : Zarith_shim.z

type ident = Zarith_shim.z

val pos_of_z : Zarith_shim.z -> Zarith_shim.z

val x86_64_linux_compcert_cfg : compcert_target_cfg

val x86_64_linux_cil_machdep : cil_machdep

val aarch64_linux_compcert_cfg : compcert_target_cfg

val aarch64_linux_cil_machdep : cil_machdep

val riscv64_linux_compcert_cfg : compcert_target_cfg

val riscv64_linux_cil_machdep : cil_machdep

val expected_ptr_size : compcert_target_cfg -> Zarith_shim.z

val check_machdep :
  cil_machdep -> compcert_target_cfg -> unit validation_result

val lookup_comp : comp_desc list -> Zarith_shim.z -> comp_desc option

val cil_sizeof_type : cil_machdep -> comp_desc list -> btype -> Zarith_shim.z

val cil_alignof_type : cil_machdep -> comp_desc list -> btype -> Zarith_shim.z

val check_fields_pair :
  field_desc list -> field_desc list -> unit validation_result

val check_composite_pair : comp_desc -> comp_desc -> unit validation_result

val has_comp_id : Zarith_shim.z -> comp_desc list -> bool

val no_dup_comp_ids : comp_desc list -> bool

val check_composite_env_list_pair :
  comp_desc list -> comp_desc list -> unit validation_result

val check_composite_env_list :
  comp_desc list -> comp_desc list -> unit validation_result

val sc_expr_reads_id : ident -> clight_expr -> bool

val sc_expr_list_reads_id : ident -> clight_expr list -> bool

val sc_stmt_reads_id : ident -> clight_stmt -> bool

val is_bool_btype : btype -> bool

val is_i32s_btype : btype -> bool

val rewrite_sc_pair_bool :
  clight_stmt -> clight_stmt -> (ident * clight_stmt) option

val subst_set_to_assign :
  Zarith_shim.z -> Zarith_shim.z -> btype -> clight_stmt -> clight_stmt option

val rewrite_assign_if :
  clight_stmt -> clight_stmt -> (ident * clight_stmt) option

val rewrite_sc_pair :
  clight_stmt -> clight_stmt -> (ident * clight_stmt) option

val ids_disjoint_stmt : ident list -> clight_stmt -> bool

val ids_disjoint_expr : ident list -> clight_expr -> bool

val norm_sc_aux : clight_stmt -> clight_stmt * ident list

val norm_sc_pass : clight_stmt -> clight_stmt

val norm_flip_neg_if_clight : clight_stmt -> clight_stmt

val norm_shortcircuit_clight : clight_stmt -> clight_stmt

val is_nonvol_scalar_btype : btype -> bool

val rewrite_postinc_pair : clight_stmt -> clight_stmt -> clight_stmt option

val norm_postinc_clight : clight_stmt -> clight_stmt

val cil_seq_append : cil_stmt -> cil_stmt -> cil_stmt

val norm_reassoc_cil : cil_stmt -> cil_stmt

val clight_seq_append : clight_stmt -> clight_stmt -> clight_stmt

val norm_reassoc_clight : clight_stmt -> clight_stmt

val drop_trailing_void_ret : cil_stmt -> cil_stmt

val norm_strip_trailing_void_return : btype -> cil_stmt -> cil_stmt

val retres_id_match : Zarith_shim.z option -> Zarith_shim.z -> bool

val norm_inline_retres_cil : Zarith_shim.z option -> cil_stmt -> cil_stmt

val is_i32s_nonvol : btype -> bool

val norm_flip_neg_break_clight : clight_stmt -> clight_stmt

val stmt_has_continue : clight_stmt -> bool

val norm_loops_clight : clight_stmt -> clight_stmt

val norm_cil_body : btype -> cil_stmt -> cil_stmt

val norm_clight_body : clight_stmt -> clight_stmt

type temp_map = (Zarith_shim.z * Zarith_shim.z) list

val tm_eqb : temp_map -> temp_map -> bool

val tm_lookup_cil : temp_map -> Zarith_shim.z -> Zarith_shim.z option

val tm_lookup_clight : temp_map -> Zarith_shim.z -> Zarith_shim.z option

val tm_match : temp_map -> Zarith_shim.z -> Zarith_shim.z -> bool

val tm_clight_free : temp_map -> Zarith_shim.z -> bool

val tm_bind :
  temp_map -> Zarith_shim.z -> Zarith_shim.z -> temp_map validation_result

val expr_has_clight_temp : Zarith_shim.z -> clight_expr -> bool

val inline_clight_temp :
  Zarith_shim.z -> clight_expr -> clight_expr -> clight_expr

val validate_type : btype -> btype -> unit validation_result

val validate_cast_type : btype -> btype -> unit validation_result

val validate_expr :
  temp_map -> cil_expr -> clight_expr -> unit validation_result

val validate_expr_list :
  temp_map -> cil_expr list -> clight_expr list -> unit validation_result

val validate_lval :
  temp_map -> cil_lval -> clight_expr -> unit validation_result

val validate_stmt_core :
  temp_map -> cil_stmt -> clight_stmt -> temp_map validation_result

val validate_stmt :
  temp_map -> cil_stmt -> clight_stmt -> temp_map validation_result

val validate_var_list :
  (Zarith_shim.z * btype) list -> (Zarith_shim.z * btype) list -> unit
  validation_result

val validate_global :
  global_var_desc -> global_var_desc -> unit validation_result

val validate_globals :
  global_var_desc list -> global_var_desc list -> unit validation_result

val validate_function :
  cil_function -> clight_function -> unit validation_result

val validate_functions :
  cil_function list -> clight_function list -> unit validation_result

val validate_program : cil_program -> clight_program -> unit validation_result

type sym_sig =
| Mk_sym_sig of Zarith_shim.z * bool * btype * bool * bool

val ss_id : sym_sig -> Zarith_shim.z

val ss_is_func : sym_sig -> bool

val ss_type : sym_sig -> btype

val ss_readonly : sym_sig -> bool

val ss_volatile : sym_sig -> bool

val sym_sig_eqb : sym_sig -> sym_sig -> bool

type tu_unit =
| Mk_tu_unit of Zarith_shim.z * cil_program * clight_program * sym_sig list
   * sym_sig list

val tu_cil : tu_unit -> cil_program

val tu_clight : tu_unit -> clight_program

val tu_exports : tu_unit -> sym_sig list

val tu_imports : tu_unit -> sym_sig list

val lookup_sym : sym_sig list -> Zarith_shim.z -> sym_sig option

type id_binding =
| Mk_id_binding of Zarith_shim.z list * Zarith_shim.z

val ib_name : id_binding -> Zarith_shim.z list

val ib_id : id_binding -> Zarith_shim.z

val name_eqb : Zarith_shim.z list -> Zarith_shim.z list -> bool

val lookup_id_by_name :
  id_binding list -> Zarith_shim.z list -> Zarith_shim.z option

val lookup_name_by_id :
  id_binding list -> Zarith_shim.z -> Zarith_shim.z list option

val check_id_bijection :
  (Zarith_shim.z -> bridge_error) -> id_binding list -> unit validation_result

val check_tu_id_agreement :
  (Zarith_shim.z -> bridge_error) -> id_binding list -> id_binding list ->
  unit validation_result

val check_tu_id_tables :
  (Zarith_shim.z -> bridge_error) -> id_binding list -> id_binding list list
  -> tu_unit list -> unit validation_result

val check_id_in_table :
  (Zarith_shim.z -> bridge_error) -> id_binding list -> Zarith_shim.z -> unit
  validation_result

val check_ids_in_table :
  (Zarith_shim.z -> bridge_error) -> id_binding list -> Zarith_shim.z list ->
  unit validation_result

val check_tu_unit_ids_covered :
  id_binding list -> id_binding list -> tu_unit -> unit validation_result

val check_tu_ids_covered :
  id_binding list -> id_binding list -> tu_unit list -> unit validation_result

type extern_effect_class =
| ExtIoPure
| ExtPure
| ExtReadOnlyMem
| ExtBoundedWriteDst

type extern_spec_entry =
| Mk_extern_spec of Zarith_shim.z list * sym_sig * extern_effect_class * bool

val es_name : extern_spec_entry -> Zarith_shim.z list

val es_sig : extern_spec_entry -> sym_sig

val es_audited : extern_spec_entry -> bool

val extern_pointee_type_ok : btype -> bool

val extern_arg_type_ok : btype -> bool

val extern_ret_type_ok : btype -> bool

val extern_fn_type_ok : btype -> bool

val lookup_extern_spec :
  extern_spec_entry list -> Zarith_shim.z -> extern_spec_entry option

val check_extern_spec_entry :
  id_binding list -> extern_spec_entry -> unit validation_result

val check_extern_spec_entries :
  id_binding list -> extern_spec_entry list -> unit validation_result

val validate_extern_spec_table :
  id_binding list -> extern_spec_entry list -> sym_sig list validation_result

val lookup_cil_func :
  cil_function list -> Zarith_shim.z -> cil_function option

val lookup_cil_global :
  global_var_desc list -> Zarith_shim.z -> global_var_desc option

val check_export_matches_tu : cil_program -> sym_sig -> unit validation_result

val check_exports_match_tu :
  cil_program -> sym_sig list -> unit validation_result

val check_no_dup_exports : sym_sig list -> unit validation_result

val check_composites_pair_compat :
  comp_desc list -> comp_desc list -> unit validation_result

val check_composites_against_rest :
  comp_desc list -> tu_unit list -> unit validation_result

val check_all_composites_compat : tu_unit list -> unit validation_result

val check_all_tus_valid :
  cil_machdep -> compcert_target_cfg -> Zarith_shim.z -> tu_unit list -> unit
  validation_result

val check_import_resolved :
  sym_sig list -> sym_sig list -> sym_sig -> unit validation_result

val check_imports_list :
  sym_sig list -> sym_sig list -> sym_sig list -> unit validation_result

val check_all_imports_resolved :
  sym_sig list -> sym_sig list -> tu_unit list -> unit validation_result

val validate_multi_tu : sym_sig list -> tu_unit list -> unit validation_result

val validate_multi_tu_checked :
  id_binding list -> id_binding list -> id_binding list list -> id_binding
  list list -> extern_spec_entry list -> tu_unit list -> unit
  validation_result

val i8_min : Zarith_shim.z

val i8_max : Zarith_shim.z

val u8_max : Zarith_shim.z

val i16_min : Zarith_shim.z

val i16_max : Zarith_shim.z

val u16_max : Zarith_shim.z

val i32_min : Zarith_shim.z

val i32_max : Zarith_shim.z

val u32_max : Zarith_shim.z

val i64_min : Zarith_shim.z

val i64_max : Zarith_shim.z

val u64_max : Zarith_shim.z

val btype_elem_size : btype -> Zarith_shim.z

val btype_elem_align : btype -> Zarith_shim.z

val int_bounds_of_btype :
  btype -> (((bool * bool) * Zarith_shim.z) * Zarith_shim.z) option

type abs_val =
| AVBot
| AVInt of Zarith_shim.z * Zarith_shim.z
| AVUInt of Zarith_shim.z * Zarith_shim.z
| AVI64 of Zarith_shim.z * Zarith_shim.z
| AVU64 of Zarith_shim.z * Zarith_shim.z
| AVPtr of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| AVPtrBound of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| AVFloat64
| AVTop

type abs_env = (Zarith_shim.z * abs_val) list

val ae_get : abs_env -> Zarith_shim.z -> abs_val

val ae_set : abs_env -> Zarith_shim.z -> abs_val -> abs_env

val av_le : abs_val -> abs_val -> bool

val ae_le : abs_env -> abs_env -> bool

val av_is_i32_safe : abs_val -> bool

val av_is_u32_safe : abs_val -> bool

val av_is_i64_safe : abs_val -> bool

val av_is_u64_safe : abs_val -> bool

val abs_eval_binop_itv :
  bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> abs_val

val abs_eval_binop_u32 :
  bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> abs_val

val abs_eval_binop_i64 :
  bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> abs_val

val abs_eval_binop_u64 :
  bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> abs_val

val abs_eval_ptr_arith :
  bbinop -> Zarith_shim.z -> abs_val -> abs_val -> abs_val

val is_cmp_binop : bbinop -> bool

val is_shift_binop : bbinop -> bool

val is_int_btype : btype -> bool

val shift_lhs_btype : btype -> btype option

val binarith_btype : btype -> btype -> btype option

val av_shift_amt : abs_val -> (Zarith_shim.z * Zarith_shim.z) option

val abs_eval_shift : bbinop -> abs_val -> abs_val -> abs_val

val abs_eval_binop : bbinop -> abs_val -> abs_val -> abs_val

val abs_eval_cast : btype -> btype -> abs_val -> abs_val

val abs_eval_int_binop :
  bbinop -> btype -> btype -> btype -> abs_val -> abs_val -> abs_val

val abs_eval_expr : abs_env -> clight_expr -> abs_val

val abs_binop_ub_free_i32s :
  bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> bool

val abs_binop_ub_free_u32 :
  bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> bool

val abs_binop_ub_free_i64s :
  bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> bool

val abs_binop_ub_free_u64 :
  bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> bool

val abs_shift_ub_free : bbinop -> abs_val -> abs_val -> bool

val abs_binop_ub_free : bbinop -> abs_val -> abs_val -> bool

val abs_ptr_arith_ub_free :
  bbinop -> Zarith_shim.z -> abs_val -> abs_val -> bool

val abs_ptr_deref_safe : abs_val -> Zarith_shim.z -> bool

val abs_cast_ub_free : btype -> btype -> abs_val -> bool

val abs_int_binop_ub_free :
  bbinop -> btype -> btype -> btype -> abs_val -> abs_val -> bool

val abs_expr_ub_free : abs_env -> clight_expr -> bool

val refine_lt_true : abs_val -> Zarith_shim.z -> abs_val

val refine_lt_false : abs_val -> Zarith_shim.z -> abs_val

val negate_cmp_op : bbinop -> bbinop

val flip_cmp_op : bbinop -> bbinop

val refine_itv_cmp :
  bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> (Zarith_shim.z * Zarith_shim.z) option

val refine_av_cmp : bbinop -> abs_val -> abs_val -> abs_val

val refine_env_cmp :
  abs_env -> bbinop -> clight_expr -> clight_expr -> abs_env

type mem_slot_inv =
| Mk_mem_slot of Zarith_shim.z * Zarith_shim.z * btype * abs_val

val ms_base : mem_slot_inv -> Zarith_shim.z

val ms_off : mem_slot_inv -> Zarith_shim.z

val ms_ty : mem_slot_inv -> btype

val ms_av : mem_slot_inv -> abs_val

type callee_summary =
| Mk_callee_summary of Zarith_shim.z * abs_val list * abs_val option * bool

val cs_id : callee_summary -> Zarith_shim.z

val cs_arg_reqs : callee_summary -> abs_val list

val cs_ret_av : callee_summary -> abs_val option

val cs_preserves_slots : callee_summary -> bool

val is_supported_mem_btype : btype -> bool

val av_of_loaded_btype : btype -> abs_val

val abs_ptr_aligned_ok : abs_val -> Zarith_shim.z -> Zarith_shim.z -> bool

val ptr_expr_is_aligned : abs_env -> clight_expr -> Zarith_shim.z -> bool

val abs_ptr_expr_aligned_ok :
  abs_env -> clight_expr -> Zarith_shim.z -> Zarith_shim.z -> bool

val lookup_mem_slot :
  mem_slot_inv list -> Zarith_shim.z -> Zarith_shim.z -> btype -> abs_val
  option

val abs_load_result_av : mem_slot_inv list -> abs_val -> btype -> abs_val

val slot_preserved_by_store :
  abs_val -> abs_val -> btype -> mem_slot_inv -> bool

val slots_preserved_by_store :
  mem_slot_inv list -> abs_val -> abs_val -> btype -> bool

val lookup_callee_summary :
  callee_summary list -> Zarith_shim.z -> callee_summary option

type cfg_instr =
| CISkip of Zarith_shim.z
| CISet of Zarith_shim.z * clight_expr * Zarith_shim.z
| CIBranchLt of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| CIBranchCmp of bbinop * clight_expr * clight_expr * Zarith_shim.z
   * Zarith_shim.z
| CIBranchBool of clight_expr * Zarith_shim.z * Zarith_shim.z
| CISwitch of clight_expr * (Zarith_shim.z * Zarith_shim.z) list
   * Zarith_shim.z
| CIBoundsCheck of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| CILoad of Zarith_shim.z * clight_expr * btype * Zarith_shim.z
| CIStore of clight_expr * clight_expr * btype * Zarith_shim.z
| CIAlloc of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
   * Zarith_shim.z
| CIExternPure of clight_expr list * Zarith_shim.z
| CICall of Zarith_shim.z option * Zarith_shim.z * clight_expr list
   * Zarith_shim.z
| CIReturn of clight_expr
| CIReturnVoid

type cfg_node =
| Mk_cfg_node of Zarith_shim.z * cfg_instr

val cn_pc : cfg_node -> Zarith_shim.z

val cn_instr : cfg_node -> cfg_instr

type cfg_func =
| Mk_cfg_func of Zarith_shim.z * abs_env * cfg_node list

val cg_entry : cfg_func -> Zarith_shim.z

val cg_entry_env : cfg_func -> abs_env

val cg_nodes : cfg_func -> cfg_node list

type inv_map = (Zarith_shim.z * abs_env) list

val inv_lookup : inv_map -> Zarith_shim.z -> abs_env option

val check_edge : inv_map -> abs_env -> Zarith_shim.z -> unit validation_result

val check_call_args : abs_env -> clight_expr list -> abs_val list -> bool

val refine_switch_case : abs_env -> clight_expr -> Zarith_shim.z -> abs_env

val refine_switch_default :
  abs_env -> clight_expr -> (Zarith_shim.z * Zarith_shim.z) list -> abs_env

val check_switch_cases :
  inv_map -> abs_env -> clight_expr -> (Zarith_shim.z * Zarith_shim.z) list ->
  unit validation_result

val check_cfg_node_ext :
  mem_slot_inv list -> callee_summary list -> inv_map -> cfg_node -> unit
  validation_result

val check_cfg_nodes_ext :
  mem_slot_inv list -> callee_summary list -> inv_map -> cfg_node list -> unit
  validation_result

val check_cfg_fixpoint_ext :
  cfg_func -> mem_slot_inv list -> callee_summary list -> inv_map -> unit
  validation_result

val check_cfg_fixpoint : cfg_func -> inv_map -> unit validation_result

type cfg_module_entry =
| Mk_cfg_mod_entry of Zarith_shim.z * Zarith_shim.z list * cfg_func
   * mem_slot_inv list * inv_map * callee_summary

val cme_id : cfg_module_entry -> Zarith_shim.z

val cme_params : cfg_module_entry -> Zarith_shim.z list

val cme_func : cfg_module_entry -> cfg_func

val cme_slots : cfg_module_entry -> mem_slot_inv list

val cme_inv : cfg_module_entry -> inv_map

val cme_summary : cfg_module_entry -> callee_summary

val check_param_reqs : abs_env -> Zarith_shim.z list -> abs_val list -> bool

val check_return_summary : inv_map -> abs_val option -> cfg_node list -> bool

val cfg_is_slot_preserving : callee_summary list -> cfg_node list -> bool

val check_cfg_module_aux :
  callee_summary list -> cfg_module_entry list -> unit validation_result

val check_cfg_module : cfg_module_entry list -> unit validation_result

type flow_slot =
| Mk_flow_slot of Zarith_shim.z * Zarith_shim.z * btype * abs_val
   * Zarith_shim.z option

val fs_base : flow_slot -> Zarith_shim.z

val fs_off : flow_slot -> Zarith_shim.z

val fs_ty : flow_slot -> btype

val fs_av : flow_slot -> abs_val

val fs_alias : flow_slot -> Zarith_shim.z option

type flow_state = abs_env * flow_slot list

type flow_inv_map = (Zarith_shim.z * flow_state) list

val flow_inv_lookup : flow_inv_map -> Zarith_shim.z -> flow_state option

val lookup_flow_slot :
  flow_slot list -> Zarith_shim.z -> Zarith_shim.z -> btype -> flow_slot
  option

val flow_alias_le : Zarith_shim.z option -> Zarith_shim.z option -> bool

val flow_slots_le : flow_slot list -> flow_slot list -> bool

val check_flow_edge :
  flow_inv_map -> abs_env -> flow_slot list -> Zarith_shim.z -> unit
  validation_result

val clear_slot_alias : Zarith_shim.z -> flow_slot -> flow_slot

val clear_flow_alias : Zarith_shim.z -> flow_slot list -> flow_slot list

val set_slot_load_alias :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> btype -> flow_slot ->
  flow_slot

val record_flow_load_alias :
  Zarith_shim.z -> abs_val -> btype -> flow_slot list -> flow_slot list

val flow_load_result_av : flow_slot list -> abs_val -> btype -> abs_val

val refine_flow_slot_from_env : abs_env -> flow_slot -> flow_slot

val refine_flow_slots_from_env : abs_env -> flow_slot list -> flow_slot list

val update_flow_slot_by_store :
  abs_val -> abs_val -> btype -> flow_slot -> flow_slot option

val update_flow_slots_by_store :
  flow_slot list -> abs_val -> abs_val -> btype -> flow_slot list

val check_flow_switch_cases :
  flow_inv_map -> abs_env -> flow_slot list -> clight_expr ->
  (Zarith_shim.z * Zarith_shim.z) list -> unit validation_result

val check_cfg_node_flow :
  callee_summary list -> flow_inv_map -> cfg_node -> unit validation_result

val check_cfg_nodes_flow :
  callee_summary list -> flow_inv_map -> cfg_node list -> unit
  validation_result

val flow_slots_supported : flow_slot list -> bool

val flow_inv_slots_supported : flow_inv_map -> bool

val check_cfg_fixpoint_flow :
  cfg_func -> flow_slot list -> callee_summary list -> flow_inv_map -> unit
  validation_result

type cfg_flow_module_entry =
| Mk_cfg_flow_mod_entry of Zarith_shim.z * Zarith_shim.z list * cfg_func
   * flow_slot list * flow_inv_map * callee_summary

val cfme_id : cfg_flow_module_entry -> Zarith_shim.z

val cfme_params : cfg_flow_module_entry -> Zarith_shim.z list

val cfme_func : cfg_flow_module_entry -> cfg_func

val cfme_init_slots : cfg_flow_module_entry -> flow_slot list

val cfme_inv : cfg_flow_module_entry -> flow_inv_map

val cfme_summary : cfg_flow_module_entry -> callee_summary

val check_flow_return_summary :
  flow_inv_map -> abs_val option -> cfg_node list -> bool

val check_cfg_module_flow_aux :
  callee_summary list -> cfg_flow_module_entry list -> unit validation_result

val check_cfg_module_flow :
  cfg_flow_module_entry list -> unit validation_result

val api_x86_64_cil_machdep : cil_machdep

val api_x86_64_compcert_cfg : compcert_target_cfg

val api_aarch64_cil_machdep : cil_machdep

val api_aarch64_compcert_cfg : compcert_target_cfg

val api_riscv64_cil_machdep : cil_machdep

val api_riscv64_compcert_cfg : compcert_target_cfg

val api_error_code : bridge_error -> Zarith_shim.z

val api_error_detail : bridge_error -> Zarith_shim.z

val api_check_machdep :
  cil_machdep -> compcert_target_cfg -> unit validation_result

val api_check_composite_env :
  comp_desc list -> comp_desc list -> unit validation_result

val api_cil_sizeof : cil_machdep -> comp_desc list -> btype -> Zarith_shim.z

val api_cil_alignof : cil_machdep -> comp_desc list -> btype -> Zarith_shim.z

val api_validate_type : btype -> btype -> unit validation_result

val api_validate_lval :
  temp_map -> cil_lval -> clight_expr -> unit validation_result

val api_validate_expr :
  temp_map -> cil_expr -> clight_expr -> unit validation_result

val api_validate_stmt :
  temp_map -> cil_stmt -> clight_stmt -> temp_map validation_result

val api_validate_global :
  global_var_desc -> global_var_desc -> unit validation_result

val api_validate_function :
  cil_function -> clight_function -> unit validation_result

val api_validate_program :
  cil_program -> clight_program -> unit validation_result

val api_validate_multi_tu :
  sym_sig list -> tu_unit list -> unit validation_result

val api_check_id_bijection :
  (Zarith_shim.z -> bridge_error) -> id_binding list -> unit validation_result

val api_check_tu_id_agreement :
  (Zarith_shim.z -> bridge_error) -> id_binding list -> id_binding list ->
  unit validation_result

val api_check_tu_ids_covered :
  id_binding list -> id_binding list -> tu_unit list -> unit validation_result

val api_validate_extern_spec_table :
  id_binding list -> extern_spec_entry list -> sym_sig list validation_result

val api_validate_multi_tu_checked :
  id_binding list -> id_binding list -> id_binding list list -> id_binding
  list list -> extern_spec_entry list -> tu_unit list -> unit
  validation_result

val api_norm_cil_body : btype -> cil_stmt -> cil_stmt

val api_norm_clight_body : clight_stmt -> clight_stmt

val api_abs_eval_expr : abs_env -> clight_expr -> abs_val

val api_abs_expr_ub_free : abs_env -> clight_expr -> bool

val api_check_cfg_fixpoint : cfg_func -> inv_map -> unit validation_result

val api_check_cfg_fixpoint_ext :
  cfg_func -> mem_slot_inv list -> callee_summary list -> inv_map -> unit
  validation_result

val api_check_cfg_module : cfg_module_entry list -> unit validation_result

val api_check_cfg_fixpoint_flow :
  cfg_func -> flow_slot list -> callee_summary list -> flow_inv_map -> unit
  validation_result

val api_check_cfg_module_flow :
  cfg_flow_module_entry list -> unit validation_result
