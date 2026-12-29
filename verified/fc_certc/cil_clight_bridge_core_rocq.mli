
type __ = Obj.t

val implb : bool -> bool -> bool

val negb : bool -> bool

val fst : __ -> __ -> ('a1 * 'a2) -> 'a1

val snd : __ -> __ -> ('a1 * 'a2) -> 'a2

val length : __ -> 'a1 list -> int

val app : __ -> 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Nat :
 sig
  val add : int -> int -> int

  val sub : int -> int -> int

  val eqb : int -> int -> bool

  val leb : int -> int -> bool

  val ltb : int -> int -> bool
 end

module Pos :
 sig
  val add_carry : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val pred_double : Zarith_shim.z -> Zarith_shim.z

  val pred_N : Zarith_shim.z -> Zarith_shim.z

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

  val coq_Nsucc_double : Zarith_shim.z -> Zarith_shim.z

  val coq_Ndouble : Zarith_shim.z -> Zarith_shim.z

  val coq_lor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val coq_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val ldiff : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val coq_lxor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val of_succ_nat : int -> Zarith_shim.z
 end

module Coq_Pos :
 sig
  val succ : Zarith_shim.z -> Zarith_shim.z

  val pred_double : Zarith_shim.z -> Zarith_shim.z

  type mask = Pos.mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  val succ_double_mask : mask -> mask

  val double_mask : mask -> mask

  val double_pred_mask : Zarith_shim.z -> mask

  val sub_mask : Zarith_shim.z -> Zarith_shim.z -> mask

  val sub_mask_carry : Zarith_shim.z -> Zarith_shim.z -> mask

  val sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val compare : Zarith_shim.z -> Zarith_shim.z -> int

  val eqb : Zarith_shim.z -> Zarith_shim.z -> bool

  val size_nat : Zarith_shim.z -> int

  val size : Zarith_shim.z -> Zarith_shim.z

  val gcdn : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val gcd : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
 end

module N :
 sig
  val succ_double : Zarith_shim.z -> Zarith_shim.z

  val double : Zarith_shim.z -> Zarith_shim.z

  val succ_pos : Zarith_shim.z -> Zarith_shim.z

  val sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val compare : Zarith_shim.z -> Zarith_shim.z -> int

  val leb : Zarith_shim.z -> Zarith_shim.z -> bool

  val pos_div_eucl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val coq_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val ldiff : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val coq_lxor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
 end

module Z :
 sig
  val of_nat : int -> Zarith_shim.z

  val pos_div_eucl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : __ -> __ -> ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val flat_map : __ -> __ -> ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val existsb : __ -> ('a1 -> bool) -> 'a1 list -> bool

val forallb : __ -> ('a1 -> bool) -> 'a1 list -> bool

val filter : __ -> ('a1 -> bool) -> 'a1 list -> 'a1 list

val find : __ -> ('a1 -> bool) -> 'a1 list -> 'a1 option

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

val vbind : __ -> __ -> 'a1 validation_result -> ('a1 -> 'a2 validation_result) -> 'a2 validation_result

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

val btype_list_eqb : btype list -> btype list -> bool

type cil_machdep =
| Mk_cil_machdep of Zarith_shim.z * bool * bool * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z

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

val compcert_target_cfg_eqb : compcert_target_cfg -> compcert_target_cfg -> bool

type field_desc =
| Mk_field_desc of Zarith_shim.z * btype * Zarith_shim.z * bool

val fd_id : field_desc -> Zarith_shim.z

val fd_type : field_desc -> btype

val fd_offset : field_desc -> Zarith_shim.z

val fd_is_bitfield : field_desc -> bool

type comp_desc =
| Mk_comp_desc of Zarith_shim.z * bool * bool * Zarith_shim.z * Zarith_shim.z * field_desc list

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
| CSLabel of Zarith_shim.z * cil_stmt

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
| KSLabel of Zarith_shim.z * clight_stmt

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

type global_var_desc =
| Mk_global_var_desc of Zarith_shim.z * btype * bool * bool * init_datum list

val gv_id : global_var_desc -> Zarith_shim.z

val gv_type : global_var_desc -> btype

val gv_readonly : global_var_desc -> bool

val gv_volatile : global_var_desc -> bool

val gv_init : global_var_desc -> init_datum list

type cil_function =
| Mk_cil_function of Zarith_shim.z * btype * (Zarith_shim.z * btype) list * (Zarith_shim.z * btype) list * cil_stmt

val cf_id : cil_function -> Zarith_shim.z

val cf_return : cil_function -> btype

val cf_params : cil_function -> (Zarith_shim.z * btype) list

val cf_vars : cil_function -> (Zarith_shim.z * btype) list

val cf_body : cil_function -> cil_stmt

type clight_function =
| Mk_clight_function of Zarith_shim.z * btype * (Zarith_shim.z * btype) list * (Zarith_shim.z * btype) list * (Zarith_shim.z * btype) list * clight_stmt

val kf_id : clight_function -> Zarith_shim.z

val kf_return : clight_function -> btype

val kf_params : clight_function -> (Zarith_shim.z * btype) list

val kf_vars : clight_function -> (Zarith_shim.z * btype) list

val kf_temps : clight_function -> (Zarith_shim.z * btype) list

val kf_body : clight_function -> clight_stmt

type cil_program =
| Mk_cil_program of cil_machdep * comp_desc list * global_var_desc list * cil_function list * Zarith_shim.z

val cp_machdep : cil_program -> cil_machdep

val cp_composites : cil_program -> comp_desc list

val cp_globals : cil_program -> global_var_desc list

val cp_functions : cil_program -> cil_function list

val cp_main : cil_program -> Zarith_shim.z

type clight_program =
| Mk_clight_program of compcert_target_cfg * comp_desc list * global_var_desc list * clight_function list * Zarith_shim.z

val kp_target : clight_program -> compcert_target_cfg

val kp_composites : clight_program -> comp_desc list

val kp_globals : clight_program -> global_var_desc list

val kp_functions : clight_program -> clight_function list

val kp_main : clight_program -> Zarith_shim.z

val ptr_max_unsigned : bool -> Zarith_shim.z

val init_datum_size : bool -> init_datum -> Zarith_shim.z

val init_list_size_acc : bool -> init_datum list -> Zarith_shim.z -> Zarith_shim.z

val init_list_size_tr : bool -> init_datum list -> Zarith_shim.z

val init_datum_wf : bool -> init_datum -> bool

val btype_array_lens_nonneg : btype -> bool

val btype_complete_object : btype -> bool

val btype_is_incomplete_array : btype -> bool

val btype_return_ok : btype -> bool

val byte_in_char_range : bsignedness -> Zarith_shim.z -> bool

val wchar_in_i32s_range : Zarith_shim.z -> bool

val scan_strlit_inits : bsignedness -> init_datum list -> init_datum list -> Zarith_shim.z -> bool -> bool -> bool -> (((Zarith_shim.z * bool) * bool) * bool) option

val scan_wstrlit_inits : init_datum list -> init_datum list -> Zarith_shim.z -> bool -> bool -> bool -> (((Zarith_shim.z * bool) * bool) * bool) option

type strlit_desc =
| Mk_strlit_desc of Zarith_shim.z * bool * Zarith_shim.z list * bool * bool * bool

val sl_id : strlit_desc -> Zarith_shim.z

val sl_char_signed : strlit_desc -> bool

val sl_bytes : strlit_desc -> Zarith_shim.z list

val sl_readonly : strlit_desc -> bool

val sl_volatile : strlit_desc -> bool

val sl_is_wide : strlit_desc -> bool

val strlit_btype : strlit_desc -> btype

val strlit_init : strlit_desc -> init_datum list

val strlit_to_global : strlit_desc -> global_var_desc

type battr =
| Mk_battr of bool * Zarith_shim.z option

val ba_volatile : battr -> bool

val ba_alignas : battr -> Zarith_shim.z option

val opt_z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val battr_wf : battr -> bool

val bitsize_bintsize : bintsize -> Zarith_shim.z

val bitsize_carrier_bintsize : bintsize -> Zarith_shim.z

type bmember =
| BMember_plain of Zarith_shim.z * btype
| BMember_bitfield of Zarith_shim.z * bintsize * bsignedness * battr * Zarith_shim.z * bool

val bmember_name : bmember -> Zarith_shim.z

val bmember_type : bmember -> btype

type bf_member_desc =
| Mk_bf_member_desc of bmember * Zarith_shim.z * Zarith_shim.z

val bm_member : bf_member_desc -> bmember

val bm_byte_ofs : bf_member_desc -> Zarith_shim.z

val bm_bit_ofs : bf_member_desc -> Zarith_shim.z

type bf_comp_desc =
| Mk_bf_comp_desc of Zarith_shim.z * bool * bool * Zarith_shim.z * Zarith_shim.z * bf_member_desc list

val bcd_id : bf_comp_desc -> Zarith_shim.z

val bcd_is_struct : bf_comp_desc -> bool

val bcd_packed : bf_comp_desc -> bool

val bcd_sizeof : bf_comp_desc -> Zarith_shim.z

val bcd_alignof : bf_comp_desc -> Zarith_shim.z

val bcd_members : bf_comp_desc -> bf_member_desc list

type bfunsig =
| Mk_bfunsig of Zarith_shim.z * btype list * btype * Zarith_shim.z option

val bfs_id : bfunsig -> Zarith_shim.z

val bfs_args : bfunsig -> btype list

val bfs_res : bfunsig -> btype

val bfs_vararg_fixed_arity : bfunsig -> Zarith_shim.z option

val bfunsig_proto_eqb : bfunsig -> bfunsig -> bool

val bfunsig_eqb : bfunsig -> bfunsig -> bool

val is_c99_default_promoted_type : btype -> bool

val option_map : __ -> __ -> ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val split_bits : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> (bool * Zarith_shim.z) * Zarith_shim.z

type ident = Zarith_shim.z

val pos_of_z : Zarith_shim.z -> Zarith_shim.z

type compcert_abi_kind =
| AbiSysV64
| AbiWin64
| AbiAAPCS64
| AbiAppleAArch64
| AbiRV64LP64D
| AbiOther of Zarith_shim.z

type compcert_nan_choice =
| NanFirst
| NanFirstSignalingElseFirst
| NanAlwaysDefault

type compcert_fma_order =
| FmaXYZ
| FmaZXY

val compcert_abi_kind_eqb : compcert_abi_kind -> compcert_abi_kind -> bool

val compcert_nan_choice_eqb : compcert_nan_choice -> compcert_nan_choice -> bool

val compcert_fma_order_eqb : compcert_fma_order -> compcert_fma_order -> bool

type compcert_archi_spec =
| Mk_compcert_archi_spec of bool * bool * bool * bool * Zarith_shim.z * Zarith_shim.z * bool * bool * compcert_abi_kind * bool * bool * bool * Zarith_shim.z * bool * Zarith_shim.z * compcert_nan_choice * compcert_fma_order * bool * bool * bool

val as_ptr64 : compcert_archi_spec -> bool

val as_big_endian : compcert_archi_spec -> bool

val as_char_signed : compcert_archi_spec -> bool

val as_wchar_signed : compcert_archi_spec -> bool

val as_align_int64 : compcert_archi_spec -> Zarith_shim.z

val as_align_float64 : compcert_archi_spec -> Zarith_shim.z

val as_splitlong : compcert_archi_spec -> bool

val as_win64 : compcert_archi_spec -> bool

val as_abi : compcert_archi_spec -> compcert_abi_kind

val as_struct_passing : compcert_archi_spec -> bool

val as_struct_return : compcert_archi_spec -> bool

val as_default_nan_64_sign : compcert_archi_spec -> bool

val as_default_nan_64_payload : compcert_archi_spec -> Zarith_shim.z

val as_default_nan_32_sign : compcert_archi_spec -> bool

val as_default_nan_32_payload : compcert_archi_spec -> Zarith_shim.z

val as_choose_nan : compcert_archi_spec -> compcert_nan_choice

val as_fma_order : compcert_archi_spec -> compcert_fma_order

val as_fma_invalid_mul_is_nan : compcert_archi_spec -> bool

val as_float_of_single_preserves_sNaN : compcert_archi_spec -> bool

val as_float_conversion_default_nan : compcert_archi_spec -> bool

val archi_spec_to_target_cfg : compcert_archi_spec -> compcert_target_cfg

val x86_64_linux_archi_spec : compcert_archi_spec

val aarch64_linux_archi_spec : compcert_archi_spec

val riscv64_linux_archi_spec : compcert_archi_spec

val check_archi_spec : compcert_archi_spec -> compcert_archi_spec -> unit validation_result

val x86_64_linux_compcert_cfg : compcert_target_cfg

val x86_64_linux_cil_machdep : cil_machdep

val aarch64_linux_compcert_cfg : compcert_target_cfg

val aarch64_linux_cil_machdep : cil_machdep

val riscv64_linux_compcert_cfg : compcert_target_cfg

val riscv64_linux_cil_machdep : cil_machdep

val expected_ptr_size : compcert_target_cfg -> Zarith_shim.z

val check_machdep : cil_machdep -> compcert_target_cfg -> unit validation_result

val lookup_comp : comp_desc list -> Zarith_shim.z -> comp_desc option

val lookup_field : field_desc list -> Zarith_shim.z -> field_desc option

val cil_sizeof_type : cil_machdep -> comp_desc list -> btype -> Zarith_shim.z

val cil_alignof_type : cil_machdep -> comp_desc list -> btype -> Zarith_shim.z

val check_fields_pair : field_desc list -> field_desc list -> unit validation_result

val check_composite_pair : comp_desc -> comp_desc -> unit validation_result

val has_comp_id : Zarith_shim.z -> comp_desc list -> bool

val no_dup_comp_ids : comp_desc list -> bool

val check_composite_env_list_pair : comp_desc list -> comp_desc list -> unit validation_result

val check_composite_env_list : comp_desc list -> comp_desc list -> unit validation_result

val sc_expr_reads_id : ident -> clight_expr -> bool

val sc_expr_list_reads_id : ident -> clight_expr list -> bool

val sc_stmt_reads_id : ident -> clight_stmt -> bool

val sc_cases_reads_id : ident -> (Zarith_shim.z option * clight_stmt) list -> bool

val is_bool_btype : btype -> bool

val is_i32s_btype : btype -> bool

val rewrite_sc_pair_bool : clight_stmt -> clight_stmt -> (ident * clight_stmt) option

val subst_set_to_assign : Zarith_shim.z -> Zarith_shim.z -> btype -> clight_stmt -> clight_stmt option

val rewrite_assign_if : clight_stmt -> clight_stmt -> (ident * clight_stmt) option

val rewrite_sc_pair : clight_stmt -> clight_stmt -> (ident * clight_stmt) option

val ids_disjoint_stmt : ident list -> clight_stmt -> bool

val ids_disjoint_expr : ident list -> clight_expr -> bool

val norm_sc_aux : clight_stmt -> clight_stmt * ident list

val norm_sc_pass : clight_stmt -> clight_stmt

val norm_flip_neg_if_clight : clight_stmt -> clight_stmt

val norm_shortcircuit_clight : clight_stmt -> clight_stmt

val is_nonvol_scalar_btype : btype -> bool

val kexpr_eqb : clight_expr -> clight_expr -> bool

val is_pure_postinc_lval : clight_expr -> bool

val rewrite_postinc_pair : clight_stmt -> clight_stmt -> clight_stmt option

val norm_postinc_clight : clight_stmt -> clight_stmt

val cil_seq_append : cil_stmt -> cil_stmt -> cil_stmt

val norm_reassoc_cil : cil_stmt -> cil_stmt

val clight_has_label : clight_stmt -> bool

val clight_seq_append : clight_stmt -> clight_stmt -> clight_stmt

val norm_reassoc_clight : clight_stmt -> clight_stmt

val drop_trailing_void_ret : cil_stmt -> cil_stmt

val norm_strip_trailing_void_return : btype -> cil_stmt -> cil_stmt

val drop_trailing_void_ret_clight : clight_stmt -> clight_stmt

val norm_strip_trailing_void_return_clight : btype -> clight_stmt -> clight_stmt

val retres_id_match : Zarith_shim.z option -> Zarith_shim.z -> bool

val norm_inline_retres_cil : Zarith_shim.z option -> cil_stmt -> cil_stmt

val is_i32s_nonvol : btype -> bool

val norm_flip_neg_break_clight : clight_stmt -> clight_stmt

val stmt_has_continue : clight_stmt -> bool

val norm_loops_clight : clight_stmt -> clight_stmt

val norm_cil_body : btype -> cil_stmt -> cil_stmt

val norm_clight_body : clight_stmt -> clight_stmt

type temp_map = (Zarith_shim.z * Zarith_shim.z) list

val tm_lookup_cil : temp_map -> Zarith_shim.z -> Zarith_shim.z option

val tm_lookup_clight : temp_map -> Zarith_shim.z -> Zarith_shim.z option

val tm_match : temp_map -> Zarith_shim.z -> Zarith_shim.z -> bool

val tm_intersect : temp_map -> temp_map -> temp_map

val tm_clight_free : temp_map -> Zarith_shim.z -> bool

val tm_bind : temp_map -> Zarith_shim.z -> Zarith_shim.z -> temp_map validation_result

val expr_has_clight_temp : Zarith_shim.z -> clight_expr -> bool

val expr_substitutes_temp : Zarith_shim.z -> btype -> clight_expr -> bool

val inline_clight_temp : Zarith_shim.z -> clight_expr -> clight_expr -> clight_expr

val validate_type : btype -> btype -> unit validation_result

val validate_cast_type : btype -> btype -> unit validation_result

val validate_expr : temp_map -> cil_expr -> clight_expr -> unit validation_result

val validate_expr_list : temp_map -> cil_expr list -> clight_expr list -> unit validation_result

val validate_lval : temp_map -> cil_lval -> clight_expr -> unit validation_result

val validate_stmt_core : temp_map -> cil_stmt -> clight_stmt -> temp_map validation_result

val validate_stmt : temp_map -> cil_stmt -> clight_stmt -> temp_map validation_result

val validate_var_list : (Zarith_shim.z * btype) list -> (Zarith_shim.z * btype) list -> unit validation_result

val check_init_datum_wf : bool -> init_datum -> unit validation_result

val validate_init_datum : bool -> init_datum -> init_datum -> unit validation_result

val validate_init_list : bool -> init_datum list -> init_datum list -> unit validation_result

val btype_comp_kinds_ok : comp_desc list -> btype -> bool

val validate_fields_complete : field_desc list -> unit validation_result

val btype_fam_ok : btype -> bool

val validate_fields_complete_fam_tail : bool -> field_desc list -> unit validation_result

val validate_comp_fields_complete : comp_desc -> unit validation_result

val validate_composites_complete : comp_desc list -> unit validation_result

val validate_global : global_var_desc -> global_var_desc -> unit validation_result

val validate_global_checked : bool -> cil_machdep -> comp_desc list -> global_var_desc -> global_var_desc -> unit validation_result

val validate_globals_checked : bool -> cil_machdep -> comp_desc list -> global_var_desc list -> global_var_desc list -> unit validation_result

val validate_extern_array_decl : global_var_desc -> global_var_desc -> unit validation_result

val validate_union_global : bool -> cil_machdep -> comp_desc list -> global_var_desc -> global_var_desc -> unit validation_result

val validate_strlit_global : global_var_desc -> global_var_desc -> unit validation_result

val validate_strlit : strlit_desc -> strlit_desc -> unit validation_result

val validate_strlit_list : strlit_desc list -> strlit_desc list -> unit validation_result

val validate_function : cil_function -> clight_function -> unit validation_result

val validate_functions : cil_function list -> clight_function list -> unit validation_result

val validate_program : cil_program -> clight_program -> unit validation_result

val validate_wstrlit_global : global_var_desc -> global_var_desc -> unit validation_result

val unwrap_fn_sig : btype -> (btype list * btype) option

val validate_fn_param_types : btype list -> btype list -> unit validation_result

val validate_indirect_call_sig : btype -> btype -> unit validation_result

val validate_struct_pass_param : comp_desc list -> comp_desc list -> btype -> btype -> unit validation_result

val validate_struct_param_opt : comp_desc list -> comp_desc list -> btype -> unit validation_result

val validate_params_struct_byval : comp_desc list -> comp_desc list -> (Zarith_shim.z * btype) list -> unit validation_result

val z_in_zlist_b : Zarith_shim.z -> Zarith_shim.z list -> bool

val no_dup_z : Zarith_shim.z list -> bool

val zlist_subset_b : Zarith_shim.z list -> Zarith_shim.z list -> bool

val collect_cil_labels : cil_stmt -> Zarith_shim.z list

val collect_clight_labels : clight_stmt -> Zarith_shim.z list

val collect_cil_gotos : cil_stmt -> Zarith_shim.z list

val collect_clight_gotos : clight_stmt -> Zarith_shim.z list

val check_labels_ok : cil_stmt -> clight_stmt -> Zarith_shim.z list validation_result

val split_sret_locals : Zarith_shim.z list -> (Zarith_shim.z * btype) list -> (Zarith_shim.z * btype) list * (Zarith_shim.z * btype) list

val lookup_sret_slot : (Zarith_shim.z * btype) list -> Zarith_shim.z -> btype option

val validate_sret_slots : comp_desc list -> comp_desc list -> (Zarith_shim.z * btype) list -> unit validation_result

val check_sret_slots_disjoint : Zarith_shim.z list -> (Zarith_shim.z * btype) list -> unit validation_result

val validate_call_target : temp_map -> cil_expr -> clight_expr -> unit validation_result

val validate_sret_callee_expr : temp_map -> cil_expr -> clight_expr -> unit validation_result

val validate_sret_call_target : comp_desc list -> comp_desc list -> temp_map -> btype -> cil_expr -> clight_expr -> unit validation_result

val validate_call_arg_structs : comp_desc list -> comp_desc list -> cil_expr list -> unit validation_result

val sret_slot_matches : (Zarith_shim.z * btype) list -> Zarith_shim.z -> btype -> btype -> bool

val validate_sret_return_assign : (Zarith_shim.z * btype) option -> temp_map -> cil_expr -> Zarith_shim.z -> btype -> btype -> clight_expr -> temp_map validation_result

val validate_stmt_ctx : comp_desc list -> comp_desc list -> Zarith_shim.z list -> (Zarith_shim.z * btype) option -> (Zarith_shim.z * btype) list -> temp_map -> cil_stmt -> clight_stmt -> temp_map validation_result

val validate_sret_fn_core : bool -> comp_desc list -> comp_desc list -> cil_function -> clight_function -> unit validation_result

val validate_struct_return_lowering : comp_desc list -> comp_desc list -> cil_function -> clight_function -> unit validation_result

val validate_function_tierb : comp_desc list -> comp_desc list -> cil_function -> clight_function -> unit validation_result

val validate_functions_tierb : comp_desc list -> comp_desc list -> cil_function list -> clight_function list -> unit validation_result

val validate_program_tierb : cil_program -> clight_program -> unit validation_result

type sym_sig =
| Mk_sym_sig of Zarith_shim.z * bool * btype * bool * bool

val ss_id : sym_sig -> Zarith_shim.z

val ss_is_func : sym_sig -> bool

val ss_type : sym_sig -> btype

val ss_readonly : sym_sig -> bool

val ss_volatile : sym_sig -> bool

val sym_sig_eqb : sym_sig -> sym_sig -> bool

type tu_unit =
| Mk_tu_unit of Zarith_shim.z * cil_program * clight_program * sym_sig list * sym_sig list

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

val lookup_id_by_name : id_binding list -> Zarith_shim.z list -> Zarith_shim.z option

val lookup_name_by_id : id_binding list -> Zarith_shim.z -> Zarith_shim.z list option

val check_id_bijection : (Zarith_shim.z -> bridge_error) -> id_binding list -> unit validation_result

val check_tu_id_agreement : (Zarith_shim.z -> bridge_error) -> id_binding list -> id_binding list -> unit validation_result

val check_tu_id_tables : (Zarith_shim.z -> bridge_error) -> id_binding list -> id_binding list list -> tu_unit list -> unit validation_result

val check_id_in_table : (Zarith_shim.z -> bridge_error) -> id_binding list -> Zarith_shim.z -> unit validation_result

val check_ids_in_table : (Zarith_shim.z -> bridge_error) -> id_binding list -> Zarith_shim.z list -> unit validation_result

val check_tu_unit_ids_covered : id_binding list -> id_binding list -> tu_unit -> unit validation_result

val check_tu_ids_covered : id_binding list -> id_binding list -> tu_unit list -> unit validation_result

type extern_effect_class =
| ExtIoPure
| ExtPure
| ExtReadOnlyMem
| ExtBoundedWriteDst

type extern_spec_entry =
| Mk_extern_spec of Zarith_shim.z list * sym_sig * extern_effect_class * bool

val es_name : extern_spec_entry -> Zarith_shim.z list

val es_sig : extern_spec_entry -> sym_sig

val es_effect : extern_spec_entry -> extern_effect_class

val es_audited : extern_spec_entry -> bool

val extern_pointee_type_ok : btype -> bool

val extern_arg_type_ok : btype -> bool

val extern_ret_type_ok : btype -> bool

val extern_fn_type_ok : btype -> bool

val lookup_extern_spec : extern_spec_entry list -> Zarith_shim.z -> extern_spec_entry option

val check_extern_spec_entry : id_binding list -> extern_spec_entry -> unit validation_result

val check_extern_spec_entries : id_binding list -> extern_spec_entry list -> unit validation_result

val validate_extern_spec_table : id_binding list -> extern_spec_entry list -> sym_sig list validation_result

val extern_effect_class_eqb : extern_effect_class -> extern_effect_class -> bool

type audited_libc_template =
| Mk_audited_libc_template of Zarith_shim.z list * btype * extern_effect_class

val alt_name : audited_libc_template -> Zarith_shim.z list

val alt_type : audited_libc_template -> btype

val alt_effect : audited_libc_template -> extern_effect_class

val stage48_audited_libc_catalogue : bool -> bool -> Zarith_shim.z -> audited_libc_template list

val lookup_audited_template_list : audited_libc_template list -> Zarith_shim.z list -> audited_libc_template option

val lookup_audited_libc_template : bool -> bool -> Zarith_shim.z -> Zarith_shim.z list -> audited_libc_template option

val check_extern_spec_in_catalogue : bool -> bool -> Zarith_shim.z -> extern_spec_entry -> unit validation_result

val check_extern_specs_in_catalogue : bool -> bool -> Zarith_shim.z -> extern_spec_entry list -> unit validation_result

val validate_extern_spec_table_audited : bool -> bool -> Zarith_shim.z -> id_binding list -> extern_spec_entry list -> sym_sig list validation_result

type audited_vararg_libc_template =
| Mk_audited_vararg_libc_template of Zarith_shim.z list * bfunsig * extern_effect_class

val avt_name : audited_vararg_libc_template -> Zarith_shim.z list

val avt_sig : audited_vararg_libc_template -> bfunsig

val avt_effect : audited_vararg_libc_template -> extern_effect_class

type vararg_extern_spec_entry =
| Mk_vararg_extern_spec of Zarith_shim.z list * bfunsig * extern_effect_class * bool * bool

val ves_name : vararg_extern_spec_entry -> Zarith_shim.z list

val ves_sig : vararg_extern_spec_entry -> bfunsig

val ves_effect : vararg_extern_spec_entry -> extern_effect_class

val ves_audited : vararg_extern_spec_entry -> bool

val ves_is_vararg_def : vararg_extern_spec_entry -> bool

val vararg_funsig_wf : bfunsig -> bool

val tierd_audited_vararg_libc_catalogue : bool -> bool -> bool -> Zarith_shim.z -> audited_vararg_libc_template list

val lookup_audited_vararg_template_list : audited_vararg_libc_template list -> Zarith_shim.z list -> audited_vararg_libc_template option

val lookup_audited_vararg_libc_template : bool -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z list -> audited_vararg_libc_template option

val lookup_vararg_extern_spec : vararg_extern_spec_entry list -> Zarith_shim.z -> vararg_extern_spec_entry option

val check_vararg_extern_spec_entry : id_binding list -> vararg_extern_spec_entry -> unit validation_result

val check_vararg_extern_spec_entries : id_binding list -> vararg_extern_spec_entry list -> unit validation_result

val check_vararg_extern_spec_in_catalogue : bool -> bool -> bool -> Zarith_shim.z -> vararg_extern_spec_entry -> unit validation_result

val check_vararg_extern_specs_in_catalogue : bool -> bool -> bool -> Zarith_shim.z -> vararg_extern_spec_entry list -> unit validation_result

val validate_vararg_extern_table_audited : bool -> bool -> bool -> Zarith_shim.z -> id_binding list -> vararg_extern_spec_entry list -> bfunsig list validation_result

val lookup_cil_func : cil_function list -> Zarith_shim.z -> cil_function option

val lookup_cil_global : global_var_desc list -> Zarith_shim.z -> global_var_desc option

val check_export_matches_tu : cil_program -> sym_sig -> unit validation_result

val check_exports_match_tu : cil_program -> sym_sig list -> unit validation_result

val check_no_dup_exports : sym_sig list -> unit validation_result

val check_composites_pair_compat : comp_desc list -> comp_desc list -> unit validation_result

val check_composites_against_rest : comp_desc list -> tu_unit list -> unit validation_result

val check_all_composites_compat : tu_unit list -> unit validation_result

val check_all_tus_valid : cil_machdep -> compcert_target_cfg -> Zarith_shim.z -> tu_unit list -> unit validation_result

val sym_sig_import_matches_export : sym_sig -> sym_sig -> bool

val check_import_resolved : sym_sig list -> sym_sig list -> sym_sig -> unit validation_result

val check_imports_list : sym_sig list -> sym_sig list -> sym_sig list -> unit validation_result

val check_all_imports_resolved : sym_sig list -> sym_sig list -> tu_unit list -> unit validation_result

val validate_multi_tu : sym_sig list -> tu_unit list -> unit validation_result

val vararg_spec_to_sym_sig : vararg_extern_spec_entry -> sym_sig

val validate_multi_tu_checked_vararg : bool -> bool -> bool -> Zarith_shim.z -> id_binding list -> id_binding list -> id_binding list list -> id_binding list list -> extern_spec_entry list -> vararg_extern_spec_entry list -> tu_unit list -> bfunsig list validation_result

val is_nonvol_scalar_btype0 : btype -> bool

val z_in_int_btype : Zarith_shim.z -> btype -> bool

val f64_neg_bits : Zarith_shim.z -> Zarith_shim.z

val f32_neg_bits : Zarith_shim.z -> Zarith_shim.z

val z_to_f64_bits : Zarith_shim.z -> Zarith_shim.z

val z_to_f32_bits : Zarith_shim.z -> Zarith_shim.z

val binop_uses_uac : bbinop -> bool

val uac_btype : btype -> btype -> btype option

val ptr_target_of_btype : btype -> btype option

val param_tys_of_fn_btype : btype -> btype list option

val is_int_const_cil : cil_expr -> bool

val is_null_zero_cil : cil_expr -> bool

val is_void_ptr_null_cil : cil_expr -> cil_expr option

val retarget_null_cil : btype -> cil_expr -> cil_expr

val strip_implicit_cast_cil : btype -> cil_expr -> cil_expr

val norm_unop_cil : bunop -> cil_expr -> btype -> cil_expr

val norm_cast_cil : cil_expr -> btype -> cil_expr

val strip_uac_lhs_cil : cil_expr -> cil_expr -> cil_expr

val strip_uac_rhs_cil : cil_expr -> cil_expr -> cil_expr

val norm_binop_cil : bbinop -> cil_expr -> cil_expr -> btype -> cil_expr

val norm_expr_cil : cil_expr -> cil_expr

val norm_lval_cil : cil_lval -> cil_lval

val norm_call_args_cil : btype list -> cil_expr list -> cil_expr list

val norm_expr_cil_stmt : btype -> cil_stmt -> cil_stmt

val is_int_const_clight : clight_expr -> bool

val is_null_zero_clight : clight_expr -> bool

val is_void_ptr_null_clight : clight_expr -> clight_expr option

val retarget_null_clight : btype -> clight_expr -> clight_expr

val strip_implicit_cast_clight : btype -> clight_expr -> clight_expr

val norm_unop_clight : bunop -> clight_expr -> btype -> clight_expr

val norm_cast_clight : clight_expr -> btype -> clight_expr

val strip_uac_lhs_clight : clight_expr -> clight_expr -> clight_expr

val strip_uac_rhs_clight : clight_expr -> clight_expr -> clight_expr

val norm_binop_clight : bbinop -> clight_expr -> clight_expr -> btype -> clight_expr

val norm_expr_clight : clight_expr -> clight_expr

val norm_call_args_clight : btype list -> clight_expr list -> clight_expr list

val norm_expr_clight_stmt : btype -> clight_stmt -> clight_stmt

val btype_strip_volatile0 : btype -> btype

val is_val_id_cast_btype : btype -> bool

val promote_const_cil : btype -> cil_expr -> cil_expr

val promote_const_clight : btype -> clight_expr -> clight_expr

val unop_self_norm_ok : bunop -> btype -> btype -> bool

val is_self_norm_clight : clight_expr -> btype -> bool

val is_self_norm_cil : cil_expr -> btype -> bool

val norm_expr_w26_cil : cil_expr -> cil_expr

val norm_lval_w26_cil : cil_lval -> cil_lval

val norm_call_args_w26_cil : btype list -> cil_expr list -> cil_expr list

val norm_stmt_expr_w26_cil : btype -> cil_stmt -> cil_stmt

val norm_expr_w26_clight : clight_expr -> clight_expr

val norm_call_args_w26_clight : btype list -> clight_expr list -> clight_expr list

val norm_stmt_expr_w26_clight : btype -> clight_stmt -> clight_stmt

val cil_stmt_has_label : cil_stmt -> bool

val clight_stmt_has_label : clight_stmt -> bool

val cil_stmt_has_break : cil_stmt -> bool

val clight_stmt_has_break : clight_stmt -> bool

val has_default_case : __ -> (Zarith_shim.z option * 'a1) list -> bool

val cil_stmt_always_exits : cil_stmt -> bool

val norm_dead_after_exit_cil : cil_stmt -> cil_stmt

val clight_stmt_always_exits : clight_stmt -> bool

val norm_dead_after_exit_clight : clight_stmt -> clight_stmt

val is_temp_of : ident -> btype -> clight_expr -> bool

val is_binop_forced_btype : btype -> bool

val expr_forces_temp : ident -> btype -> clight_expr -> bool

val stmt_first_forces_temp : btype -> ident -> btype -> clight_stmt -> bool

val strip_forced_set_clight : Zarith_shim.z -> btype -> clight_stmt -> clight_stmt

val forced_cast_candidate : clight_stmt -> (Zarith_shim.z * btype) option

val norm_forced_id_cast_clight : btype -> clight_stmt -> clight_stmt

val is_scalar_const_clight : clight_expr -> bool

val propagate_temp_prefix_clight : Zarith_shim.z -> btype -> clight_expr -> clight_stmt -> clight_stmt option

val sc_stmt_live_in : ident -> clight_stmt -> bool

val sc_cases_live_in : ident -> (Zarith_shim.z option * clight_stmt) list -> bool

val norm_chained_assign_clight_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_chained_assign_clight : clight_stmt -> clight_stmt

val cil_expr_reads_id : ident -> cil_expr -> bool

val cil_lval_reads_id : ident -> cil_lval -> bool

val cil_expr_list_reads_id : ident -> cil_expr list -> bool

val cil_stmt_reads_id : ident -> cil_stmt -> bool

val cil_cases_reads_id : ident -> (Zarith_shim.z option * cil_stmt) list -> bool

val is_scalar_const_cil : cil_expr -> bool

val propagate_temp_prefix_cil : Zarith_shim.z -> btype -> cil_expr -> cil_stmt -> cil_stmt option

val cil_stmt_live_in : ident -> cil_stmt -> bool

val cil_cases_live_in : ident -> (Zarith_shim.z option * cil_stmt) list -> bool

val norm_chained_assign_cil_aux : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_chained_assign_cil : cil_stmt -> cil_stmt

val is_norm_scalar_const_cil : cil_expr -> btype -> bool

val pure_lval_matches_expr : cil_lval -> cil_expr -> bool

val rewrite_head_load_const : cil_lval -> cil_expr -> cil_stmt -> cil_stmt

val norm_store_load_const_cil : cil_stmt -> cil_stmt

val is_pure_nonvol_cil_expr : cil_expr -> bool

val norm_dead_temp_cil : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_dead_unused_temp_cil : cil_stmt -> cil_stmt

val norm_cil_stmt_w26 : btype -> cil_stmt -> cil_stmt

val norm_clight_stmt_w26 : btype -> clight_stmt -> clight_stmt

val norm_cil_expr_full : cil_expr -> cil_expr

val norm_clight_expr_full : clight_expr -> clight_expr

val is_narrow_int_nonvol : btype -> bool

val is_ptr_or_arr_btype : btype -> bool

val is_i32s_nv : btype -> bool

val ret_ty_of_fn_btype : btype -> btype option

val is_voidptr_compat : btype -> btype -> bool

val is_null_zero_or_ptr_cil : cil_expr -> bool

val is_null_zero_or_ptr_clight : clight_expr -> bool

val retarget_bare_null_cil : btype -> cil_expr -> cil_expr

val retarget_bare_null_clight : btype -> clight_expr -> clight_expr

val strip_fn_addrof_cil : cil_expr -> cil_expr

val strip_fn_addrof_clight : clight_expr -> clight_expr

val strip_fn_deref_cil : cil_expr -> cil_expr

val strip_fn_deref_clight : clight_expr -> clight_expr

val strip_ptr_arith_idx_cil : cil_expr -> cil_expr

val strip_ptr_arith_idx_clight : clight_expr -> clight_expr

val norm_binop_tierb_cil : bbinop -> cil_expr -> cil_expr -> btype -> cil_expr

val norm_binop_tierb_clight : bbinop -> clight_expr -> clight_expr -> btype -> clight_expr

val norm_expr_tierb_cil : cil_expr -> cil_expr

val norm_lval_tierb_cil : cil_lval -> cil_lval

val norm_call_args_tierb_cil : btype list -> cil_expr list -> cil_expr list

val norm_stmt_tierb_expr_cil : btype -> cil_stmt -> cil_stmt

val norm_expr_tierb_clight : clight_expr -> clight_expr

val norm_call_args_tierb_clight : btype list -> clight_expr list -> clight_expr list

val norm_stmt_tierb_expr_clight : btype -> clight_stmt -> clight_stmt

val retype_call_use_cil : btype -> Zarith_shim.z -> btype -> cil_stmt -> cil_stmt

val norm_voidptr_call_cil : btype -> cil_stmt -> cil_stmt

val ids_disjoint_cases : ident list -> (Zarith_shim.z option * clight_stmt) list -> bool

val norm_cases_with : (clight_stmt -> clight_stmt * ident list) -> clight_expr -> (Zarith_shim.z option * clight_stmt) list -> (Zarith_shim.z option * clight_stmt) list * ident list

val is_bool01_kexpr : clight_expr -> bool

val is_i32_or_bool_nv : btype -> bool

val subst_bool_if : Zarith_shim.z -> clight_stmt -> clight_stmt -> clight_stmt -> clight_stmt option

val extract_if_temp_cond : clight_stmt -> (((Zarith_shim.z * btype) * clight_stmt) * clight_stmt) option

val kstmt_size_cap : Zarith_shim.z -> clight_stmt -> Zarith_shim.z

val kstmt_fits : Zarith_shim.z -> clight_stmt -> bool

val count_bool_if_uses : Zarith_shim.z -> clight_stmt -> int * int

val nested_sc_arm_ok : int -> clight_stmt -> bool

val nested_sc_duplication_ok : Zarith_shim.z -> clight_stmt -> clight_stmt -> clight_stmt -> bool

val rewrite_nested_sc_pair : clight_stmt -> clight_stmt -> (ident * clight_stmt) option

val rewrite_nested_sc_triple : clight_stmt -> clight_stmt -> clight_stmt -> (ident * clight_stmt) option

val is_ksseq : clight_stmt -> (clight_stmt * clight_stmt) option

val norm_nested_sc_seq_direct : clight_stmt -> clight_stmt -> (clight_stmt * ident list) option

val norm_nested_sc_aux : clight_stmt -> clight_stmt * ident list

val is_bool01_set_rhs : clight_expr -> bool

val is_self_bool_cast_stmt : Zarith_shim.z -> clight_stmt -> bool

val norm_strip_dup_bool_cast_clight : clight_stmt -> clight_stmt

val norm_nested_sc_pass : clight_stmt -> clight_stmt

val norm_nested_sc_clight : clight_stmt -> clight_stmt

val is_i32_or_i64_nv : btype -> bool

val subst_temp_kexpr : Zarith_shim.z -> Zarith_shim.z -> btype -> clight_expr -> clight_expr

val subst_temp_in_use_stmt : Zarith_shim.z -> Zarith_shim.z -> btype -> clight_stmt -> clight_stmt option

val rewrite_preinc_triple : clight_stmt -> clight_stmt -> clight_stmt -> (ident * clight_stmt) option

val norm_preinc_seq_direct : clight_stmt -> clight_stmt -> (clight_stmt * ident list) option

val norm_preinc_aux : clight_stmt -> clight_stmt * ident list

val norm_preinc_clight : clight_stmt -> clight_stmt

val norm_cil_expr_tierb : cil_expr -> cil_expr

val norm_clight_expr_tierb : clight_expr -> clight_expr

val norm_cil_stmt_tierb : btype -> cil_stmt -> cil_stmt

val cil_stmt_live_in2 : ident -> bool -> bool -> bool -> cil_stmt -> bool

val cil_loop_live_in2 : ident -> bool -> cil_stmt -> cil_stmt -> bool

val subst_cil_set_to_assign : Zarith_shim.z -> cil_lval -> btype -> cil_stmt -> cil_stmt option

val subst_set_to_assign_gen : Zarith_shim.z -> clight_expr -> btype -> clight_stmt -> clight_stmt option

val subst_set_to_return : Zarith_shim.z -> btype -> clight_stmt -> clight_stmt option

val rewrite_tierb_if_pair : btype -> clight_stmt -> clight_stmt -> (ident * clight_stmt) option

val norm_if_fold_seq_direct : btype -> clight_stmt -> clight_stmt -> (clight_stmt * ident list) option

val norm_tierb_if_fold_aux : btype -> clight_stmt -> clight_stmt * ident list

val norm_tierb_if_fold_clight : btype -> clight_stmt -> clight_stmt

val retype_call_use_clight : Zarith_shim.z -> btype -> clight_stmt -> clight_stmt

val norm_tierb_const_if_clight : clight_stmt -> clight_stmt

val norm_bool_if_cil : cil_stmt -> cil_stmt

val subst_cil_set_to_return : Zarith_shim.z -> btype -> cil_stmt -> cil_stmt option

val is_flat_bool10_if_cil : cil_stmt -> bool

val try_inline_cil_seq : bool -> btype -> (ident -> bool) -> (ident -> bool) -> (ident -> bool) -> cil_stmt -> cil_stmt -> cil_stmt

val norm_clight_stmt_tierb2_core : btype -> clight_stmt -> clight_stmt

val const_if_cil_branch : cil_expr -> bool option

val is_int_or_long_nv : btype -> bool

val is_ptr_or_arr_nv : btype -> bool

val comm_ptr_add_expr : clight_expr -> clight_expr -> btype -> clight_expr

val is_nonfn_nonvol : btype -> bool

val strip_arr_add0_one : clight_expr -> clight_expr

val strip_ptr_u64_cast : clight_expr -> clight_expr

val norm_ptr_add_lval_clight : clight_expr -> clight_expr

val norm_ptr_add_rval_clight : clight_expr -> clight_expr

val norm_ptr_add_clight_stmt : clight_stmt -> clight_stmt

val norm_bool_if_clight : clight_stmt -> clight_stmt

val norm_inline_temp_cil_ctx : bool -> btype -> (ident -> (bool * bool) * bool) -> cil_stmt -> cil_stmt

val norm_tierb_cil_polish_fast : btype -> cil_stmt -> cil_stmt

val norm_clight_expr_tierb3 : clight_expr -> clight_expr

val norm_clight_stmt_tierb3_core : btype -> clight_stmt -> clight_stmt

val norm_clight_stmt_tierb3 : btype -> clight_stmt -> clight_stmt

val norm_clight_stmt_tierb3_keep_ret : btype -> clight_stmt -> clight_stmt

val tierc_strip_outer_vol : btype -> btype

val tierc_is_nonvol_scalar : btype -> bool

val tierc_is_int_or_long_nv : btype -> bool

val tierc_is_narrow_signed_nv : btype -> bool

val tierc_is_zero_int_cil : cil_expr -> bool

val tierc_is_zero_int_clight : clight_expr -> bool

val tierc_is_null_zero_or_ptr_cil : cil_expr -> bool

val tierc_is_null_zero_or_ptr_clight : clight_expr -> bool

val tierc_ptr_target_of_btype : btype -> btype option

val tierc_retarget_null_cil : btype -> cil_expr -> cil_expr

val tierc_retarget_null_clight : btype -> clight_expr -> clight_expr

val tierc_strip_implicit_cast_cil : btype -> cil_expr -> cil_expr

val tierc_strip_implicit_cast_clight : btype -> clight_expr -> clight_expr

val tierc_is_ksseq : clight_stmt -> (clight_stmt * clight_stmt) option

val tierc_dead_pair_seq_direct : (clight_stmt -> clight_stmt -> (ident * clight_stmt) option) -> clight_stmt -> clight_stmt -> (clight_stmt * ident list) option

val tierc_dead_pair_aux : (clight_stmt -> clight_stmt -> (ident * clight_stmt) option) -> clight_stmt -> clight_stmt * ident list

val extract_arr_base_cil : btype -> cil_expr -> cil_expr option

val strip_arr_add0_cil_one : cil_expr -> cil_expr

val norm_tierc_arr_add0_cil : cil_expr -> cil_expr

val norm_tierc_arr_add0_lval_cil : cil_lval -> cil_lval

val norm_tierc_arr_add0_stmt_cil : cil_stmt -> cil_stmt

val norm_binop_vol_temp_cil : bbinop -> cil_expr -> cil_expr -> btype -> cil_expr

val norm_tierc_vol_temp_cil : cil_expr -> cil_expr

val norm_tierc_vol_temp_lval_cil : cil_lval -> cil_lval

val norm_tierc_vol_temp_call_args_cil : btype list -> cil_expr list -> cil_expr list

val norm_tierc_vol_temp_stmt_cil : btype -> cil_stmt -> cil_stmt

val norm_binop_vol_temp_clight : bbinop -> clight_expr -> clight_expr -> btype -> clight_expr

val norm_tierc_vol_temp_clight : clight_expr -> clight_expr

val norm_tierc_vol_temp_call_args_clight : btype list -> clight_expr list -> clight_expr list

val norm_tierc_vol_temp_stmt_clight : btype -> clight_stmt -> clight_stmt

val rewrite_tierc_vstore_pair : clight_stmt -> clight_stmt -> (ident * clight_stmt) option

val norm_tierc_vstore_inline_clight : clight_stmt -> clight_stmt

val norm_narrow_neg_one_cil : bunop -> cil_expr -> btype -> cil_expr

val norm_tierc_narrow_neg_cil : cil_expr -> cil_expr

val norm_tierc_narrow_neg_lval_cil : cil_lval -> cil_lval

val norm_tierc_narrow_neg_stmt_cil : cil_stmt -> cil_stmt

val norm_narrow_neg_one_clight : bunop -> clight_expr -> btype -> clight_expr

val norm_tierc_narrow_neg_clight : clight_expr -> clight_expr

val norm_tierc_narrow_neg_stmt_clight : clight_stmt -> clight_stmt

val strip_bool_assign_ne0_cil : btype -> cil_expr -> cil_expr

val norm_tierc_bool_assign_cil : cil_stmt -> cil_stmt

val tierc_is_postdec_op : bbinop -> bool

val tierc_rewrite_postdec_lhs : Zarith_shim.z -> clight_expr -> clight_expr -> clight_expr option

val rewrite_tierc_postdec_pair : clight_stmt -> clight_stmt -> clight_stmt option

val norm_tierc_postdec_clight : clight_stmt -> clight_stmt

val is_cmp_binop : bbinop -> bool

val is_bool_producing_i32s_clight : clight_expr -> bool

val norm_tierc_bool_cast_clight : clight_expr -> clight_expr

val extract_sc_bool_rhs : clight_expr -> clight_expr option

val extract_sc_const01 : clight_expr -> bool option

val extract_if_temp_cond0 : clight_expr -> (Zarith_shim.z * bool) option

val rewrite_tierc_bool_sc_pair : clight_stmt -> clight_stmt -> (ident * clight_stmt) option

val strip_if_bool_cast_clight : clight_expr -> clight_expr

val norm_tierc_bool_cast_expr_stmt_clight : clight_stmt -> clight_stmt

val norm_tierc_bool_sc_clight : clight_stmt -> clight_stmt

val norm_tierc_bool_cast_stmt_clight : clight_stmt -> clight_stmt

val f64_neg_zero_bits : Zarith_shim.z

val f32_neg_zero_bits : Zarith_shim.z

val norm_neg_zero_one_clight : bunop -> clight_expr -> btype -> clight_expr

val norm_tierc_neg_zero_clight : clight_expr -> clight_expr

val norm_tierc_neg_zero_stmt_clight : clight_stmt -> clight_stmt

val norm_tierc_expr_cil : cil_expr -> cil_expr

val norm_tierc_expr_clight : clight_expr -> clight_expr

val norm_tierc_stmt_expr_cil : btype -> cil_stmt -> cil_stmt

val norm_tierc_stmt_expr_clight : btype -> clight_stmt -> clight_stmt

val btype_compat_arr_decay : btype -> btype -> bool

val norm_tierc_cil_arr_retres : cil_stmt -> cil_stmt

val is_nonptr_scalar_nv : btype -> bool

val is_pure_inline_sub_clight : clight_expr -> bool

val clight_expr_temps : clight_expr -> ident list

val clight_stmt_writes_id : ident -> clight_stmt -> bool

val clight_stmt_writes_any_temp_of : clight_expr -> clight_stmt -> bool

val count_ktemp_expr : Zarith_shim.z -> clight_expr -> int

val count_ktemp_expr_list : Zarith_shim.z -> clight_expr list -> int

val ktemp_all_typed : Zarith_shim.z -> btype -> clight_expr -> bool

val ktemp_all_typed_list : Zarith_shim.z -> btype -> clight_expr list -> bool

val is_ktemp_root : Zarith_shim.z -> clight_expr -> bool

val subst_ktemp_expr : Zarith_shim.z -> clight_expr -> clight_expr -> clight_expr

val subst_ktemp_stmt : Zarith_shim.z -> clight_expr -> clight_stmt -> clight_stmt

val can_inline_ktemp_into_stmt : Zarith_shim.z -> clight_expr -> clight_stmt -> bool

val inline_ktemp_assign_prefix : Zarith_shim.z -> clight_expr -> clight_stmt -> clight_stmt option

val norm_tierc_clight_set_inline_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierc_clight_set_inline_fuel : int -> clight_stmt -> clight_stmt

val norm_tierc_clight_set_inline : clight_stmt -> clight_stmt

val cil_stmt_has_label0 : cil_stmt -> bool

val norm_tierc_cil_label_retres : cil_stmt -> cil_stmt

val cil_cases_has_default : (Zarith_shim.z option * cil_stmt) list -> bool

val rewrite_switch_arm_retres : Zarith_shim.z -> btype -> cil_stmt -> cil_stmt option

val rewrite_switch_cases_retres : Zarith_shim.z -> btype -> (Zarith_shim.z option * cil_stmt) list -> (Zarith_shim.z option * cil_stmt) list option

val norm_tierc_cil_switch_retres : cil_stmt -> cil_stmt

val clight_stmt_has_label0 : clight_stmt -> bool

val clight_stmt_has_break0 : clight_stmt -> bool

val norm_tierc_dead_after_inf_loop_cil : cil_stmt -> cil_stmt

val norm_tierc_dead_after_inf_loop_clight : clight_stmt -> clight_stmt

val is_total_int_binop : bbinop -> bool

val is_int_cmp_binop : bbinop -> bool

val binop_int_result_ok : bbinop -> btype -> btype -> btype -> bool

val unop_int_result_ok : bunop -> btype -> btype -> bool

val is_total_scalar_clight_expr : clight_expr -> bool

val is_dead_total_if_clight : (ident -> bool) -> clight_stmt -> bool

val norm_tierc_dead_total_if_clight_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierc_dead_total_if_clight : clight_stmt -> clight_stmt

val rewrite_dead_sc_guard_if : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierc_dead_sc_guard_clight_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierc_dead_sc_guard_clight : clight_stmt -> clight_stmt

val cil_expr_has_deref : cil_expr -> bool

val mk_safe_if_notbool_cil : cil_expr -> cil_stmt -> cil_stmt -> cil_stmt

val norm_tierc_safe_const_if_cil : cil_stmt -> cil_stmt

val cil_expr_refs_sym : Zarith_shim.z -> cil_expr -> bool

val cil_lval_refs_sym : Zarith_shim.z -> cil_lval -> bool

val cil_expr_list_refs_sym : Zarith_shim.z -> cil_expr list -> bool

val cil_stmt_refs_sym : Zarith_shim.z -> cil_stmt -> bool

val clight_expr_refs_sym : Zarith_shim.z -> clight_expr -> bool

val clight_expr_list_refs_sym : Zarith_shim.z -> clight_expr list -> bool

val clight_stmt_refs_sym : Zarith_shim.z -> clight_stmt -> bool

val init_datum_refs_sym : Zarith_shim.z -> init_datum -> bool

val init_list_refs_sym : Zarith_shim.z -> init_datum list -> bool

val globals_ref_sym : Zarith_shim.z -> global_var_desc list -> bool

val validate_unreferenced_cil_only_static : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> cil_function list -> global_var_desc list -> bool

val validate_unreferenced_clight_only_static : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> clight_function list -> global_var_desc list -> bool

val norm_tierc_cfg_cil : cil_stmt -> cil_stmt

val norm_tierc_cfg_clight_uncond : clight_stmt -> clight_stmt

val norm_tierc_cfg_clight : clight_stmt -> clight_stmt

val expr_always_evals_var : Zarith_shim.z -> btype -> clight_expr -> bool

val norm_tierc2_dead_var_set_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierc2_dead_var_set_clight : clight_stmt -> clight_stmt

val strip_ptr_assign_cast_clight : clight_expr -> clight_expr -> clight_expr

val norm_tierc2_ptr_assign_cast_clight : clight_stmt -> clight_stmt

val is_zero_int_btype : Zarith_shim.z -> btype -> bool

val norm_tierc2_deref_arr0_expr_cil : cil_expr -> cil_expr

val norm_tierc2_deref_arr0_lval_cil : cil_lval -> cil_lval

val norm_tierc2_deref_arr0_stmt_cil : cil_stmt -> cil_stmt

val norm_tierc2_deref_arr0_expr_clight : clight_expr -> clight_expr

val norm_tierc2_deref_arr0_stmt_clight : clight_stmt -> clight_stmt

val push_temp_assign_cil : Zarith_shim.z -> btype -> cil_lval -> cil_stmt -> cil_stmt option

val norm_tierc2_ternary_assign_aux : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_tierc2_ternary_assign_cil : cil_stmt -> cil_stmt

val is_i32_int_btype_nv : btype -> bool

val is_pure_i32_binop : bbinop -> bool

val bsigned_eqb : bsignedness -> bsignedness -> bool

val strip_vol_i32_cast_clight : clight_expr -> clight_expr

val norm_tierc2_vol_cast_clight : clight_stmt -> clight_stmt

val is_nested_dead_skip_if : cil_stmt -> cil_stmt -> bool

val norm_tierc2_dead_skip_if_cil : cil_stmt -> cil_stmt

val subst_cil_const_expr : Zarith_shim.z -> Zarith_shim.z -> btype -> cil_expr -> cil_expr

val subst_cil_const_lval : Zarith_shim.z -> Zarith_shim.z -> btype -> cil_lval -> cil_lval

val is_nv_int_btype : btype -> bool

val norm_tierc3_const_temp_aux : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_tierc3_const_temp_inline_cil : cil_stmt -> cil_stmt

val norm_tierc3_if_notbool_clight : clight_stmt -> clight_stmt

val push_temp_set_cil : Zarith_shim.z -> btype -> Zarith_shim.z -> cil_stmt -> cil_stmt option

val subst_clight_temp_expr : Zarith_shim.z -> clight_expr -> clight_expr -> clight_expr

val try_vstore_prop_seq : (ident -> bool) -> clight_stmt -> clight_stmt -> clight_stmt

val norm_tierc3_vstore_prop_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierc3_vstore_temp_prop_clight : clight_stmt -> clight_stmt

val is_cast_idem_btype : btype -> bool

val norm_tierc3_strip_assign_cast_cil : cil_stmt -> cil_stmt

val is_store_load_exact_c3 : btype -> bool

val subst_clight_temp_to_var : Zarith_shim.z -> Zarith_shim.z -> btype -> clight_expr -> clight_expr

val subst_clight_voidcast_to_var : Zarith_shim.z -> Zarith_shim.z -> btype -> clight_expr -> clight_expr

val rewrite_assign_use_clight : clight_stmt -> clight_stmt -> clight_stmt

val norm_tierc3_assign_use_clight : clight_stmt -> clight_stmt

val is_lval_clight_expr : clight_expr -> bool

val norm_tierc3_ret_arr0_clight : btype -> clight_stmt -> clight_stmt

val btype_strip_vol : btype -> btype

val norm_tierc4_strip_temp_vol_expr : clight_expr -> clight_expr

val norm_tierc4_strip_temp_vol_clight : clight_stmt -> clight_stmt

val try_set_assign_var_seq : (ident -> bool) -> clight_stmt -> clight_stmt -> clight_stmt

val clight_expr_eqb : clight_expr -> clight_expr -> bool

val opt_z_eqb_c4 : Zarith_shim.z option -> Zarith_shim.z option -> bool

val clight_expr_list_eqb : clight_expr list -> clight_expr list -> bool

val clight_stmt_eqb : clight_stmt -> clight_stmt -> bool

val norm_tierc4_set_assign_var_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierc4_set_assign_var_clight : clight_stmt -> clight_stmt

val is_small_const_int_field_ty : btype -> bool

val is_nv_int_const_ty : btype -> bool

val is_nv_struct_ty : btype -> bool

val fits_small_nonneg_int : Zarith_shim.z -> bool

val rewrite_field_const_pair : cil_stmt -> cil_stmt -> cil_stmt

val norm_tierc5_field_store_load_const_cil : cil_stmt -> cil_stmt

val cil_expr_eqb : cil_expr -> cil_expr -> bool

val cil_lval_eqb : cil_lval -> cil_lval -> bool

val opt_z_eqb_c5 : Zarith_shim.z option -> Zarith_shim.z option -> bool

val cil_expr_list_eqb : cil_expr list -> cil_expr list -> bool

val cil_stmt_eqb : cil_stmt -> cil_stmt -> bool

val norm_cil_seq_pass_aux : ((ident -> bool) -> cil_stmt -> cil_stmt -> cil_stmt) -> (ident -> bool) -> cil_stmt -> cil_stmt

val norm_cil_seq_pass : ((ident -> bool) -> cil_stmt -> cil_stmt -> cil_stmt) -> cil_stmt -> cil_stmt

val try_nested_ternary_seq : (ident -> bool) -> cil_stmt -> cil_stmt -> cil_stmt

val norm_tierc5_loop_nested_ternary_cil : cil_stmt -> cil_stmt

val try_ternary_assign_seq : (ident -> bool) -> cil_stmt -> cil_stmt -> cil_stmt

val norm_tierc5_loop_ternary_assign_cil : cil_stmt -> cil_stmt

val is_lvalue_kexpr : clight_expr -> bool

val strip_arr_add0_kexpr : clight_expr -> clight_expr

val strip_arr_add0_args : btype list -> clight_expr list -> clight_expr list

val norm_tierc6_arr_add0_clight : clight_stmt -> clight_stmt

val in_s32_range : Zarith_shim.z -> bool

val in_nonneg_s32_range : Zarith_shim.z -> bool

val is_promotable_binop : bbinop -> bool

val promote_s32_const_for : btype -> cil_expr -> cil_expr

val fold_cil_binop_step : bbinop -> cil_expr -> cil_expr -> btype -> cil_expr

val norm_tierc6_const_fold_cil_expr : cil_expr -> cil_expr

val norm_tierc6_const_fold_cil_lval : cil_lval -> cil_lval

val norm_tierc6_const_fold_cil : cil_stmt -> cil_stmt

val norm_tierc6_temp_copy_clight : clight_stmt -> clight_stmt

val promote_s32_const_clight_for : btype -> clight_expr -> clight_expr

val fold_clight_binop_step : bbinop -> clight_expr -> clight_expr -> btype -> clight_expr

val norm_tierc6_const_fold_clight_expr : clight_expr -> clight_expr

val norm_tierc6_const_fold_clight : clight_stmt -> clight_stmt

val cil_expr_reads_temp_id : ident -> cil_expr -> bool

val is_nonvar_cil_expr : cil_expr -> bool

val rewrite_postinc_lval_cil : cil_stmt -> cil_stmt -> cil_stmt

val norm_tierc6_postinc_lval_cil : cil_stmt -> cil_stmt

val subst_clight_voidcast_to_expr : Zarith_shim.z -> btype -> clight_expr -> clight_expr -> clight_expr

val rewrite_field_voidcast_clight : clight_stmt -> clight_stmt -> clight_stmt

val norm_tierc6_struct_field_voidcast_clight : clight_stmt -> clight_stmt

val match_ptr_field_i32_lv : clight_expr -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * bsignedness) option

val clight_expr_no_addrof : clight_expr -> bool

val try_ptr_field_predec_seq : (ident -> bool) -> clight_stmt -> clight_stmt -> clight_stmt

val norm_tierc6_ptr_field_predec_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierc6_ptr_field_predec_clight : clight_stmt -> clight_stmt

val subst_clight_temp_to_var_deep : Zarith_shim.z -> Zarith_shim.z -> btype -> clight_expr -> clight_expr

val is_ext_assign_lhs : clight_expr -> bool

val rewrite_assign_use_ext_clight : clight_stmt -> clight_stmt -> clight_stmt

val norm_tierc7_assign_use_ext_clight : clight_stmt -> clight_stmt

val norm_tierc7_assign_u32_cast_clight : clight_stmt -> clight_stmt

val is_store_load_exact_btype : btype -> bool

val subst_cil_var_to_temp : Zarith_shim.z -> Zarith_shim.z -> btype -> cil_expr -> cil_expr

val rewrite_assign_if_cil : cil_stmt -> cil_stmt -> cil_stmt

val norm_tierc_cil_assign_if : cil_stmt -> cil_stmt

val subst_clight_var_to_temp : Zarith_shim.z -> Zarith_shim.z -> btype -> clight_expr -> clight_expr

val rewrite_assign_if_clight : clight_stmt -> clight_stmt -> clight_stmt

val norm_tierc_clight_assign_if : clight_stmt -> clight_stmt

val rewrite_self_set_clight : clight_stmt -> clight_stmt -> clight_stmt

val norm_tierc_self_set_clight : clight_stmt -> clight_stmt

val norm_cil_expr_tierc : cil_expr -> cil_expr

val norm_clight_expr_tierc : clight_expr -> clight_expr

val norm_cil_stmt_tierc_uncond : btype -> cil_stmt -> cil_stmt

val norm_cil_stmt_tierc : btype -> cil_stmt -> cil_stmt

val norm_clight_stmt_tierc_pre : btype -> clight_stmt -> clight_stmt

val norm_clight_stmt_tierc : btype -> clight_stmt -> clight_stmt

val norm_clight_stmt_tierc_keep_ret : btype -> clight_stmt -> clight_stmt

val norm_clight_stmt_tierc_uncond : btype -> clight_stmt -> clight_stmt

val norm_cil_function_tierc_uncond : cil_function -> cil_function

val norm_cil_function_tierc : cil_function -> cil_function

val norm_clight_function_tierc : clight_function -> clight_function

val norm_clight_function_tierc_uncond : clight_function -> clight_function

val norm_clight_fn_for_cil_tierc : cil_function -> clight_function -> clight_function

val norm_clight_fns_for_cil_tierc : cil_function list -> clight_function list -> clight_function list

val norm_cil_program_tierc : cil_program -> cil_program

val norm_clight_prog_for_cil_tierc : cil_program -> clight_program -> clight_program

val split_matched_cil_fns : cil_function list -> clight_function list -> ((cil_function * clight_function) list * cil_function list) option

val validate_matched_functions_tierb : comp_desc list -> comp_desc list -> (cil_function * clight_function) list -> unit validation_result

val validate_functions_tierc : comp_desc list -> comp_desc list -> Zarith_shim.z -> Zarith_shim.z list -> global_var_desc list -> cil_function list -> clight_function list -> unit validation_result

val split_matched_globals_clight_ro : global_var_desc list -> global_var_desc list -> ((global_var_desc * global_var_desc) list * global_var_desc list) option

val validate_matched_globals_checked : bool -> cil_machdep -> comp_desc list -> (global_var_desc * global_var_desc) list -> unit validation_result

val validate_globals_tierc : bool -> cil_machdep -> comp_desc list -> Zarith_shim.z -> Zarith_shim.z list -> clight_function list -> global_var_desc list -> global_var_desc list -> unit validation_result

val validate_program_tierc : Zarith_shim.z list -> cil_program -> clight_program -> unit validation_result

val lookup_bf_comp : bf_comp_desc list -> Zarith_shim.z -> bf_comp_desc option

val lookup_bf_member : bf_member_desc list -> Zarith_shim.z -> bf_member_desc option

val check_bf_member_wf : bf_member_desc -> unit validation_result

val check_bf_member_pair : bf_member_desc -> bf_member_desc -> unit validation_result

val check_bf_members_pair : bf_member_desc list -> bf_member_desc list -> unit validation_result

val check_bf_comp_pair : bf_comp_desc -> bf_comp_desc -> unit validation_result

val has_bf_comp_id : Zarith_shim.z -> bf_comp_desc list -> bool

val no_dup_bf_comp_ids : bf_comp_desc list -> bool

val check_bf_comp_list_pair : bf_comp_desc list -> bf_comp_desc list -> unit validation_result

val check_composite_env_bf : bf_comp_desc list -> bf_comp_desc list -> unit validation_result

val extract_comp_kind_id : btype -> (bool * Zarith_shim.z) option

val validate_bf_access : bf_comp_desc list -> bf_comp_desc list -> btype -> Zarith_shim.z -> Zarith_shim.z -> btype -> btype -> unit validation_result

val validate_expr_bf : bf_comp_desc list -> bf_comp_desc list -> temp_map -> cil_expr -> clight_expr -> unit validation_result

val validate_expr_list_bf : bf_comp_desc list -> bf_comp_desc list -> temp_map -> cil_expr list -> clight_expr list -> unit validation_result

val validate_lval_bf : bf_comp_desc list -> bf_comp_desc list -> temp_map -> cil_lval -> clight_expr -> unit validation_result

val lookup_bfunsig : bfunsig list -> Zarith_shim.z -> bfunsig option

val callee_direct_id : cil_expr -> Zarith_shim.z option

val vararg_fixed_arg_compat : btype -> btype -> bool

val is_c99_default_arg_promotion : btype -> btype -> bool

val validate_vararg_tail_arg_bf : bf_comp_desc list -> bf_comp_desc list -> temp_map -> cil_expr -> clight_expr -> unit validation_result

val validate_vararg_tail_bf : bf_comp_desc list -> bf_comp_desc list -> temp_map -> cil_expr list -> clight_expr list -> unit validation_result

val validate_vararg_call_args_bf : bf_comp_desc list -> bf_comp_desc list -> temp_map -> btype list -> cil_expr list -> clight_expr list -> unit validation_result

val check_vararg_sig_pair : bfunsig -> bfunsig -> unit validation_result

val check_vararg_sigs_pair : bfunsig list -> bfunsig list -> unit validation_result

val validate_vararg_call_bf : bf_comp_desc list -> bf_comp_desc list -> bfunsig list -> bfunsig list -> temp_map -> Zarith_shim.z option -> cil_expr -> cil_expr list -> Zarith_shim.z option -> clight_expr -> clight_expr list -> temp_map validation_result

val validate_call_target_bf : bf_comp_desc list -> bf_comp_desc list -> temp_map -> cil_expr -> clight_expr -> unit validation_result

val validate_stmt_bf : bf_comp_desc list -> bf_comp_desc list -> bfunsig list -> bfunsig list -> comp_desc list -> comp_desc list -> Zarith_shim.z list -> (Zarith_shim.z * btype) option -> (Zarith_shim.z * btype) list -> temp_map -> cil_stmt -> clight_stmt -> temp_map validation_result

val cil_sizeof_type_bf : cil_machdep -> comp_desc list -> bf_comp_desc list -> btype -> Zarith_shim.z

val btype_comp_kinds_ok_bf : comp_desc list -> bf_comp_desc list -> btype -> bool

val validate_global_checked_bf : bool -> cil_machdep -> comp_desc list -> bf_comp_desc list -> global_var_desc -> global_var_desc -> unit validation_result

val validate_sret_fn_bf_va : bf_comp_desc list -> bf_comp_desc list -> bfunsig list -> bfunsig list -> comp_desc list -> comp_desc list -> cil_function -> clight_function -> unit validation_result

val validate_function_bf_va : bf_comp_desc list -> bf_comp_desc list -> bfunsig list -> bfunsig list -> comp_desc list -> comp_desc list -> cil_function -> clight_function -> unit validation_result

val check_bf_composites_pair_compat : bf_comp_desc list -> bf_comp_desc list -> unit validation_result

val check_bf_composites_against_rest : bf_comp_desc list -> bf_comp_desc list list -> unit validation_result

val check_all_bf_composites_compat : bf_comp_desc list list -> unit validation_result

val subst_ktemp_stmt_rec : Zarith_shim.z -> clight_expr -> clight_stmt -> clight_stmt

val ktemp_all_typed_stmt : Zarith_shim.z -> btype -> clight_stmt -> bool

val no_ktemp_root_lval_stmt : Zarith_shim.z -> clight_stmt -> bool

val stmt_always_normal : clight_stmt -> bool

val stmt_must_eval_ktemp : Zarith_shim.z -> clight_stmt -> bool

val stmt_safe_for_multiuse : Zarith_shim.z -> clight_expr -> clight_stmt -> bool

val split_safe_prefix : Zarith_shim.z -> clight_expr -> clight_stmt -> (clight_stmt * clight_stmt option) option

val is_pure_addrof_var_clight : clight_expr -> bool

val is_pure_inline_sub_tierd : clight_expr -> bool

val try_multiuse_inline : (ident -> bool) -> Zarith_shim.z -> clight_expr -> clight_stmt -> clight_stmt

val norm_tierd_multiuse_temp_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierd_multiuse_temp_fuel : int -> clight_stmt -> clight_stmt

val norm_tierd_multiuse_temp_clight : clight_stmt -> clight_stmt

val extract_idint8_bytes : init_datum list -> Zarith_shim.z list option

val lookup_ro_strlit_bytes : global_var_desc list -> Zarith_shim.z -> bsignedness -> Zarith_shim.z -> Zarith_shim.z list option

val emit_char_array_byte_stores : Zarith_shim.z -> bsignedness -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> cil_stmt

val norm_tierd_local_strlit_init_cil : global_var_desc list -> cil_stmt -> cil_stmt

val is_ptr_btype : btype -> bool

val expr_derefs_ptr_temp : Zarith_shim.z -> clight_expr -> bool

val expr_forces_ptr_temp : Zarith_shim.z -> clight_expr -> bool

val stmt_preserves_ktemp_normal : Zarith_shim.z -> clight_stmt -> bool

val stmt_forces_ptr_defined : Zarith_shim.z -> clight_stmt -> bool

val try_vload_cast_branch : (ident -> bool) -> clight_stmt -> clight_stmt -> clight_stmt

val norm_tierd_vload_copy_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierd_vload_copy_clight : clight_stmt -> clight_stmt

val rewrite_self_cast_set_clight : clight_stmt -> clight_stmt -> clight_stmt

val norm_tierd_self_cast_set_clight : clight_stmt -> clight_stmt

val norm_tierd_expr_clight : clight_expr -> clight_expr

val norm_tierd_stmt_expr_clight : clight_stmt -> clight_stmt

val stmt_no_loop_exit_clight : clight_stmt -> bool

val stmt_no_loop_exit_cil : cil_stmt -> bool

val norm_tierd_trivial_loop_clight : clight_stmt -> clight_stmt

val norm_tierd_trivial_loop_cil : cil_stmt -> cil_stmt

val is_nonvol_int_btype : btype -> bool

val const_int_is_zero : Zarith_shim.z -> bool

val norm_tierd_const_temp_if_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierd_const_temp_if_clight : clight_stmt -> clight_stmt

val strip_notbool_if_clight : clight_expr -> clight_stmt -> clight_stmt -> clight_stmt

val norm_tierd_notnot_if_clight : clight_stmt -> clight_stmt

val norm_assign_ptr_rhs_clight : clight_expr -> clight_expr -> clight_expr

val norm_tierd_assign_ptr_clight : clight_stmt -> clight_stmt

val is_store_load_exact_tierd : btype -> bool

val is_nonint_exact_tierd : btype -> bool

val is_chain_lval_clight : clight_expr -> bool

val is_pure_const_kexpr : clight_expr -> bool

val norm_tierd_chained_assign_aux : bool -> (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierd_chained_assign_clight : clight_stmt -> clight_stmt

val norm_tierd_chained_assign_const_clight : clight_stmt -> clight_stmt

val norm_tierd_expr_full_clight : clight_expr -> clight_expr

val norm_tierd_expr_fold_clight : clight_stmt -> clight_stmt

val is_struct_var_rhs_clight : Zarith_shim.z -> clight_expr -> bool

val norm_tierd_chained_struct_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierd_chained_struct_clight : clight_stmt -> clight_stmt

val is_nested_if_clight : clight_stmt -> bool

val norm_tierd_sink_if_assign_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierd_sink_if_assign_clight : clight_stmt -> clight_stmt

val is_ptr_field_chain_lv : (Zarith_shim.z -> Zarith_shim.z -> bool) -> clight_expr -> bool

val norm_tierd_chained_ptr_field_aux : (Zarith_shim.z -> Zarith_shim.z -> bool) -> (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierd_chained_ptr_field_clight : (Zarith_shim.z -> Zarith_shim.z -> bool) -> clight_stmt -> clight_stmt

val retarget_call_null_cil : btype -> cil_expr -> cil_expr

val retarget_call_null_clight : btype -> clight_expr -> clight_expr

val norm_call_null_args_cil : btype list -> cil_expr list -> cil_expr list

val norm_call_null_args_clight : btype list -> clight_expr list -> clight_expr list

val norm_tierd_call_null_cil : cil_stmt -> cil_stmt

val norm_tierd_call_null_clight : clight_stmt -> clight_stmt

val norm_tierd_bool_const_assign_clight : clight_stmt -> clight_stmt

val is_narrow_int_nv_btype : btype -> bool

val is_float_uac_binop : bbinop -> bool

val widen_narrow_const_clight : clight_expr -> clight_expr

val promote_int_const_f32_clight : clight_expr -> clight_expr

val promote_int_const_f64_clight : clight_expr -> clight_expr

val norm_uac_binop_clight : bbinop -> clight_expr -> clight_expr -> btype -> clight_expr

val norm_tierd_uac_expr_clight : clight_expr -> clight_expr

val norm_tierd_uac_const_clight : clight_stmt -> clight_stmt

val is_narrow_or_i32s_btype : btype -> bool

val cil_expr_reads_id0 : ident -> cil_expr -> bool

val cil_lval_reads_id0 : ident -> cil_lval -> bool

val cil_stmt_reads_id0 : ident -> cil_stmt -> bool

val cil_cases_reads_id0 : ident -> (Zarith_shim.z option * cil_stmt) list -> bool

val is_ptr_vload_copy_rhs_cil : Zarith_shim.z -> cil_expr -> bool

val norm_tierd_vload_copy_cil_aux : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_tierd_vload_copy_cil : cil_stmt -> cil_stmt

val is_pure_const_cexpr : cil_expr -> bool

val is_local_comp_chain_base_cil : cil_lval -> bool

val is_chain_lval_cil : cil_lval -> bool

val cil_chain_lval_expr_match : cil_lval -> cil_expr -> bool

val prop_const_chain_cil : cil_lval -> cil_expr -> cil_stmt -> cil_stmt

val norm_tierd_const_chain_cil : cil_stmt -> cil_stmt

val subst_temp_rhs_cil : Zarith_shim.z -> cil_expr -> cil_expr -> cil_expr option

val norm_tierd_sink_if_vload_cil_aux : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_tierd_sink_if_vload_cil : cil_stmt -> cil_stmt

val norm_tierd_call_copy_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierd_call_copy_clight : clight_stmt -> clight_stmt

val norm_tierd_bool_const_assign_cil : cil_stmt -> cil_stmt

val strip_narrow_int_cast_cil : cil_expr -> cil_expr

val norm_uac_binop_cil : bbinop -> cil_expr -> cil_expr -> btype -> cil_expr

val norm_tierd_uac_expr_cil : cil_expr -> cil_expr

val norm_tierd_uac_lval_cil : cil_lval -> cil_lval

val norm_tierd_uac_strip_int_cast_cil : cil_stmt -> cil_stmt

val norm_tierd_self_set_clight : clight_stmt -> clight_stmt

val norm_tierd_if_set_copy_cil_aux : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_tierd_if_set_copy_cil : cil_stmt -> cil_stmt

val in_i32s_range : Zarith_shim.z -> bool

val in_i32u_range : Zarith_shim.z -> bool

val eval_const_cmp_z : bbinop -> Zarith_shim.z -> Zarith_shim.z -> bool option

val const_cond_cil_branch : cil_expr -> bool option

val cil_stmt_has_goto : cil_stmt -> bool

val clight_stmt_has_goto : clight_stmt -> bool

val norm_tierd_const_if_cil : cil_stmt -> cil_stmt

val norm_tierd_temp_copy_cil_aux : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_tierd_temp_copy_cil_fuel : int -> cil_stmt -> cil_stmt

val norm_tierd_temp_copy_cil : cil_stmt -> cil_stmt

val cil_expr_has_volatile : cil_expr -> bool

val is_pure_if_set_cil : cil_stmt -> (((Zarith_shim.z * cil_expr) * cil_expr) * cil_expr) option

val can_swap_pure_if_cil : cil_stmt -> cil_stmt -> bool

val first_arg_idx_reading_aux : ident -> int -> cil_expr list -> int option

val first_arg_idx_reading : ident -> cil_expr list -> int option

val cil_expr_temp_order : ident -> ident -> cil_expr -> bool option

val should_swap_for_rest_cil : Zarith_shim.z -> Zarith_shim.z -> cil_stmt -> bool

val norm_tierd_swap_pure_if_step_cil : cil_stmt -> cil_stmt

val norm_tierd_swap_pure_if_fuel : int -> cil_stmt -> cil_stmt

val norm_tierd_swap_pure_if_args_cil : cil_stmt -> cil_stmt

type cil_temp_consumer =
| CTAssign of cil_lval
| CTReturn

val cil_consumer_stmt : cil_temp_consumer -> cil_expr -> cil_stmt

val push_temp_consumer_cil : Zarith_shim.z -> btype -> cil_temp_consumer -> cil_stmt -> cil_stmt option

val norm_tierd_sink_if_temp_cil_aux : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_tierd_sink_if_temp_cil : cil_stmt -> cil_stmt

val is_lossless_id_cast_btype : btype -> btype -> bool

val norm_tierd_call_cast_copy_cil_aux : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_tierd_call_cast_copy_cil : cil_stmt -> cil_stmt

val is_nonvol_ptr_btype : btype -> bool

val strip_ptr_cast_cond_clight : clight_expr -> clight_expr

val norm_tierd_if_ptr_cast_clight : clight_stmt -> clight_stmt

val is_uac_i32_i64_binop : bbinop -> bool

val promote_i32_const_to_long_cil : bsignedness -> cil_expr -> cil_expr

val norm_tierd_uac_i32_i64_expr_cil : cil_expr -> cil_expr

val norm_tierd_uac_i32_i64_lval_cil : cil_lval -> cil_lval

val norm_tierd_uac_i32_i64_cil : cil_stmt -> cil_stmt

val norm_tierd_set_assign_any_aux : (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierd_set_assign_any_clight : clight_stmt -> clight_stmt

val cil_stmt_is_skip : cil_stmt -> bool

val cil_stmt_size_cap : int -> cil_stmt -> int

val cil_stmt_fits : int -> cil_stmt -> bool

val push_bool_if_cil : Zarith_shim.z -> cil_stmt -> cil_stmt -> cil_stmt -> cil_stmt option

val match_bool_temp_if_cil : cil_stmt -> ((Zarith_shim.z * cil_stmt) * cil_stmt) option

val bool_if_arms_small : cil_stmt -> cil_stmt -> bool

val cil_stmt_never_normal_raw : cil_stmt -> bool

val cil_stmt_never_normal : cil_stmt -> bool

val norm_tierd_bool_if_sink_aux : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_tierd_bool_if_sink_fuel : int -> cil_stmt -> cil_stmt

val norm_tierd_bool_if_sink_cil : cil_stmt -> cil_stmt

val is_null_ptr_const_cil : cil_expr -> bool

val propagate_null_ptr_prefix_cil : Zarith_shim.z -> btype -> cil_expr -> cil_stmt -> cil_stmt option

val norm_tierd_null_ptr_temp_aux : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_tierd_null_ptr_temp_cil : cil_stmt -> cil_stmt

val is_ptr_deref_struct_base_clight : clight_expr -> bool

val is_nested_ptr_field_lv : (Zarith_shim.z -> Zarith_shim.z -> bool) -> clight_expr -> bool

val subst_ktemp_no_addrof : Zarith_shim.z -> clight_expr -> clight_expr -> clight_expr

val norm_tierd_ptr_field_call_aux : (Zarith_shim.z -> Zarith_shim.z -> bool) -> (ident -> bool) -> clight_stmt -> clight_stmt

val norm_tierd_ptr_field_call_clight : (Zarith_shim.z -> Zarith_shim.z -> bool) -> clight_stmt -> clight_stmt

val norm_tierd_dead_nonvol_temp_aux : (ident -> bool) -> cil_stmt -> cil_stmt

val norm_tierd_dead_nonvol_temp_cil : cil_stmt -> cil_stmt

val norm_tierd_cast_u8_const_expr_clight : clight_expr -> clight_expr

val norm_tierd_cast_u8_const_clight : clight_stmt -> clight_stmt

val retype_voidptr_cond_cil : Zarith_shim.z -> cil_expr -> cil_expr

val retype_voidptr_if_head_cil : Zarith_shim.z -> cil_stmt -> cil_stmt

val norm_tierd_if_voidptr_cil : cil_stmt -> cil_stmt

val bf_member_is_bitfield : bf_member_desc -> bool

val bf_comp_has_bitfield : bf_comp_desc -> bool

val bf_ce_has_bitfields : bf_comp_desc list -> bool

val bf_members_field_is_plain : Zarith_shim.z -> bf_member_desc list -> bool

val bf_field_is_plain : bf_comp_desc list -> Zarith_shim.z -> Zarith_shim.z -> bool

val norm_cil_stmt_tierd_post : global_var_desc list -> cil_stmt -> cil_stmt

val norm_cil_stmt_tierd_post9 : global_var_desc list -> cil_stmt -> cil_stmt

val norm_cil_stmt_tierd_uncond : global_var_desc list -> btype -> cil_stmt -> cil_stmt

val norm_cil_stmt_tierd : global_var_desc list -> btype -> cil_stmt -> cil_stmt

val norm_clight_stmt_tierd_round : clight_stmt -> clight_stmt

val norm_clight_stmt_tierd_round9 : clight_stmt -> clight_stmt

val norm_clight_stmt_tierd_post : clight_stmt -> clight_stmt

val norm_clight_stmt_tierd_post9 : clight_stmt -> clight_stmt

val norm_clight_stmt_tierd_post_pf : (Zarith_shim.z -> Zarith_shim.z -> bool) -> clight_stmt -> clight_stmt

val norm_clight_stmt_tierd_post9_pf : (Zarith_shim.z -> Zarith_shim.z -> bool) -> clight_stmt -> clight_stmt

val norm_clight_stmt_tierc_uncond_keep_ret : btype -> clight_stmt -> clight_stmt

val norm_clight_stmt_tierd_uncond : btype -> clight_stmt -> clight_stmt

val norm_clight_stmt_tierd_uncond_keep_ret : btype -> clight_stmt -> clight_stmt

val norm_clight_stmt_tierd : btype -> clight_stmt -> clight_stmt

val norm_clight_stmt_tierd_keep_ret : btype -> clight_stmt -> clight_stmt

val norm_cil_function_tierd_uncond : global_var_desc list -> cil_function -> cil_function

val norm_cil_function_tierd_full : global_var_desc list -> cil_function -> cil_function

val norm_cil_function_tierd : bool -> global_var_desc list -> cil_function -> cil_function

val norm_clight_function_tierd_uncond : clight_function -> clight_function

val norm_clight_function_tierd_full : clight_function -> clight_function

val norm_clight_function_tierd : bool -> clight_function -> clight_function

val norm_clight_fn_for_cil_tierd : bool -> cil_function -> clight_function -> clight_function

val validate_matched_globals_checked_bf : bool -> cil_machdep -> comp_desc list -> bf_comp_desc list -> (global_var_desc * global_var_desc) list -> unit validation_result

val norm_clight_fn_for_cil_tierc_uncond : cil_function -> clight_function -> clight_function

val norm_clight_fn_for_cil_tierd_pf : bool -> bf_comp_desc list -> cil_function -> clight_function -> clight_function

val norm_cil_function_tierd9 : bool -> global_var_desc list -> cil_function -> cil_function

val norm_clight_fn_for_cil_tierd9 : bool -> cil_function -> clight_function -> clight_function

val norm_clight_fn_for_cil_tierd9_pf : bool -> bf_comp_desc list -> cil_function -> clight_function -> clight_function

val validate_function_tierd_pair : bool -> global_var_desc list -> bf_comp_desc list -> bf_comp_desc list -> bfunsig list -> bfunsig list -> comp_desc list -> comp_desc list -> cil_function -> clight_function -> (cil_function * clight_function) validation_result

val validate_matched_functions_tierd : bool -> global_var_desc list -> bf_comp_desc list -> bf_comp_desc list -> bfunsig list -> bfunsig list -> comp_desc list -> comp_desc list -> (cil_function * clight_function) list -> (cil_function * clight_function) list validation_result

val validate_functions_tierd : bool -> bf_comp_desc list -> bf_comp_desc list -> bfunsig list -> bfunsig list -> comp_desc list -> comp_desc list -> Zarith_shim.z -> Zarith_shim.z list -> global_var_desc list -> cil_function list -> clight_function list -> (cil_function * clight_function) list validation_result

val validate_program_tierd : Zarith_shim.z list -> bf_comp_desc list -> bf_comp_desc list -> bfunsig list -> bfunsig list -> cil_program -> clight_program -> unit validation_result

val f_scale_exp : Zarith_shim.z

val f_scale : Zarith_shim.z

val f64_fin_max : Zarith_shim.z

val f32_fin_max : Zarith_shim.z

val f_fin_in_range : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val f_div_floor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val f_div_ceil : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val f_fin_add : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val f_fin_sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val f_fin_mul : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val f_fin_div : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val f_fin_binop : Zarith_shim.z -> bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val f_fin_to_int_bounds : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val int_to_f_fin_bounds : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val f_fin_refine_cmp : bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val f_bits_decode_scaled : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val f64_bits_to_fin_bounds : Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val f32_bits_to_fin_bounds : Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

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

val int_bounds_of_btype : btype -> (((bool * bool) * Zarith_shim.z) * Zarith_shim.z) option

type abs_val =
| AVBot
| AVInt of Zarith_shim.z * Zarith_shim.z
| AVUInt of Zarith_shim.z * Zarith_shim.z
| AVI64 of Zarith_shim.z * Zarith_shim.z
| AVU64 of Zarith_shim.z * Zarith_shim.z
| AVPtr of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| AVPtrBound of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| AVNull
| AVPtrOpt of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| AVFloat32
| AVFloat32Fin of Zarith_shim.z * Zarith_shim.z
| AVFloat64
| AVFloat64Fin of Zarith_shim.z * Zarith_shim.z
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

val abs_eval_binop_itv : bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> abs_val

val abs_eval_binop_u32 : bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> abs_val

val abs_eval_binop_i64 : bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> abs_val

val abs_eval_binop_u64 : bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> abs_val

val abs_eval_ptr_arith : bbinop -> Zarith_shim.z -> abs_val -> abs_val -> abs_val

val is_cmp_binop0 : bbinop -> bool

val is_shift_binop : bbinop -> bool

val is_int_btype : btype -> bool

val shift_lhs_btype : btype -> btype option

val binarith_btype : btype -> btype -> btype option

val av_shift_amt : abs_val -> (Zarith_shim.z * Zarith_shim.z) option

val abs_eval_shift : bbinop -> abs_val -> abs_val -> abs_val

val abs_eval_binop : bbinop -> abs_val -> abs_val -> abs_val

val abs_eval_float_to_int : Zarith_shim.z -> Zarith_shim.z -> btype -> abs_val

val abs_eval_cast : btype -> btype -> abs_val -> abs_val

val abs_eval_int_binop : bbinop -> btype -> btype -> btype -> abs_val -> abs_val -> abs_val

val abs_eval_expr : abs_env -> clight_expr -> abs_val

val abs_binop_ub_free_i32s : bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val abs_binop_ub_free_u32 : bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val abs_binop_ub_free_i64s : bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val abs_binop_ub_free_u64 : bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val abs_shift_ub_free : bbinop -> abs_val -> abs_val -> bool

val abs_binop_ub_free : bbinop -> abs_val -> abs_val -> bool

val abs_ptr_arith_ub_free : bbinop -> Zarith_shim.z -> abs_val -> abs_val -> bool

val abs_ptr_deref_safe : abs_val -> Zarith_shim.z -> bool

val abs_cast_ub_free : btype -> btype -> abs_val -> bool

val abs_int_binop_ub_free : bbinop -> btype -> btype -> btype -> abs_val -> abs_val -> bool

val abs_expr_ub_free : abs_env -> clight_expr -> bool

val refine_lt_true : abs_val -> Zarith_shim.z -> abs_val

val refine_lt_false : abs_val -> Zarith_shim.z -> abs_val

val negate_cmp_op : bbinop -> bbinop

val flip_cmp_op : bbinop -> bbinop

val refine_itv_cmp : bbinop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val refine_av_cmp : bbinop -> abs_val -> abs_val -> abs_val

val refine_env_cmp : abs_env -> bbinop -> clight_expr -> clight_expr -> abs_env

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

val abs_ptr_expr_aligned_ok : abs_env -> clight_expr -> Zarith_shim.z -> Zarith_shim.z -> bool

val lookup_mem_slot : mem_slot_inv list -> Zarith_shim.z -> Zarith_shim.z -> btype -> abs_val option

val abs_load_result_av : mem_slot_inv list -> abs_val -> btype -> abs_val

val slot_preserved_by_store : abs_val -> abs_val -> btype -> mem_slot_inv -> bool

val slots_preserved_by_store : mem_slot_inv list -> abs_val -> abs_val -> btype -> bool

val lookup_callee_summary : callee_summary list -> Zarith_shim.z -> callee_summary option

val av_uses_base : Zarith_shim.z -> abs_val -> bool

val av_base_list : abs_val -> Zarith_shim.z list

val ae_base_fresh : abs_env -> Zarith_shim.z -> Zarith_shim.z -> bool

val ae_used_bases : abs_env -> Zarith_shim.z -> Zarith_shim.z list

val slots_base_fresh : mem_slot_inv list -> Zarith_shim.z -> bool

type cfg_instr =
| CISkip of Zarith_shim.z
| CISet of Zarith_shim.z * clight_expr * Zarith_shim.z
| CIBranchLt of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| CIBranchCmp of bbinop * clight_expr * clight_expr * Zarith_shim.z * Zarith_shim.z
| CIBranchBool of clight_expr * Zarith_shim.z * Zarith_shim.z
| CISwitch of clight_expr * (Zarith_shim.z * Zarith_shim.z) list * Zarith_shim.z
| CIBoundsCheck of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| CILoad of Zarith_shim.z * clight_expr * btype * Zarith_shim.z
| CIStore of clight_expr * clight_expr * btype * Zarith_shim.z
| CIAlloc of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| CIExternPure of clight_expr list * Zarith_shim.z
| CICall of Zarith_shim.z option * Zarith_shim.z * clight_expr list * Zarith_shim.z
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

val refine_switch_default : abs_env -> clight_expr -> (Zarith_shim.z * Zarith_shim.z) list -> abs_env

val check_switch_cases : inv_map -> abs_env -> clight_expr -> (Zarith_shim.z * Zarith_shim.z) list -> unit validation_result

val is_num_btype : btype -> bool

val refine_ptr_bool : bool -> abs_val -> abs_val

val check_cfg_node_ext : mem_slot_inv list -> callee_summary list -> inv_map -> cfg_node -> unit validation_result

val check_cfg_nodes_ext : mem_slot_inv list -> callee_summary list -> inv_map -> cfg_node list -> unit validation_result

val check_cfg_fixpoint_ext : cfg_func -> mem_slot_inv list -> callee_summary list -> inv_map -> unit validation_result

val check_cfg_fixpoint : cfg_func -> inv_map -> unit validation_result

type cfg_module_entry =
| Mk_cfg_mod_entry of Zarith_shim.z * Zarith_shim.z list * cfg_func * mem_slot_inv list * inv_map * callee_summary

val cme_id : cfg_module_entry -> Zarith_shim.z

val cme_params : cfg_module_entry -> Zarith_shim.z list

val cme_func : cfg_module_entry -> cfg_func

val cme_slots : cfg_module_entry -> mem_slot_inv list

val cme_inv : cfg_module_entry -> inv_map

val cme_summary : cfg_module_entry -> callee_summary

val check_param_reqs : abs_env -> Zarith_shim.z list -> abs_val list -> bool

val check_return_summary : inv_map -> abs_val option -> cfg_node list -> bool

val cfg_is_slot_preserving : callee_summary list -> cfg_node list -> bool

val check_cfg_module_aux : callee_summary list -> cfg_module_entry list -> unit validation_result

val check_cfg_module : cfg_module_entry list -> unit validation_result

type flow_slot =
| Mk_flow_slot of Zarith_shim.z * Zarith_shim.z * btype * abs_val * Zarith_shim.z option

val fs_base : flow_slot -> Zarith_shim.z

val fs_off : flow_slot -> Zarith_shim.z

val fs_ty : flow_slot -> btype

val fs_av : flow_slot -> abs_val

val fs_alias : flow_slot -> Zarith_shim.z option

type flow_state = abs_env * flow_slot list

type flow_inv_map = (Zarith_shim.z * flow_state) list

val flow_inv_lookup : flow_inv_map -> Zarith_shim.z -> flow_state option

val lookup_flow_slot : flow_slot list -> Zarith_shim.z -> Zarith_shim.z -> btype -> flow_slot option

val flow_alias_le : Zarith_shim.z option -> Zarith_shim.z option -> bool

val flow_slots_le : flow_slot list -> flow_slot list -> bool

val check_flow_edge : flow_inv_map -> abs_env -> flow_slot list -> Zarith_shim.z -> unit validation_result

val clear_slot_alias : Zarith_shim.z -> flow_slot -> flow_slot

val clear_flow_alias : Zarith_shim.z -> flow_slot list -> flow_slot list

val set_slot_load_alias : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> btype -> flow_slot -> flow_slot

val record_flow_load_alias : Zarith_shim.z -> abs_val -> btype -> flow_slot list -> flow_slot list

val flow_load_result_av : flow_slot list -> abs_val -> btype -> abs_val

val refine_flow_slot_from_env : abs_env -> flow_slot -> flow_slot

val refine_flow_slots_from_env : abs_env -> flow_slot list -> flow_slot list

val update_flow_slot_by_store : abs_val -> abs_val -> btype -> flow_slot -> flow_slot option

val update_flow_slots_by_store_list : flow_slot list -> abs_val -> abs_val -> btype -> flow_slot list

val update_flow_slots_by_store : flow_slot list -> abs_val -> abs_val -> btype -> flow_slot list

val check_flow_switch_cases : flow_inv_map -> abs_env -> flow_slot list -> clight_expr -> (Zarith_shim.z * Zarith_shim.z) list -> unit validation_result

val flow_slots_base_fresh : flow_slot list -> Zarith_shim.z -> bool

val check_cfg_node_flow : callee_summary list -> flow_inv_map -> cfg_node -> unit validation_result

val check_cfg_nodes_flow : callee_summary list -> flow_inv_map -> cfg_node list -> unit validation_result

val flow_slots_supported : flow_slot list -> bool

val flow_inv_slots_supported : flow_inv_map -> bool

val check_cfg_fixpoint_flow : cfg_func -> flow_slot list -> callee_summary list -> flow_inv_map -> unit validation_result

type cfg_flow_module_entry =
| Mk_cfg_flow_mod_entry of Zarith_shim.z * Zarith_shim.z list * cfg_func * flow_slot list * flow_inv_map * callee_summary

val cfme_id : cfg_flow_module_entry -> Zarith_shim.z

val cfme_params : cfg_flow_module_entry -> Zarith_shim.z list

val cfme_func : cfg_flow_module_entry -> cfg_func

val cfme_init_slots : cfg_flow_module_entry -> flow_slot list

val cfme_inv : cfg_flow_module_entry -> flow_inv_map

val cfme_summary : cfg_flow_module_entry -> callee_summary

val check_flow_return_summary : flow_inv_map -> abs_val option -> cfg_node list -> bool

val check_cfg_module_flow_aux : callee_summary list -> cfg_flow_module_entry list -> unit validation_result

val check_cfg_module_flow : cfg_flow_module_entry list -> unit validation_result

type int_repr =
| IRI32
| IRU32
| IRI64
| IRU64

val int_repr_eqb : int_repr -> int_repr -> bool

val btype_int_repr : btype -> int_repr option

val av_bounds_for_repr : int_repr -> abs_val -> (Zarith_shim.z * Zarith_shim.z) option

type ptr_rel =
| PRRemGe of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * int_repr * Zarith_shim.z
| PRDiffLe of Zarith_shim.z * int_repr * Zarith_shim.z * int_repr * Zarith_shim.z
| PRSubDef of Zarith_shim.z * int_repr * Zarith_shim.z * int_repr * Zarith_shim.z * int_repr * Zarith_shim.z
| PRAddDef of Zarith_shim.z * int_repr * Zarith_shim.z * int_repr * Zarith_shim.z * int_repr * Zarith_shim.z
| PRDecOf of Zarith_shim.z * Zarith_shim.z * int_repr

val ptr_rel_eqb : ptr_rel -> ptr_rel -> bool

type cstr_byte_alias =
| Mk_cstr_byte_alias of Zarith_shim.z * Zarith_shim.z * int_repr * bool

val cba_tmp : cstr_byte_alias -> Zarith_shim.z

val cba_ptr : cstr_byte_alias -> Zarith_shim.z

val cba_ir : cstr_byte_alias -> int_repr

val cba_nz : cstr_byte_alias -> bool

val cba_eqb : cstr_byte_alias -> cstr_byte_alias -> bool

type byte_idx_alias =
| Mk_byte_idx_alias of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * int_repr

val bia_tmp : byte_idx_alias -> Zarith_shim.z

val bia_src : byte_idx_alias -> Zarith_shim.z

val bia_idx : byte_idx_alias -> Zarith_shim.z

val bia_ir : byte_idx_alias -> int_repr

val bia_eqb : byte_idx_alias -> byte_idx_alias -> bool

val pair_distinct : (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> Zarith_shim.z -> bool

val av_is_nonnull_ptr : abs_val -> bool

val av_ptr_align : abs_val -> Zarith_shim.z

val av_static_rem : abs_val -> Zarith_shim.z

val eval_lin_lb : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val rel_var_rem_lb_aux : abs_env -> ptr_rel list -> Zarith_shim.z -> Zarith_shim.z

val rel_var_rem_lb : abs_env -> ptr_rel list -> Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z

val direct_diff_ub : ptr_rel list -> Zarith_shim.z -> int_repr -> Zarith_shim.z -> int_repr -> Zarith_shim.z option

val trans_diff_ub_aux : ptr_rel list -> ptr_rel list -> Zarith_shim.z -> int_repr -> Zarith_shim.z -> int_repr -> Zarith_shim.z option

val rel_diff_ub : ptr_rel list -> Zarith_shim.z -> int_repr -> Zarith_shim.z -> int_repr -> Zarith_shim.z option

val var_is_nonzero : abs_env -> Zarith_shim.z -> int_repr -> bool

val vars_equal_by_diff : ptr_rel list -> Zarith_shim.z -> int_repr -> Zarith_shim.z -> int_repr -> bool

val var_known_nonzero : abs_env -> ptr_rel list -> Zarith_shim.z -> int_repr -> bool

val cstr_known_non_nul : abs_env -> ptr_rel list -> cstr_byte_alias list -> Zarith_shim.z -> bool

val strip_ptr_casts_var : clight_expr -> Zarith_shim.z option

val unwrap_int_temp : clight_expr -> (Zarith_shim.z * int_repr) option

val expr_int_bounds : abs_env -> clight_expr -> ((int_repr * Zarith_shim.z) * Zarith_shim.z) option

val rel_ptr_add_var_rem_lb_all : ptr_rel list -> ptr_rel list -> Zarith_shim.z -> Zarith_shim.z -> int_repr -> Zarith_shim.z

val rel_ptr_expr_info : abs_env -> ptr_rel list -> Zarith_shim.z list -> clight_expr -> (Zarith_shim.z * Zarith_shim.z) option

val rel_ptr_expr_aligned_ok : abs_env -> ptr_rel list -> Zarith_shim.z list -> clight_expr -> Zarith_shim.z -> Zarith_shim.z -> bool

val rel_i32_inc_safe : abs_env -> ptr_rel list -> Zarith_shim.z -> Zarith_shim.z -> bool

val rel_expr_ub_free : abs_env -> ptr_rel list -> Zarith_shim.z list -> cstr_byte_alias list -> clight_expr -> bool

val rel_eval_expr : abs_env -> ptr_rel list -> Zarith_shim.z list -> cstr_byte_alias list -> clight_expr -> abs_val

type copy_prefix_ext =
| Mk_copy_prefix_ext of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * int_repr * Zarith_shim.z * Zarith_shim.z

val cpe_dst : copy_prefix_ext -> Zarith_shim.z

val cpe_src : copy_prefix_ext -> Zarith_shim.z

val cpe_idx : copy_prefix_ext -> Zarith_shim.z

val cpe_ir : copy_prefix_ext -> int_repr

val cpe_len : copy_prefix_ext -> Zarith_shim.z

val cpe_extra : copy_prefix_ext -> Zarith_shim.z

val cpe_eqb : copy_prefix_ext -> copy_prefix_ext -> bool

type rel_bundle =
| Mk_rel_bundle of ptr_rel list * Zarith_shim.z list * (Zarith_shim.z * Zarith_shim.z) list * cstr_byte_alias list * copy_prefix_ext list * byte_idx_alias list * (Zarith_shim.z * Zarith_shim.z) list

val rb_rels : rel_bundle -> ptr_rel list

val rb_cstrs : rel_bundle -> Zarith_shim.z list

val rb_cbnds : rel_bundle -> (Zarith_shim.z * Zarith_shim.z) list

val rb_cals : rel_bundle -> cstr_byte_alias list

val rb_cps : rel_bundle -> copy_prefix_ext list

val rb_bias : rel_bundle -> byte_idx_alias list

val rb_dbs : rel_bundle -> (Zarith_shim.z * Zarith_shim.z) list

val ptr_rel_mentions : Zarith_shim.z -> ptr_rel -> bool

val kill_rels : Zarith_shim.z -> ptr_rel list -> ptr_rel list

val kill_cstrs : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val kill_cbnds : Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list

val kill_cals : Zarith_shim.z -> cstr_byte_alias list -> cstr_byte_alias list

val kill_cps : Zarith_shim.z -> copy_prefix_ext list -> copy_prefix_ext list

val kill_bias : Zarith_shim.z -> byte_idx_alias list -> byte_idx_alias list

val kill_dbs : Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list

val kill_rel_bundle : Zarith_shim.z -> rel_bundle -> rel_bundle

val copy_rels_for_var : Zarith_shim.z -> Zarith_shim.z -> ptr_rel list -> ptr_rel list

val copy_dbs_for_var : Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list

val shift_rem_rels : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> ptr_rel list -> ptr_rel list

val derive_rem_from_subdef : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int_repr -> Zarith_shim.z -> ptr_rel list -> ptr_rel list

val shift_diff_rels : Zarith_shim.z -> Zarith_shim.z -> int_repr -> Zarith_shim.z -> ptr_rel list -> ptr_rel list

val shift_rem_on_sub : Zarith_shim.z -> Zarith_shim.z -> int_repr -> Zarith_shim.z -> ptr_rel list -> ptr_rel list

val make_dec_of_rels : Zarith_shim.z -> int_repr -> ptr_rel list -> ptr_rel list

val advance_cps_on_inc : Zarith_shim.z -> int_repr -> copy_prefix_ext list -> copy_prefix_ext list

val const_int_of_expr : clight_expr -> (int_repr * Zarith_shim.z) option

val int_add_const_exact : abs_env -> int_repr -> Zarith_shim.z -> Zarith_shim.z -> bool

val rel_transfer_set : abs_env -> rel_bundle -> Zarith_shim.z -> clight_expr -> rel_bundle

val resolve_dec_of_rels : abs_env -> ptr_rel list -> ptr_rel list

val promote_copy_cstrs : abs_env -> rel_bundle -> Zarith_shim.z list

val btype_wide_int_repr : btype -> int_repr option

val rel_transfer_branch_cmp : abs_env -> rel_bundle -> bbinop -> clight_expr -> clight_expr -> rel_bundle

val rel_transfer_branch_bool : abs_env -> rel_bundle -> rel_bundle

val rel_transfer_load : abs_env -> rel_bundle -> Zarith_shim.z -> clight_expr -> btype -> rel_bundle

val store_base_var : clight_expr -> Zarith_shim.z option

val unwrap_byte_temp : clight_expr -> Zarith_shim.z option

val rel_transfer_store : abs_env -> rel_bundle -> clight_expr -> clight_expr -> btype -> rel_bundle

val ptr_vars_in_env : abs_env -> Zarith_shim.z list

val rel_transfer_alloc : abs_env -> rel_bundle -> Zarith_shim.z -> rel_bundle

val ptr_rel_entailed : abs_env -> ptr_rel list -> ptr_rel -> bool

val copy_prefix_entailed : abs_env -> rel_bundle -> copy_prefix_ext -> bool

val rel_bundle_le : abs_env -> rel_bundle -> rel_bundle -> bool

val list_hdr_size : Zarith_shim.z

val list_item_size : Zarith_shim.z

type dl_list_entry =
| Mk_dl_list_entry of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * bool

val dle_id : dl_list_entry -> Zarith_shim.z

val dle_var : dl_list_entry -> Zarith_shim.z

val dle_off : dl_list_entry -> Zarith_shim.z

val dle_hi : dl_list_entry -> Zarith_shim.z

val dle_nonempty : dl_list_entry -> bool

type dl_list_alias =
| Mk_dl_list_alias of Zarith_shim.z * Zarith_shim.z list * bool

val dla_var : dl_list_alias -> Zarith_shim.z

val dla_lids : dl_list_alias -> Zarith_shim.z list

val dla_nonempty : dl_list_alias -> bool

type dl_raw_entry =
| Mk_dl_raw_entry of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z

val dre_id : dl_raw_entry -> Zarith_shim.z

val dre_var : dl_raw_entry -> Zarith_shim.z

val dre_off : dl_raw_entry -> Zarith_shim.z

type dl_free_entry =
| Mk_dl_free_entry of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z

val dfe_id : dl_free_entry -> Zarith_shim.z

val dfe_var : dl_free_entry -> Zarith_shim.z

val dfe_off : dl_free_entry -> Zarith_shim.z

type dl_node_var =
| Mk_dl_node_var of Zarith_shim.z * Zarith_shim.z list * bool * Zarith_shim.z

val dnv_var : dl_node_var -> Zarith_shim.z

val dnv_lids : dl_node_var -> Zarith_shim.z list

val dnv_non_sent : dl_node_var -> bool

val dnv_alias_var : dl_node_var -> Zarith_shim.z

type dlist_phase =
| DPNone
| DPInit of Zarith_shim.z * bool * bool * bool * bool
| DPInsert of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z list * Zarith_shim.z list * bool * bool * bool * bool * bool
| DPRemove of Zarith_shim.z * Zarith_shim.z list * Zarith_shim.z list * Zarith_shim.z list * bool * bool * bool * bool * bool

type dlist_state =
| Mk_dlist_state of dl_list_entry list * dl_list_alias list * dl_raw_entry list * dl_free_entry list * dl_node_var list * ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list * (Zarith_shim.z * Zarith_shim.z) list * ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list * (Zarith_shim.z * Zarith_shim.z) list * ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list * dlist_phase

val dl_lists : dlist_state -> dl_list_entry list

val dl_aliases : dlist_state -> dl_list_alias list

val dl_raws : dlist_state -> dl_raw_entry list

val dl_frees : dlist_state -> dl_free_entry list

val dl_nodes : dlist_state -> dl_node_var list

val dl_adj : dlist_state -> ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list

val dl_idx_vars : dlist_state -> (Zarith_shim.z * Zarith_shim.z) list

val dl_num_vars : dlist_state -> ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list

val dl_num_alias : dlist_state -> (Zarith_shim.z * Zarith_shim.z) list

val dl_frames : dlist_state -> ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list

val dl_phase : dlist_state -> dlist_phase

val empty_dlist_state : dlist_state

val ptr_var_const_offset : clight_expr -> (Zarith_shim.z * Zarith_shim.z) option

val find_dle_at : Zarith_shim.z -> Zarith_shim.z -> dl_list_entry list -> (dl_list_entry * Zarith_shim.z) option

val find_dre_at : Zarith_shim.z -> Zarith_shim.z -> dl_raw_entry list -> (dl_raw_entry * Zarith_shim.z) option

val find_dfe_at : Zarith_shim.z -> Zarith_shim.z -> dl_free_entry list -> (dl_free_entry * Zarith_shim.z) option

val find_dla : Zarith_shim.z -> dl_list_alias list -> dl_list_alias option

val find_dnv : Zarith_shim.z -> dl_node_var list -> dl_node_var option

val list_field_valid : Zarith_shim.z -> btype -> bool

val item_field_valid : Zarith_shim.z -> btype -> bool

val z_in_list : Zarith_shim.z -> Zarith_shim.z list -> bool

val dlist_ptr_valid_access : dlist_state -> clight_expr -> btype -> bool

val dlist_load_u32_bounds : dlist_state -> clight_expr -> btype -> (Zarith_shim.z * Zarith_shim.z) option

val kill_dlist_var : Zarith_shim.z -> dlist_state -> dlist_state

val dlist_transfer_set : dlist_state -> Zarith_shim.z -> clight_expr -> dlist_state

val dlist_transfer_load : dlist_state -> Zarith_shim.z -> clight_expr -> btype -> dlist_state

val expr_is_zero_u32 : clight_expr -> bool

val expr_is_null_ptr : clight_expr -> bool

val is_scalar_or_ptr_btype : btype -> bool

val store_in_frame : dlist_state -> clight_expr -> btype -> bool

val dlist_is_raw_only : dlist_state -> bool

val rhs_is_num_delta : dlist_state -> Zarith_shim.z -> clight_expr -> Zarith_shim.z -> bool

val dlist_transfer_store : dlist_state -> clight_expr -> clight_expr -> btype -> dlist_state option

val dlist_transfer_branch_cmp : dlist_state -> bbinop -> clight_expr -> clight_expr -> bool -> dlist_state

type dlist_alloc_part =
| DAPFrame
| DAPRawList of Zarith_shim.z
| DAPFreeItem of Zarith_shim.z

val all_lids : dlist_state -> Zarith_shim.z list

val all_rids : dlist_state -> Zarith_shim.z list

val all_fids : dlist_state -> Zarith_shim.z list

val dlist_alloc_plan_ok : dlist_state -> Zarith_shim.z -> ((Zarith_shim.z * Zarith_shim.z) * dlist_alloc_part) list -> bool

val dlist_transfer_alloc : dlist_state -> Zarith_shim.z -> Zarith_shim.z -> ((Zarith_shim.z * Zarith_shim.z) * dlist_alloc_part) list -> dlist_state

val subset_z : Zarith_shim.z list -> Zarith_shim.z list -> bool

val dlist_phase_le : dlist_phase -> dlist_phase -> bool

val dlist_state_le : dlist_state -> dlist_state -> bool

val narrow_av_ok : abs_env -> Zarith_shim.z -> btype -> bool

val narrow_temp_opt : abs_env -> clight_expr -> (Zarith_shim.z * btype) option

val narrow_av_back : abs_val -> btype -> abs_val -> abs_val

val rel_refine_env_cmp : abs_env -> bbinop -> clight_expr -> clight_expr -> abs_env

val narrow_temp_eq_repr : abs_env -> clight_expr -> (Zarith_shim.z * int_repr) option

val rel_transfer_branch_cmp_narrow : abs_env -> rel_bundle -> bbinop -> clight_expr -> clight_expr -> rel_bundle

val refine_ptr_null_cmp : bbinop -> abs_val -> abs_val -> abs_val

val rel_refine_ptr_null_cmp : abs_env -> bbinop -> clight_expr -> clight_expr -> abs_env

type rel_state =
| Mk_rel_state of abs_env * flow_slot list * rel_bundle * dlist_state

val rs_env : rel_state -> abs_env

val rs_slots : rel_state -> flow_slot list

val rs_rel : rel_state -> rel_bundle

val rs_dl : rel_state -> dlist_state

type rel_inv_map = (Zarith_shim.z * rel_state) list

type alloc_plan_map = (Zarith_shim.z * ((Zarith_shim.z * Zarith_shim.z) * dlist_alloc_part) list) list

val rel_inv_lookup : rel_inv_map -> Zarith_shim.z -> rel_state option

val alloc_plan_lookup : alloc_plan_map -> Zarith_shim.z -> ((Zarith_shim.z * Zarith_shim.z) * dlist_alloc_part) list

val ae_has_bot : abs_env -> bool

val rel_state_le : rel_state -> rel_state -> bool

val check_rel_edge : rel_inv_map -> rel_state -> Zarith_shim.z -> unit validation_result

val rel_inv_slots_supported : rel_inv_map -> bool

type dlist_callee_spec =
| Mk_dlist_callee_spec of (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * bool) list * (Zarith_shim.z * Zarith_shim.z) list * (Zarith_shim.z * Zarith_shim.z) list * ((Zarith_shim.z * Zarith_shim.z) * bool) option * ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list * (Zarith_shim.z * Zarith_shim.z) option * (Zarith_shim.z * Zarith_shim.z) list * bool

val dcs_in_lists : dlist_callee_spec -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * bool) list

val dcs_in_raws : dlist_callee_spec -> (Zarith_shim.z * Zarith_shim.z) list

val dcs_in_frees : dlist_callee_spec -> (Zarith_shim.z * Zarith_shim.z) list

val dcs_in_node : dlist_callee_spec -> ((Zarith_shim.z * Zarith_shim.z) * bool) option

val dcs_out_lists : dlist_callee_spec -> ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list

val dcs_consumes_free : dlist_callee_spec -> (Zarith_shim.z * Zarith_shim.z) option

val dcs_promotes_raw : dlist_callee_spec -> (Zarith_shim.z * Zarith_shim.z) list

val dcs_mod_only_dlists : dlist_callee_spec -> bool

type rel_callee_summary =
| Mk_rel_callee_summary of Zarith_shim.z * bool * abs_val list * abs_val option * (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * int_repr) option * bool * (((Zarith_shim.z * Zarith_shim.z) * btype) * abs_val) list * (((Zarith_shim.z * Zarith_shim.z) * btype) * abs_val) list * Zarith_shim.z list * ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list * ptr_rel list * Zarith_shim.z list * dlist_callee_spec option

val rcs_id : rel_callee_summary -> Zarith_shim.z

val rcs_callable : rel_callee_summary -> bool

val rcs_arg_reqs : rel_callee_summary -> abs_val list

val rcs_ret_av : rel_callee_summary -> abs_val option

val rcs_ret_lin : rel_callee_summary -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * int_repr) option

val rcs_preserves_slots : rel_callee_summary -> bool

val rcs_in_slots : rel_callee_summary -> (((Zarith_shim.z * Zarith_shim.z) * btype) * abs_val) list

val rcs_out_slots : rel_callee_summary -> (((Zarith_shim.z * Zarith_shim.z) * btype) * abs_val) list

val rcs_mod_params : rel_callee_summary -> Zarith_shim.z list

val rcs_mod_frame_ranges : rel_callee_summary -> ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list

val rcs_in_rels : rel_callee_summary -> ptr_rel list

val rcs_in_cstrs : rel_callee_summary -> Zarith_shim.z list

val rcs_dlist_spec : rel_callee_summary -> dlist_callee_spec option

val lookup_rel_callee_summary : rel_callee_summary list -> Zarith_shim.z -> rel_callee_summary option

val nth_expr_opt : clight_expr list -> Zarith_shim.z -> clight_expr option

val nth_z_opt : Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z option

val rel_expr_eval_av : abs_env -> rel_bundle -> clight_expr -> abs_val

val rel_expr_ub_ok : abs_env -> rel_bundle -> clight_expr -> bool

val rel_ptr_arg_av : abs_env -> rel_bundle -> clight_expr -> abs_val

val rel_ptr_access_ok : abs_env -> rel_bundle -> dlist_state -> clight_expr -> btype -> bool

val dlist_var_is_valid_node : dlist_state -> Zarith_shim.z -> bool

val rel_load_result_av : flow_slot list -> dlist_state -> dlist_state -> Zarith_shim.z -> abs_val -> clight_expr -> btype -> abs_val

val slot_covered_by_frames : abs_env -> ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> flow_slot -> bool

val preserve_frame_slots : abs_env -> ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> flow_slot list -> flow_slot list

val mark_cstr_alias_nz : clight_expr -> bool -> cstr_byte_alias list -> cstr_byte_alias list

val propagate_cstr_alias_nz : abs_env -> ptr_rel list -> cstr_byte_alias list -> cstr_byte_alias list

val rel_transfer_branch_bool_cond : abs_env -> rel_bundle -> clight_expr -> bool -> rel_bundle

val rel_branch_bool_env : abs_env -> clight_expr -> bool -> abs_env

val rel_branch_cmp_can_refine : abs_env -> clight_expr -> clight_expr -> bool

val rel_cond_bool_typed : abs_env -> rel_bundle -> clight_expr -> bool

val check_rel_switch_cases : rel_inv_map -> rel_state -> clight_expr -> (Zarith_shim.z * Zarith_shim.z) list -> unit validation_result

val check_rel_call_args : abs_env -> rel_bundle -> clight_expr list -> abs_val list -> bool

val arg_base_var_opt : clight_expr -> Zarith_shim.z option

val arg_int_var_opt : int_repr -> clight_expr -> Zarith_shim.z option

val subst_param_ptr_rel : clight_expr list -> ptr_rel -> ptr_rel option

val check_call_rem_static : abs_env -> rel_bundle -> clight_expr list -> ptr_rel -> bool

val check_call_in_rels : abs_env -> rel_bundle -> clight_expr list -> ptr_rel list -> bool

val check_call_in_cstrs : rel_bundle -> clight_expr list -> Zarith_shim.z list -> bool

val arg_ptr_base_bid : abs_env -> rel_bundle -> clight_expr -> (Zarith_shim.z * Zarith_shim.z) option

val check_call_in_slots : abs_env -> rel_bundle -> flow_slot list -> clight_expr list -> (((Zarith_shim.z * Zarith_shim.z) * btype) * abs_val) list -> bool

val collect_mod_bids : abs_env -> rel_bundle -> clight_expr list -> Zarith_shim.z list -> Zarith_shim.z list option

val build_out_slots : abs_env -> rel_bundle -> clight_expr list -> (((Zarith_shim.z * Zarith_shim.z) * btype) * abs_val) list -> flow_slot list

val arg_ptr_const_off : clight_expr list -> Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val slot_disjoint_from_raws : abs_env -> clight_expr list -> (Zarith_shim.z * Zarith_shim.z) list -> flow_slot -> bool

val call_post_slots : abs_env -> rel_bundle -> flow_slot list -> dlist_state -> clight_expr list -> rel_callee_summary -> flow_slot list

val call_post_rel : rel_bundle -> clight_expr list -> rel_callee_summary -> rel_bundle

val apply_ret_lin : abs_env -> rel_bundle -> Zarith_shim.z -> clight_expr list -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * int_repr) option -> ptr_rel list

val check_and_apply_call_dlist : dlist_state -> clight_expr list -> rel_callee_summary -> dlist_state option

val check_cfg_node_rel : rel_callee_summary list -> alloc_plan_map -> rel_inv_map -> cfg_node -> unit validation_result

val check_cfg_nodes_rel : rel_callee_summary list -> alloc_plan_map -> rel_inv_map -> cfg_node list -> unit validation_result

val check_cfg_fixpoint_rel : cfg_func -> rel_state -> alloc_plan_map -> rel_callee_summary list -> rel_inv_map -> unit validation_result

type cfg_rel_module_entry =
| Mk_cfg_rel_mod_entry of Zarith_shim.z * Zarith_shim.z list * cfg_func * rel_state * alloc_plan_map * rel_inv_map * rel_callee_summary

val crme_id : cfg_rel_module_entry -> Zarith_shim.z

val crme_params : cfg_rel_module_entry -> Zarith_shim.z list

val crme_func : cfg_rel_module_entry -> cfg_func

val crme_init_state : cfg_rel_module_entry -> rel_state

val crme_alloc_plans : cfg_rel_module_entry -> alloc_plan_map

val crme_inv : cfg_rel_module_entry -> rel_inv_map

val crme_summary : cfg_rel_module_entry -> rel_callee_summary

val check_entry_in_slots : abs_env -> Zarith_shim.z list -> flow_slot list -> (((Zarith_shim.z * Zarith_shim.z) * btype) * abs_val) list -> bool

val instantiate_param_ptr_rel : Zarith_shim.z list -> ptr_rel -> ptr_rel option

val check_entry_rel_bundle : Zarith_shim.z list -> rel_bundle -> ptr_rel list -> Zarith_shim.z list -> bool

val check_entry_dlist : Zarith_shim.z list -> dlist_state -> dlist_callee_spec option -> bool

val check_return_lin_at_node : rel_state -> Zarith_shim.z list -> clight_expr -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * int_repr) option -> bool

val check_return_out_slots : abs_env -> Zarith_shim.z list -> rel_state -> (((Zarith_shim.z * Zarith_shim.z) * btype) * abs_val) list -> bool

val check_return_dlist : Zarith_shim.z list -> dlist_state -> rel_state -> dlist_callee_spec option -> bool

val check_rel_return_summary : abs_env -> Zarith_shim.z list -> dlist_state -> rel_inv_map -> rel_callee_summary -> cfg_node list -> bool

val cfg_rel_is_slot_preserving : rel_callee_summary list -> cfg_node list -> bool

val check_mod_frame_ranges_ok : abs_env -> Zarith_shim.z list -> rel_callee_summary list -> rel_inv_map -> ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> cfg_node list -> bool

val check_dcs_mod_only_dlists : rel_callee_summary list -> rel_inv_map -> dlist_callee_spec option -> cfg_node list -> bool

val check_mod_params_ok : abs_env -> Zarith_shim.z list -> rel_callee_summary list -> rel_inv_map -> Zarith_shim.z list -> cfg_node list -> bool

val param_av_bids : abs_env -> Zarith_shim.z list -> Zarith_shim.z list

val entry_allocs_disjoint_params : abs_env -> Zarith_shim.z list -> cfg_node list -> bool

val av_ptr_in_bids_b : Zarith_shim.z list -> abs_val -> bool

val summary_ptrs_in_params : abs_env -> Zarith_shim.z list -> rel_callee_summary -> bool

val check_cfg_module_rel_aux : rel_callee_summary list -> cfg_rel_module_entry list -> unit validation_result

val check_cfg_module_rel : cfg_rel_module_entry list -> unit validation_result

val z_in_list_b : Zarith_shim.z -> Zarith_shim.z list -> bool

val var_cfg_id : Zarith_shim.z -> Zarith_shim.z

val tmp_cfg_id : Zarith_shim.z -> Zarith_shim.z

val max_id_expr : clight_expr -> Zarith_shim.z

val max_id_expr_list : clight_expr list -> Zarith_shim.z

val max_id_stmt : clight_stmt -> Zarith_shim.z

val max_id_zlist : Zarith_shim.z list -> Zarith_shim.z

val max_id_bindings : (Zarith_shim.z * btype) list -> Zarith_shim.z

val max_id_func : Zarith_shim.z list -> clight_function -> Zarith_shim.z

val fresh_tmp_base : Zarith_shim.z list -> clight_function -> Zarith_shim.z

val is_agg_btype : btype -> bool

val collect_addr_taken_expr : clight_expr -> Zarith_shim.z list

val collect_addr_taken_lval : clight_expr -> Zarith_shim.z list

val collect_addr_taken_exprs : clight_expr list -> Zarith_shim.z list

val collect_addr_taken_stmt : clight_stmt -> Zarith_shim.z list

val collect_agg_vars : (Zarith_shim.z * btype) list -> Zarith_shim.z list

val collect_mem_vars : Zarith_shim.z list -> clight_function -> Zarith_shim.z list

val is_mem_var : Zarith_shim.z list -> Zarith_shim.z -> bool

type lower_config =
| Mk_lower_config of cil_machdep * comp_desc list * Zarith_shim.z list * Zarith_shim.z list * Zarith_shim.z list

val lc_machdep : lower_config -> cil_machdep

val lc_composites : lower_config -> comp_desc list

val lc_global_vars : lower_config -> Zarith_shim.z list

val lc_pure_externs : lower_config -> Zarith_shim.z list

val lc_verified_callees : lower_config -> Zarith_shim.z list

type lower_state =
| Mk_lower_state of Zarith_shim.z * Zarith_shim.z * cfg_node list

val ls_next_pc : lower_state -> Zarith_shim.z

val ls_next_tmp : lower_state -> Zarith_shim.z

val ls_nodes : lower_state -> cfg_node list

val alloc_pc : lower_state -> Zarith_shim.z * lower_state

val alloc_tmp : lower_state -> Zarith_shim.z * lower_state

val emit_node : Zarith_shim.z -> cfg_instr -> lower_state -> lower_state

val retype_ptr : clight_expr -> btype -> clight_expr

val add_byte_offset : clight_expr -> Zarith_shim.z -> btype -> clight_expr

val is_idempotent_cast_btype : btype -> bool

val cast_for_assign : clight_expr -> btype -> clight_expr

val btype_composites_closed_b : comp_desc list -> btype -> bool

val is_float_binop_ok : bbinop -> bool

val check_binop_types : bbinop -> btype -> btype -> btype -> bool

val resolve_field_addr : comp_desc list -> clight_expr -> btype -> Zarith_shim.z -> btype -> (clight_expr * btype) validation_result

val lower_expr : lower_config -> Zarith_shim.z list -> clight_expr -> lower_state -> ((clight_expr * ((Zarith_shim.z * clight_expr) * btype) list) * lower_state) validation_result

val lower_lval_addr : lower_config -> Zarith_shim.z list -> clight_expr -> lower_state -> (((clight_expr * btype) * ((Zarith_shim.z * clight_expr) * btype) list) * lower_state) validation_result

val lower_expr_list : lower_config -> Zarith_shim.z list -> clight_expr list -> lower_state -> ((clight_expr list * ((Zarith_shim.z * clight_expr) * btype) list) * lower_state) validation_result

val emit_loads : Zarith_shim.z -> ((Zarith_shim.z * clight_expr) * btype) list -> lower_state -> Zarith_shim.z * lower_state

val is_branch_cmp_ty : btype -> bool

val emit_branch : Zarith_shim.z -> clight_expr -> Zarith_shim.z -> Zarith_shim.z -> lower_state -> lower_state

val switch_cases_valid : Zarith_shim.z list -> bool -> (Zarith_shim.z option * clight_stmt) list -> bool

val alloc_n_pcs : __ -> 'a1 list -> lower_state -> Zarith_shim.z list * lower_state

val build_switch_targets : (Zarith_shim.z option * clight_stmt) list -> Zarith_shim.z list -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list * Zarith_shim.z

val lower_mem_store : lower_config -> Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z -> clight_expr -> clight_expr -> lower_state -> lower_state validation_result

val is_skip_stmt : clight_stmt -> bool

val lower_stmt : lower_config -> Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option -> clight_stmt -> lower_state -> lower_state validation_result

val lower_clight_function : lower_config -> abs_env -> clight_function -> cfg_func validation_result

val ae_keys_aux : Zarith_shim.z list -> abs_env -> Zarith_shim.z list

val ae_canonical_rocq : abs_env -> abs_env

val av_max_base : abs_val -> Zarith_shim.z

val ae_max_base : abs_env -> Zarith_shim.z

val hints_max_base : (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z

val nodup_z_b : Zarith_shim.z list -> bool

val is_list_item_comp_b : comp_desc list -> Zarith_shim.z -> bool

val is_list_comp_b : comp_desc list -> Zarith_shim.z -> bool

val insert_z_sorted : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val sort_z_asc : Zarith_shim.z list -> Zarith_shim.z list

val embedded_list_offsets_fn : comp_desc list -> Zarith_shim.z -> Zarith_shim.z list

val is_dlist_struct_b : comp_desc list -> btype -> bool

val is_agg_struct_or_union : btype -> bool

val collect_alloc_vars : Zarith_shim.z list -> (Zarith_shim.z * btype) list -> (Zarith_shim.z * btype) list

val lookup_base_hint : (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> Zarith_shim.z option

val build_embedded_parts : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z -> ((Zarith_shim.z * Zarith_shim.z) * dlist_alloc_part) list * Zarith_shim.z

val build_var_alloc_parts : comp_desc list -> bool -> btype -> Zarith_shim.z -> Zarith_shim.z -> ((Zarith_shim.z * Zarith_shim.z) * dlist_alloc_part) list * Zarith_shim.z

val max_pc_nodes : Zarith_shim.z -> cfg_node list -> Zarith_shim.z

val build_prologue_aux : cil_machdep -> comp_desc list -> (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z list -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * btype) list -> ((Zarith_shim.z * cfg_node list) * alloc_plan_map) validation_result

val lower_clight_function_with_prologue : lower_config -> abs_env -> (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> clight_function -> (cfg_func * alloc_plan_map) validation_result

val av_wf_b : abs_val -> bool

val ae_wf_b : abs_env -> bool

val flow_slot_entry_wf_b : flow_slot -> bool

val ptr_rel_entry_wf_b : ptr_rel -> bool

val rel_bundle_entry_wf_b : rel_bundle -> bool

val dlist_entry_wf_b : dlist_state -> bool

val check_alloc_nodes_fresh_aux : abs_env -> flow_slot list -> Zarith_shim.z list -> cfg_node list -> bool

val check_alloc_nodes_fresh : abs_env -> flow_slot list -> cfg_node list -> bool

val node_pc_exists_b : Zarith_shim.z -> cfg_node list -> bool

val build_init_state : Zarith_shim.z -> cfg_node list -> abs_env -> flow_slot list -> rel_bundle -> dlist_state -> (cfg_func * rel_state) validation_result

type eo_var_meta =
| Mk_eo_var_meta of Zarith_shim.z * bool * bool * bool * bool

val eov_id : eo_var_meta -> Zarith_shim.z

val eov_is_global : eo_var_meta -> bool

val eov_addr_taken : eo_var_meta -> bool

val eov_is_temp : eo_var_meta -> bool

val eov_volatile : eo_var_meta -> bool

val eo_lookup_var : eo_var_meta list -> Zarith_shim.z -> eo_var_meta option

val eo_is_unaliased_local : eo_var_meta list -> Zarith_shim.z -> bool

val eo_is_cil_temp : eo_var_meta list -> Zarith_shim.z -> bool

val eo_in_zlist : Zarith_shim.z -> Zarith_shim.z list -> bool

val eo_expr_has_volatile : clight_expr -> bool

val eo_strip_casts : clight_expr -> clight_expr

val eo_is_const_int_like : clight_expr -> bool

val eo_const_int_val : clight_expr -> Zarith_shim.z option

val eo_expr_uses_var_or_temp : Zarith_shim.z -> clight_expr -> bool

val eo_expr_uses_temp : Zarith_shim.z -> clight_expr -> bool

val eo_expr_is_pure_local : eo_var_meta list -> clight_expr -> bool

val eo_is_nonvol_struct_btype : btype -> bool

val eo_struct_field_path : clight_expr -> (clight_expr * Zarith_shim.z list) option

val eo_field_paths_disjoint : Zarith_shim.z list -> Zarith_shim.z list -> bool

val eo_is_local_struct_cell : eo_var_meta list -> clight_expr -> bool

val eo_is_mem_struct_cell : eo_var_meta list -> clight_expr -> bool

val eo_cell_root_id : clight_expr -> (Zarith_shim.z * Zarith_shim.z list) option

val eo_mem_cell_root : clight_expr -> (clight_expr * Zarith_shim.z list) option

val eo_is_ptr_scalar_btype : btype -> bool

val eo_is_inc_or_dec_op : bbinop -> bool

val eo_is_incdec_assign : clight_expr -> clight_expr -> bool

val eo_cell_root_typed : clight_expr -> ((Zarith_shim.z * btype) * Zarith_shim.z list) option

val eo_local_cells_disjoint : eo_var_meta list -> clight_expr -> clight_expr -> bool

val eo_cells_disjoint_uncond : eo_var_meta list -> clight_expr -> clight_expr -> bool

val eo_expr_disjoint_from_cell : eo_var_meta list -> clight_expr -> clight_expr -> bool

val eo_pairwise_disjoint_uncond : eo_var_meta list -> clight_expr list -> bool

type eo_rule_tag =
| EORuleNone
| EORuleSinglePostInc
| EORuleSinglePreInc
| EORuleDualPostIncUncond
| EORuleDualPostIncCondSep
| EORuleChainedConstDisjoint
| EORulePureCallPair
| EORulePreIncAssignCondSep
| EORulePreIncCallArgCondSep

val eo_rule_tag_eqb : eo_rule_tag -> eo_rule_tag -> bool

val check_eo_single_postinc : eo_var_meta list -> clight_stmt list -> bool

val check_eo_single_preinc : eo_var_meta list -> clight_stmt list -> bool

val eo_match_postinc_ptr : eo_var_meta list -> clight_stmt -> clight_stmt -> (Zarith_shim.z * clight_expr) option

val check_eo_dual_postinc_uncond : eo_var_meta list -> clight_stmt list -> bool

val check_eo_dual_postinc_cond_sep : eo_var_meta list -> clight_stmt list -> bool

val eo_collect_same_const_dsts : eo_var_meta list -> Zarith_shim.z -> clight_stmt list -> clight_expr list option

val check_eo_chained_const_disjoint : eo_var_meta list -> clight_stmt list -> bool

val check_eo_pure_call_pair : eo_var_meta list -> Zarith_shim.z list -> clight_stmt list -> bool

val check_eo_preinc_assign_cond_sep : eo_var_meta list -> clight_stmt list -> bool

val check_eo_preinc_call_arg_cond_sep : eo_var_meta list -> clight_stmt list -> bool

val classify_eval_order_seq : eo_var_meta list -> Zarith_shim.z list -> bool -> clight_stmt list -> eo_rule_tag

val check_eval_order_seq_uncond : eo_var_meta list -> Zarith_shim.z list -> clight_stmt list -> bool

val api_x86_64_cil_machdep : cil_machdep

val api_x86_64_compcert_cfg : compcert_target_cfg

val api_aarch64_cil_machdep : cil_machdep

val api_aarch64_compcert_cfg : compcert_target_cfg

val api_riscv64_cil_machdep : cil_machdep

val api_riscv64_compcert_cfg : compcert_target_cfg

val api_error_code : bridge_error -> Zarith_shim.z

val api_error_detail : bridge_error -> Zarith_shim.z

val api_check_machdep : cil_machdep -> compcert_target_cfg -> unit validation_result

val api_check_composite_env : comp_desc list -> comp_desc list -> unit validation_result

val api_cil_sizeof : cil_machdep -> comp_desc list -> btype -> Zarith_shim.z

val api_cil_alignof : cil_machdep -> comp_desc list -> btype -> Zarith_shim.z

val api_validate_type : btype -> btype -> unit validation_result

val api_validate_lval : temp_map -> cil_lval -> clight_expr -> unit validation_result

val norm_clight_fn_for_cil : cil_function -> clight_function -> clight_function

val norm_clight_prog_for_cil : cil_program -> clight_program -> clight_program

val api_validate_expr : temp_map -> cil_expr -> clight_expr -> unit validation_result

val api_validate_stmt : temp_map -> cil_stmt -> clight_stmt -> temp_map validation_result

val api_validate_global : global_var_desc -> global_var_desc -> unit validation_result

val api_validate_function : cil_function -> clight_function -> unit validation_result

val api_validate_program : cil_program -> clight_program -> unit validation_result

val api_validate_program_tierc : Zarith_shim.z list -> cil_program -> clight_program -> unit validation_result

val api_validate_unreferenced_cil_only_static : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> cil_function list -> global_var_desc list -> bool

val check_all_tus_valid_tierb : cil_machdep -> compcert_target_cfg -> Zarith_shim.z -> tu_unit list -> unit validation_result

val api_validate_multi_tu : sym_sig list -> tu_unit list -> unit validation_result

val api_check_id_bijection : (Zarith_shim.z -> bridge_error) -> id_binding list -> unit validation_result

val api_check_tu_id_agreement : (Zarith_shim.z -> bridge_error) -> id_binding list -> id_binding list -> unit validation_result

val api_check_tu_ids_covered : id_binding list -> id_binding list -> tu_unit list -> unit validation_result

val api_validate_extern_spec_table : id_binding list -> extern_spec_entry list -> sym_sig list validation_result

val api_validate_multi_tu_checked : id_binding list -> id_binding list -> id_binding list list -> id_binding list list -> extern_spec_entry list -> tu_unit list -> unit validation_result

val api_norm_cil_body : btype -> cil_stmt -> cil_stmt

val api_norm_clight_body : clight_stmt -> clight_stmt

val api_abs_eval_expr : abs_env -> clight_expr -> abs_val

val api_abs_expr_ub_free : abs_env -> clight_expr -> bool

val api_check_cfg_fixpoint : cfg_func -> inv_map -> unit validation_result

val api_check_cfg_fixpoint_ext : cfg_func -> mem_slot_inv list -> callee_summary list -> inv_map -> unit validation_result

val api_check_cfg_module : cfg_module_entry list -> unit validation_result

val api_check_cfg_fixpoint_flow : cfg_func -> flow_slot list -> callee_summary list -> flow_inv_map -> unit validation_result

val api_check_cfg_module_flow : cfg_flow_module_entry list -> unit validation_result

val api_check_cfg_fixpoint_rel : cfg_func -> rel_state -> alloc_plan_map -> rel_callee_summary list -> rel_inv_map -> unit validation_result

val api_check_cfg_module_rel : cfg_rel_module_entry list -> unit validation_result

val api_collect_addr_taken_stmt : clight_stmt -> Zarith_shim.z list

val api_lower_clight_function : lower_config -> abs_env -> clight_function -> cfg_func validation_result

val api_is_list_item_comp : comp_desc list -> Zarith_shim.z -> bool

val api_is_list_comp : comp_desc list -> Zarith_shim.z -> bool

val api_embedded_list_offsets : comp_desc list -> Zarith_shim.z -> Zarith_shim.z list

val api_lower_clight_function_with_prologue : lower_config -> abs_env -> (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> clight_function -> (cfg_func * alloc_plan_map) validation_result

val api_build_init_state : Zarith_shim.z -> cfg_node list -> abs_env -> flow_slot list -> rel_bundle -> dlist_state -> (cfg_func * rel_state) validation_result

val api_x86_64_archi_spec : compcert_archi_spec

val api_aarch64_archi_spec : compcert_archi_spec

val api_riscv64_archi_spec : compcert_archi_spec

val api_check_archi_spec : compcert_archi_spec -> compcert_archi_spec -> unit validation_result

val api_check_eval_order_seq_uncond : eo_var_meta list -> Zarith_shim.z list -> clight_stmt list -> bool

val api_validate_strlit : strlit_desc -> strlit_desc -> unit validation_result

val api_validate_strlit_list : strlit_desc list -> strlit_desc list -> unit validation_result

val api_validate_strlit_global : global_var_desc -> global_var_desc -> unit validation_result

val api_validate_extern_array_decl : global_var_desc -> global_var_desc -> unit validation_result

val api_validate_union_global : bool -> cil_machdep -> comp_desc list -> global_var_desc -> global_var_desc -> unit validation_result

val api_stage48_audited_libc_catalogue : bool -> bool -> Zarith_shim.z -> audited_libc_template list

val api_lookup_audited_libc_template : bool -> bool -> Zarith_shim.z -> Zarith_shim.z list -> audited_libc_template option

val api_validate_extern_spec_table_audited : bool -> bool -> Zarith_shim.z -> id_binding list -> extern_spec_entry list -> sym_sig list validation_result

val api_validate_indirect_call_sig : btype -> btype -> unit validation_result

val api_validate_struct_pass_param : comp_desc list -> comp_desc list -> btype -> btype -> unit validation_result

val api_validate_struct_return_lowering : comp_desc list -> comp_desc list -> cil_function -> clight_function -> unit validation_result

val api_validate_wstrlit_global : global_var_desc -> global_var_desc -> unit validation_result

val api_check_bf_member_wf : bf_member_desc -> unit validation_result

val api_check_composite_env_bf : bf_comp_desc list -> bf_comp_desc list -> unit validation_result

val api_validate_bf_access : bf_comp_desc list -> bf_comp_desc list -> btype -> Zarith_shim.z -> Zarith_shim.z -> btype -> btype -> unit validation_result

val api_validate_expr_bf : bf_comp_desc list -> bf_comp_desc list -> temp_map -> cil_expr -> clight_expr -> unit validation_result

val api_validate_lval_bf : bf_comp_desc list -> bf_comp_desc list -> temp_map -> cil_lval -> clight_expr -> unit validation_result

val api_tierd_audited_vararg_libc_catalogue : bool -> bool -> bool -> Zarith_shim.z -> audited_vararg_libc_template list

val api_lookup_audited_vararg_libc_template : bool -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z list -> audited_vararg_libc_template option

val api_validate_vararg_extern_table_audited : bool -> bool -> bool -> Zarith_shim.z -> id_binding list -> vararg_extern_spec_entry list -> bfunsig list validation_result

val api_check_vararg_sigs_pair : bfunsig list -> bfunsig list -> unit validation_result

val api_validate_vararg_call_bf : bf_comp_desc list -> bf_comp_desc list -> bfunsig list -> bfunsig list -> temp_map -> Zarith_shim.z option -> cil_expr -> cil_expr list -> Zarith_shim.z option -> clight_expr -> clight_expr list -> temp_map validation_result

val api_validate_function_bf_va : bf_comp_desc list -> bf_comp_desc list -> bfunsig list -> bfunsig list -> comp_desc list -> comp_desc list -> cil_function -> clight_function -> unit validation_result

val api_validate_function_tierd_pair : bool -> global_var_desc list -> bf_comp_desc list -> bf_comp_desc list -> bfunsig list -> bfunsig list -> comp_desc list -> comp_desc list -> cil_function -> clight_function -> unit validation_result

val api_check_all_bf_composites_compat : bf_comp_desc list list -> unit validation_result

val api_validate_program_tierd : Zarith_shim.z list -> bf_comp_desc list -> bf_comp_desc list -> bfunsig list -> bfunsig list -> cil_program -> clight_program -> unit validation_result

val api_validate_multi_tu_checked_vararg : bool -> bool -> bool -> Zarith_shim.z -> id_binding list -> id_binding list -> id_binding list list -> id_binding list list -> extern_spec_entry list -> vararg_extern_spec_entry list -> tu_unit list -> bfunsig list validation_result

val api_norm_cil_stmt_tierd : global_var_desc list -> btype -> cil_stmt -> cil_stmt

val api_norm_clight_stmt_tierd : btype -> clight_stmt -> clight_stmt
