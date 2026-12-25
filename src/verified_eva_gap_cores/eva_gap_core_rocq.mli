
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



module Nat :
 sig
  val leb : int -> int -> bool

  val max : int -> int -> int
 end

module Pos :
 sig
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val of_succ_nat : int -> Zarith_shim.z
 end

module Coq_Pos :
 sig
  type mask = Pos.mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  val succ_double_mask : mask -> mask

  val double_mask : mask -> mask

  val double_pred_mask : Zarith_shim.z -> mask

  val sub_mask : Zarith_shim.z -> Zarith_shim.z -> mask

  val sub_mask_carry : Zarith_shim.z -> Zarith_shim.z -> mask

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val size_nat : Zarith_shim.z -> int

  val gcdn : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
 end

module N :
 sig
  val coq_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
 end

module Z :
 sig
  val of_nat : int -> Zarith_shim.z

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

val qopp : q -> q

type itv = { min : Zarith_shim.z option; max0 : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

val min_le_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val max_ge_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val min_is_lower : Zarith_shim.z option -> Zarith_shim.z option -> bool

val max_is_greater : Zarith_shim.z option -> Zarith_shim.z option -> bool

val min_min :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val max_max :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val round_up_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_down_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val top : itv

val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val make_or_bottom :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> itv or_bottom

val mem : Zarith_shim.z -> itv -> bool

val rem_is_included :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val is_included : itv -> itv -> bool

val euclid_ext_aux :
  Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z)

val euclid_ext :
  Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z)

val join : itv -> itv -> itv

val compute_first_common :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val compute_last_common :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val narrow : itv -> itv -> itv or_bottom

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

type flt = binary_float

val flt_zero : Zarith_shim.z -> Zarith_shim.z -> bool -> flt

val flt_pos_zero : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_is_nan : Zarith_shim.z -> Zarith_shim.z -> flt -> bool

val flt_total_compare : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> int

val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

type fval =
| FNaN
| FItv of flt * flt * bool

type 'a or_bottom0 =
| Bottom0
| Value0 of 'a

val singleton : Zarith_shim.z -> Zarith_shim.z -> flt -> fval

val contains_pos_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

type int_set = Zarith_shim.z list

type ival =
| ISet of int_set
| IFloat32 of fval
| IFloat64 of fval
| ITop of itv

type base_id = Zarith_shim.z

val base_null : base_id

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type cval =
| CVTop of base_set * origin
| CVMap of (base_id * ival) list

val map_lookup : base_id -> (base_id * ival) list -> ival option

type binop =
| BPlusA
| BMinusA
| BMult
| BDiv
| BMod
| BShiftlt
| BShiftrt
| BBAnd
| BBOr
| BBXor
| BLt
| BGt
| BLe
| BGe
| BEq
| BNe
| BPlusPI of Zarith_shim.z
| BMinusPI of Zarith_shim.z
| BMinusPP of Zarith_shim.z

val is_insert : Zarith_shim.z -> int_set -> int_set

val is_mem : Zarith_shim.z -> int_set -> bool

val is_union : int_set -> int_set -> int_set

val is_included0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool

val join0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val narrow0 :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom0

val iv_bottom : ival

val iv_top : ival

val iv_is_bottom : ival -> bool

val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool

val sorted_union :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_inter :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_subset_b : Zarith_shim.z list -> Zarith_shim.z list -> bool

val bs_union : base_set -> base_set -> base_set

val cv_map_filter :
  (base_id -> bool) -> (base_id * ival) list -> (base_id * ival) list

val cv_map_bases_list : (base_id * ival) list -> base_id list

val cv_map_bases : (base_id * ival) list -> base_set

val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val int_set_to_itv : int_set -> itv

val iv_is_included : ival -> ival -> bool

val cv_lat_iv_join : Zarith_shim.z -> ival -> ival -> ival option

val iv_narrow : ival -> ival -> ival

val cv_map_merge_opt :
  (ival -> ival -> ival option) -> (base_id * ival) list -> (base_id * ival)
  list -> (base_id * ival) list option

val cv_join : Zarith_shim.z -> cval -> cval -> cval

type abs_range = { ar_base : base_id; ar_start : Zarith_shim.z;
                   ar_size : Zarith_shim.z }

val cval_add_base_ival : Zarith_shim.z -> base_id -> ival -> cval -> cval

val cval_find_base : base_id -> cval -> ival

val ival_shift_const : Zarith_shim.z -> Zarith_shim.z -> ival -> ival

val iv_equal : ival -> ival -> bool

val cval_remove_base : base_id -> cval -> cval

val fixed_convert_abs_targets :
  abs_range list -> Zarith_shim.z -> (base_id * Zarith_shim.z) list

val bits_convert_set_targets :
  Zarith_shim.z -> abs_range list -> Zarith_shim.z list -> cval -> cval

val bits_convert_itv_one :
  Zarith_shim.z -> abs_range list -> ival -> cval -> abs_range -> cval

val bits_convert_absolute_addresses :
  Zarith_shim.z -> abs_range list -> cval -> cval

type ctype_shape =
| TScalar of Zarith_shim.z
| TArrayShape of ctype_shape * Zarith_shim.z
| TStructShape of ctype_fields
| TUnionShape of ctype_fields
and ctype_fields =
| CTFNil
| CTFCons of ctype_shape * ctype_fields

val ctype_shape_bits : ctype_shape -> Zarith_shim.z

val ctype_fields_sum : ctype_fields -> Zarith_shim.z

val ctype_fields_max : ctype_fields -> Zarith_shim.z

val final_empty_struct_exact : ctype_shape -> bool

val final_empty_struct_last : ctype_fields -> bool

val fixed_base_alignof_abs : Zarith_shim.z -> Zarith_shim.z

type thread_id = Zarith_shim.z

type mutex_state = { ms_owner : thread_id option; ms_valid : bool }

val fixed_pthread_mutex_trylock : bool -> mutex_state -> Zarith_shim.z list

val fixed_pthread_join_ret : cval -> cval

type inout_state = { io_over_out : int_set; io_over_in : int_set;
                     io_under_out : int_set; io_op_in : int_set }

val zset_diff : int_set -> int_set -> int_set

type sexp =
| SEConst of Zarith_shim.z
| SELval of Zarith_shim.z
| SEAddr of Zarith_shim.z
| SEBin of binop * sexp * sexp

val sexp_height : sexp -> int

val hce_height_limit : int

type hce_kill_kind =
| HCEModified
| HCEDeleted

val sexp_replace :
  hce_kill_kind -> Zarith_shim.z -> sexp -> sexp -> sexp option

val fixed_inout_assign :
  bool -> bool -> Zarith_shim.z -> inout_state -> inout_state

val fixed_inout_overwrite : int_set -> int_set -> inout_state -> inout_state

type domain_mode =
| DMDisabled
| DMEnabled
| DMRestricted of Zarith_shim.z

type pretty_res =
| PROk of Zarith_shim.z
| PRAssertFailure

val fixed_domain_mode_pretty : domain_mode -> pretty_res

val zpair_eqb :
  (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) -> bool

val zpair_mem :
  (Zarith_shim.z * Zarith_shim.z) -> (Zarith_shim.z * Zarith_shim.z) list ->
  bool

val z_max_list : Zarith_shim.z list -> Zarith_shim.z

val glue_fix_49 :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val glue_fix_55 :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val glue_fix_68 :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val glue_fix_69 : bool -> bool -> bool -> bool

type vertex_rationing_mode =
| VRMReturnSplit
| VRMStmtRation
| VRMNoRation

val glue_fix_69_v2 :
  bool -> bool -> bool -> bool -> bool * vertex_rationing_mode

val glue_fix_70 :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) ->
  bool * (Zarith_shim.z * Zarith_shim.z) list

val glue_fix_71 : Zarith_shim.z option list -> Zarith_shim.z list

val glue_fix_72 :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val glue_fix_73 : bool -> bool -> bool -> bool

val glue_fix_74_incl : bool -> bool -> bool

val glue_fix_74_join :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
  list

val glue_fix_75 :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) list

val alloc_temps_from :
  Zarith_shim.z -> Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z) list

val glue_fix_77 :
  Zarith_shim.z list -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list

val glue_fix_78 :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val glue_fix_79 :
  bool -> Zarith_shim.z -> Zarith_shim.z -> bool * Zarith_shim.z

val glue_fix_83 : bool -> bool -> bool

val glue_fix_87 : bool -> bool -> bool -> bool

val glue_fix_87_norm_bool : Zarith_shim.z -> Zarith_shim.z

type logic_scalar_kind =
| LSKInt of Zarith_shim.z * bool * bool
| LSKFloat of Zarith_shim.z
| LSKPtr
| LSKLInt
| LSKLReal
| LSKOther

val glue_fix_87_v2 : bool -> logic_scalar_kind -> logic_scalar_kind -> bool

type bool_cast_input =
| BCISet of Zarith_shim.z list
| BCIAbstract of bool * bool

val glue_fix_87_norm_bool_v2 : bool_cast_input -> Zarith_shim.z list

val glue_fix_88 : bool -> bool -> bool

val glue_fix_90 : bool -> bool -> bool

val glue_fix_94 : bool -> bool -> bool * bool

val glue_fix_95 :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val glue_fix_96 : bool -> bool -> Zarith_shim.z -> Zarith_shim.z

val glue_fix_100 : bool -> bool -> bool -> bool -> bool

val glue_fix_101 : Zarith_shim.z list -> bool -> Zarith_shim.z list

val glue_fix_103 :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val glue_fix_124 : bool -> bool -> bool -> Zarith_shim.z

type postcond_kf_kind =
| PKLeaf
| PKBody
| PKBuiltin
| PKUseSpec

val glue_fix_124_v2 : postcond_kf_kind -> bool -> bool -> Zarith_shim.z

val ascii_lower : Zarith_shim.z -> Zarith_shim.z

val numerors_classify_str_bytes : Zarith_shim.z list -> Zarith_shim.z

type num_literal =
| NLFinite of bool * Zarith_shim.z * bool * Zarith_shim.z
| NLInf of bool
| NLNaN
| NLInvalid

val z_pos_pow : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val scale_q_by_base_exp : Zarith_shim.z -> bool -> Zarith_shim.z -> q

val num_literal_to_q : num_literal -> q option

val numerors_rational_of_string_guard : num_literal -> (q * q) option

type rat_str_lit =
| RSLDec of bool * Zarith_shim.z * Zarith_shim.z
| RSLHex of bool * Zarith_shim.z * Zarith_shim.z
| RSLDecHugeExp of bool * Zarith_shim.z
| RSLDecTinyExp of bool * Zarith_shim.z
| RSLInvalid

val fixed_rational_of_string : rat_str_lit -> q option

type numerors_const_input =
| NCNonReal
| NCRealFloat of num_literal
| NCRealStr of Zarith_shim.z list * num_literal

type numerors_const_res =
| NCRTop
| NCRExactNoErr of q
| NCRExactWithRound of q

val numerors_eval_constant : numerors_const_input -> numerors_const_res

val api_base_alignof_abs : Zarith_shim.z -> Zarith_shim.z

val api_bits_convert_absolute :
  Zarith_shim.z -> abs_range list -> cval -> cval

val api_final_empty_struct : ctype_shape -> bool

val api_pthread_mutex_trylock : bool -> mutex_state -> Zarith_shim.z list

val api_pthread_join_ret : cval -> cval

val api_inout_assign :
  bool -> bool -> Zarith_shim.z -> inout_state -> inout_state

val api_inout_overwrite : int_set -> int_set -> inout_state -> inout_state

val api_domain_mode_pretty : domain_mode -> pretty_res

val api_sexp_replace :
  hce_kill_kind -> Zarith_shim.z -> sexp -> sexp -> sexp option

val api_glue_fix_49 :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val api_glue_fix_55 :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val api_glue_fix_68 :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val api_glue_fix_69 : bool -> bool -> bool -> bool

val api_glue_fix_69_v2 :
  bool -> bool -> bool -> bool -> bool * vertex_rationing_mode

val api_glue_fix_70 :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) ->
  bool * (Zarith_shim.z * Zarith_shim.z) list

val api_glue_fix_71 : Zarith_shim.z option list -> Zarith_shim.z list

val api_glue_fix_72 :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val api_glue_fix_73 : bool -> bool -> bool -> bool

val api_glue_fix_74 : bool -> bool -> bool

val api_glue_fix_74_join :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
  list

val api_glue_fix_75 :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) list

val api_glue_fix_77 :
  Zarith_shim.z list -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list

val api_glue_fix_78 :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val api_glue_fix_79 :
  bool -> Zarith_shim.z -> Zarith_shim.z -> bool * Zarith_shim.z

val api_glue_fix_83 : bool -> bool -> bool

val api_glue_fix_87 : bool -> bool -> bool -> bool

val api_glue_fix_87_v2 :
  bool -> logic_scalar_kind -> logic_scalar_kind -> bool

val api_glue_fix_87_norm_bool : Zarith_shim.z -> Zarith_shim.z

val api_glue_fix_87_norm_bool_v2 : bool_cast_input -> Zarith_shim.z list

val api_glue_fix_88 : bool -> bool -> bool

val api_glue_fix_90 : bool -> bool -> bool

val api_glue_fix_94 : bool -> bool -> bool * bool

val api_glue_fix_95 :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_glue_fix_96 : bool -> bool -> Zarith_shim.z -> Zarith_shim.z

val api_glue_fix_100 : bool -> bool -> bool -> bool -> bool

val api_glue_fix_101 : Zarith_shim.z list -> bool -> Zarith_shim.z list

val api_glue_fix_103 :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val api_glue_fix_124 : bool -> bool -> bool -> Zarith_shim.z

val api_glue_fix_124_v2 : postcond_kf_kind -> bool -> bool -> Zarith_shim.z

val api_numerors_eval_constant : numerors_const_input -> numerors_const_res

val api_rational_of_string : rat_str_lit -> q option
