
val implb : bool -> bool -> bool

val xorb : bool -> bool -> bool

val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2



val eqb : bool -> bool -> bool

module Nat :
 sig
  val eqb : int -> int -> bool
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

module Coq_Pos :
 sig
  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val pow : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val square : Zarith_shim.z -> Zarith_shim.z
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

module Coq_Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val sgn : Zarith_shim.z -> Zarith_shim.z

  val log2_up : Zarith_shim.z -> Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val nth : int -> 'a1 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

type ikind =
| IBool
| IChar
| ISChar
| IUChar
| IShort
| IUShort
| IInt
| IUInt
| ILong
| IULong
| ILongLong
| IULongLong

type fkind =
| FFloat
| FDouble
| FLongDouble

val ikind_eq_dec : ikind -> ikind -> bool

val fkind_eq_dec : fkind -> fkind -> bool

val ik_bits : ikind -> Zarith_shim.z

val ik_signed : ikind -> bool

val ik_min : ikind -> Zarith_shim.z

val ik_max : ikind -> Zarith_shim.z

val in_range : ikind -> Zarith_shim.z -> bool

val wrap : ikind -> Zarith_shim.z -> Zarith_shim.z

type ctype =
| CVoid
| CInt of ikind
| CBitField of ikind * Zarith_shim.z
| CEnum of ikind
| CFloat of fkind
| CPtr of ctype
| CArray of ctype * Zarith_shim.z option
| CFun of ctype * ctype list

type ltype =
| LInteger
| LReal
| LBoolean
| LC of ctype
| LVar of int
| LApp of int * ltype list
| LSet of ltype
| LArrow of ltype list * ltype

val is_c_integral : ctype -> bool

val is_c_float : ctype -> bool

val is_integral_ltype : ltype -> bool

val is_real_ltype : ltype -> bool

val is_arith_ltype : ltype -> bool

val ckind : ctype -> ikind option

val c_min : ctype -> Zarith_shim.z option

val c_max : ctype -> Zarith_shim.z option

val ctype_eqb : ctype -> ctype -> bool

val ltype_eqb : ltype -> ltype -> bool

type subst = (int * ltype) list

val lookup : subst -> int -> ltype option

val apply : subst -> ltype -> ltype

val occurs : int -> ltype -> bool

val lsize : ltype -> int

val bind : subst -> int -> ltype -> subst

val unify_fuel : int -> subst -> ltype -> ltype -> subst option

val unify : ltype -> ltype -> subst option

val is_instance : ltype -> ltype -> bool

type binop =
| OAdd
| OSub
| OMul
| ODiv
| OMod

type term =
| TK of Zarith_shim.z
| TV of int
| TNeg of term
| TBin of binop * term * term

type env = int -> Zarith_shim.z

val sem_binop : binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val teval : env -> term -> Zarith_shim.z

type rel =
| REq
| RNe
| RLt
| RLe
| RGt
| RGe

val sem_rel : rel -> Zarith_shim.z -> Zarith_shim.z -> bool

type pred =
| PT
| PF
| PRel of rel * term * term
| PAnd of pred * pred
| POr of pred * pred
| PXor of pred * pred
| PNot of pred
| PImp of pred * pred
| PIff of pred * pred
| PIf of pred * pred * pred
| PForall of int list * pred
| PExists of int list * pred
| PLet of int * term * pred

val upd : env -> int -> Zarith_shim.z -> env

val pand : pred -> pred -> pred

val por : pred -> pred -> pred

val pnot : pred -> pred

val pxor_upstream : pred -> pred -> pred

val pxor : pred -> pred -> pred

val pimplies : pred -> pred -> pred

val pif : pred -> pred -> pred -> pred

val piff : pred -> pred -> pred

val pforall : int list -> pred -> pred

val pexists : int list -> pred -> pred

val peval : env -> pred -> bool option

type fbop =
| FAdd
| FSub
| FMul
| FDiv
| FMod
| FBAnd
| FBOr
| FBXor
| FShl
| FShr
| FEq
| FNe
| FLe
| FGe
| FLt
| FGt
| FLAnd
| FLOr

type fuop =
| FNeg
| FBNot
| FLNot

type fterm =
| FK of Zarith_shim.z
| FVar of int
| FUn of fuop * fterm
| FBin of fbop * fterm * fterm

val b2z : bool -> Zarith_shim.z

val sem_fbop : fbop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val sem_fuop : fuop -> Zarith_shim.z -> Zarith_shim.z

val fsem : (int -> Zarith_shim.z) -> fterm -> Zarith_shim.z

val zediv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val zerem : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type fres =
| FCrash
| FVal of Zarith_shim.z option

val fold_bop_upstream : fbop -> Zarith_shim.z -> Zarith_shim.z -> fres

val fold_upstream : fterm -> fres

val fold_bop : fbop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val fold : fterm -> Zarith_shim.z option

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

val inject_Z : Zarith_shim.z -> q

val qeq_bool : q -> q -> bool

type spec_float =
| S754_zero of bool
| S754_infinity of bool
| S754_nan
| S754_finite of bool * Zarith_shim.z * Zarith_shim.z

val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val fexp : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val digits2_pos : Zarith_shim.z -> Zarith_shim.z

val zdigits2 : Zarith_shim.z -> Zarith_shim.z

val iter_pos : ('a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

type location =
| Loc_Exact
| Loc_Inexact of int

type shr_record = { shr_m : Zarith_shim.z; shr_r : bool; shr_s : bool }

val shr_1 : shr_record -> shr_record

val loc_of_shr_record : shr_record -> location

val shr_record_of_loc : Zarith_shim.z -> location -> shr_record

val shr :
  shr_record -> Zarith_shim.z -> Zarith_shim.z -> shr_record * Zarith_shim.z

val shr_fexp :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> location
  -> shr_record * Zarith_shim.z

val shl_align :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val new_location_even : Zarith_shim.z -> Zarith_shim.z -> location

val new_location_odd : Zarith_shim.z -> Zarith_shim.z -> location

val new_location : Zarith_shim.z -> Zarith_shim.z -> location

val sFdiv_core_binary :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) * location

val cond_incr : bool -> Zarith_shim.z -> Zarith_shim.z

val round_sign_DN : bool -> location -> bool

val round_sign_UP : bool -> location -> bool

val round_N : bool -> location -> bool

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

val sF2B : Zarith_shim.z -> Zarith_shim.z -> spec_float -> binary_float

type mode =
| Mode_NE
| Mode_ZR
| Mode_DN
| Mode_UP
| Mode_NA

val choice_mode : mode -> bool -> Zarith_shim.z -> location -> Zarith_shim.z

val overflow_to_inf : mode -> bool -> bool

val binary_overflow :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> spec_float

val binary_fit_aux :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> spec_float

val binary_round_aux :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> location -> spec_float

val shl_align_fexp :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val binary_round :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> spec_float

val binary_normalize :
  Zarith_shim.z -> Zarith_shim.z -> mode -> Zarith_shim.z -> Zarith_shim.z ->
  bool -> binary_float

type binary_float0 =
| B754_zero0 of bool
| B754_infinity0 of bool
| B754_nan0 of bool * Zarith_shim.z
| B754_finite0 of bool * Zarith_shim.z * Zarith_shim.z

val bSN2B' : Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float0

val binary_normalize0 :
  Zarith_shim.z -> Zarith_shim.z -> mode -> Zarith_shim.z -> Zarith_shim.z ->
  bool -> binary_float0

type binary32 = binary_float0

type binary64 = binary_float0

val bofZ : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float0

val pos_pow : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val bparse :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> binary_float0

type float = binary64

type float32 = binary32

module Float :
 sig
  val from_parsed : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> float
 end

module Float32 :
 sig
  val from_parsed : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> float32
 end

val q_of_mant_exp : bool -> Zarith_shim.z -> Zarith_shim.z -> q

val q_of_binary : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> q option

val q_of_double : float -> q option

val q_of_single : float32 -> q option

type lreal = { r_lit : q; r_suffixed : bool; r_lower : q; r_nearest : 
               q; r_upper : q; r_finite : bool }

val lit_denote : lreal -> q

val round_literal : fkind -> Zarith_shim.z -> Zarith_shim.z -> q option

val dec_value : Zarith_shim.z -> Zarith_shim.z -> q

val c_literal : fkind -> Zarith_shim.z -> Zarith_shim.z -> lreal

val acsl_suffixed_literal : fkind -> Zarith_shim.z -> Zarith_shim.z -> lreal

type cterm =
| CTInt of Zarith_shim.z
| CTReal of lreal
| CTCastI of ikind * Zarith_shim.z
| CTCastF of fkind * lreal
| CTCoerce of cterm

val denote : cterm -> q

type ltarget =
| ToInteger
| ToReal

val fits_in_int_upstream : ikind -> Zarith_shim.z -> bool

val is_exact_float_upstream : lreal -> bool

val numeric_coerce_upstream : ltarget -> cterm -> cterm

val fits_in_int : ikind -> Zarith_shim.z -> bool

val is_exact_float : lreal -> bool

val numeric_coerce : ltarget -> cterm -> cterm

val fits_in_width : bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool

val truncate_int_width :
  bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * bool

val fits_in_width_upstream :
  bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool

val truncate_int_width_upstream :
  bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * bool

val multichar_reduce_go :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val type_acsl_wchar :
  bool -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val type_acsl_wchar_upstream : Zarith_shim.z list -> Zarith_shim.z

val check_acsl_narrow_char_codes : Zarith_shim.z list -> bool

val check_acsl_narrow_char_codes_upstream : Zarith_shim.z list -> bool

type allocation =
| AllocAny
| Alloc of int list * int list

type assigns =
| WritesAny
| Writes of int list

type behavior = { b_name : int; b_assumes : int list; b_requires : int list;
                  b_post : (int * int) list; b_assigns : assigns;
                  b_alloc : allocation }

val list_eqb : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list -> bool

val pair_eqb : (int * int) -> (int * int) -> bool

val is_same_assigns : assigns -> assigns -> bool

val is_same_allocation : allocation -> allocation -> bool

val is_same_behavior_upstream : behavior -> behavior -> bool

val is_same_behavior : behavior -> behavior -> bool

val merge_ip_list : int list -> int list -> int list

val merge_post_cond : (int * int) list -> (int * int) list -> (int * int) list

val merge_assigns : assigns -> assigns -> assigns

val merge_allocation : allocation -> allocation -> allocation * bool

val merge_behavior_with :
  (behavior -> behavior -> bool) -> behavior -> behavior -> behavior * bool

val merge_behavior_upstream : behavior -> behavior -> behavior * bool

val merge_behavior : behavior -> behavior -> behavior * bool

type arg =
| AX of Zarith_shim.z
| AK of Zarith_shim.z

type hyp =
| HP of arg
| HTrue
| HFalse
| HLe of arg * arg
| HAnd of hyp * hyp
| HOr of hyp * hyp
| HXor of hyp * hyp
| HNot of hyp
| HImp of hyp * hyp
| HIff of hyp * hyp
| HIf of hyp * hyp * hyp

type concl =
| CP of arg
| CImp of hyp * concl
| CIf of hyp * concl * concl

type polarity =
| Pos
| Neg
| Both

val invert : polarity -> polarity

val var_ok : polarity -> bool

val check_hyp_upstream : polarity -> hyp -> bool

val check_main_hyp_upstream : hyp -> bool

val check_concl_upstream : concl -> bool

val check_def_upstream : concl list -> bool

val check_hyp : polarity -> hyp -> bool

val check_concl : concl -> bool

val check_def : concl list -> bool

val c_bits : ctype -> Zarith_shim.z option

val c_signed : ctype -> bool

val implicit_int_upstream : ctype -> ctype -> bool

val implicit_int : ctype -> ctype -> bool

val arith_promotion : ltype -> ltype option

val arith_join : ltype -> ltype -> ltype option

val arith_binop_type : ltype -> ltype -> ltype option

type cast_elab =
| ENoop
| ENeZero
| ETruncate
| EWrap of ikind
| EError

val elab_cast : bool -> ltype -> ltype -> cast_elab

type lval =
| VInt of Zarith_shim.z
| VBool of bool

val run_cast : cast_elab -> lval -> lval option

val is_ptr_or_array : ctype -> bool

val pointee : ctype -> ctype option

val type_ptr_sub_upstream : ctype -> ctype -> ltype option

val type_ptr_sub : ctype -> ctype -> ltype option

type binding =
| BLogic of int
| BC of int

type scope = { locals : (int * int) list; cvars : (int * int) list }

val assoc : int -> (int * int) list -> int option

val lookup0 : scope -> int -> binding option

val tsubst : int -> term -> term -> term

val psubst : int -> term -> pred -> pred

type label =
| LHere
| LOld
| LPre
| LPost
| LLoopEntry
| LLoopCurrent
| LInit

type clause_kind =
| KRequires
| KAssumes
| KEnsures
| KAssigns
| KExits
| KAssert
| KLoopInvariant
| KLemma

val label_ok : clause_kind -> label -> bool

val default_label : clause_kind -> label

val api_ik_min : ikind -> Zarith_shim.z

val api_ik_max : ikind -> Zarith_shim.z

val api_wrap : ikind -> Zarith_shim.z -> Zarith_shim.z

val api_in_range : ikind -> Zarith_shim.z -> bool

val api_unify : ltype -> ltype -> subst option

val api_is_instance : ltype -> ltype -> bool

val api_apply_subst : subst -> ltype -> ltype

val api_env_of_list : Zarith_shim.z list -> env

val api_teval : env -> term -> Zarith_shim.z

val api_peval : env -> pred -> bool option

val api_pand : pred -> pred -> pred

val api_por : pred -> pred -> pred

val api_pnot : pred -> pred

val api_pxor : pred -> pred -> pred

val api_pxor_upstream : pred -> pred -> pred

val api_pimplies : pred -> pred -> pred

val api_pif : pred -> pred -> pred -> pred

val api_piff : pred -> pred -> pred

val api_pforall : int list -> pred -> pred

val api_pexists : int list -> pred -> pred

val api_fold : fterm -> Zarith_shim.z option

val api_fold_upstream : fterm -> fres

val api_fsem : (int -> Zarith_shim.z) -> fterm -> Zarith_shim.z

val api_c_literal : fkind -> Zarith_shim.z -> Zarith_shim.z -> lreal

val api_suffixed_literal : fkind -> Zarith_shim.z -> Zarith_shim.z -> lreal

val api_denote : cterm -> q

val api_numeric_coerce : ltarget -> cterm -> cterm

val api_numeric_coerce_upstream : ltarget -> cterm -> cterm

val api_qeq : q -> q -> bool

val api_is_exact_float : lreal -> bool

val api_is_exact_float_upstream : lreal -> bool

val api_fits_in_int_width :
  bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_fits_in_int_width_upstream :
  bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_truncate_int_width :
  bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * bool

val api_truncate_int_width_upstream :
  bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * bool

val api_type_acsl_wchar :
  bool -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val api_type_acsl_wchar_upstream : Zarith_shim.z list -> Zarith_shim.z

val api_check_acsl_narrow_char_codes : Zarith_shim.z list -> bool

val api_check_acsl_narrow_char_codes_upstream : Zarith_shim.z list -> bool

val api_is_same_behavior : behavior -> behavior -> bool

val api_is_same_behavior_upstream : behavior -> behavior -> bool

val api_merge_behavior : behavior -> behavior -> behavior * bool

val api_merge_behavior_upstream : behavior -> behavior -> behavior * bool

val api_merge_allocation : allocation -> allocation -> allocation * bool

val api_check_def : concl list -> bool

val api_check_def_upstream : concl list -> bool

val api_implicit_int : ctype -> ctype -> bool

val api_implicit_int_upstream : ctype -> ctype -> bool

val api_arith_binop_type : ltype -> ltype -> ltype option

val api_elab_cast : bool -> ltype -> ltype -> cast_elab

val api_run_cast : cast_elab -> lval -> lval option

val api_type_ptr_sub : ctype -> ctype -> ltype option

val api_type_ptr_sub_upstream : ctype -> ctype -> ltype option

val api_lookup : scope -> int -> binding option

val api_psubst : int -> term -> pred -> pred

val api_label_ok : clause_kind -> label -> bool

val api_default_label : clause_kind -> label
