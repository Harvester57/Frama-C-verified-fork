
val xorb : bool -> bool -> bool

val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val compOpp : int -> int

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)



val eqb : bool -> bool -> bool

module Nat :
 sig
  val eqb : int -> int -> bool

  val leb : int -> int -> bool

  val ltb : int -> int -> bool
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

  val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

  val to_nat : Zarith_shim.z -> int

  val of_succ_nat : int -> Zarith_shim.z
 end

module Coq_Pos :
 sig
  val pred_N : Zarith_shim.z -> Zarith_shim.z

  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val div2 : Zarith_shim.z -> Zarith_shim.z

  val coq_lor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val square : Zarith_shim.z -> Zarith_shim.z

  val shiftr_nat : Zarith_shim.z -> int -> Zarith_shim.z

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
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Coq_Z :
 sig
  val to_nat : Zarith_shim.z -> int

  val of_nat : int -> Zarith_shim.z

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val iter : Zarith_shim.z -> ('a1 -> 'a1) -> 'a1 -> 'a1

  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool

  val log2_up : Zarith_shim.z -> Zarith_shim.z
 end

val z_lt_dec : Zarith_shim.z -> Zarith_shim.z -> bool

val z_le_dec : Zarith_shim.z -> Zarith_shim.z -> bool

val z_le_gt_dec : Zarith_shim.z -> Zarith_shim.z -> bool

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val repeat : 'a1 -> int -> 'a1 list

val nth : int -> 'a1 list -> 'a1 -> 'a1

val nth_error : 'a1 list -> int -> 'a1 option

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val shift_nat : int -> Zarith_shim.z -> Zarith_shim.z

val shift_pos : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val two_power_nat : int -> Zarith_shim.z

val two_power_pos : Zarith_shim.z -> Zarith_shim.z

val two_p : Zarith_shim.z -> Zarith_shim.z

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

val ikind_eqb : ikind -> ikind -> bool

val fkind_eqb : fkind -> fkind -> bool

val all_ikinds : ikind list

type machdep = { md_size_short : Zarith_shim.z; md_size_int : Zarith_shim.z;
                 md_size_long : Zarith_shim.z;
                 md_size_longlong : Zarith_shim.z;
                 md_size_ptr : Zarith_shim.z; md_size_float : Zarith_shim.z;
                 md_size_double : Zarith_shim.z;
                 md_align_short : Zarith_shim.z; md_align_int : Zarith_shim.z;
                 md_align_long : Zarith_shim.z;
                 md_align_longlong : Zarith_shim.z;
                 md_align_ptr : Zarith_shim.z; md_align_float : Zarith_shim.z;
                 md_align_double : Zarith_shim.z; md_char_signed : bool;
                 md_little_endian : bool }

val x86_64 : machdep

val x86_32 : machdep

val ik_size : machdep -> ikind -> Zarith_shim.z

val ik_align : machdep -> ikind -> Zarith_shim.z

val ik_bits : machdep -> ikind -> Zarith_shim.z

val ik_signed : machdep -> ikind -> bool

val rank : ikind -> Zarith_shim.z

val unsigned_of : ikind -> ikind

val bits_min : Zarith_shim.z -> bool -> Zarith_shim.z

val bits_max : Zarith_shim.z -> bool -> Zarith_shim.z

val ik_min : machdep -> ikind -> Zarith_shim.z

val ik_max : machdep -> ikind -> Zarith_shim.z

val in_ik : machdep -> ikind -> Zarith_shim.z -> bool

val wrap_bits : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z

val conv_ik : machdep -> ikind -> Zarith_shim.z -> Zarith_shim.z

type atype =
| AInt of ikind
| ABit of ikind * Zarith_shim.z
| AFloat of fkind

val atype_eqb : atype -> atype -> bool

val is_integral : atype -> bool

val at_min : machdep -> atype -> Zarith_shim.z

val at_max : machdep -> atype -> Zarith_shim.z

val int_bits : machdep -> Zarith_shim.z

val promote_ik : machdep -> ikind -> ikind

val integer_promotion : machdep -> atype -> atype

val promoted_kind : machdep -> atype -> ikind

val uac_kinds : machdep -> ikind -> ikind -> ikind

val usual_arith_conv : machdep -> atype -> atype -> atype

val arith_conv_upstream : machdep -> ikind -> ikind -> ikind

val literal_candidates : bool -> bool -> Zarith_shim.z -> ikind list

val first_fit : machdep -> Zarith_shim.z -> ikind list -> ikind option

val literal_type :
  machdep -> Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> ikind option

val need_cast_upstream : atype -> atype -> bool

val conv_at : machdep -> atype -> Zarith_shim.z -> Zarith_shim.z

val range_included : machdep -> atype -> atype -> bool

val need_cast : machdep -> atype -> atype -> bool

val ternary_type : machdep -> atype -> atype -> atype

type unop =
| ONeg
| OBNot
| OLNot

type binop =
| OAdd
| OSub
| OMul
| ODiv
| OMod
| OShl
| OShr
| OBAnd
| OBOr
| OBXor
| OEq
| ONe
| OLt
| OGt
| OLe
| OGe
| OLAnd
| OLOr

type expr =
| EConst of Zarith_shim.z * ikind
| EVar of int * ikind
| EUn of unop * expr * ikind
| EBin of binop * expr * expr * ikind * ikind
| ECast of ikind * expr
| ECond of expr * expr * expr * ikind

type env = int -> Zarith_shim.z

val bool_z : bool -> Zarith_shim.z

val arith_result : machdep -> ikind -> Zarith_shim.z -> Zarith_shim.z option

val eval_unop :
  machdep -> unop -> ikind -> Zarith_shim.z -> Zarith_shim.z option

val shift_ok : machdep -> ikind -> Zarith_shim.z -> bool

val eval_binop :
  machdep -> binop -> ikind -> ikind -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z option

val eval : machdep -> env -> expr -> Zarith_shim.z option

val never_ub : expr -> bool

val is_mul : binop -> bool

val fold_strict : machdep -> binop -> expr -> expr -> ikind -> ikind -> expr

val fold_land : expr -> expr -> ikind -> ikind -> expr

val fold_lor : expr -> expr -> ikind -> ikind -> expr

val fold_bin : machdep -> binop -> expr -> expr -> ikind -> ikind -> expr

val const_fold : machdep -> expr -> expr

val shift_in_bounds : machdep -> ikind -> Zarith_shim.z -> bool

val kint_up : machdep -> ikind -> Zarith_shim.z -> expr

val is_zero_e : expr -> bool

val is_one_e : expr -> bool

val is_const_e : expr -> bool

val same_kind_consts : expr -> expr -> (Zarith_shim.z * Zarith_shim.z) option

val cmp_consts :
  machdep -> expr -> expr -> (Zarith_shim.z * Zarith_shim.z) option

val shift_consts :
  expr -> expr -> ((Zarith_shim.z * ikind) * Zarith_shim.z) option

val div_consts :
  machdep -> expr -> expr -> (Zarith_shim.z * Zarith_shim.z) option

val fold_bin_upstream :
  machdep -> binop -> expr -> expr -> ikind -> ikind -> expr

val const_fold_upstream : machdep -> expr -> expr

type cexp =
| CLit of Zarith_shim.z
| CNot of cexp
| CAnd of cexp * cexp
| COr of cexp * cexp

val cval : cexp -> Zarith_shim.z

val cond_const : cexp -> Zarith_shim.z option

type cshape =
| SConst of Zarith_shim.z
| SPure
| STemp

val cshape_upstream : cexp -> cshape

val cond_const_upstream : cexp -> Zarith_shim.z option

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

val sFcompare : spec_float -> spec_float -> int option

val cond_Zopp : bool -> Zarith_shim.z -> Zarith_shim.z

val new_location_even : Zarith_shim.z -> Zarith_shim.z -> location

val new_location_odd : Zarith_shim.z -> Zarith_shim.z -> location

val new_location : Zarith_shim.z -> Zarith_shim.z -> location

val sFdiv_core_binary :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) * location

type radix =
  Zarith_shim.z
  (* singleton inductive, whose constructor was Build_radix *)

val radix2 : radix

val iter_nat : ('a1 -> 'a1) -> int -> 'a1 -> 'a1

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

val b2SF : Zarith_shim.z -> Zarith_shim.z -> binary_float -> spec_float

val bcompare :
  Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float -> int option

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

type full_float =
| F754_zero of bool
| F754_infinity of bool
| F754_nan of bool * Zarith_shim.z
| F754_finite of bool * Zarith_shim.z * Zarith_shim.z

type binary_float0 =
| B754_zero0 of bool
| B754_infinity0 of bool
| B754_nan0 of bool * Zarith_shim.z
| B754_finite0 of bool * Zarith_shim.z * Zarith_shim.z

val b2BSN : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float

val fF2B : Zarith_shim.z -> Zarith_shim.z -> full_float -> binary_float0

val bsign : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> bool

val get_nan_pl :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z

val build_nan :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float0

val bSN2B' : Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float0

val bcompare0 :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float0 -> int
  option

val binary_normalize0 :
  Zarith_shim.z -> Zarith_shim.z -> mode -> Zarith_shim.z -> Zarith_shim.z ->
  bool -> binary_float0

val join_bits :
  Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val split_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  (bool * Zarith_shim.z) * Zarith_shim.z

val bits_of_binary_float :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z

val binary_float_of_bits_aux :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> full_float

val binary_float_of_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float0

type binary32 = binary_float0

val bits_of_b32 : binary32 -> Zarith_shim.z

type binary64 = binary_float0

val b64_of_bits : Zarith_shim.z -> binary64

val bits_of_b64 : binary64 -> Zarith_shim.z

val zeq : Zarith_shim.z -> Zarith_shim.z -> bool

val zlt : Zarith_shim.z -> Zarith_shim.z -> bool

val zle : Zarith_shim.z -> Zarith_shim.z -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val proj_sumbool : bool -> bool

val p_mod_two_p : Zarith_shim.z -> int -> Zarith_shim.z

val zshiftin : bool -> Zarith_shim.z -> Zarith_shim.z

val zzero_ext : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val zsign_ext : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val z_one_bits : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val p_is_power2 : Zarith_shim.z -> bool

val z_is_power2 : Zarith_shim.z -> Zarith_shim.z option

val zsize : Zarith_shim.z -> Zarith_shim.z

val default_nan_32 : bool * Zarith_shim.z

val float_conversion_default_nan : bool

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

module Wordsize_32 :
 sig
  val wordsize : int
 end

module Int :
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

  type int =
    Zarith_shim.z
    (* singleton inductive, whose constructor was mkint *)

  val intval : int -> Zarith_shim.z

  val coq_Z_mod_modulus : Zarith_shim.z -> Zarith_shim.z

  val unsigned : int -> Zarith_shim.z

  val signed : int -> Zarith_shim.z

  val repr : Zarith_shim.z -> int
 end

val bofZ : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float0

val zofB :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z option

val zofB_range :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val pos_pow : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val bparse :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> binary_float0

val bconv :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  (binary_float0 -> binary_float0) -> mode -> binary_float0 -> binary_float0

type float = binary64

type float32 = binary32

val cmp_of_comparison : comparison0 -> int option -> bool

val quiet_nan_64_payload : Zarith_shim.z -> Zarith_shim.z

val quiet_nan_32_payload : Zarith_shim.z -> Zarith_shim.z

val quiet_nan_32 : (bool * Zarith_shim.z) -> float32

val default_nan_0 : float32

module Float :
 sig
  val reduce_nan_payload : Zarith_shim.z -> Zarith_shim.z

  val to_single_nan : float -> float32

  val zero : float

  val compare : float -> float -> int option

  val cmp : comparison0 -> float -> float -> bool

  val to_single : float -> float32

  val to_int : float -> Int.int option

  val of_long : Int64.int -> float

  val from_parsed : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> float

  val to_bits : float -> Int64.int

  val of_bits : Int64.int -> float
 end

module Float32 :
 sig
  val of_double : float -> float32

  val of_long : Int64.int -> float32

  val from_parsed : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> float32

  val to_bits : float32 -> Int.int
 end

val fold_long_to_single : Zarith_shim.z -> float32

val fold_long_to_single_upstream : Zarith_shim.z -> float32

val fold_long_to_double : Zarith_shim.z -> float

val single_bits : float32 -> Zarith_shim.z

val double_bits : float -> Zarith_shim.z

val parse_hex_single : Zarith_shim.z -> Zarith_shim.z -> float32

val parse_hex_single_upstream : Zarith_shim.z -> Zarith_shim.z -> float32

val parse_hex_double : Zarith_shim.z -> Zarith_shim.z -> float

val bool_of_double : float -> Zarith_shim.z

val fold_double_to_int : float -> Zarith_shim.z option

val align_up : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type fdesc = { fd_size : Zarith_shim.z; fd_align : Zarith_shim.z;
               fd_bits : Zarith_shim.z option; fd_alignas : Zarith_shim.z }

val eff_align : bool -> fdesc -> Zarith_shim.z

val place : bool -> Zarith_shim.z -> fdesc -> Zarith_shim.z * Zarith_shim.z

val contrib_align : bool -> fdesc -> Zarith_shim.z

val layout_from :
  bool -> Zarith_shim.z -> fdesc list -> (Zarith_shim.z * Zarith_shim.z)
  list * Zarith_shim.z

val struct_align : bool -> Zarith_shim.z -> fdesc list -> Zarith_shim.z

val struct_end_bits : bool -> fdesc list -> Zarith_shim.z

val struct_size : bool -> Zarith_shim.z -> fdesc list -> Zarith_shim.z

val field_offsets : bool -> fdesc list -> (Zarith_shim.z * Zarith_shim.z) list

val member_bytes : fdesc -> Zarith_shim.z

val union_size : bool -> Zarith_shim.z -> fdesc list -> Zarith_shim.z

val place_upstream :
  bool -> Zarith_shim.z -> fdesc -> Zarith_shim.z * Zarith_shim.z

val layout_from_upstream :
  bool -> Zarith_shim.z -> fdesc list -> (Zarith_shim.z * Zarith_shim.z)
  list * Zarith_shim.z

val struct_size_upstream :
  bool -> Zarith_shim.z -> fdesc list -> Zarith_shim.z

val field_offsets_upstream :
  bool -> fdesc list -> (Zarith_shim.z * Zarith_shim.z) list

type otype =
| OScalar
| OArr of int * otype
| OStruct of otype list
| OUnion of otype list

type oval =
| VScalar of Zarith_shim.z
| VAgg of oval list
| VUnion of int option * oval

val zero0 : otype -> oval

type init =
| IExpr of Zarith_shim.z
| IBrace of (int list * init) list

val replace_nth : 'a1 list -> int -> 'a1 -> 'a1 list

val child_type : otype -> int -> otype option

val set_at :
  bool -> otype -> oval -> int list -> (otype -> oval -> oval option) -> oval
  option

val get_at : otype -> oval -> int list -> oval option

val elab : bool -> bool -> otype -> oval -> init -> oval option

val initialize : otype -> (int list * init) list -> oval option

val initialize_upstream : otype -> (int list * init) list -> oval option

type cglobal = { cg_const : bool; cg_volatile : bool;
                 cg_init : Zarith_shim.z list }

type rexp =
| RConst of Zarith_shim.z
| RVar of int
| RRead of int * rexp
| RAdd of rexp * rexp

val eval_r :
  cglobal list -> (int -> Zarith_shim.z) -> (int -> Zarith_shim.z) -> rexp ->
  Zarith_shim.z option

val subst : cglobal list -> rexp -> rexp

val subst_upstream : cglobal list -> rexp -> rexp

val sizeof_array :
  Zarith_shim.z -> bool -> Zarith_shim.z -> (Zarith_shim.z * int) option

val sizeof_array_upstream :
  Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> (Zarith_shim.z * int)
  option

val md_of : Zarith_shim.z -> machdep

val ik_of : Zarith_shim.z -> ikind

val index_of : ikind -> ikind list -> Zarith_shim.z -> Zarith_shim.z

val ik_code : ikind -> Zarith_shim.z

val at_of : Zarith_shim.z -> Zarith_shim.z -> atype

val at_code : atype -> Zarith_shim.z * Zarith_shim.z

val all_unops : unop list

val all_binops : binop list

val unop_of : Zarith_shim.z -> unop

val binop_of : Zarith_shim.z -> binop

val env_of : Zarith_shim.z list -> env

val fd_of :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) -> fdesc

val api_ik_size : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_ik_align : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_ik_signed : Zarith_shim.z -> Zarith_shim.z -> bool

val api_ik_min : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_ik_max : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_rank : Zarith_shim.z -> Zarith_shim.z

val api_conv_ik :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_in_ik : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_integer_promotion :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val api_usual_arith_conv :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val api_arith_conv_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_literal_type :
  Zarith_shim.z -> Zarith_shim.z -> bool -> bool -> Zarith_shim.z ->
  Zarith_shim.z option

val api_need_cast :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val api_need_cast_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_conv_at :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val api_ternary_type :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val api_eval_unop :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z option

val api_eval_binop :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_eval :
  Zarith_shim.z -> Zarith_shim.z list -> expr -> Zarith_shim.z option

val api_const_fold : Zarith_shim.z -> expr -> expr

val api_const_fold_upstream : Zarith_shim.z -> expr -> expr

val api_const_value : expr -> Zarith_shim.z option

val api_long_to_single_bits : Zarith_shim.z -> Zarith_shim.z

val api_long_to_single_bits_upstream : Zarith_shim.z -> Zarith_shim.z

val api_long_to_double_bits : Zarith_shim.z -> Zarith_shim.z

val api_hex_single_bits : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_hex_single_bits_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_hex_double_bits : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_bool_of_double_bits : Zarith_shim.z -> Zarith_shim.z

val api_double_to_int : Zarith_shim.z -> Zarith_shim.z option

val api_struct_size :
  bool -> Zarith_shim.z ->
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) list ->
  Zarith_shim.z

val api_struct_align :
  bool -> Zarith_shim.z ->
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) list ->
  Zarith_shim.z

val api_field_offsets :
  bool -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z)
  list -> (Zarith_shim.z * Zarith_shim.z) list

val api_union_size :
  bool -> Zarith_shim.z ->
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) list ->
  Zarith_shim.z

val api_scalar_fd :
  Zarith_shim.z -> Zarith_shim.z ->
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z

val api_initialize : otype -> (int list * init) list -> oval option

val api_initialize_upstream : otype -> (int list * init) list -> oval option

val api_get_at : otype -> oval -> int list -> oval option

val cg_of : ((bool * bool) * Zarith_shim.z list) -> cglobal

val api_eval_r :
  ((bool * bool) * Zarith_shim.z list) list -> Zarith_shim.z list ->
  Zarith_shim.z list -> rexp -> Zarith_shim.z option

val api_subst : ((bool * bool) * Zarith_shim.z list) list -> rexp -> rexp

val api_subst_upstream :
  ((bool * bool) * Zarith_shim.z list) list -> rexp -> rexp

val api_sizeof_array :
  Zarith_shim.z -> bool -> Zarith_shim.z -> (Zarith_shim.z * int) option

val api_sizeof_array_upstream :
  Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> (Zarith_shim.z * int)
  option

val api_cond_const : cexp -> Zarith_shim.z option

val api_cond_const_upstream : cexp -> Zarith_shim.z option

val api_struct_size_upstream :
  bool -> Zarith_shim.z ->
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) list ->
  Zarith_shim.z

val api_field_offsets_upstream :
  bool -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z)
  list -> (Zarith_shim.z * Zarith_shim.z) list
