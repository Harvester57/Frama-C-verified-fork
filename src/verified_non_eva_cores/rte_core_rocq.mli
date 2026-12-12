
val xorb : bool -> bool -> bool

val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list

val compOpp : int -> int

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)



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

  val of_succ_nat : int -> Zarith_shim.z
 end

module Coq_Pos :
 sig
  val pred_N : Zarith_shim.z -> Zarith_shim.z

  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val div2 : Zarith_shim.z -> Zarith_shim.z

  val coq_lor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val pow : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val shiftl_nat : Zarith_shim.z -> int -> Zarith_shim.z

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

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val shift_nat : int -> Zarith_shim.z -> Zarith_shim.z

val shift_pos : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val two_power_nat : int -> Zarith_shim.z

val two_power_pos : Zarith_shim.z -> Zarith_shim.z

val two_p : Zarith_shim.z -> Zarith_shim.z

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

val inject_Z : Zarith_shim.z -> q

val qeq_bool : q -> q -> bool

val qle_bool : q -> q -> bool

val qplus : q -> q -> q

val qmult : q -> q -> q

val qopp : q -> q

val qminus : q -> q -> q

val qinv : q -> q

val qdiv : q -> q -> q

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

val bmult :
  Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
  binary_float

val shl_align_fexp :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val binary_round :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> spec_float

val binary_normalize :
  Zarith_shim.z -> Zarith_shim.z -> mode -> Zarith_shim.z -> Zarith_shim.z ->
  bool -> binary_float

val fplus_naive :
  bool -> Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val bplus :
  Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
  binary_float

val bminus :
  Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
  binary_float

val bdiv :
  Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
  binary_float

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

val is_finite : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> bool

val is_nan : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> bool

val get_nan_pl :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z

val build_nan :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float0

val bSN2B :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float ->
  binary_float0

val bSN2B' : Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float0

val bopp :
  Zarith_shim.z -> Zarith_shim.z -> (binary_float0 -> binary_float0) ->
  binary_float0 -> binary_float0

val bcompare0 :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float0 -> int
  option

val bmult0 :
  Zarith_shim.z -> Zarith_shim.z -> (binary_float0 -> binary_float0 ->
  binary_float0) -> mode -> binary_float0 -> binary_float0 -> binary_float0

val binary_normalize0 :
  Zarith_shim.z -> Zarith_shim.z -> mode -> Zarith_shim.z -> Zarith_shim.z ->
  bool -> binary_float0

val bplus0 :
  Zarith_shim.z -> Zarith_shim.z -> (binary_float0 -> binary_float0 ->
  binary_float0) -> mode -> binary_float0 -> binary_float0 -> binary_float0

val bminus0 :
  Zarith_shim.z -> Zarith_shim.z -> (binary_float0 -> binary_float0 ->
  binary_float0) -> mode -> binary_float0 -> binary_float0 -> binary_float0

val bdiv0 :
  Zarith_shim.z -> Zarith_shim.z -> (binary_float0 -> binary_float0 ->
  binary_float0) -> mode -> binary_float0 -> binary_float0 -> binary_float0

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

val b32_of_bits : Zarith_shim.z -> binary32

val bits_of_b32 : binary32 -> Zarith_shim.z

type binary64 = binary_float0

val b64_of_bits : Zarith_shim.z -> binary64

val bits_of_b64 : binary64 -> Zarith_shim.z

val default_nan_64 : bool * Zarith_shim.z

val default_nan_32 : bool * Zarith_shim.z

val choose_nan_64 : (bool * Zarith_shim.z) list -> bool * Zarith_shim.z

val choose_nan_32 : (bool * Zarith_shim.z) list -> bool * Zarith_shim.z

val float_of_single_preserves_sNaN : bool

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

  type int =
    Zarith_shim.z
    (* singleton inductive, whose constructor was mkint *)

  val intval : int -> Zarith_shim.z

  val coq_Z_mod_modulus : Zarith_shim.z -> Zarith_shim.z

  val unsigned : int -> Zarith_shim.z

  val repr : Zarith_shim.z -> int
 end

val bofZ : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float0

val zofB :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z option

val bconv :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  (binary_float0 -> binary_float0) -> mode -> binary_float0 -> binary_float0

type float = binary64

type float32 = binary32

val cmp_of_comparison : comparison0 -> int option -> bool

val quiet_nan_64_payload : Zarith_shim.z -> Zarith_shim.z

val quiet_nan_64 : (bool * Zarith_shim.z) -> float

val default_nan_0 : float

val quiet_nan_32_payload : Zarith_shim.z -> Zarith_shim.z

val quiet_nan_32 : (bool * Zarith_shim.z) -> float32

val default_nan_1 : float32

module Float :
 sig
  val expand_nan_payload : Zarith_shim.z -> Zarith_shim.z

  val expand_nan : bool -> Zarith_shim.z -> binary_float0

  val of_single_nan : float32 -> float

  val reduce_nan_payload : Zarith_shim.z -> Zarith_shim.z

  val to_single_nan : float -> float32

  val neg_nan : float -> float

  val cons_pl :
    float -> (bool * Zarith_shim.z) list -> (bool * Zarith_shim.z) list

  val binop_nan : float -> float -> float

  val zero : float

  val neg : float -> float

  val add : float -> float -> float

  val sub : float -> float -> float

  val mul : float -> float -> float

  val div : float -> float -> float

  val compare : float -> float -> int option

  val cmp : comparison0 -> float -> float -> bool

  val of_single : float32 -> float

  val to_single : float -> float32

  val to_bits : float -> Int64.int

  val of_bits : Int64.int -> float
 end

module Float32 :
 sig
  val neg_nan : float32 -> float32

  val cons_pl :
    float32 -> (bool * Zarith_shim.z) list -> (bool * Zarith_shim.z) list

  val binop_nan : float32 -> float32 -> float32

  val zero : float32

  val neg : float32 -> float32

  val add : float32 -> float32 -> float32

  val sub : float32 -> float32 -> float32

  val mul : float32 -> float32 -> float32

  val div : float32 -> float32 -> float32

  val compare : float32 -> float32 -> int option

  val cmp : comparison0 -> float32 -> float32 -> bool

  val to_bits : float32 -> Int.int

  val of_bits : Int.int -> float32
 end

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

val ik_size : ikind -> Zarith_shim.z

val ik_signed : ikind -> bool

val ik_bits : ikind -> Zarith_shim.z

val fk_size : fkind -> Zarith_shim.z

val min_signed0 : Zarith_shim.z -> Zarith_shim.z

val max_signed0 : Zarith_shim.z -> Zarith_shim.z

val max_unsigned0 : Zarith_shim.z -> Zarith_shim.z

val rng_min : bool -> Zarith_shim.z -> Zarith_shim.z

val rng_max : bool -> Zarith_shim.z -> Zarith_shim.z

val ik_min : ikind -> Zarith_shim.z

val ik_max : ikind -> Zarith_shim.z

val in_range : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val wrap : bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type tname =
| NIntptr
| NUintptr
| NOther of Zarith_shim.z

type typ =
| TVoid
| TInt of ikind
| TBitfield of ikind * Zarith_shim.z
| TEnum of ikind
| TFloat of fkind
| TPtr of typ
| TArray of typ * Zarith_shim.z option
| TComp of bool * Zarith_shim.z * Zarith_shim.z
| TFun of int
| TNamed of tname * typ

val unroll : typ -> typ

val sizeof : typ -> Zarith_shim.z

val alignof : typ -> Zarith_shim.z

val ty_int_kind : typ -> ikind option

val bits_bf : typ -> Zarith_shim.z

val is_ptr : typ -> bool

val is_fun : typ -> bool

val is_comp : typ -> bool

val is_intptr_name : typ -> bool

val pointee : typ -> typ

type var = { vid : Zarith_shim.z; vtype : typ; vglob : bool; vformal : 
             bool; vtemp : bool; vaddrof : bool }

type unop =
| Neg
| BNot
| LNot

type binop =
| PlusA
| MinusA
| Mult
| Div
| Mod
| Shiftlt
| Shiftrt
| Lt
| Gt
| Le
| Ge
| Eq
| Ne
| BAnd
| BXor
| BOr
| PlusPI
| MinusPI

type exp =
| EConst of Zarith_shim.z * ikind
| EFConst32 of float32
| EFConst64 of float
| ELval of lval
| ESizeOf of typ
| ESizeOfE of exp
| EAlignOf of typ
| EUnOp of unop * exp * typ
| EBinOp of binop * exp * exp * typ
| ECast of typ * exp
| EAddrOf of lval
| EStartOf of lval
and lval =
| LV of lhost * offset
and lhost =
| LVar of var
| LMem of exp
and offset =
| ONo
| OField of typ * Zarith_shim.z * offset
| OIndex of exp * offset

val offset_type : typ -> offset -> typ

val typeof : exp -> typ

val typeof_lval : lval -> typ

val typeof_lhost : lhost -> typ

type access =
| ForReading
| ForWriting

type okind =
| OSigned
| OUnsigned
| OSignedDowncast
| OUnsignedDowncast
| OPointerDowncast

type bkind =
| Lower
| Upper

type alarm =
| ADivByZero of exp
| AMemAccess of lval * access
| AIndexBound of exp * Zarith_shim.z option
| AInvalidShift of exp * Zarith_shim.z option
| AOverflow of okind * exp * Zarith_shim.z * bkind
| AFloatToInt of exp * Zarith_shim.z * bkind
| AUninitialized of lval
| AIsNanOrInf of exp * fkind
| AIsNan of exp * fkind
| AFunctionPointer of exp * int
| AInvalidBool of lval
| AInvalidPointer of exp
| AUnalignedPointer of exp * typ

type term =
| TmC of exp
| TmMath of exp
| TmRaw of exp
| TmZ of Zarith_shim.z
| TmUintptr of exp

type rel =
| RLt
| RLe
| REq
| RNe

type pred =
| PTrue
| PRel of rel * term * term
| PAnd of pred * pred
| POr of pred * pred
| PNot of pred
| PValid of lval
| PValidRead of lval
| PInitialized of lval
| PIsFinite of exp * fkind
| PIsNaN of exp * fkind
| PValidFunction of exp * int
| PObjectPointerOrNull of exp
| PAligned of exp * Zarith_shim.z

val alarm_code : alarm -> Zarith_shim.z

type flags = { f_remove_trivial : bool; f_initialized : bool;
               f_mem_access : bool; f_div_mod : bool; f_shift : bool;
               f_left_shift_negative : bool; f_right_shift_negative : 
               bool; f_signed_overflow : bool; f_unsigned_overflow : 
               bool; f_signed_downcast : bool; f_unsigned_downcast : 
               bool; f_pointer_downcast : bool; f_float_to_int : bool;
               f_finite_float : bool; f_pointer_call : bool;
               f_pointer_alignment : bool; f_pointer_value : bool;
               f_bool_value : bool; f_safe_arrays : bool; f_nan_only : 
               bool }

val flags_default : flags

val flags_all : flags

val with_trivial : flags -> flags

type ub =
| UB_div_zero
| UB_signed_overflow
| UB_unsigned_overflow
| UB_shift
| UB_shift_neg_left
| UB_shift_neg_right
| UB_signed_downcast
| UB_unsigned_downcast
| UB_pointer_downcast
| UB_float_to_int
| UB_mem
| UB_align
| UB_uninit
| UB_bool
| UB_fptr
| UB_pointer_value
| UB_special_float

val ub_enabled : flags -> ub -> bool

val ub_is_c99 : ub -> bool

type quirks = { q_f2i_raw_dst : bool; q_f2i_no_enum : bool;
                q_f2i_real_pred : bool; q_zero_len_no_valid : bool;
                q_shift_ge : bool; q_shift_crash : bool }

val q_upstream : quirks

val q_verified : quirks

val ocaml_max_int : Zarith_shim.z

val dy_to_Q : bool -> Zarith_shim.z -> Zarith_shim.z -> q

val bf_to_Q : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> q option

val f64_to_Q : float -> q option

val f32_to_Q : float32 -> q option

val qltb : q -> q -> bool

val f32_of_Z : Zarith_shim.z -> float32

val f64_of_Z : Zarith_shim.z -> float

type val0 =
| VInt of Zarith_shim.z
| VF32 of float32
| VF64 of float
| VPtr of Zarith_shim.z * Zarith_shim.z
| VFun of Zarith_shim.z

type 'a res =
| Ok of 'a
| Ub of ub
| Stuck

val bind : 'a1 res -> ('a1 -> 'a2 res) -> 'a2 res

type mem = { m_size : (Zarith_shim.z -> Zarith_shim.z option);
             m_base : (Zarith_shim.z -> Zarith_shim.z);
             m_cont : (Zarith_shim.z -> Zarith_shim.z -> val0 option);
             m_fun : (Zarith_shim.z -> int option) }

type env =
  Zarith_shim.z -> Zarith_shim.z
  (* singleton inductive, whose constructor was mkenv *)

val blk : env -> var -> Zarith_shim.z

val valid_access : mem -> Zarith_shim.z -> Zarith_shim.z -> typ -> bool

val ptr_int : mem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val aligned : mem -> Zarith_shim.z -> Zarith_shim.z -> typ -> bool

val object_pointer : mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val is_null : Zarith_shim.z -> Zarith_shim.z -> bool

val raise : flags -> ub -> val0 -> val0 res

val int_res : flags -> ikind -> Zarith_shim.z -> val0 res

val b2z : bool -> Zarith_shim.z

val dst_range :
  typ -> (((bool * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) option

val is_bool_ty : typ -> bool

val is_signed_int : typ -> bool

val is_narrowing : typ -> typ -> bool

val special64 : flags -> float -> bool

val special32 : flags -> float32 -> bool

val fres64 : flags -> float -> val0 res

val fres32 : flags -> float32 -> val0 res

val fop64 : binop -> float -> float -> float option

val fop32 : binop -> float32 -> float32 -> float32 option

val fcmp_op : binop -> comparison0 option

val zcmp : binop -> Zarith_shim.z -> Zarith_shim.z -> bool option

val unop_sem : flags -> unop -> typ -> val0 -> val0 res

val shift_count_ok : ikind -> Zarith_shim.z -> bool

val obj_check : mem -> Zarith_shim.z -> Zarith_shim.z -> val0 res

val binop_sem : flags -> mem -> binop -> typ -> val0 -> val0 -> val0 res

val cast_int : flags -> typ -> typ -> Zarith_shim.z -> val0 res

val cast_f2i : typ -> Zarith_shim.z option -> bool -> val0 res

val cast_sem : flags -> mem -> typ -> typ -> val0 -> val0 res

val is_scalar : typ -> bool

val load : mem -> typ -> (Zarith_shim.z * Zarith_shim.z) -> val0 res

val fits : typ -> val0 -> bool

val tc : typ -> val0 res -> val0 res

val eval : flags -> env -> mem -> exp -> val0 res

val eval_lval :
  flags -> env -> mem -> lval -> (Zarith_shim.z * Zarith_shim.z) res

val eval_lhost :
  flags -> env -> mem -> lhost -> (Zarith_shim.z * Zarith_shim.z) res

val eval_offset :
  flags -> env -> mem -> typ -> offset -> (Zarith_shim.z * Zarith_shim.z) ->
  (Zarith_shim.z * Zarith_shim.z) res

val eval_align : flags -> env -> mem -> lval -> unit res

type tval =
| TVZ of Zarith_shim.z
| TVQ of q

val tv_Q : tval -> q

val val_term : mem -> val0 -> tval option

val eval_tc : flags -> env -> mem -> exp -> tval option

val raw_fits : typ -> val0 -> bool

val eval_raw : flags -> env -> mem -> exp -> val0 option

val eval_traw : flags -> env -> mem -> exp -> tval option

val shift_cap : Zarith_shim.z

val math_bin : binop -> tval -> tval -> tval option

val math_op : binop -> bool

val obind : 'a1 option -> ('a1 -> 'a2 option) -> 'a2 option

val eval_term : flags -> env -> mem -> term -> tval option

val eval_rel : rel -> tval -> tval -> bool

val eval_pred : flags -> env -> mem -> pred -> bool option

val bound_rel : bkind -> Zarith_shim.z -> term -> pred

val create_pred : quirks -> alarm -> pred

type gen = (alarm * bool) list

val gate : bool -> gen -> gen

val flit : exp -> Zarith_shim.z option option

val is_zero_opt : Zarith_shim.z option -> bool

val cfold : exp -> Zarith_shim.z option

val is_unsigned_ty : typ -> bool

val valid_index : quirks -> bool -> exp -> Zarith_shim.z -> gen * bool

val check_access :
  quirks -> flags -> lval -> access -> bool -> offset -> typ -> bool -> gen

val lval_assertion : quirks -> flags -> lval -> access -> gen

val init_assertion : lval -> gen

val uminus : bool -> exp -> ikind -> gen

val msa : bool -> bool -> exp -> binop -> exp -> exp -> ikind -> gen

val divmod : bool -> exp -> gen

val signed_div : bool -> exp -> exp -> exp -> gen

val shift_check : bool -> exp -> Zarith_shim.z option -> gen

val shl_exceeds :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val shift_overflow :
  quirks -> bool -> bool -> exp -> binop -> exp -> exp -> ikind -> gen

val downcast : bool -> typ -> exp -> gen

val f2i : quirks -> bool -> typ -> exp -> gen

val finite_alarm : flags -> exp -> fkind -> gen

val is_safe_pointer_value : exp -> bool

val pointer_value : bool -> exp -> gen

val strip_casts : exp -> exp

val is_void_or_fun_ptr : typ -> bool

val trivially_aligned : exp -> typ -> bool option

val pointer_alignment : bool -> exp -> typ -> gen

val bool_value : bool -> lval -> gen

val fk_rank : fkind -> Zarith_shim.z

val host_emits_alignment : exp -> bool

val aligned_access : flags -> lval -> gen

val lval_node : quirks -> flags -> lval -> gen

val node_has_finite_alarm : exp -> bool

val unop_node : flags -> exp -> unop -> exp -> typ -> gen

val binop_node : quirks -> flags -> exp -> binop -> exp -> exp -> typ -> gen

val intlike : quirks -> typ -> bool

val cast_node : quirks -> flags -> exp -> typ -> exp -> gen

val fconst_node : flags -> exp -> bool -> fkind -> gen

val rte_exp : quirks -> flags -> exp -> gen

val rte_lchildren : quirks -> flags -> lval -> gen

val rte_lhost : quirks -> flags -> lhost -> gen

val rte_off : quirks -> flags -> offset -> gen

type instr =
| ISet of lval * exp
| ICall of lval option * exp * exp list
| IDirectCall of lval option * exp list

val write_node : quirks -> flags -> lval -> gen

val rte_args : quirks -> flags -> exp list -> gen

val rte_instr : quirks -> flags -> instr -> gen

val shift_crash_node : quirks -> flags -> binop -> exp -> exp -> typ -> bool

val crash_exp : quirks -> flags -> exp -> bool

val crash_lval : quirks -> flags -> lval -> bool

val crash_off : quirks -> flags -> offset -> bool

val store : mem -> Zarith_shim.z -> Zarith_shim.z -> val0 -> mem

val eval_args : flags -> env -> mem -> exp list -> val0 list res

val write : flags -> env -> mem -> lval -> val0 -> mem res

val default_val : typ -> val0

val exec_instr : flags -> env -> mem -> instr -> mem res

type stmt =
| SSkip
| SInstr of instr
| SSeq of stmt * stmt
| SIf of exp * stmt * stmt
| SLoop of stmt * exp * stmt
| SAssert of pred

type outcome =
| ONormal of mem
| OAssertFail
| OUb of ub
| OStuck
| OTimeout

val truthy : val0 -> bool option

val exec : int -> flags -> env -> mem -> stmt -> outcome

val asserts : quirks -> gen -> stmt

val annotate : quirks -> flags -> stmt -> stmt

val api_flags_default : flags

val api_flags_all : flags

val api_with_trivial : flags -> flags

val api_rte_exp : flags -> exp -> gen

val api_rte_exp_upstream : flags -> exp -> gen

val api_rte_instr : flags -> instr -> gen

val api_rte_instr_upstream : flags -> instr -> gen

val crash_instr : quirks -> flags -> instr -> bool

val api_crash_instr : flags -> instr -> bool

val api_crash_instr_upstream : flags -> instr -> bool

val api_alarm_code : alarm -> Zarith_shim.z

val api_codes : gen -> (Zarith_shim.z * bool) list

val api_f2i : flags -> typ -> exp -> gen

val api_f2i_upstream : flags -> typ -> exp -> gen

val api_cast_node : flags -> typ -> exp -> gen

val api_cast_node_upstream : flags -> typ -> exp -> gen

val api_lval_assertion : flags -> lval -> gen

val api_lval_assertion_upstream : flags -> lval -> gen

val api_shl_exceeds : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_shl_exceeds_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_cfold : exp -> Zarith_shim.z option

val api_create_pred : alarm -> pred

val api_create_pred_upstream : alarm -> pred

val api_holds : flags -> env -> mem -> alarm -> bool option

val api_holds_upstream : flags -> env -> mem -> alarm -> bool option

val api_eval : flags -> env -> mem -> exp -> val0 res

val api_exec_instr : flags -> env -> mem -> instr -> mem res

val api_store : mem -> Zarith_shim.z -> Zarith_shim.z -> val0 -> mem

val api_typeof : exp -> typ

val api_sizeof : typ -> Zarith_shim.z

val api_ub_enabled : flags -> ub -> bool

val api_ik_min : ikind -> Zarith_shim.z

val api_ik_max : ikind -> Zarith_shim.z

val api_wrap : bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_f64_of_bits : Zarith_shim.z -> float

val api_f32_of_bits : Zarith_shim.z -> float32

val api_bits_of_f64 : float -> Zarith_shim.z

val api_bits_of_f32 : float32 -> Zarith_shim.z

val api_zofb64 : float -> Zarith_shim.z option

val api_zofb32 : float32 -> Zarith_shim.z option

val api_f64_to_Q : float -> q option

val api_f64_add : float -> float -> float

val api_f32_add : float32 -> float32 -> float32

val api_annotate : flags -> stmt -> stmt

val api_annotate_upstream : flags -> stmt -> stmt

val api_exec : int -> flags -> env -> mem -> stmt -> outcome
