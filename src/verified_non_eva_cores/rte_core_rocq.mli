
val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val app : 'a1 list -> 'a1 list -> 'a1 list



type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)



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

  val coq_lor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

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

val shift_nat : int -> Zarith_shim.z -> Zarith_shim.z

val shift_pos : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val two_power_nat : int -> Zarith_shim.z

val two_power_pos : Zarith_shim.z -> Zarith_shim.z

val two_p : Zarith_shim.z -> Zarith_shim.z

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

val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val cond_Zopp : bool -> Zarith_shim.z -> Zarith_shim.z

type radix =
  Zarith_shim.z
  (* singleton inductive, whose constructor was Build_radix *)

val radix2 : radix

val iter_nat : ('a1 -> 'a1) -> int -> 'a1 -> 'a1

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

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

val bopp :
  Zarith_shim.z -> Zarith_shim.z -> (binary_float0 -> binary_float0) ->
  binary_float0 -> binary_float0

val split_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  (bool * Zarith_shim.z) * Zarith_shim.z

val binary_float_of_bits_aux :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> full_float

val binary_float_of_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float0

type binary32 = binary_float0

val b32_of_bits : Zarith_shim.z -> binary32

type binary64 = binary_float0

val b64_of_bits : Zarith_shim.z -> binary64

val default_nan_64 : bool * Zarith_shim.z

val default_nan_32 : bool * Zarith_shim.z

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

val zofB :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z option

type float = binary64

type float32 = binary32

val quiet_nan_64_payload : Zarith_shim.z -> Zarith_shim.z

val quiet_nan_64 : (bool * Zarith_shim.z) -> float

val default_nan_0 : float

val quiet_nan_32_payload : Zarith_shim.z -> Zarith_shim.z

val quiet_nan_32 : (bool * Zarith_shim.z) -> float32

val default_nan_1 : float32

module Float :
 sig
  val neg_nan : float -> float

  val neg : float -> float

  val of_bits : Int64.int -> float
 end

module Float32 :
 sig
  val neg_nan : float32 -> float32

  val neg : float32 -> float32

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

type quirks = { q_f2i_raw_dst : bool; q_f2i_no_enum : bool;
                q_f2i_real_pred : bool; q_zero_len_no_valid : bool;
                q_shift_ge : bool; q_shift_crash : bool }

val q_verified : quirks

val b2z : bool -> Zarith_shim.z

val dst_range :
  typ -> (((bool * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) option

val is_bool_ty : typ -> bool

val is_signed_int : typ -> bool

val is_narrowing : typ -> typ -> bool

val zcmp : binop -> Zarith_shim.z -> Zarith_shim.z -> bool option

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

val shl_exceeds :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val downcast : bool -> typ -> exp -> gen

val f2i : quirks -> bool -> typ -> exp -> gen

val finite_alarm : flags -> exp -> fkind -> gen

val is_safe_pointer_value : exp -> bool

val pointer_value : bool -> exp -> gen

val strip_casts : exp -> exp

val is_void_or_fun_ptr : typ -> bool

val trivially_aligned : exp -> typ -> bool option

val pointer_alignment : bool -> exp -> typ -> gen

val fk_rank : fkind -> Zarith_shim.z

val intlike : quirks -> typ -> bool

val cast_node : quirks -> flags -> exp -> typ -> exp -> gen

val api_flags_default : flags

val api_f2i : flags -> typ -> exp -> gen

val api_cast_node : flags -> typ -> exp -> gen

val api_lval_assertion : flags -> lval -> gen

val api_shl_exceeds : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_create_pred : alarm -> pred

val api_f64_of_bits : Zarith_shim.z -> float

val api_f32_of_bits : Zarith_shim.z -> float32
