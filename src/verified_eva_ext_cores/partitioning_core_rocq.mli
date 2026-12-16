
val implb : bool -> bool -> bool

val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int



val eqb : bool -> bool -> bool

module Nat :
 sig
  val sub : int -> int -> int

  val eqb : int -> int -> bool

  val leb : int -> int -> bool

  val max : int -> int -> int

  val divmod : int -> int -> int -> int -> int * int

  val modulo : int -> int -> int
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

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

  val to_nat : Zarith_shim.z -> int

  val of_succ_nat : int -> Zarith_shim.z
 end

module Coq_Pos :
 sig
  val pred_N : Zarith_shim.z -> Zarith_shim.z

  type mask = Pos.mask =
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

  val size_nat : Zarith_shim.z -> int

  val gcdn : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool

  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module N :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val coq_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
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
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val iter : Zarith_shim.z -> ('a1 -> 'a1) -> 'a1 -> 'a1

  val odd : Zarith_shim.z -> bool

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool

  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool
 end

val z_lt_dec : Zarith_shim.z -> Zarith_shim.z -> bool

val z_le_dec : Zarith_shim.z -> Zarith_shim.z -> bool

val z_le_gt_dec : Zarith_shim.z -> Zarith_shim.z -> bool

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val shift_nat : int -> Zarith_shim.z -> Zarith_shim.z

val shift_pos : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val two_power_nat : int -> Zarith_shim.z

val two_power_pos : Zarith_shim.z -> Zarith_shim.z

val two_p : Zarith_shim.z -> Zarith_shim.z

val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type itv = { min : Zarith_shim.z option; max0 : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

type relation =
| Lt
| Le
| Gt
| Ge
| Eq
| Ne

type truth =
| True
| False
| Unknown

val z_cast : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z

val option_map0 : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val opt_map2 : ('a1 -> 'a2 -> 'a3) -> 'a1 option -> 'a2 option -> 'a3 option

val min_le_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val max_ge_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val min_is_lower : Zarith_shim.z option -> Zarith_shim.z option -> bool

val max_is_greater : Zarith_shim.z option -> Zarith_shim.z option -> bool

val min_min :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val max_max :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val bound_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val itv_eqb : itv -> itv -> bool

val round_up_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_down_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val top : itv

val inject_singleton : Zarith_shim.z -> itv

val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val make_or_bottom :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> itv or_bottom

val make :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> itv or_bottom

val mem : Zarith_shim.z -> itv -> bool

val rem_is_included :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val is_included : itv -> itv -> bool

type fprec =
| Single
| Double

val prec_of : fprec -> Zarith_shim.z

val emax_of : fprec -> Zarith_shim.z

type flt = float

type relation0 =
| Lt0
| Le0
| Gt0
| Ge0
| Eq0
| Ne0

val flt_pos_zero : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg_zero : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_pos_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_min_fin : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ltb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_eqb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val flt_next_ieee : Zarith_shim.z -> Zarith_shim.z -> flt -> flt

val flt_prev_ieee : Zarith_shim.z -> Zarith_shim.z -> flt -> flt



type fval =
| FNaN
| FItv of flt * flt * bool

type 'a or_bottom0 =
| Bottom0
| Value0 of 'a

type truth0 =
| True0
| False0
| Unknown0

val singleton : Zarith_shim.z -> Zarith_shim.z -> flt -> fval

val top0 : Zarith_shim.z -> Zarith_shim.z -> fval

val add_nan : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val contains_pos_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_neg_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_a_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_non_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_pos_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_neg_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_nan : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

type full_float =
| F754_zero of bool
| F754_infinity of bool
| F754_nan of bool * Zarith_shim.z
| F754_finite of bool * Zarith_shim.z * Zarith_shim.z

type binary_float0 =
| B754_zero of bool
| B754_infinity of bool
| B754_nan of bool * Zarith_shim.z
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

val fF2B : Zarith_shim.z -> Zarith_shim.z -> full_float -> binary_float0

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

val nearest_le_acc :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> Zarith_shim.z
  option

val nearest_le : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option

val nearest_ge_acc :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> Zarith_shim.z
  option

val nearest_ge : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option

val widen : Zarith_shim.z list -> itv -> itv -> itv

val neg : itv -> itv

val add_singleton_int : Zarith_shim.z -> itv -> itv

val add : itv -> itv -> itv

val sub0 : itv -> itv -> itv

val scale : Zarith_shim.z -> itv -> itv

type ext_value =
| Ninf
| Pinf
| Val of Zarith_shim.z

val inject_min : Zarith_shim.z option -> ext_value

val inject_max : Zarith_shim.z option -> ext_value

val ext_mul : ext_value -> ext_value -> ext_value

val ext_min : ext_value -> ext_value -> ext_value

val ext_max : ext_value -> ext_value -> ext_value

val ext_proj : ext_value -> Zarith_shim.z option

val mul : itv -> itv -> itv

val div_range :
  (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> itv -> Zarith_shim.z ->
  Zarith_shim.z -> itv

val bottom_join : itv or_bottom -> itv or_bottom -> itv or_bottom

val div_generic :
  (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> itv -> itv -> itv
  or_bottom

val div : itv -> itv -> itv or_bottom

val c_rem : itv -> itv -> itv or_bottom

val cast : Zarith_shim.z -> bool -> itv -> itv

val shift_cap : Zarith_shim.z

val bit_mask : Zarith_shim.z -> Zarith_shim.z

val pow2_factor_aux : Zarith_shim.z -> Zarith_shim.z

val pow2_factor : Zarith_shim.z -> Zarith_shim.z

val bitwise_signed_not : itv -> itv

val is_singleton_val : itv -> Zarith_shim.z option

val refine_with_mod : itv -> Zarith_shim.z -> Zarith_shim.z -> itv

val opt_min_upper :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val bitwise_and_quad : itv -> itv -> itv

val quad_app :
  (itv -> itv -> itv) -> itv or_bottom -> itv or_bottom -> itv or_bottom

val eval_quads : (itv -> itv -> itv) -> itv -> itv -> itv

val bitwise_and : itv -> itv -> itv

val bitwise_or : itv -> itv -> itv

val bitwise_xor_quad : itv -> itv -> itv

val bitwise_xor : itv -> itv -> itv

val is_zero_singleton : itv -> bool

val shift_left : itv -> itv -> itv or_bottom

val shift_right_exact : itv -> Zarith_shim.z -> itv

val shift_right : itv -> itv -> itv or_bottom

val inv_truth : truth -> truth

val forward_le : itv -> itv -> truth

val forward_lt : itv -> itv -> truth

val forward_eq : itv -> itv -> truth

val forward_comp : relation -> itv -> itv -> truth

val diff_if_one : itv -> itv -> itv or_bottom

val backward_comp_left : relation -> itv -> itv -> itv or_bottom

val is_included0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool

val join0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val narrow0 :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom0

val nearest_le_flt_acc :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt option -> flt list -> flt
  option

val nearest_le_flt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt list -> flt option

val nearest_ge_flt_acc :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt option -> flt list -> flt
  option

val nearest_ge_flt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt list -> flt option

val widen_down_bound :
  Zarith_shim.z -> Zarith_shim.z -> flt list -> flt -> flt

val widen_up_bound : Zarith_shim.z -> Zarith_shim.z -> flt list -> flt -> flt

val widen0 :
  Zarith_shim.z -> Zarith_shim.z -> flt list -> fval -> fval -> fval

val forward_cast_gen :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval ->
  fval

val forward_cast_s2d : fval -> fval

val forward_cast_d2s : fval -> fval

val forward_cast_id : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val cast_int_to_float :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z
  option -> fval

val min_int : bool -> Zarith_shim.z -> Zarith_shim.z

val max_int : bool -> Zarith_shim.z -> Zarith_shim.z

type trunc_bound =
| TB_Underflow
| TB_InRange of Zarith_shim.z
| TB_Overflow

val classify_trunc_bound :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> flt ->
  trunc_bound

val cast_float_to_int :
  Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z -> fval ->
  (Zarith_shim.z * Zarith_shim.z) or_bottom0

type 'a or_bottom1 =
| Bottom1
| Value1 of 'a

type ival_in =
| IBot
| IRange of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z

val ival_in_is_bottom : ival_in -> bool

val ival_in_singleton : Zarith_shim.z -> ival_in

val round_up_mod :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_down_mod :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val extract_shift :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val place_shift :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type base_validity =
| VInvalid
| VEmpty
| VKnown of Zarith_shim.z * Zarith_shim.z
| VUnknown of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| VVariable of bool * Zarith_shim.z * Zarith_shim.z

type tr_offset =
| TrInvalid
| TrSet of Zarith_shim.z list
| TrInterval of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| TrOverlap of Zarith_shim.z * Zarith_shim.z

val is_weak_validity : base_validity -> bool

val size_from_validity : base_validity -> Zarith_shim.z or_bottom1

val validity_bounds : base_validity -> (Zarith_shim.z * Zarith_shim.z) option

val trim_by_validity : ival_in -> Zarith_shim.z -> base_validity -> tr_offset

type crel =
| CLt
| CLe
| CGt
| CGe
| CEq
| CNe

val crel_to_ival : crel -> relation

val crel_to_fval : crel -> relation0

type ctruth =
| CTTrue
| CTFalse
| CTUnknown

val ctruth_of_ival : truth -> ctruth

val ctruth_of_fval : truth0 -> ctruth

type 'a atruth =
| TTrue
| TFalse
| TUnknown of 'a

type int_set = Zarith_shim.z list

val default_small_cardinal : Zarith_shim.z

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

type ikind = { ik_size : Zarith_shim.z; ik_signed : bool }

type ctype =
| CTInt of ikind
| CTFloat of fprec
| CTPtr of Zarith_shim.z

val is_singleton : Zarith_shim.z -> int_set

val is_insert : Zarith_shim.z -> int_set -> int_set

val is_of_list : Zarith_shim.z list -> int_set

val is_mem : Zarith_shim.z -> int_set -> bool

val is_last : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val gcd_diffs :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val is_to_itv : int_set -> itv

val gen_arith : int -> Zarith_shim.z -> Zarith_shim.z -> int_set

val is_of_itv_opt : Zarith_shim.z -> itv -> int_set option

val is_promote_or_set : Zarith_shim.z -> int_set -> ival

val iv_to_itv_opt : ival -> itv option

val iv_of_itv : Zarith_shim.z -> itv -> ival

val iv_bottom : ival

val iv_inject_singleton : Zarith_shim.z -> Zarith_shim.z -> ival

val iv_inject_set : Zarith_shim.z -> Zarith_shim.z list -> ival

val iv_inject_range :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option -> ival

val iv_contains_zero : ival -> bool

val iv_cast_float_to_int :
  Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival

val iv_cast_int_to_float : fprec -> ival -> ival

type ascii =
| Ascii of bool * bool * bool * bool * bool * bool * bool * bool

type string =
| EmptyString
| String of ascii * string

val peq : Zarith_shim.z -> Zarith_shim.z -> bool

val zeq : Zarith_shim.z -> Zarith_shim.z -> bool

val zlt : Zarith_shim.z -> Zarith_shim.z -> bool

val zle : Zarith_shim.z -> Zarith_shim.z -> bool

val align : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val floor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val option_map1 : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val proj_sumbool : bool -> bool

module PTree :
 sig
  type 'a tree' =
  | Node001 of 'a tree'
  | Node010 of 'a
  | Node011 of 'a * 'a tree'
  | Node100 of 'a tree'
  | Node101 of 'a tree' * 'a tree'
  | Node110 of 'a tree' * 'a
  | Node111 of 'a tree' * 'a * 'a tree'

  type 'a tree =
  | Empty
  | Nodes of 'a tree'

  type 'a t = 'a tree

  val empty : 'a1 t

  val get' : Zarith_shim.z -> 'a1 tree' -> 'a1 option

  val get : Zarith_shim.z -> 'a1 tree -> 'a1 option
 end

val p_mod_two_p : Zarith_shim.z -> int -> Zarith_shim.z

val zshiftin : bool -> Zarith_shim.z -> Zarith_shim.z

val zzero_ext : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val zsign_ext : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val z_one_bits : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val p_is_power2 : Zarith_shim.z -> bool

val z_is_power2 : Zarith_shim.z -> Zarith_shim.z option

val zsize : Zarith_shim.z -> Zarith_shim.z

val ptr64 : bool

val big_endian : bool

val align_int64 : Zarith_shim.z

val align_float64 : Zarith_shim.z

type comparison0 =
| Ceq
| Cne
| Clt
| Cle
| Cgt
| Cge

val negate_comparison : comparison0 -> comparison0

val swap_comparison : comparison0 -> comparison0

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

  val mone : int
 end

type float = binary64

type float32 = binary32

module Float :
 sig
  val of_bits : Int64.int -> float
 end

module Float32 :
 sig
  val of_bits : Int.int -> float32
 end

type errcode =
| MSG of string
| CTX of Zarith_shim.z
| POS of Zarith_shim.z

type errmsg = errcode list

val msg : string -> errmsg

type 'a res =
| OK of 'a
| Error of errmsg

type ident = Zarith_shim.z

val ident_eq : Zarith_shim.z -> Zarith_shim.z -> bool

type typ =
| Tint
| Tfloat
| Tlong
| Tsingle
| Tany32
| Tany64

type xtype =
| Xbool
| Xint8signed
| Xint8unsigned
| Xint16signed
| Xint16unsigned
| Xint
| Xfloat
| Xlong
| Xsingle
| Xptr
| Xany32
| Xany64
| Xvoid

type calling_convention = { cc_vararg : Zarith_shim.z option;
                            cc_unproto : bool; cc_structret : bool }

type signature = { sig_args : xtype list; sig_res : xtype;
                   sig_cc : calling_convention }

type memory_chunk =
| Mbool
| Mint8signed
| Mint8unsigned
| Mint16signed
| Mint16unsigned
| Mint32
| Mint64
| Mfloat32
| Mfloat64
| Many32
| Many64

val mptr : memory_chunk

type external_function =
| EF_external of string * signature
| EF_builtin of string * signature
| EF_runtime of string * signature
| EF_vload of memory_chunk
| EF_vstore of memory_chunk
| EF_malloc
| EF_free
| EF_memcpy of Zarith_shim.z * Zarith_shim.z
| EF_annot of Zarith_shim.z * string * typ list
| EF_annot_val of Zarith_shim.z * string * typ
| EF_inline_asm of string * signature * string list
| EF_debug of Zarith_shim.z * ident * typ list

val size_chunk : memory_chunk -> Zarith_shim.z

type signedness =
| Signed
| Unsigned

type intsize =
| I8
| I16
| I32
| IBool

type floatsize =
| F32
| F64

type attr = { attr_volatile : bool; attr_alignas : Zarith_shim.z option }

val noattr : attr

type type0 =
| Tvoid
| Tint0 of intsize * signedness * attr
| Tlong0 of signedness * attr
| Tfloat0 of floatsize * attr
| Tpointer of type0 * attr
| Tarray of type0 * Zarith_shim.z * attr
| Tfunction of type0 list * type0 * calling_convention
| Tstruct of ident * attr
| Tunion of ident * attr

val intsize_eq : intsize -> intsize -> bool

val attr_of_type : type0 -> attr

val change_attributes : (attr -> attr) -> type0 -> type0

val remove_attributes : type0 -> type0

val bitsize_intsize : intsize -> Zarith_shim.z

type struct_or_union =
| Struct
| Union

type member =
| Member_plain of ident * type0
| Member_bitfield of ident * intsize * signedness * attr * Zarith_shim.z
   * bool

type members = member list

val name_member : member -> ident

type composite = { co_su : struct_or_union; co_members : members;
                   co_attr : attr; co_sizeof : Zarith_shim.z;
                   co_alignof : Zarith_shim.z; co_rank : int }

type composite_env = composite PTree.t

type bitfield =
| Full
| Bits of intsize * signedness * Zarith_shim.z * Zarith_shim.z

val typeconv : type0 -> type0

val align_attr : attr -> Zarith_shim.z -> Zarith_shim.z

val alignof : composite_env -> type0 -> Zarith_shim.z

val sizeof : composite_env -> type0 -> Zarith_shim.z

val bitalignof : composite_env -> type0 -> Zarith_shim.z

val bitsizeof : composite_env -> type0 -> Zarith_shim.z

val bitalignof_intsize : intsize -> Zarith_shim.z

val next_field : composite_env -> Zarith_shim.z -> member -> Zarith_shim.z

val layout_field :
  composite_env -> Zarith_shim.z -> member -> (Zarith_shim.z * bitfield) res

val field_offset_rec :
  composite_env -> ident -> members -> Zarith_shim.z ->
  (Zarith_shim.z * bitfield) res

val field_offset :
  composite_env -> ident -> members -> (Zarith_shim.z * bitfield) res

val union_field_offset :
  composite_env -> ident -> members -> (Zarith_shim.z * bitfield) res

type mode0 =
| By_value of memory_chunk
| By_reference
| By_copy
| By_nothing

val access_mode : type0 -> mode0

type unary_operation =
| Onotbool
| Onotint
| Oneg
| Oabsfloat

type binary_operation =
| Oadd
| Osub
| Omul
| Odiv
| Omod
| Oand
| Oor
| Oxor
| Oshl
| Oshr
| Oeq
| One
| Olt
| Ogt
| Ole
| Oge

type classify_cast_cases =
| Cast_case_pointer
| Cast_case_i2i of intsize * signedness
| Cast_case_f2f
| Cast_case_s2s
| Cast_case_f2s
| Cast_case_s2f
| Cast_case_i2f of signedness
| Cast_case_i2s of signedness
| Cast_case_f2i of intsize * signedness
| Cast_case_s2i of intsize * signedness
| Cast_case_l2l
| Cast_case_i2l of signedness
| Cast_case_l2i of intsize * signedness
| Cast_case_l2f of signedness
| Cast_case_l2s of signedness
| Cast_case_f2l of signedness
| Cast_case_s2l of signedness
| Cast_case_i2bool
| Cast_case_l2bool
| Cast_case_f2bool
| Cast_case_s2bool
| Cast_case_struct of ident * ident
| Cast_case_union of ident * ident
| Cast_case_void
| Cast_case_default

val classify_cast : type0 -> type0 -> classify_cast_cases

type classify_bool_cases =
| Bool_case_i
| Bool_case_l
| Bool_case_f
| Bool_case_s
| Bool_default

val classify_bool : type0 -> classify_bool_cases

type classify_neg_cases =
| Neg_case_i of signedness
| Neg_case_f
| Neg_case_s
| Neg_case_l of signedness
| Neg_default

val classify_neg : type0 -> classify_neg_cases

type classify_notint_cases =
| Notint_case_i of signedness
| Notint_case_l of signedness
| Notint_default

val classify_notint : type0 -> classify_notint_cases

type binarith_cases =
| Bin_case_i of signedness
| Bin_case_l of signedness
| Bin_case_f
| Bin_case_s
| Bin_default

val classify_binarith : type0 -> type0 -> binarith_cases

type classify_add_cases =
| Add_case_pi of type0 * signedness
| Add_case_pl of type0
| Add_case_ip of signedness * type0
| Add_case_lp of type0
| Add_default

val classify_add : type0 -> type0 -> classify_add_cases

type classify_sub_cases =
| Sub_case_pi of type0 * signedness
| Sub_case_pp of type0
| Sub_case_pl of type0
| Sub_default

val classify_sub : type0 -> type0 -> classify_sub_cases

type classify_shift_cases =
| Shift_case_ii of signedness
| Shift_case_ll of signedness
| Shift_case_il of signedness
| Shift_case_li of signedness
| Shift_default

val classify_shift : type0 -> type0 -> classify_shift_cases

type classify_cmp_cases =
| Cmp_case_pp
| Cmp_case_pi of signedness
| Cmp_case_ip of signedness
| Cmp_case_pl
| Cmp_case_lp
| Cmp_default

val classify_cmp : type0 -> type0 -> classify_cmp_cases

type expr =
| Econst_int of Int.int * type0
| Econst_float of float * type0
| Econst_single of float32 * type0
| Econst_long of Int64.int * type0
| Evar of ident * type0
| Etempvar of ident * type0
| Ederef of expr * type0
| Eaddrof of expr * type0
| Eunop of unary_operation * expr * type0
| Ebinop of binary_operation * expr * expr * type0
| Ecast of expr * type0
| Efield of expr * ident * type0
| Esizeof of type0 * type0
| Ealignof of type0 * type0

val typeof : expr -> type0

type label = ident

type statement =
| Sskip
| Sassign of expr * expr
| Sset of ident * expr
| Scall of ident option * expr * expr list
| Sbuiltin of ident option * external_function * type0 list * expr list
| Ssequence of statement * statement
| Sifthenelse of expr * statement * statement
| Sloop of statement * statement
| Sbreak
| Scontinue
| Sreturn of expr option
| Sswitch of expr * labeled_statements
| Slabel of label * statement
| Sgoto of label
and labeled_statements =
| LSnil
| LScons of Zarith_shim.z option * statement * labeled_statements

val swhile : expr -> statement -> statement

val sdowhile : statement -> expr -> statement

val sfor : statement -> expr -> statement -> statement -> statement

type v_flags = { v_init : bool; v_esc : bool }

type v_scalar =
| VBot
| VZero
| VInt of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z
| VTop

type v_or_uninit = { vou_flags : v_flags; vou_val : v_scalar }

val opt_Z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val v_flags_eqb : v_flags -> v_flags -> bool

val v_scalar_eqb : v_scalar -> v_scalar -> bool

val vou_eqb : v_or_uninit -> v_or_uninit -> bool

val mk_v_int :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> v_scalar

val vou_bottom : v_or_uninit

val vou_uninitialized : v_or_uninit

val vou_zero : v_or_uninit

val vou_top : v_or_uninit

val vou_merge_neutral_element : v_or_uninit

val vou_is_bottom : v_or_uninit -> bool

val vou_is_isotropic : v_or_uninit -> bool

val vou_topify : v_or_uninit -> v_or_uninit

val vou_extract_bits :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> v_or_uninit ->
  v_or_uninit

val opt_mul : Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option

val vou_shift_bits : Zarith_shim.z -> v_or_uninit -> v_or_uninit

val opt_add :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val vou_merge_distinct_bits :
  bool -> v_or_uninit -> v_or_uninit -> v_or_uninit

val bound_le_b : Zarith_shim.z option -> Zarith_shim.z -> bool

val bound_ge_b : Zarith_shim.z option -> Zarith_shim.z -> bool

val opt_lo_ge : Zarith_shim.z option -> Zarith_shim.z option -> bool

val opt_hi_le : Zarith_shim.z option -> Zarith_shim.z option -> bool

val v_scalar_is_included : v_scalar -> v_scalar -> bool

val vou_is_included : v_or_uninit -> v_or_uninit -> bool

val opt_min :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val opt_max :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val v_int_join :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option ->
  Zarith_shim.z -> Zarith_shim.z -> v_scalar

val v_scalar_join : v_scalar -> v_scalar -> v_scalar

val vou_join : v_or_uninit -> v_or_uninit -> v_or_uninit

val opt_max_lo :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val opt_min_hi :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val v_int_narrow :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option ->
  Zarith_shim.z -> Zarith_shim.z -> v_scalar

val v_scalar_narrow : v_scalar -> v_scalar -> v_scalar

val vou_narrow : v_or_uninit -> v_or_uninit -> v_or_uninit

val vou_narrow_reinterpret :
  bool -> Zarith_shim.z -> v_or_uninit -> v_or_uninit -> v_or_uninit

val v_int_widen :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option ->
  Zarith_shim.z -> Zarith_shim.z -> v_scalar

val v_scalar_widen : v_scalar -> v_scalar -> v_scalar

val vou_widen : v_or_uninit -> v_or_uninit -> v_or_uninit

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

val itv_inject_bounds : Zarith_shim.z -> Zarith_shim.z -> int_intervals

val itv_list_intersects :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_intersects : int_intervals -> int_intervals -> bool

type slice = { sl_lo : Zarith_shim.z; sl_hi : Zarith_shim.z;
               sl_rem : Zarith_shim.z; sl_modu : Zarith_shim.z;
               sl_val : v_or_uninit }

type offsetmap = slice list

val abs_rem : slice -> Zarith_shim.z

val mk_norm_slice :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  v_or_uninit -> slice

val slice_restrict : slice -> Zarith_shim.z -> Zarith_shim.z -> slice

val slices_can_coalesce : slice -> slice -> bool

val cons_coalesce : slice -> offsetmap -> offsetmap

val om_last_hi : offsetmap -> Zarith_shim.z

val om_size : offsetmap -> Zarith_shim.z

val om_create_isotropic : Zarith_shim.z -> v_or_uninit -> offsetmap

val sweep2_map :
  (slice -> slice -> slice) -> offsetmap -> offsetmap -> offsetmap

val sweep2_ob :
  (slice -> slice -> slice or_bottom1) -> offsetmap -> offsetmap -> offsetmap
  or_bottom1

val slice_is_included_aligned : slice -> slice -> bool

val boundary_aligned_for : slice -> Zarith_shim.z -> bool

val om_is_included : offsetmap -> offsetmap -> bool

val slice_join : slice -> slice -> slice

val om_join : offsetmap -> offsetmap -> offsetmap

val slice_widen : slice -> slice -> slice

val om_widen : offsetmap -> offsetmap -> offsetmap

val vou_narrow_flags : v_or_uninit -> v_or_uninit -> v_or_uninit

val slice_full_windows : slice -> bool

val slice_narrow_reinterpret : bool -> slice -> slice -> slice or_bottom1

val om_narrow_reinterpret :
  bool -> offsetmap -> offsetmap -> offsetmap or_bottom1

val om_find_imprecise_everywhere : offsetmap -> v_or_uninit

val om_find_imprecise_aux : int_intervals -> offsetmap -> v_or_uninit

val om_find_imprecise : int_intervals -> offsetmap -> v_or_uninit

val read_slice_windows :
  int -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> slice ->
  Zarith_shim.z -> Zarith_shim.z -> v_or_uninit -> v_or_uninit

val read_slices_stitch :
  int -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap ->
  v_or_uninit -> v_or_uninit

val find_single_fast :
  bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> v_or_uninit option

val om_find_single :
  bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> v_or_uninit

val om_find_set :
  bool -> bool -> Zarith_shim.z -> offsetmap -> Zarith_shim.z list ->
  v_or_uninit

val om_find_interval_loop :
  int -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  offsetmap -> v_or_uninit -> v_or_uninit

val om_find :
  bool -> bool -> base_validity -> ival_in -> Zarith_shim.z -> offsetmap ->
  v_or_uninit

val om_take_before : Zarith_shim.z -> offsetmap -> offsetmap

val om_drop_through : Zarith_shim.z -> offsetmap -> offsetmap

val om_append_coalesce : offsetmap -> offsetmap -> offsetmap

val slice_weak_update :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> v_or_uninit -> slice ->
  slice

val om_add_weak_aux :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  v_or_uninit -> offsetmap -> offsetmap

val om_add :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  v_or_uninit -> offsetmap -> offsetmap

val om_add_weak_set :
  Zarith_shim.z -> v_or_uninit -> Zarith_shim.z list -> offsetmap -> offsetmap

val om_add_weak_interval_loop :
  int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> v_or_uninit ->
  offsetmap -> offsetmap

val om_update :
  bool -> bool -> base_validity -> ival_in -> Zarith_shim.z -> v_or_uninit ->
  Zarith_shim.z -> offsetmap -> offsetmap or_bottom1

val om_update_imprecise_everywhere :
  base_validity -> v_or_uninit -> offsetmap -> offsetmap or_bottom1

val cc_le : bool

val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool

val sorted_remove : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_union :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_inter :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_subset_b : Zarith_shim.z list -> Zarith_shim.z list -> bool

val bs_singleton : base_id -> base_set

val bs_mem_b : base_id -> base_set -> bool

val bs_subset_b : base_set -> base_set -> bool

val bs_union : base_set -> base_set -> base_set

val bs_inter : base_set -> base_set -> base_set

val cv_map_insert :
  base_id -> ival -> (base_id * ival) list -> (base_id * ival) list

val cv_map_remove : base_id -> (base_id * ival) list -> (base_id * ival) list

val cv_map_filter :
  (base_id -> bool) -> (base_id * ival) list -> (base_id * ival) list

val cv_map_bases_list : (base_id * ival) list -> base_id list

val cv_map_bases : (base_id * ival) list -> base_set

val ival_is_bottom_b : ival -> bool

val ival_is_int_only_b : ival -> bool

val ival_contains_zero_b : ival -> bool

val ival_contains_non_zero_b : ival -> bool

val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val int_set_to_itv : int_set -> itv

val ival_to_itv_over : ival -> itv

val cv_bottom : cval

val cv_top : cval

val cv_top_int : cval

val cv_singleton_zero : cval

val cv_inject_int : Zarith_shim.z -> cval

val cv_inject_ival : ival -> cval

val cv_inject_float32 : fval -> cval

val cv_inject_float64 : fval -> cval

val cv_inject_ptr : base_id -> ival -> cval

val cv_is_bottom : cval -> bool

val cv_contains_zero : cval -> bool

val cv_contains_non_zero : cval -> bool

val cv_topify_with_origin : origin -> cval -> cval

val iv_is_included : ival -> ival -> bool

val cv_lat_iv_join : Zarith_shim.z -> ival -> ival -> ival option

val iv_narrow : ival -> ival -> ival

val iv_widen :
  Zarith_shim.z -> Zarith_shim.z list -> ival -> ival -> ival option

val cv_map_is_included :
  (base_id * ival) list -> (base_id * ival) list -> bool

val cv_map_merge_opt :
  (ival -> ival -> ival option) -> (base_id * ival) list -> (base_id * ival)
  list -> (base_id * ival) list option

val cv_map_narrow :
  (base_id * ival) list -> (base_id * ival) list -> (base_id * ival) list

val cv_is_included : cval -> cval -> bool

val cv_join : Zarith_shim.z -> cval -> cval -> cval

val cv_narrow : cval -> cval -> cval

val cv_widen : Zarith_shim.z -> Zarith_shim.z list -> cval -> cval -> cval

val cv_is_zero : cval -> bool

val flt_ieee_ltb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ieee_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ieee_eqb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_is_a_zero : Zarith_shim.z -> Zarith_shim.z -> flt -> bool

val inv_truth0 : truth0 -> truth0

val opposite_rel : relation0 -> relation0

val ob_join :
  Zarith_shim.z -> Zarith_shim.z -> fval or_bottom0 -> fval or_bottom0 -> fval
  or_bottom0

val forward_eq0 :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth0

val forward_le0 :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth0

val forward_lt0 :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth0

val forward_comp0 :
  Zarith_shim.z -> Zarith_shim.z -> relation0 -> fval -> fval -> truth0

val backward_le_aux :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0

val backward_le :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0

val backward_lt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0

val backward_ge_aux :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0

val backward_ge :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0

val backward_gt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0

val backward_comp_left_true_finite :
  Zarith_shim.z -> Zarith_shim.z -> relation0 -> flt -> flt -> flt -> flt ->
  fval or_bottom0

val backward_comp_no_nan :
  Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval
  or_bottom0) -> fval -> fval -> fval or_bottom0

val backward_comp_with_nan :
  Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval
  or_bottom0) -> fval -> fval -> fval or_bottom0

val backward_comp_left_true :
  Zarith_shim.z -> Zarith_shim.z -> relation0 -> fval -> fval -> fval
  or_bottom0

val backward_comp_left_false :
  Zarith_shim.z -> Zarith_shim.z -> relation0 -> fval -> fval -> fval
  or_bottom0

val cv_topify_pair : cval -> cval -> cval

val cv_map_all_int_only : (base_id * ival) list -> bool

val cv_map_values :
  (base_id -> ival -> ival) -> (base_id * ival) list -> (base_id * ival) list

val cv_lift_binop_itv : (itv -> itv -> itv) -> cval -> cval -> cval

val cv_lift_binop_itv_opt :
  (itv -> itv -> itv or_bottom) -> cval -> cval -> cval

val cv_add_untyped : Zarith_shim.z -> cval -> cval -> cval

val cv_sub_untyped_pointwise : Zarith_shim.z -> cval -> cval -> cval

val cv_cast_int_to_int : Zarith_shim.z -> bool -> cval -> cval

val cv_mul : cval -> cval -> cval

val cv_div : cval -> cval -> cval

val cv_c_rem : cval -> cval -> cval

val cv_shift_left : cval -> cval -> cval

val cv_shift_right : cval -> cval -> cval

val cv_bitwise_and : cval -> cval -> cval

val cv_bitwise_or : cval -> cval -> cval

val cv_bitwise_xor : cval -> cval -> cval

val cv_forward_comp_int : crel -> cval -> cval -> ctruth

val cv_backward_comp_float32_left_true : crel -> cval -> cval -> cval

val cv_backward_comp_float32_left_false : crel -> cval -> cval -> cval

val cv_backward_comp_float64_left_true : crel -> cval -> cval -> cval

val cv_backward_comp_float64_left_false : crel -> cval -> cval -> cval

val join_opt :
  Zarith_shim.z -> Zarith_shim.z -> fval option -> fval option -> fval option

val neg0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val abs : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val add0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val sub1 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val split_sign_bounds :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> (flt * flt)
  option * (flt * flt) option

val combine_quadrants :
  Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval) -> fval
  -> fval -> fval

val mul_pp :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> fval

val mul0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val div_pp :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> fval

val div0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val cv_extract_f32 : cval -> fval option

val cv_extract_f64 : cval -> fval option

val cv_of_ctruth : Zarith_shim.z -> ctruth -> cval

val ival_remove_zero : ival -> ival

val assume_non_zero : Zarith_shim.z -> cval -> cval atruth

val rewrap_integer : Zarith_shim.z -> ikind -> cval -> cval

val forward_binop_int :
  Zarith_shim.z -> binop -> ikind -> cval -> cval -> cval

val forward_cast : Zarith_shim.z -> ctype -> ctype -> cval -> cval

val sc_default : Zarith_shim.z

val api_iv_inject_range : Zarith_shim.z option -> Zarith_shim.z option -> ival

val api_cv_inject_ival : ival -> cval

val v_scalar_of_cval : cval -> v_scalar

val vou_of_cval : cval -> v_or_uninit

val cval_of_v_scalar : v_scalar -> cval

val cval_of_vou : v_or_uninit -> cval

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

val am_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

val am_add :
  Zarith_shim.z -> 'a1 -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1)
  list

val am_remove :
  Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

val am_filter_map :
  (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list

val opt_cons :
  Zarith_shim.z -> 'a1 option -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a1) list

val am_merge :
  (Zarith_shim.z -> 'a1 -> 'a2 -> 'a3 option) -> (Zarith_shim.z -> 'a1 -> 'a3
  option) -> (Zarith_shim.z -> 'a2 -> 'a3 option) -> (Zarith_shim.z * 'a1)
  list -> (Zarith_shim.z * 'a2) list -> (Zarith_shim.z * 'a3) list

val am_forall2 :
  (Zarith_shim.z -> 'a1 -> 'a2 -> bool) -> (Zarith_shim.z -> 'a1 -> bool) ->
  (Zarith_shim.z -> 'a2 -> bool) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list -> bool

type base_kind =
| BKNull
| BKGlobal
| BKLocal
| BKFormal
| BKLogic
| BKAllocated
| BKAbsolute

type base_info = { bi_kind : base_kind; bi_validity : base_validity;
                   bi_read_only : bool }

type model_env = base_id0 -> base_info

val env_validity : model_env -> base_id0 -> base_validity

val bi_is_null : base_info -> bool

val bi_is_static : base_info -> bool

val default_value : base_kind -> v_or_uninit

val default_offsetmap : base_info -> offsetmap or_bottom1

type model =
| MBottom
| MTop
| MMap of (base_id0 * offsetmap) list

val find_or_default :
  model_env -> base_id0 -> (base_id0 * offsetmap) list -> offsetmap or_bottom1

type addr_bits =
| ABTop of base_set0 * origin0
| ABMap of (base_id0 * ival_in) list

type addr_bytes = addr_bits

type size_or_top =
| SValue of Zarith_shim.z
| STop

type location = { loc_addr : addr_bits; loc_size : size_or_top }

type access_kind =
| AKRead
| AKWrite
| AKObjectPointer
| AKAnyPointer

val model_plevel : Zarith_shim.z

val vou_make_initialized : v_or_uninit -> v_or_uninit

val ival_top : ival_in

val vou_join_list : v_or_uninit list -> v_or_uninit

val mm_combine :
  model_env -> (offsetmap -> offsetmap -> offsetmap) -> (base_id0 * offsetmap)
  list -> (base_id0 * offsetmap) list -> (base_id0 * offsetmap) list

val m_join : model_env -> model -> model -> model

val m_widen : model_env -> model -> model -> model

val incl_left : model_env -> base_id0 -> offsetmap -> bool

val incl_right : model_env -> base_id0 -> offsetmap -> bool

val m_is_included : model_env -> model -> model -> bool

val narrow_pass :
  model_env -> bool -> (base_id0 * offsetmap) list -> (base_id0 * offsetmap)
  list -> (base_id0 * offsetmap or_bottom1) list

val narrow_collapses :
  model_env -> (base_id0 * offsetmap or_bottom1) list -> bool

val narrow_values :
  (base_id0 * offsetmap or_bottom1) list -> (base_id0 * offsetmap) list

val m_narrow : model_env -> bool -> model -> model -> model

val addr_top_all : addr_bits -> bool

val addr_is_map : addr_bits -> bool

val loc_keys : addr_bits -> (base_id0 * ival_in) list

val single_key : (Zarith_shim.z * 'a1) list -> bool

val mm_update_keys :
  model_env -> (base_id0 * offsetmap) list -> (base_id0 * 'a1) list ->
  (base_id0 -> 'a1 -> offsetmap -> offsetmap or_bottom1) ->
  (base_id0 * offsetmap) list

val write_nb :
  model_env -> (base_id0 * offsetmap) list -> (base_id0 * 'a1) list ->
  (base_id0 -> 'a1 -> offsetmap -> offsetmap or_bottom1) -> bool

val mm_write :
  model_env -> (base_id0 * offsetmap) list -> (base_id0 * 'a1) list ->
  (base_id0 -> 'a1 -> offsetmap -> offsetmap or_bottom1) -> model

val find_imprecise_base :
  model_env -> (base_id0 * offsetmap) list -> base_id0 -> v_or_uninit

val find_value_base :
  model_env -> bool -> bool -> Zarith_shim.z -> (base_id0 * offsetmap) list ->
  base_id0 -> ival_in -> v_or_uninit

val m_find_indeterminate :
  model_env -> bool -> bool -> model -> location -> v_or_uninit

val upd_value :
  model_env -> bool -> bool -> v_or_uninit -> Zarith_shim.z -> base_id0 ->
  ival_in -> offsetmap -> offsetmap or_bottom1

val upd_imprecise :
  model_env -> v_or_uninit -> base_id0 -> ival_in -> offsetmap -> offsetmap
  or_bottom1

val m_add_indeterminate_binding :
  model_env -> bool -> bool -> model -> location -> v_or_uninit -> model

val m_add_binding :
  model_env -> bool -> bool -> model -> location -> v_or_uninit -> model

val default_prec : Zarith_shim.z

val default_emax : Zarith_shim.z

val neg1 : fval -> fval

val abs0 : fprec -> fval -> fval

val add1 : fprec -> fval -> fval -> fval

val sub2 : fprec -> fval -> fval -> fval

val mul1 : fprec -> fval -> fval -> fval

val div1 : fprec -> fval -> fval -> fval

val forward_comp1 : relation0 -> fval -> fval -> truth0

val forward_cast0 : fprec -> fprec -> fval -> fval

val cast_int_to_float0 :
  fprec -> Zarith_shim.z option -> Zarith_shim.z option -> fval

val cast_float_to_int0 :
  fprec -> bool -> Zarith_shim.z -> fval -> (Zarith_shim.z * Zarith_shim.z)
  or_bottom0

val cc_to_crel : comparison0 -> crel

val cv_extract_f0 : cval -> fval option

val cv_extract_f1 : cval -> fval option

val cv_lift_binop_f64 : (fval -> fval -> fval) -> cval -> cval -> cval

val cv_lift_binop_f32 : (fval -> fval -> fval) -> cval -> cval -> cval

val cv_add_f64 : cval -> cval -> cval

val cv_sub_f64 : cval -> cval -> cval

val cv_mul_f64 : cval -> cval -> cval

val cv_div_f64 : cval -> cval -> cval

val cv_add_f32 : cval -> cval -> cval

val cv_sub_f32 : cval -> cval -> cval

val cv_mul_f32 : cval -> cval -> cval

val cv_div_f32 : cval -> cval -> cval

val cv_forward_comp_f64 : crel -> cval -> cval -> ctruth

val cv_forward_comp_f32 : crel -> cval -> cval -> ctruth

val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list

val ls_add : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val ii_nonbot : ival_in -> ival_in option

val lo_join :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val hi_join :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val ii_hull : ival_in -> ival_in -> ival_in

val ii_scale8 : ival_in -> ival_in

val afm :
  (Zarith_shim.z -> 'a1 -> ival_in) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * ival_in) list

val ab_bottom : addr_bits

val ab_top : addr_bits

val ab_add : base_id0 -> ival_in -> addr_bits -> addr_bits

val ab_map_ival : (ival_in -> ival_in) -> addr_bits -> addr_bits

val ab_of_bytes : addr_bytes -> addr_bits

val is_write : access_kind -> bool

val is_anyptr : access_kind -> bool

val is_empty_access : access_kind -> Zarith_shim.z -> bool

val last_valid_offset_under :
  access_kind -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val loc_top : location

val ii_is_zero : ival_in -> bool

val bounds_ok :
  access_kind -> Zarith_shim.z -> ival_in -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val offset_is_in_validity :
  access_kind -> Zarith_shim.z -> base_validity -> ival_in -> bool

val is_valid_offset :
  model_env -> access_kind -> Zarith_shim.z -> base_id0 -> ival_in -> bool

val loc_is_valid : model_env -> access_kind -> location -> bool

type alarm_kind =
| AKDivisionByZero
| AKSignedOverflow
| AKShift
| AKIndexOutOfBound
| AKMemoryAccess
| AKInitialization
| AKDangling
| AKFloatToInt
| AKIsNanOrInfinite
| AKPointerComparison

val alarm_kind_index : alarm_kind -> Zarith_shim.z

val alarm_key : alarm_kind -> Zarith_shim.z -> Zarith_shim.z

type alarm_status =
| STTrue
| STFalse
| STUnknown

type alarmset =
| ASJust of (Zarith_shim.z * alarm_status) list
| ASAllBut of (Zarith_shim.z * alarm_status) list

val as_get : alarmset -> (Zarith_shim.z * alarm_status) list

val as_default : alarmset -> alarm_status

val as_find : Zarith_shim.z -> alarmset -> alarm_status

type tval = { tv_signed : bool; tv_val : cval }

type temp_map = (Zarith_shim.z * tval) list

type abs_state =
| ASBottom
| ASState of temp_map * model * alarmset

val as_alarms : abs_state -> alarmset

val abs_top : abs_state

type abs_out = { ao_normal : abs_state; ao_break : abs_state;
                 ao_continue : abs_state; ao_return : abs_state;
                 ao_alarms : alarmset }

type actx = { ax_menv : model_env; ax_vars : (Zarith_shim.z * base_id0) list;
              ax_cenv : composite_env }

val engine_sc : Zarith_shim.z

val sg_of_type : type0 -> bool

type eval_ops = { ev_expr : (actx -> Zarith_shim.z -> expr -> abs_state ->
                            cval * alarmset);
                  ev_lvalue : (actx -> Zarith_shim.z -> expr -> abs_state ->
                              location * alarmset);
                  ev_cast : (actx -> Zarith_shim.z -> type0 -> type0 -> cval
                            -> cval * alarmset);
                  ev_reduce : (actx -> bool -> expr -> abs_state -> abs_state) }

val ts_status_eqb : alarm_status -> alarm_status -> bool

val ts_status_join : alarm_status -> alarm_status -> alarm_status

val ts_status_incl : alarm_status -> alarm_status -> bool

val ts_as_mk : alarm_status -> (Zarith_shim.z * alarm_status) list -> alarmset

val ts_norm : alarm_status -> alarm_status -> alarm_status option

val ts_as_join : alarmset -> alarmset -> alarmset

val ts_as_is_included : alarmset -> alarmset -> bool

val ts_sorted_b : Zarith_shim.z list -> bool

val ts_wf_alarmset_b : alarmset -> bool

val tv_combine :
  (cval -> cval -> cval) -> Zarith_shim.z -> tval -> tval -> tval option

val tm_combine : (cval -> cval -> cval) -> temp_map -> temp_map -> temp_map

val tv_narrow : Zarith_shim.z -> tval -> tval -> tval option

val tm_narrow : temp_map -> temp_map -> temp_map

val tm_is_included : temp_map -> temp_map -> bool

val ts_m_narrow : model_env -> model -> model -> model

val st_add_alarms : alarmset -> abs_state -> abs_state

val st_join : actx -> abs_state -> abs_state -> abs_state

val st_widen :
  actx -> Zarith_shim.z list -> abs_state -> abs_state -> abs_state

val st_narrow : actx -> abs_state -> abs_state -> abs_state

val st_is_included : actx -> abs_state -> abs_state -> bool

val out_bottom : abs_out

val out_normal : abs_state -> alarmset -> abs_out

val ts_surely_init : Zarith_shim.z -> alarmset -> bool

val ts_bind_temp : bool -> ident -> tval -> temp_map -> temp_map

val ts_set :
  eval_ops -> actx -> Zarith_shim.z -> ident -> expr -> abs_state -> abs_out

val ts_field_full : composite_env -> expr -> ident -> bool

val ts_lvalue_full : composite_env -> expr -> bool

val ts_unsigned_view : Zarith_shim.z -> bool -> cval -> cval

val ts_int_only : cval -> bool

val ts_chunk_bits : type0 -> Zarith_shim.z option

val ts_loc_size_is : location -> Zarith_shim.z -> bool

val ts_store_val : type0 -> cval -> v_or_uninit option

val ts_store : actx -> expr -> location -> cval -> model -> model

val ts_write_status : actx -> expr -> location -> model -> alarm_status

val ts_alarm1 : Zarith_shim.z -> alarm_status -> alarmset

val ts_assign :
  eval_ops -> actx -> Zarith_shim.z -> expr -> expr -> abs_state -> abs_out

val ts_return :
  eval_ops -> actx -> Zarith_shim.z -> expr -> abs_state -> abs_out

val ts_wf_ival_in_b : ival_in -> bool

val ts_wf_fval_b : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val ts_wf_ival_b : ival -> bool

val ts_ival_non_bottom_b : ival -> bool

val ts_ival_int_only_b : ival -> bool

val ts_wf_entry_b : (Zarith_shim.z * ival) -> bool

val ts_wf_cval_b : cval -> bool

val ts_wf_addr_b : addr_bits -> bool

val ts_wf_loc_b : location -> bool

val ts_wf_temps_b : temp_map -> bool

val ts_wf_slice_b : slice -> bool

val ts_wf_slices_b : Zarith_shim.z -> offsetmap -> bool

val ts_wf_binding_b : model_env -> (base_id0 * offsetmap) -> bool

val ts_wf_model_b : model_env -> model -> bool

val ts_wf_state_b : actx -> abs_state -> bool

val ts_loc_top : location

val ts_guard_cval : cval -> cval

val ts_guard_alarms : alarmset -> alarmset

val ts_guard_loc : location -> location

val ts_guard_ops : eval_ops -> eval_ops

val status_eqb : alarm_status -> alarm_status -> bool

val as_status_narrow : alarm_status -> alarm_status -> alarm_status option

val as_status_narrow_total : alarm_status -> alarm_status -> alarm_status

val as_none : alarmset

val as_all : alarmset

val as_is_empty : alarmset -> bool

val as_only_true : alarmset -> bool

val as_singleton : alarm_status -> Zarith_shim.z -> alarmset

val as_of_default :
  alarm_status -> (Zarith_shim.z * alarm_status) list -> alarmset

val as_norm : alarm_status -> alarm_status -> alarm_status option

val as_merge :
  bool -> (alarm_status -> alarm_status -> alarm_status) -> alarmset ->
  alarmset -> alarmset

val as_combine : alarmset -> alarmset -> alarmset

val rd32 : bool -> Int.int -> Zarith_shim.z

val rd64 : bool -> Int64.int -> Zarith_shim.z

val rr : Zarith_shim.z -> bool -> bool -> cval -> cval

val bool01 : cval

val sgb : signedness -> bool

val rng_cval : Zarith_shim.z option -> Zarith_shim.z option -> cval

val cv_bounds : cval -> (Zarith_shim.z option * Zarith_shim.z option) option

val in_rng : Zarith_shim.z option -> Zarith_shim.z option -> cval -> bool

val small_pos : cval -> bool

val cmp_of : binary_operation -> comparison0 option

val b64_to_flt : float -> flt

val b32_to_flt : float32 -> flt

val fconst64 : float -> cval

val fconst32 : float32 -> cval

val of64 : (fval -> cval) -> cval -> cval

val of32 : (fval -> cval) -> cval -> cval

val ob_ok : Zarith_shim.z option -> Zarith_shim.z option -> bool

val i2f64 : cval -> cval

val i2f32 : cval -> cval

val zrange : (Zarith_shim.z * Zarith_shim.z) or_bottom0 -> cval

val f2z64 : bool -> Zarith_shim.z -> fval -> cval

val f2z32 : bool -> Zarith_shim.z -> fval -> cval

val cast_int_abs : intsize -> signedness -> bool -> bool -> cval -> cval

val abs_cast : type0 -> type0 -> cval -> cval

val cmp_bop : comparison0 -> binop

val abs_arith :
  Zarith_shim.z -> bool -> bool -> binary_operation -> cval -> cval -> cval

val arith_ok : binary_operation -> type0 -> type0 -> bool

val is_cmp : binary_operation -> bool

val fbin64 : binary_operation -> cval -> cval -> cval option

val fbin32 : binary_operation -> cval -> cval -> cval option

val shift_core :
  Zarith_shim.z -> Zarith_shim.z -> binary_operation -> bool -> bool -> bool
  -> bool -> cval -> cval -> cval

val abs_shift :
  binary_operation -> type0 -> type0 -> bool -> cval -> cval -> cval option

val ptr_max : Zarith_shim.z

val iv_in : Zarith_shim.z -> Zarith_shim.z -> ival -> bool

val offs_ok : cval -> bool

val sharp_iv : Zarith_shim.z -> ival -> ival

val sharpen : Zarith_shim.z -> cval -> cval

val ptr_add : Zarith_shim.z -> cval -> cval -> cval

val ptr_arith : Zarith_shim.z -> bool -> cval -> cval -> cval

val abs_padd :
  composite_env -> type0 -> type0 -> bool -> cval -> cval -> cval option

val abs_psub :
  composite_env -> type0 -> type0 -> bool -> cval -> cval -> cval option

val abs_binop :
  composite_env -> binary_operation -> type0 -> type0 -> bool -> cval -> cval
  -> cval option

val notb : cval -> cval

val abs_unop : unary_operation -> type0 -> bool -> cval -> cval

val al1 : alarm_kind -> Zarith_shim.z -> alarm_status -> alarmset

val al_merge : alarmset -> alarmset -> alarmset

val st_of_atruth : cval atruth -> alarm_status

val min_s : Zarith_shim.z -> Zarith_shim.z

val max_s : Zarith_shim.z -> Zarith_shim.z

val ovf_math : binary_operation -> cval -> cval -> cval

val bounded_status : Zarith_shim.z -> Zarith_shim.z -> cval -> alarm_status

val div_ovf_status : Zarith_shim.z -> cval -> cval -> alarm_status

val ovf_status :
  Zarith_shim.z -> binary_operation -> cval -> cval -> alarm_status

val nz_status : cval -> alarm_status

val arith_alarms :
  Zarith_shim.z -> signedness -> Zarith_shim.z -> binary_operation -> cval ->
  cval -> alarmset

val unop_alarms :
  Zarith_shim.z -> unary_operation -> type0 -> cval -> alarmset

val shift_status : Zarith_shim.z -> cval -> alarm_status

val shift_alarms : Zarith_shim.z -> type0 -> type0 -> cval -> alarmset

val nonneg_status : cval -> alarm_status

val shl_neg_alarms : Zarith_shim.z -> type0 -> type0 -> cval -> alarmset

val fin64 : fval -> bool

val fin32 : fval -> bool

val fin_status : cval option -> alarm_status

val binop_alarms :
  Zarith_shim.z -> binary_operation -> type0 -> type0 -> cval -> cval ->
  alarmset

val cast_alarms : Zarith_shim.z -> type0 -> type0 -> alarmset

type res0 = (cval * bool) * alarmset

val find_temp : temp_map -> ident -> bool -> cval * bool

val lv_var : actx -> ident -> cval

val addr_fold : (Zarith_shim.z * ival) list -> addr_bits

val addr_of_cval : cval -> addr_bits

val loc_of_ptr : cval -> Zarith_shim.z -> location

val chunk_info :
  memory_chunk -> ((Zarith_shim.z * intsize) * signedness) option

val read_vou : actx -> model -> cval -> Zarith_shim.z -> v_or_uninit

val read_int :
  actx -> model -> bool -> cval -> Zarith_shim.z -> intsize -> signedness ->
  cval

val read_def : actx -> model -> cval -> Zarith_shim.z -> bool

val read_status : actx -> cval -> Zarith_shim.z -> alarm_status

val read_long : actx -> model -> bool -> cval -> cval

val read_other : actx -> model -> bool -> cval -> memory_chunk -> cval * bool

val ev_read :
  actx -> Zarith_shim.z -> model -> type0 -> cval -> alarmset -> res0

val fld_ofs : composite_env -> type0 -> ident -> Zarith_shim.z option

val fld_ptr : composite_env -> type0 -> ident -> cval -> cval option

val lv_ptr : actx -> (expr -> res0) -> expr -> cval * alarmset

val binop_val :
  composite_env -> binary_operation -> type0 -> type0 -> bool -> cval -> cval
  -> cval

val ev_i : actx -> Zarith_shim.z -> temp_map -> model -> expr -> res0

val omax :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val omin :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val rng_empty : Zarith_shim.z option -> Zarith_shim.z option -> bool

val inr :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z -> bool

val clip : Zarith_shim.z option -> Zarith_shim.z option -> cval -> cval

val ne_clip : Zarith_shim.z -> cval -> cval

val bw : crel -> cval -> cval -> cval

val upd_temp :
  temp_map -> ident -> bool -> cval -> model -> alarmset -> abs_state

val red_temp :
  temp_map -> model -> alarmset -> ident -> (bool -> cval -> cval) ->
  abs_state

val is_int32 : type0 -> bool

val is_long : type0 -> bool

val as_temp : expr -> (ident * type0) option

val red_sides :
  actx -> temp_map -> model -> alarmset -> (type0 -> bool) -> type0 -> bool ->
  comparison0 -> expr -> expr -> abs_state

val bwf64 : bool -> comparison0 -> cval -> cval -> cval

val bwf32 : bool -> comparison0 -> cval -> cval -> cval

val is_f64 : type0 -> bool

val is_f32 : type0 -> bool

val red_sides_g :
  actx -> temp_map -> model -> alarmset -> (type0 -> bool) -> type0 -> (cval
  -> cval -> cval) -> (cval -> cval -> cval) -> expr -> expr -> abs_state

val red_cmp :
  actx -> bool -> binary_operation -> expr -> expr -> temp_map -> model ->
  alarmset -> abs_state

val ev_red :
  actx -> bool -> expr -> temp_map -> model -> alarmset -> abs_state

val engine_ev_expr :
  actx -> Zarith_shim.z -> expr -> abs_state -> cval * alarmset

val engine_ev_lvalue :
  actx -> Zarith_shim.z -> expr -> abs_state -> location * alarmset

val engine_ev_cast :
  actx -> Zarith_shim.z -> type0 -> type0 -> cval -> cval * alarmset

val engine_ev_reduce : actx -> bool -> expr -> abs_state -> abs_state

val engine_eval_ops : eval_ops

val eng_ops : eval_ops

type mini_type =
| MI8
| MU8
| MI16
| MU16
| MI32
| MU32
| MI64
| MU64
| MF32
| MF64
| MPtr of mini_type
| MArray of mini_type * Zarith_shim.z
| MStruct of Zarith_shim.z

val mini_type_to_clight : mini_type -> type0

type mini_unop =
| MUnotbool
| MUnotint
| MUneg
| MUabsfloat

val mini_unop_to_clight : mini_unop -> unary_operation

type mini_binop =
| MBadd
| MBsub
| MBmul
| MBdiv
| MBmod
| MBand
| MBor
| MBxor
| MBshl
| MBshr
| MBeq
| MBne
| MBlt
| MBgt
| MBle
| MBge

val mini_binop_to_clight : mini_binop -> binary_operation

type mini_expr =
| MEint of Zarith_shim.z * mini_type
| MEfloat of Zarith_shim.z * mini_type
| MEtemp of Zarith_shim.z * mini_type
| MEvar of Zarith_shim.z * mini_type
| MEderef of mini_expr * mini_type
| MEaddrof of mini_expr * mini_type
| MEfield of mini_expr * Zarith_shim.z * mini_type
| MEunop of mini_unop * mini_expr * mini_type
| MEbinop of mini_binop * mini_expr * mini_expr * mini_type
| MEcast of mini_expr * mini_type
| MEindex of mini_expr * mini_expr * mini_type

val mini_const_int : Zarith_shim.z -> mini_type -> expr

val mini_const_float : Zarith_shim.z -> mini_type -> expr

val mini_expr_to_clight : mini_expr -> expr

type mini_stmt =
| MSskip
| MSassign of mini_expr * mini_expr
| MSset of Zarith_shim.z * mini_expr
| MSseq of mini_stmt * mini_stmt
| MSif of mini_expr * mini_stmt * mini_stmt
| MSloop of mini_stmt * mini_stmt
| MSwhile of mini_expr * mini_stmt
| MSdowhile of mini_expr * mini_stmt
| MSfor of mini_stmt * mini_expr * mini_stmt * mini_stmt
| MSbreak
| MScontinue
| MSreturn of mini_expr option

val mini_stmt_to_clight : mini_stmt -> statement

type api_var = { av_id : Zarith_shim.z; av_base : Zarith_shim.z;
                 av_size : Zarith_shim.z; av_global : bool;
                 av_read_only : bool }

type api_config = { ac_hints : Zarith_shim.z list; ac_wfuel : Zarith_shim.z;
                    ac_nfuel : Zarith_shim.z; ac_vars : api_var list }

type api_temp = { tp_id : Zarith_shim.z; tp_signed : bool;
                  tp_lo : Zarith_shim.z; tp_hi : Zarith_shim.z }

type api_cell = { ce_base : Zarith_shim.z; ce_offset : Zarith_shim.z;
                  ce_size : Zarith_shim.z; ce_lo : Zarith_shim.z;
                  ce_hi : Zarith_shim.z }

val eng_base_table : api_var list -> (Zarith_shim.z * api_var) list

val eng_var_map : api_var list -> (Zarith_shim.z * base_id0) list

val api_menv : api_var list -> model_env

val api_actx : api_config -> actx

val eng_san : actx -> abs_state -> abs_state

val api_sanitize : api_config -> abs_state -> abs_state

val api_cv_range : Zarith_shim.z -> Zarith_shim.z -> cval

val eng_init_temps : api_temp list -> temp_map

val api_init_temps : api_temp list -> temp_map

val eng_init_mem : model_env -> api_cell list -> model

val api_init_mem : api_config -> api_cell list -> model

val api_init_state : api_config -> api_temp list -> api_cell list -> abs_state

val api_as_is_empty : alarmset -> bool

val api_as_only_true : alarmset -> bool

val api_as_find : Zarith_shim.z -> alarmset -> alarm_status

val api_alarm_key : alarm_kind -> Zarith_shim.z -> Zarith_shim.z

type api_vkind =
| VKBottom
| VKInt
| VKFloat
| VKPointer
| VKTop

type api_obs = { ob_kind : api_vkind; ob_lo : Zarith_shim.z option;
                 ob_hi : Zarith_shim.z option; ob_signed : bool;
                 ob_init : bool }

val eng_ival_bounds :
  ival -> (Zarith_shim.z option * Zarith_shim.z option) option

val eng_summary :
  cval -> api_vkind * (Zarith_shim.z option * Zarith_shim.z option)

val api_obs_cval : bool -> cval -> api_obs

val api_obs_temp : abs_state -> Zarith_shim.z -> api_obs

val api_obs_cell :
  api_config -> abs_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> bool -> api_obs

val api_alarm_list : alarmset -> (Zarith_shim.z * alarm_status) list

type loop_marker = { lm_loop : Zarith_shim.z; lm_current : Zarith_shim.z;
                     lm_limit : Zarith_shim.z }

type part_key = { pk_ration_stamp : (Zarith_shim.z * Zarith_shim.z) option;
                  pk_branches : Zarith_shim.z list;
                  pk_loops : loop_marker list;
                  pk_splits : (Zarith_shim.z * Zarith_shim.z) list;
                  pk_return : Zarith_shim.z option }

val part_key_empty : part_key

val take_n : int -> 'a1 list -> 'a1 list

val key_add_branch : int -> Zarith_shim.z -> part_key -> part_key

val key_set_ration :
  (Zarith_shim.z * Zarith_shim.z) option -> part_key -> part_key

val key_set_return : Zarith_shim.z option -> part_key -> part_key

val key_set_split : Zarith_shim.z -> Zarith_shim.z -> part_key -> part_key

val split_map_remove :
  Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val key_remove_split : Zarith_shim.z -> part_key -> part_key

val key_enter_loop : Zarith_shim.z -> Zarith_shim.z -> part_key -> part_key

val key_incr_loop : Zarith_shim.z -> part_key -> part_key

val loop_markers_remove :
  Zarith_shim.z -> loop_marker list -> loop_marker list

val key_leave_loop : Zarith_shim.z -> part_key -> part_key

val cmp_lex : int -> int -> int

val cmp_option : ('a1 -> 'a1 -> int) -> 'a1 option -> 'a1 option -> int

val cmp_pair :
  ('a1 -> 'a1 -> int) -> ('a2 -> 'a2 -> int) -> ('a1 * 'a2) -> ('a1 * 'a2) ->
  int

val cmp_list : ('a1 -> 'a1 -> int) -> 'a1 list -> 'a1 list -> int

val loop_marker_compare : loop_marker -> loop_marker -> int

val part_key_compare : part_key -> part_key -> int

val part_key_ltb : part_key -> part_key -> bool

type split_return_mode =
| SRNone
| SRAuto
| SRFull
| SRValues of Zarith_shim.z list

type widen_config = { wc_delay : int; wc_period : int;
                      wc_hints : Zarith_shim.z list; wc_wfuel : int;
                      wc_nfuel : int }

type part_policy = { pp_slevel : int; pp_merge_after_loop : bool;
                     pp_history_size : int; pp_auto_unroll_limit : int;
                     pp_split_return : split_return_mode;
                     pp_widen : widen_config }

type bucket_list = (part_key * abs_state) list

type pstore = { ps_buckets : bucket_list; ps_alarms : alarmset }

type pflow = { pf_buckets : bucket_list; pf_alarms : alarmset }

type pout = { po_normal : pflow; po_break : pflow; po_continue : pflow;
              po_return : pflow; po_alarms : alarmset }

type cmp_dir =
| CmpLt
| CmpLe
| CmpGt
| CmpGe
| CmpNe

type counter_kind =
| CKTemp of Zarith_shim.z
| CKVar of Zarith_shim.z

type loop_bound_spec = { lbs_counter : counter_kind; lbs_init : Zarith_shim.z;
                         lbs_bound : Zarith_shim.z; lbs_step : Zarith_shim.z;
                         lbs_cmp : cmp_dir; lbs_bits : Zarith_shim.z;
                         lbs_signed : bool; lbs_is_volatile : bool;
                         lbs_may_alias : bool; lbs_inner_modified : bool }

type unroll_decision =
| UDNoUnroll
| UDUnroll of int

type 'n wto_elem =
| WTOVertex of 'n
| WTOComponent of 'n * 'n wto_elem list

type 'n wto = 'n wto_elem list

val pm_find : part_key -> (part_key * 'a1) list -> 'a1 option

val is_bottom_b : abs_state -> bool

val pm_add_join_aux :
  actx -> part_key -> abs_state -> bucket_list -> bucket_list

val pm_add_join : actx -> part_key -> abs_state -> bucket_list -> bucket_list

val pm_join : actx -> bucket_list -> bucket_list -> bucket_list

val pm_add_widen_aux :
  actx -> Zarith_shim.z list -> part_key -> abs_state -> bucket_list ->
  bucket_list

val pm_add_widen :
  actx -> Zarith_shim.z list -> part_key -> abs_state -> bucket_list ->
  bucket_list

val pm_widen :
  actx -> Zarith_shim.z list -> bucket_list -> bucket_list -> bucket_list

val pm_narrow : actx -> bucket_list -> bucket_list -> bucket_list

val pm_bucket_included : actx -> part_key -> abs_state -> bucket_list -> bool

val pm_is_included : actx -> bucket_list -> bucket_list -> bool

val pm_collapse : actx -> bucket_list -> abs_state

val pm_remap : actx -> (part_key -> part_key) -> bucket_list -> bucket_list

val pm_insert_all : actx -> bucket_list -> bucket_list -> bucket_list

val pm_flat_map :
  actx -> (part_key -> abs_state -> bucket_list) -> bucket_list -> bucket_list

val split_at : int -> 'a1 list -> 'a1 list * 'a1 list

val pm_enforce_slevel : actx -> int -> bucket_list -> bucket_list

val pstore_empty : pstore

val pstore_singleton : part_key -> abs_state -> pstore

val pstore_top : pstore

val pstore_add : actx -> part_key -> abs_state -> pstore -> pstore

val pstore_join : actx -> pstore -> pstore -> pstore

val pstore_widen : actx -> Zarith_shim.z list -> pstore -> pstore -> pstore

val pstore_narrow : actx -> pstore -> pstore -> pstore

val pstore_is_included : actx -> pstore -> pstore -> bool

val pstore_collapse : actx -> pstore -> abs_state

val pstore_enforce_slevel : actx -> int -> pstore -> pstore

val pstore_is_empty : pstore -> bool

val pstore_card : pstore -> int

val pflow_empty : pflow

val pflow_singleton : part_key -> abs_state -> pflow

val pflow_top : pflow

val pflow_add : actx -> part_key -> abs_state -> pflow -> pflow

val pflow_union : actx -> pflow -> pflow -> pflow

val pflow_widen : actx -> Zarith_shim.z list -> pflow -> pflow -> pflow

val pflow_narrow : actx -> pflow -> pflow -> pflow

val pflow_is_included : actx -> pflow -> pflow -> bool

val pflow_collapse : actx -> pflow -> abs_state

val pflow_enforce_slevel : actx -> int -> pflow -> pflow

val pflow_remap : actx -> (part_key -> part_key) -> pflow -> pflow

val pflow_split_branch : actx -> int -> Zarith_shim.z -> pflow -> pflow

val pflow_merge_split : actx -> Zarith_shim.z -> pflow -> pflow

val pflow_merge_all : actx -> pflow -> pflow

val pflow_enter_loop :
  actx -> Zarith_shim.z -> Zarith_shim.z -> pflow -> pflow

val pflow_incr_loop : actx -> Zarith_shim.z -> pflow -> pflow

val pflow_merge_after_loop : actx -> Zarith_shim.z -> pflow -> pflow

val pm_assign_stamps : actx -> Zarith_shim.z -> bucket_list -> bucket_list

val pflow_ration : actx -> int -> pflow -> pflow

val pflow_split_values :
  actx -> Zarith_shim.z -> (abs_state -> (Zarith_shim.z * abs_state) list) ->
  pflow -> pflow

val pflow_tag_return :
  actx -> split_return_mode -> (abs_state -> Zarith_shim.z option) -> pflow ->
  pflow

val flow_to_store : actx -> int -> pflow -> pstore -> pstore

val store_to_flow : pstore -> pflow

val pflow_is_empty : pflow -> bool

val pflow_card : pflow -> int

val pout_bottom : pout

val pout_top : pout

val pout_normal : pflow -> alarmset -> pout

val pout_break : pflow -> alarmset -> pout

val pout_continue : pflow -> alarmset -> pout

val pout_return : pflow -> alarmset -> pout

val pout_join : actx -> pout -> pout -> pout

val pm_transfer_out : actx -> (abs_state -> abs_out) -> bucket_list -> pout

val pflow_transfer : actx -> (abs_state -> abs_out) -> pflow -> pout

val sorted_pkeys_b : (part_key * 'a1) list -> bool

val wf_buckets_b : actx -> bucket_list -> bool

val wf_pstore_b : actx -> pstore -> bool

val wf_pflow_b : actx -> pflow -> bool

val pstore_sanitize : actx -> pstore -> pstore

val pflow_sanitize : actx -> pflow -> pflow

val effective_period : widen_config -> int

val should_widen : widen_config -> int -> bool

val hint_insert : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val merge_hints :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val wto_ascend_flow :
  actx -> int -> widen_config -> (pflow -> Zarith_shim.z list) -> (pflow ->
  pflow) -> pflow -> int -> int -> pflow -> pflow option

val wto_descend_flow :
  actx -> int -> (pflow -> pflow) -> pflow -> int -> pflow -> pflow

val wto_fixpoint_flow :
  actx -> int -> widen_config -> (pflow -> Zarith_shim.z list) -> (pflow ->
  pflow) -> pflow -> pflow

type cfg_env = (Zarith_shim.z * pstore) list

val cfg_get : cfg_env -> Zarith_shim.z -> pstore

val cfg_set : Zarith_shim.z -> pstore -> cfg_env -> cfg_env

val cfg_propagate_edges :
  actx -> int -> (Zarith_shim.z * pflow) list -> cfg_env -> cfg_env

val cfg_eval_vertex :
  actx -> int -> (Zarith_shim.z -> pstore -> (Zarith_shim.z * pflow) list) ->
  Zarith_shim.z -> cfg_env -> cfg_env

val wto_iter_component :
  actx -> int -> widen_config -> (cfg_env -> cfg_env) -> Zarith_shim.z -> int
  -> int -> cfg_env -> cfg_env

val wto_eval_elem :
  actx -> int -> widen_config -> (Zarith_shim.z -> pstore ->
  (Zarith_shim.z * pflow) list) -> Zarith_shim.z wto_elem -> cfg_env ->
  cfg_env

val wto_eval_list :
  actx -> int -> widen_config -> (Zarith_shim.z -> pstore ->
  (Zarith_shim.z * pflow) list) -> Zarith_shim.z wto -> cfg_env -> cfg_env

val int_min_val : Zarith_shim.z -> bool -> Zarith_shim.z

val int_max_val : Zarith_shim.z -> bool -> Zarith_shim.z

val in_int_range : Zarith_shim.z -> bool -> Zarith_shim.z -> bool

val counter_at : Zarith_shim.z -> Zarith_shim.z -> int -> Zarith_shim.z

val no_wraparound_b :
  Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z -> int -> bool

val safe_unroll_precond_b : loop_bound_spec -> bool

val compute_trip_count : loop_bound_spec -> int option

val auto_loop_unroll : loop_bound_spec -> int -> unroll_decision

type unroll_res = { ur_residual : pflow; ur_break : pflow; ur_return : 
                    pflow; ur_alarms : alarmset }

val unroll_prefix :
  actx -> int -> Zarith_shim.z -> (pflow -> pout) -> int -> pflow ->
  unroll_res

val unroll_loop_abstract :
  actx -> part_policy -> Zarith_shim.z -> int -> (pflow -> Zarith_shim.z list)
  -> (pflow -> pout) -> pflow -> pout

val pm_branch_split :
  eval_ops -> actx -> int -> Zarith_shim.z -> expr -> bucket_list ->
  (pflow * pflow) * alarmset

val pflow_branch_split :
  eval_ops -> actx -> int -> Zarith_shim.z -> expr -> pflow ->
  (pflow * pflow) * alarmset

val hints_of_cval : cval -> Zarith_shim.z list

val hints_of_temps : temp_map -> Zarith_shim.z list

val pflow_extract_hints_buckets : bucket_list -> Zarith_shim.z list

val pflow_extract_hints : pflow -> Zarith_shim.z list

val return_key_of_expr :
  eval_ops -> actx -> Zarith_shim.z -> expr option -> abs_state ->
  Zarith_shim.z option

val ptransfer_stmt_g :
  eval_ops -> actx -> part_policy -> Zarith_shim.z -> statement -> pflow ->
  pout

val ptransfer_stmt :
  eval_ops -> actx -> part_policy -> Zarith_shim.z -> statement -> pflow ->
  pout

val enum_range : Zarith_shim.z -> int -> Zarith_shim.z list

val cval_small_ints : int -> cval -> Zarith_shim.z list option

val eq_const_expr : expr -> Zarith_shim.z -> expr

val split_state_on_expr :
  eval_ops -> actx -> int -> expr -> abs_state -> (Zarith_shim.z * abs_state)
  list

val pflow_split_on_expr :
  eval_ops -> actx -> Zarith_shim.z -> int -> expr -> pflow -> pflow

type part_stmt =
| PSMini of mini_stmt
| PSSeq of part_stmt * part_stmt
| PSIf of mini_expr * part_stmt * part_stmt
| PSLoop of Zarith_shim.z option * part_stmt * part_stmt
| PSSlevel of Zarith_shim.z * part_stmt
| PSMergeAll
| PSSplit of Zarith_shim.z * Zarith_shim.z * mini_expr
| PSMerge of Zarith_shim.z
| PSSplitReturn of split_return_mode * part_stmt

val pol_with_slevel : part_policy -> int -> part_policy

val pol_with_split_return : part_policy -> split_return_mode -> part_policy

val ptransfer_part_stmt :
  eval_ops -> actx -> part_policy -> Zarith_shim.z -> part_stmt -> pflow ->
  pout

type api_part_config = { apc_engine : api_config; apc_slevel : Zarith_shim.z;
                         apc_merge_after_loop : bool;
                         apc_history_size : Zarith_shim.z;
                         apc_auto_unroll_limit : Zarith_shim.z;
                         apc_split_return : split_return_mode;
                         apc_widen_delay : Zarith_shim.z;
                         apc_widen_period : Zarith_shim.z }

val api_p_policy : api_part_config -> part_policy

val api_p_actx : api_part_config -> actx

val api_p_sanitize_flow : api_part_config -> pflow -> pflow

val api_p_sanitize_store : api_part_config -> pstore -> pstore

val api_p_init_flow :
  api_part_config -> api_temp list -> api_cell list -> pflow

val api_p_init_store :
  api_part_config -> api_temp list -> api_cell list -> pstore

val api_p_flow_empty : pflow

val api_p_flow_top : pflow

val api_p_store_empty : pstore

val api_p_store_top : pstore

val api_p_store_add :
  api_part_config -> part_key -> abs_state -> pstore -> pstore

val api_p_store_join : api_part_config -> pstore -> pstore -> pstore

val api_p_store_widen : api_part_config -> pstore -> pstore -> pstore

val api_p_store_narrow : api_part_config -> pstore -> pstore -> pstore

val api_p_store_is_included : api_part_config -> pstore -> pstore -> bool

val api_p_store_collapse : api_part_config -> pstore -> abs_state

val api_p_store_enforce_slevel :
  api_part_config -> Zarith_shim.z -> pstore -> pstore

val api_p_store_card : pstore -> Zarith_shim.z

val api_p_store_is_empty : pstore -> bool

val api_p_flow_add :
  api_part_config -> part_key -> abs_state -> pflow -> pflow

val api_p_flow_union : api_part_config -> pflow -> pflow -> pflow

val api_p_flow_widen : api_part_config -> pflow -> pflow -> pflow

val api_p_flow_narrow : api_part_config -> pflow -> pflow -> pflow

val api_p_flow_is_included : api_part_config -> pflow -> pflow -> bool

val api_p_flow_collapse : api_part_config -> pflow -> abs_state

val api_p_flow_enforce_slevel :
  api_part_config -> Zarith_shim.z -> pflow -> pflow

val api_p_flow_ration : api_part_config -> Zarith_shim.z -> pflow -> pflow

val api_p_flow_split_branch :
  api_part_config -> Zarith_shim.z -> pflow -> pflow

val api_p_flow_split_on_expr :
  api_part_config -> Zarith_shim.z -> Zarith_shim.z -> mini_expr -> pflow ->
  pflow

val api_p_flow_merge_split :
  api_part_config -> Zarith_shim.z -> pflow -> pflow

val api_p_flow_merge_all : api_part_config -> pflow -> pflow

val api_p_flow_merge_after_loop :
  api_part_config -> Zarith_shim.z -> pflow -> pflow

val api_p_flow_tag_return :
  api_part_config -> mini_expr option -> pflow -> pflow

val api_p_flow_card : pflow -> Zarith_shim.z

val api_p_flow_is_empty : pflow -> bool

val api_p_flow_to_store : api_part_config -> pflow -> pstore -> pstore

val api_p_store_to_flow : pstore -> pflow

val api_p_auto_loop_unroll :
  loop_bound_spec -> Zarith_shim.z -> unroll_decision

val api_p_compute_trip_count : loop_bound_spec -> Zarith_shim.z option

val api_p_no_wraparound :
  Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val api_p_should_widen :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_p_wto_fixpoint_flow :
  api_part_config -> (pflow -> pflow) -> pflow -> pflow

val api_p_wto_eval :
  api_part_config -> (Zarith_shim.z -> pstore -> (Zarith_shim.z * pflow) list)
  -> Zarith_shim.z wto -> cfg_env -> cfg_env

val api_p_transfer_stmt :
  api_part_config -> Zarith_shim.z -> mini_stmt -> pflow -> pout

val api_p_analyze : api_part_config -> mini_stmt -> pflow -> pout

val api_p_analyze_part : api_part_config -> part_stmt -> pflow -> pout

val api_p_out_normal : pout -> pflow

val api_p_out_break : pout -> pflow

val api_p_out_continue : pout -> pflow

val api_p_out_return : pout -> pflow

val api_p_out_alarms : pout -> alarmset

val api_p_obs_flow_temp : api_part_config -> pflow -> Zarith_shim.z -> api_obs

val api_p_obs_flow_buckets_temp : pflow -> Zarith_shim.z -> api_obs list

val api_p_obs_flow_cell :
  api_part_config -> pflow -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> bool -> api_obs

val api_p_key_empty : part_key

val api_p_as_is_empty : alarmset -> bool

val api_p_as_only_true : alarmset -> bool

val api_p_as_find : Zarith_shim.z -> alarmset -> alarm_status

val api_p_alarm_key : alarm_kind -> Zarith_shim.z -> Zarith_shim.z

val api_p_alarm_list : alarmset -> (Zarith_shim.z * alarm_status) list

val api_p_exported_ops : Zarith_shim.z
