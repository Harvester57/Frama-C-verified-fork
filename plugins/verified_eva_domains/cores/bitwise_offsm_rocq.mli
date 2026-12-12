
val implb : bool -> bool -> bool

val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int



type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)

val eqb : bool -> bool -> bool

module Pos :
 sig
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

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

  val shiftl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module N :
 sig
 end

module Coq_N :
 sig
  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

module Z :
 sig
  val double : Zarith_shim.z -> Zarith_shim.z

  val succ_double : Zarith_shim.z -> Zarith_shim.z

  val pred_double : Zarith_shim.z -> Zarith_shim.z

  val pos_sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val add : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val opp : Zarith_shim.z -> Zarith_shim.z

  val sub : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
 end

module Coq_Z :
 sig
  val to_nat : Zarith_shim.z -> int

  val of_nat : int -> Zarith_shim.z

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val encode_key : Zarith_shim.z -> Zarith_shim.z

val mask_prefix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val match_prefix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val branch_bit : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type 'v ptree =
| Empty
| Leaf of Zarith_shim.z * 'v
| Branch of Zarith_shim.z * Zarith_shim.z * 'v ptree * 'v ptree

val pt_find_aux : Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree -> 'a1 option

val pt_find : Zarith_shim.z -> 'a1 ptree -> 'a1 option

val pt_empty : 'a1 ptree

val mk_branch_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree ->
  'a1 ptree -> 'a1 ptree

val join_ne_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> Zarith_shim.z ->
  'a1 ptree -> 'a1 ptree

val join_opt_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> Zarith_shim.z ->
  'a1 ptree -> 'a1 ptree

val pt_add_aux :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1
  ptree -> 'a1 ptree

val pt_add_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 -> 'a1 ptree -> 'a1 ptree

val pt_add : Zarith_shim.z -> 'a1 -> 'a1 ptree -> 'a1 ptree

val pt_remove_aux :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree ->
  'a1 ptree

val pt_remove_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> 'a1 ptree

val pt_replace_aux :
  ('a1 ptree -> 'a1 ptree) -> ('a1 option -> 'a1 option) -> Zarith_shim.z ->
  Zarith_shim.z -> 'a1 ptree -> 'a1 ptree

val pt_replace_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 option -> 'a1 option) -> Zarith_shim.z ->
  'a1 ptree -> 'a1 ptree

val pt_filter_map_hc :
  ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2 option) -> 'a1
  ptree -> 'a2 ptree

val pt_filter_hc :
  ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z -> 'a1 -> bool) -> 'a1 ptree ->
  'a1 ptree

val pt_to_list_acc :
  'a1 ptree -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

val pt_to_list : 'a1 ptree -> (Zarith_shim.z * 'a1) list

val pt_generic_merge_hc :
  ('a3 ptree -> 'a3 ptree) -> ('a1 ptree -> 'a2 ptree -> 'a3 ptree option) ->
  ('a1 ptree -> 'a3 ptree) -> ('a2 ptree -> 'a3 ptree) -> (Zarith_shim.z ->
  'a1 -> 'a2 -> 'a3 option) -> 'a1 ptree -> 'a2 ptree -> 'a3 ptree

type 'v homo_empty_action =
| HEA_Neutral
| HEA_Absorbing
| HEA_Traversing of (Zarith_shim.z -> 'v -> 'v option)

val apply_hea_hc :
  ('a1 ptree -> 'a1 ptree) -> 'a1 homo_empty_action -> 'a1 ptree -> 'a1 ptree

val pt_merge_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> bool ->
  (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option) -> 'a1 homo_empty_action -> 'a1
  homo_empty_action -> 'a1 ptree -> 'a1 ptree -> 'a1 ptree

val pt_inter_with_shape_hc :
  ('a2 ptree -> 'a2 ptree) -> 'a1 ptree -> 'a2 ptree -> 'a2 ptree

val pt_diff_with_shape_hc :
  ('a2 ptree -> 'a2 ptree) -> 'a1 ptree -> 'a2 ptree -> 'a2 ptree

type pred_mode =
| Pred_Universal
| Pred_Existential

type fast_decision =
| FD_True
| FD_False
| FD_Unknown

val combine_mode : pred_mode -> bool -> bool -> bool

val pt_binary_predicate :
  pred_mode -> ('a1 ptree -> 'a2 ptree -> fast_decision) -> (Zarith_shim.z ->
  'a1 -> 'a2 -> bool) -> ('a1 ptree -> bool) -> ('a2 ptree -> bool) -> 'a1
  ptree -> 'a2 ptree -> bool

type pset = unit ptree

val ps_empty : pset

val ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset

val ps_add : Zarith_shim.z -> pset -> pset

val ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset

val ps_of_list : Zarith_shim.z list -> pset

type 'a or_bottom =
| Bottom
| Value of 'a

type ival_in =
| IBot
| IRange of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z

val ival_in_is_bottom : ival_in -> bool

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

val size_from_validity : base_validity -> Zarith_shim.z or_bottom

val validity_bounds : base_validity -> (Zarith_shim.z * Zarith_shim.z) option

val trim_by_validity : ival_in -> Zarith_shim.z -> base_validity -> tr_offset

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

val vou_zero : v_or_uninit

val vou_top : v_or_uninit

val vou_merge_neutral_element : v_or_uninit

val vou_singleton : Zarith_shim.z -> v_or_uninit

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

val vou_cardinal_zero_or_one : v_or_uninit -> bool

type slice = { sl_lo : Zarith_shim.z; sl_hi : Zarith_shim.z;
               sl_rem : Zarith_shim.z; sl_modu : Zarith_shim.z;
               sl_val : v_or_uninit }

type offsetmap = slice list

val abs_rem : slice -> Zarith_shim.z

val mk_norm_slice :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  v_or_uninit -> slice

val slice_restrict : slice -> Zarith_shim.z -> Zarith_shim.z -> slice

val slice_shift : Zarith_shim.z -> slice -> slice

val slices_can_coalesce : slice -> slice -> bool

val cons_coalesce : slice -> offsetmap -> offsetmap

val om_last_hi : offsetmap -> Zarith_shim.z

val om_size : offsetmap -> Zarith_shim.z

val om_create : Zarith_shim.z -> v_or_uninit -> Zarith_shim.z -> offsetmap

val om_create_isotropic : Zarith_shim.z -> v_or_uninit -> offsetmap

val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

val bopp : Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom0 =
| Bottom0
| Value0 of 'a

val z_cast : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val min_le_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val max_ge_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val min_min :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val max_max :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val round_up_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_down_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val top : itv

val inject_singleton : Zarith_shim.z -> itv

val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val make_or_bottom :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> itv or_bottom0

val make :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> itv or_bottom0

val mem : Zarith_shim.z -> itv -> bool

type fprec =
| Single
| Double

type flt = binary_float

val flt_zero : Zarith_shim.z -> Zarith_shim.z -> bool -> flt

val flt_pos_zero : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg_zero : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_inf : Zarith_shim.z -> Zarith_shim.z -> bool -> flt

val flt_pos_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg : Zarith_shim.z -> Zarith_shim.z -> flt -> flt

val flt_is_nan : Zarith_shim.z -> Zarith_shim.z -> flt -> bool

val flt_total_compare : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> int

val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ltb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

type fval =
| FNaN
| FItv of flt * flt * bool

type 'a or_bottom1 =
| Bottom1
| Value1 of 'a

val singleton : Zarith_shim.z -> Zarith_shim.z -> flt -> fval

val top0 : Zarith_shim.z -> Zarith_shim.z -> fval

val contains_pos_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_neg_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_a_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val contains_non_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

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

type unop =
| UNeg
| UBNot
| ULNot

type ikind = { ik_size : Zarith_shim.z; ik_signed : bool }

type ctype =
| CTInt of ikind
| CTFloat of fprec
| CTPtr of Zarith_shim.z

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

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

val bi_is_static : base_info -> bool

type addr_bits =
| ABTop of base_set0 * origin0
| ABMap of (base_id0 * ival_in) list

type size_or_top =
| SValue of Zarith_shim.z
| STop

type location = { loc_addr : addr_bits; loc_size : size_or_top }

type offsm_or_top =
| O of offsetmap
| Top

type shift_dir =
| SLeft
| SRight

type bw_unop =
| BwBNot
| BwNeg
| BwLNot

type bw_binop =
| BwShiftlt
| BwShiftrt
| BwBAnd
| BwBOr
| BwBXor
| BwPlusA
| BwMinusA
| BwEq
| BwNe
| BwLt
| BwLe
| BwGt
| BwGe

type scalar_type =
| STInt of Zarith_shim.z * bool
| STPtr of Zarith_shim.z
| STFloat of bool

type bit_info =
| BitZero
| BitOne
| BitZeroOne

val slice_eqb : slice -> slice -> bool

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

val narrow : itv -> itv -> itv or_bottom0

val neg : itv -> itv

val add_singleton_int : Zarith_shim.z -> itv -> itv

val bottom_join : itv or_bottom0 -> itv or_bottom0 -> itv or_bottom0

val cast : Zarith_shim.z -> bool -> itv -> itv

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
  (itv -> itv -> itv) -> itv or_bottom0 -> itv or_bottom0 -> itv or_bottom0

val eval_quads : (itv -> itv -> itv) -> itv -> itv -> itv

val bitwise_and : itv -> itv -> itv

val bitwise_or : itv -> itv -> itv

val bitwise_xor_quad : itv -> itv -> itv

val bitwise_xor : itv -> itv -> itv

val sweep2_map :
  (slice -> slice -> slice) -> offsetmap -> offsetmap -> offsetmap

val sweep2_ob :
  (slice -> slice -> slice or_bottom) -> offsetmap -> offsetmap -> offsetmap
  or_bottom

val slice_is_included_aligned : slice -> slice -> bool

val boundary_aligned_for : slice -> Zarith_shim.z -> bool

val om_is_included : offsetmap -> offsetmap -> bool

val slice_join : slice -> slice -> slice

val om_join : offsetmap -> offsetmap -> offsetmap

val slice_widen : slice -> slice -> slice

val om_widen : offsetmap -> offsetmap -> offsetmap

val vou_narrow_flags : v_or_uninit -> v_or_uninit -> v_or_uninit

val slice_full_windows : slice -> bool

val slice_narrow_reinterpret : bool -> slice -> slice -> slice or_bottom

val om_narrow_reinterpret :
  bool -> offsetmap -> offsetmap -> offsetmap or_bottom

val om_map_on_values : (v_or_uninit -> v_or_uninit) -> offsetmap -> offsetmap

val om_find_imprecise_everywhere : offsetmap -> v_or_uninit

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
  Zarith_shim.z -> offsetmap -> offsetmap or_bottom

val om_copy_slice_aux :
  Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap

val om_copy_slice :
  Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap or_bottom

val om_paste_exact_at :
  Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap -> offsetmap

val om_paste_weak_at :
  Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap -> offsetmap

val om_paste_weak_set :
  Zarith_shim.z -> offsetmap -> offsetmap -> Zarith_shim.z list -> offsetmap
  -> offsetmap

val om_paste_interval_loop :
  int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> offsetmap ->
  offsetmap -> offsetmap -> offsetmap

val om_paste_slice :
  base_validity -> bool -> offsetmap -> Zarith_shim.z -> ival_in -> offsetmap
  -> offsetmap or_bottom

val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool

val sorted_inter :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val bs_mem_b : base_id -> base_set -> bool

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

val cv_singleton_zero : cval

val cv_inject_ival : ival -> cval

val cv_inject_float32 : fval -> cval

val cv_inject_float64 : fval -> cval

val cv_is_bottom : cval -> bool

val cv_contains_zero : cval -> bool

val cv_contains_non_zero : cval -> bool

val cv_topify_with_origin : origin -> cval -> cval

val join0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val narrow0 :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom1

val iv_narrow : ival -> ival -> ival

val cv_map_narrow :
  (base_id * ival) list -> (base_id * ival) list -> (base_id * ival) list

val cv_narrow : cval -> cval -> cval

val cv_is_zero : cval -> bool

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

val bSN2B :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float ->
  binary_float0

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

val is_singleton : Zarith_shim.z -> int_set

val is_insert : Zarith_shim.z -> int_set -> int_set

val is_of_list : Zarith_shim.z list -> int_set

val is_map : (Zarith_shim.z -> Zarith_shim.z) -> int_set -> int_set

val is_last : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val gcd_diffs :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val is_to_itv : int_set -> itv

val gen_arith : int -> Zarith_shim.z -> Zarith_shim.z -> int_set

val is_of_itv_opt : Zarith_shim.z -> itv -> int_set option

val is_promote_or_set : Zarith_shim.z -> int_set -> ival

val iv_of_itv : Zarith_shim.z -> itv -> ival

val iv_bottom : ival

val iv_top : ival

val iv_inject_singleton : Zarith_shim.z -> Zarith_shim.z -> ival

val iv_inject_set : Zarith_shim.z -> Zarith_shim.z list -> ival

val iv_inject_range :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option -> ival

val iv_cast_int_to_int :
  Zarith_shim.z -> Zarith_shim.z -> bool -> ival -> ival

val b32_canon_nan : binary32

val b64_canon_nan : binary64

val flt32_to_bits : flt -> Zarith_shim.z

val flt32_of_bits : Zarith_shim.z -> flt

val flt64_to_bits : flt -> Zarith_shim.z

val flt64_of_bits : Zarith_shim.z -> flt

val f32_sign_bit : Zarith_shim.z

val f32_pos_inf_bits : Zarith_shim.z

val f32_neg_inf_bits : Zarith_shim.z

val f32_mod_bits : Zarith_shim.z

val f64_sign_bit : Zarith_shim.z

val f64_pos_inf_bits : Zarith_shim.z

val f64_neg_inf_bits : Zarith_shim.z

val f64_mod_bits : Zarith_shim.z

val opt_fval_join :
  Zarith_shim.z -> Zarith_shim.z -> fval option -> fval option -> fval option

val reinterpret_range_f32 : Zarith_shim.z -> Zarith_shim.z -> fval option

val reinterpret_range_f64 : Zarith_shim.z -> Zarith_shim.z -> fval option

val join_fval_list :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z -> flt) -> Zarith_shim.z
  list -> fval option

val iv_reinterpret_as_float : fprec -> ival -> ival

val opt_range_join :
  (Zarith_shim.z * Zarith_shim.z) option -> (Zarith_shim.z * Zarith_shim.z)
  option -> (Zarith_shim.z * Zarith_shim.z) option

val f32_bits_range : fval -> Zarith_shim.z * Zarith_shim.z

val f64_bits_range : fval -> Zarith_shim.z * Zarith_shim.z

val iv_reinterpret_as_int :
  Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival

val neg0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

val cv_map_all_int_only : (base_id * ival) list -> bool

val cv_map_values :
  (base_id -> ival -> ival) -> (base_id * ival) list -> (base_id * ival) list

val cv_lift_unop_itv : (itv -> itv) -> cval -> cval

val cv_cast_int_to_int : Zarith_shim.z -> bool -> cval -> cval

val cv_bitwise_not : cval -> cval

val cv_extract_f32 : cval -> fval option

val cv_extract_f64 : cval -> fval option

val rewrap_integer : Zarith_shim.z -> ikind -> cval -> cval

val forward_unop : Zarith_shim.z -> unop -> ctype -> cval -> cval

val reinterpret : Zarith_shim.z -> ctype -> cval -> cval

val v_scalar_of_cval : cval -> v_scalar

val vou_of_cval : cval -> v_or_uninit

val cval_of_v_scalar : v_scalar -> cval

val cval_of_vou : v_or_uninit -> cval

val ov_default : Zarith_shim.z -> offsetmap

val ov_inject : Zarith_shim.z -> v_or_uninit -> offsetmap

val ov_basic_copy :
  Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap or_bottom

val ov_basic_paste :
  Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap -> offsetmap
  or_bottom

val vou_reinterpret_unsigned : Zarith_shim.z -> v_or_uninit -> v_or_uninit

val ov_basic_find :
  bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> v_or_uninit

val ov_basic_add :
  bool -> Zarith_shim.z -> Zarith_shim.z -> v_or_uninit -> offsetmap ->
  offsetmap or_bottom

val ival_in_has_zero : ival_in -> bool

val ival_in_has_nonzero : ival_in -> bool

val ov_read_bit : bool -> offsetmap -> Zarith_shim.z -> bit_info

val explode_emit_run :
  slice -> Zarith_shim.z -> Zarith_shim.z -> bit_info -> offsetmap

val explode_slice_bits :
  bool -> slice -> offsetmap -> Zarith_shim.z -> Zarith_shim.z -> bit_info ->
  int -> offsetmap

val explode_slice : bool -> offsetmap -> slice -> offsetmap

val explode_list : bool -> offsetmap -> offsetmap -> offsetmap

val ov_explode : bool -> offsetmap -> offsetmap

val ov_is_zero : slice -> bool

val ov_is_all_ones : Zarith_shim.z -> slice -> bool

val ov_same_concr : slice -> slice -> bool

val vou_to_itv : v_or_uninit -> itv

val itv_to_vou : itv -> v_or_uninit

val vou_bw_binop : bw_binop -> v_or_uninit -> v_or_uninit -> v_or_uninit

val ov_lift_slice : bw_binop -> bool -> slice -> slice -> slice

val ov_aux_or : bool -> slice -> slice -> slice

val ov_aux_and : bool -> slice -> slice -> slice

val ov_aux_xor : bool -> slice -> slice -> slice

val ov_map2 :
  (slice -> slice -> slice) -> offsetmap -> offsetmap -> offsetmap option

val ov_bitwise_or : bool -> offsetmap -> offsetmap -> offsetmap option

val ov_bitwise_and : bool -> offsetmap -> offsetmap -> offsetmap option

val ov_bitwise_xor : bool -> offsetmap -> offsetmap -> offsetmap option

val ov_vou_bnot : v_or_uninit -> v_or_uninit

val ov_bnot : offsetmap -> offsetmap

val ov_sign_bit : bool -> Zarith_shim.z -> offsetmap -> v_or_uninit

val ov_signed_default :
  bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap

val ov_shift :
  bool -> Zarith_shim.z -> bool -> offsetmap -> shift_dir -> Zarith_shim.z ->
  offsetmap

val ov_cast :
  bool -> Zarith_shim.z -> Zarith_shim.z -> bool -> offsetmap -> offsm_or_top

val ov_top : offsm_or_top

val ov_is_included : offsm_or_top -> offsm_or_top -> bool

val ov_join : offsm_or_top -> offsm_or_top -> offsm_or_top

val ov_widen : offsm_or_top -> offsm_or_top -> offsm_or_top

val ov_narrow : bool -> offsm_or_top -> offsm_or_top -> offsm_or_top or_bottom

val ov_forward_unop : bw_unop -> offsm_or_top -> offsm_or_top

val ov_forward_binop :
  bool -> bw_binop -> offsm_or_top -> offsm_or_top -> offsm_or_top

val ov_forward_cast :
  bool -> scalar_type -> scalar_type -> offsm_or_top -> offsm_or_top

val ov_backward_unop :
  bw_unop -> offsm_or_top -> offsm_or_top -> offsm_or_top option

val ov_backward_binop :
  bw_binop -> offsm_or_top -> offsm_or_top -> offsm_or_top -> offsm_or_top
  option * offsm_or_top option

val ov_backward_cast :
  scalar_type -> scalar_type -> offsm_or_top -> offsm_or_top -> offsm_or_top
  option

val scalar_bits : scalar_type -> Zarith_shim.z

val ov_to_offsm : scalar_type -> cval -> offsm_or_top -> offsm_or_top

val scalar_to_ctype : scalar_type -> ctype

val ov_strengthen_v : bool -> scalar_type -> cval -> offsm_or_top -> cval

type prod_val = { pv_cval : cval; pv_offsm : offsm_or_top }

val ov_reduced_unop : bool -> scalar_type -> bw_unop -> prod_val -> prod_val

val cval_project_int : cval -> Zarith_shim.z option

val ov_reduced_binop :
  bool -> scalar_type -> bw_binop -> prod_val -> prod_val -> cval -> prod_val

val ov_reduced_cast :
  bool -> scalar_type -> scalar_type -> prod_val -> cval -> prod_val

val ov_float32_bits_to_offsm : Zarith_shim.z -> offsm_or_top

val ov_float64_bits_to_offsm : Zarith_shim.z -> offsm_or_top

val ov_merge_split_rem_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val ov_read_bit_upstream : bool -> offsetmap -> Zarith_shim.z -> bit_info

val ov_signed_default_upstream :
  bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap

val ov_bnot_float_upstream : bool -> offsetmap -> offsetmap option

val ov_merge_mismatch_upstream :
  bool -> bw_binop -> offsetmap -> offsetmap -> offsetmap option

val ov_reduced_shift_upstream :
  bool -> scalar_type -> bw_binop -> prod_val -> prod_val -> cval -> prod_val

val ival_top : ival_in

val ob_join :
  offsetmap or_bottom -> offsetmap or_bottom -> offsetmap or_bottom

val ob_join_list : offsetmap or_bottom list -> offsetmap or_bottom

val addr_top_all : addr_bits -> bool

val addr_is_map : addr_bits -> bool

val loc_keys : addr_bits -> (base_id0 * ival_in) list

val single_key : (Zarith_shim.z * 'a1) list -> bool

val offsets_from : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val copy_imprecise : Zarith_shim.z -> offsetmap -> offsetmap or_bottom

val copy_at_list :
  Zarith_shim.z -> offsetmap -> Zarith_shim.z list -> offsetmap or_bottom

val copy_one :
  base_validity -> ival_in -> Zarith_shim.z -> offsetmap -> offsetmap
  or_bottom

val top_offsetmap : Zarith_shim.z -> offsetmap

val upd_paste :
  model_env -> bool -> offsetmap -> Zarith_shim.z -> base_id0 -> ival_in ->
  offsetmap -> offsetmap or_bottom

type bw_state =
| BWBottom
| BWTop
| BWMap of offsetmap ptree

val bw_default_offsetmap : base_info -> offsetmap or_bottom

val bw_find_or_default :
  model_env -> base_id0 -> offsetmap ptree -> offsetmap or_bottom

val vou_is_top : v_or_uninit -> bool

val om_is_all_top : offsetmap -> bool

val pt_for_all : (Zarith_shim.z -> 'a1 -> bool) -> 'a1 ptree -> bool

val bw_bottom : bw_state

val bw_top : bw_state

val bw_empty : bw_state

val bw_combine_hc :
  (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap ptree
  -> bool) -> (offsetmap -> offsetmap -> bool) -> (offsetmap -> offsetmap ->
  offsetmap) -> offsetmap ptree -> offsetmap ptree -> offsetmap ptree

val bw_join_hc :
  (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap ptree
  -> bool) -> (offsetmap -> offsetmap -> bool) -> model_env -> bw_state ->
  bw_state -> bw_state

val bw_widen_hc :
  (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap ptree
  -> bool) -> (offsetmap -> offsetmap -> bool) -> model_env -> bw_state ->
  bw_state -> bw_state

val bw_join : model_env -> bw_state -> bw_state -> bw_state

val bw_widen : model_env -> bw_state -> bw_state -> bw_state

val bw_is_included_hc :
  (offsetmap ptree -> offsetmap ptree -> bool) -> (offsetmap -> offsetmap ->
  bool) -> model_env -> bw_state -> bw_state -> bool

val bw_is_included : model_env -> bw_state -> bw_state -> bool

val bw_narrow_collapses_hc :
  (offsetmap ptree -> offsetmap ptree -> bool) -> (offsetmap -> offsetmap ->
  bool) -> model_env -> bool -> offsetmap ptree -> offsetmap ptree -> bool

val bw_narrow_merge_hc :
  (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap ptree
  -> bool) -> (offsetmap -> offsetmap -> bool) -> bool -> offsetmap ptree ->
  offsetmap ptree -> offsetmap ptree

val bw_narrow_hc :
  (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap ptree
  -> bool) -> (offsetmap -> offsetmap -> bool) -> model_env -> bool ->
  bw_state -> bw_state -> bw_state

val bw_narrow : model_env -> bool -> bw_state -> bw_state -> bw_state

val bw_update_keys_hc :
  (offsetmap ptree -> offsetmap ptree) -> model_env -> offsetmap ptree ->
  (base_id0 * 'a1) list -> (base_id0 -> 'a1 -> offsetmap -> offsetmap
  or_bottom) -> offsetmap ptree

val bw_write_nb :
  model_env -> offsetmap ptree -> (base_id0 * 'a1) list -> (base_id0 -> 'a1 ->
  offsetmap -> offsetmap or_bottom) -> bool

val bw_write_hc :
  (offsetmap ptree -> offsetmap ptree) -> model_env -> offsetmap ptree ->
  (base_id0 * 'a1) list -> (base_id0 -> 'a1 -> offsetmap -> offsetmap
  or_bottom) -> bw_state

val bw_remove_list_hc :
  (offsetmap ptree -> offsetmap ptree) -> base_id0 list -> offsetmap ptree ->
  offsetmap ptree

val bw_kill_bases_hc :
  (offsetmap ptree -> offsetmap ptree) -> model_env -> addr_bits -> bw_state
  -> bw_state

val bw_kill_bases : model_env -> addr_bits -> bw_state -> bw_state

val bw_paste_offsetmap_hc :
  (offsetmap ptree -> offsetmap ptree) -> model_env -> bool -> bool ->
  bw_state -> offsetmap -> addr_bits -> Zarith_shim.z -> bw_state

val bw_paste_offsetmap :
  model_env -> bool -> bool -> bw_state -> offsetmap -> addr_bits ->
  Zarith_shim.z -> bw_state

val bw_kill_keys_hc :
  (offsetmap ptree -> offsetmap ptree) -> model_env -> Zarith_shim.z ->
  offsetmap ptree -> (base_id0 * ival_in) list -> offsetmap ptree

val bw_kill_hc :
  (offsetmap ptree -> offsetmap ptree) -> model_env -> bool -> location ->
  bw_state -> bw_state

val bw_kill : model_env -> bool -> location -> bw_state -> bw_state

val bw_store_hc :
  (offsetmap ptree -> offsetmap ptree) -> model_env -> bool -> bool ->
  location -> offsm_or_top -> bw_state -> bw_state

val bw_store :
  model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
  bw_state

val bw_assign_hc :
  (offsetmap ptree -> offsetmap ptree) -> model_env -> bool -> bool ->
  location -> offsm_or_top -> bw_state -> bw_state

val bw_assign :
  model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
  bw_state

val bw_copy_keys :
  model_env -> offsetmap ptree -> (base_id0 * ival_in) list -> Zarith_shim.z
  -> offsetmap or_bottom

val bw_find_loc : model_env -> bool -> bw_state -> location -> offsm_or_top

val bw_extract_lval :
  model_env -> bool -> bw_state -> location -> offsm_or_top

type bw_expr =
| BELval of location * Zarith_shim.z * bool
| BEConst of Zarith_shim.z * Zarith_shim.z
| BEUnop of bw_unop * bw_expr * Zarith_shim.z
| BEBinop of bw_binop * bw_expr * bw_expr * Zarith_shim.z
| BECast of bw_expr * scalar_type * scalar_type

val bw_extract_expr : model_env -> bool -> bw_state -> bw_expr -> offsm_or_top

val bw_filter_base_hc :
  (offsetmap ptree -> offsetmap ptree) -> (base_id0 -> bool) -> bw_state ->
  bw_state

val bw_filter_base : (base_id0 -> bool) -> bw_state -> bw_state

val bw_filter_shape_hc :
  (offsetmap ptree -> offsetmap ptree) -> pset -> bw_state -> bw_state

val bw_overwrite_hc :
  (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap ptree
  -> bool) -> pset -> bw_state -> bw_state -> bw_state

val bw_remove_variables_hc :
  (offsetmap ptree -> offsetmap ptree) -> base_id0 list -> bw_state ->
  bw_state

val bw_remove_variables : base_id0 list -> bw_state -> bw_state

val bw_enter_scope_hc :
  (offsetmap ptree -> offsetmap ptree) -> base_id0 list -> bw_state ->
  bw_state

val bw_leave_scope_hc :
  (offsetmap ptree -> offsetmap ptree) -> base_id0 list -> bw_state ->
  bw_state

val bw_finalize_call_hc :
  (offsetmap ptree -> offsetmap ptree) -> base_id0 list -> bw_state ->
  bw_state

val bw_enter_scope : base_id0 list -> bw_state -> bw_state

val bw_leave_scope : base_id0 list -> bw_state -> bw_state

val bw_start_call_hc :
  (offsetmap ptree -> offsetmap ptree) ->
  ((base_id0 * location) * offsm_or_top) list -> model_env -> bool -> bw_state
  -> bw_state

val bw_start_call :
  ((base_id0 * location) * offsm_or_top) list -> model_env -> bool -> bw_state
  -> bw_state

val bw_finalize_call : base_id0 list -> bw_state -> bw_state

val bw_assume_hc :
  (offsetmap ptree -> offsetmap ptree) -> model_env -> bool -> location ->
  offsm_or_top -> bw_state -> bw_state

val bw_assume :
  model_env -> bool -> location -> offsm_or_top -> bw_state -> bw_state

val bw_store_top_size_upstream :
  model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
  bw_state option

val bw_store_size0_garbled_upstream :
  model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
  bw_state

val bw_cexp_is_single_slice : offsetmap -> bool

val bw_cexp_norm_val : bool -> offsm_or_top -> offsm_or_top

val bw_cexp_inject_int : Zarith_shim.z -> Zarith_shim.z -> offsm_or_top

val bw_cexp_forward_cast :
  bool -> scalar_type option -> scalar_type option -> bool -> offsm_or_top ->
  offsm_or_top

val bw_cexp_to_offsm :
  scalar_type -> cval -> Zarith_shim.z option -> Zarith_shim.z option ->
  offsm_or_top -> offsm_or_top

type bw_unop_plan =
| UnopUseCore of prod_val
| UnopNarrowNative of offsm_or_top * prod_val

val bw_cexp_reduced_unop_plan :
  bool -> scalar_type -> bw_unop -> cval -> bool -> Zarith_shim.z option ->
  Zarith_shim.z option -> offsm_or_top -> bw_unop_plan

val bw_cexp_reduced_binop_prep :
  scalar_type -> bw_binop -> cval -> cval -> Zarith_shim.z option ->
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option ->
  offsm_or_top -> offsm_or_top -> offsm_or_top * offsm_or_top

type bw_binop_finish =
| BinopKeepNativeCval of offsm_or_top
| BinopNarrowCval of prod_val

val bw_cexp_reduced_binop_finish :
  bool -> scalar_type -> bw_binop -> cval -> cval -> cval -> offsm_or_top ->
  offsm_or_top -> bw_binop_finish

val bw_cexp_rewrap_integer :
  bool -> Zarith_shim.z -> bool -> cval -> offsm_or_top -> cval option

type bw_cast_finish =
| CastKeepNative
| CastStrengthenOnly of cval
| CastNarrowBoth of prod_val

val bw_cexp_reduced_cast_finish :
  bool -> scalar_type option -> scalar_type option -> bool -> cval -> cval ->
  offsm_or_top -> offsm_or_top -> bw_cast_finish

val bw_cexp_store_loc_hc :
  (offsetmap ptree -> offsetmap ptree) -> model_env -> bool -> bool ->
  location -> offsm_or_top -> bw_state -> bw_state

val bw_cexp_extract_locs_go :
  model_env -> bool -> bool -> bw_state -> location list -> offsm_or_top
  option -> offsm_or_top option

val bw_cexp_is_empty_or_top : bw_state -> bool

val bw_cexp_extract_lval_fold :
  model_env -> bool -> bool -> bool -> bool -> bw_state -> location list ->
  offsm_or_top option

val bw_cexp_overwrite_hc :
  (offsetmap ptree -> offsetmap ptree) -> (offsetmap ptree -> offsetmap ptree
  -> bool) -> pset -> bw_state -> bw_state -> bw_state

val bw_lex_cmp : int -> int -> int

val bw_cmp_bool : bool -> bool -> int

val bw_cmp_opt_z : Zarith_shim.z option -> Zarith_shim.z option -> int

val bw_cmp_v_scalar : v_scalar -> v_scalar -> int

val bw_cmp_vou : v_or_uninit -> v_or_uninit -> int

val bw_cmp_slice : slice -> slice -> int

val bw_cmp_offsm : offsetmap -> offsetmap -> int

val bw_cmp_offsm_or_top : offsm_or_top -> offsm_or_top -> int

val bw_hash_mask : Zarith_shim.z

val bw_hash_mix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val bw_hash_opt_z : Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z

val bw_hash_vou : v_or_uninit -> Zarith_shim.z

val bw_hash_slice : slice -> Zarith_shim.z

val bw_hash_offsm : offsetmap -> Zarith_shim.z

val bw_hash_offsm_or_top : offsm_or_top -> Zarith_shim.z

val api_ov_default : Zarith_shim.z -> offsetmap

val api_ov_inject : Zarith_shim.z -> v_or_uninit -> offsetmap

val api_ov_basic_copy :
  Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap or_bottom

val api_ov_basic_paste :
  Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap -> offsetmap
  or_bottom

val api_ov_basic_find :
  bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> v_or_uninit

val api_ov_basic_add :
  bool -> Zarith_shim.z -> Zarith_shim.z -> v_or_uninit -> offsetmap ->
  offsetmap or_bottom

val api_ov_read_bit : bool -> offsetmap -> Zarith_shim.z -> bit_info

val api_ov_explode : bool -> offsetmap -> offsetmap

val api_ov_bitwise_or : bool -> offsetmap -> offsetmap -> offsetmap option

val api_ov_bitwise_and : bool -> offsetmap -> offsetmap -> offsetmap option

val api_ov_bitwise_xor : bool -> offsetmap -> offsetmap -> offsetmap option

val api_ov_bnot : offsetmap -> offsetmap

val api_ov_shift :
  bool -> Zarith_shim.z -> bool -> offsetmap -> shift_dir -> Zarith_shim.z ->
  offsetmap

val api_ov_cast :
  bool -> Zarith_shim.z -> Zarith_shim.z -> bool -> offsetmap -> offsm_or_top

val api_ov_top : offsm_or_top

val api_ov_is_included : offsm_or_top -> offsm_or_top -> bool

val api_ov_join : offsm_or_top -> offsm_or_top -> offsm_or_top

val api_ov_widen : offsm_or_top -> offsm_or_top -> offsm_or_top

val api_ov_narrow :
  bool -> offsm_or_top -> offsm_or_top -> offsm_or_top or_bottom

val api_ov_forward_unop : bw_unop -> offsm_or_top -> offsm_or_top

val api_ov_forward_binop :
  bool -> bw_binop -> offsm_or_top -> offsm_or_top -> offsm_or_top

val api_ov_forward_cast :
  bool -> scalar_type -> scalar_type -> offsm_or_top -> offsm_or_top

val api_ov_backward_unop :
  bw_unop -> offsm_or_top -> offsm_or_top -> offsm_or_top option

val api_ov_backward_binop :
  bw_binop -> offsm_or_top -> offsm_or_top -> offsm_or_top -> offsm_or_top
  option * offsm_or_top option

val api_ov_backward_cast :
  scalar_type -> scalar_type -> offsm_or_top -> offsm_or_top -> offsm_or_top
  option

val api_ov_to_offsm : scalar_type -> cval -> offsm_or_top -> offsm_or_top

val api_ov_strengthen_v : bool -> scalar_type -> cval -> offsm_or_top -> cval

val api_ov_reduced_unop :
  bool -> scalar_type -> bw_unop -> prod_val -> prod_val

val api_ov_reduced_binop :
  bool -> scalar_type -> bw_binop -> prod_val -> prod_val -> cval -> prod_val

val api_ov_reduced_cast :
  bool -> scalar_type -> scalar_type -> prod_val -> cval -> prod_val

val api_ov_float32_bits_to_offsm : Zarith_shim.z -> offsm_or_top

val api_ov_float64_bits_to_offsm : Zarith_shim.z -> offsm_or_top

val api_ov_bool_cast_fixed :
  bool -> Zarith_shim.z -> Zarith_shim.z -> bool -> offsetmap -> offsm_or_top

val api_bw_bottom : bw_state

val api_bw_top : bw_state

val api_bw_empty : bw_state

val api_bw_join : model_env -> bw_state -> bw_state -> bw_state

val api_bw_widen : model_env -> bw_state -> bw_state -> bw_state

val api_bw_is_included : model_env -> bw_state -> bw_state -> bool

val api_bw_narrow : model_env -> bool -> bw_state -> bw_state -> bw_state

val api_bw_kill_bases : model_env -> addr_bits -> bw_state -> bw_state

val api_bw_paste_offsetmap :
  model_env -> bool -> bool -> bw_state -> offsetmap -> addr_bits ->
  Zarith_shim.z -> bw_state

val api_bw_kill : model_env -> bool -> location -> bw_state -> bw_state

val api_bw_store :
  model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
  bw_state

val api_bw_assign :
  model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
  bw_state

val api_bw_find_loc :
  model_env -> bool -> bw_state -> location -> offsm_or_top

val api_bw_extract_lval :
  model_env -> bool -> bw_state -> location -> offsm_or_top

val api_bw_extract_expr :
  model_env -> bool -> bw_state -> bw_expr -> offsm_or_top

val api_bw_assume :
  model_env -> bool -> location -> offsm_or_top -> bw_state -> bw_state

val api_bw_filter_base : (base_id0 -> bool) -> bw_state -> bw_state

val api_bw_remove_variables : base_id0 list -> bw_state -> bw_state

val api_bw_enter_scope : base_id0 list -> bw_state -> bw_state

val api_bw_leave_scope : base_id0 list -> bw_state -> bw_state

val api_bw_start_call :
  ((base_id0 * location) * offsm_or_top) list -> model_env -> bool -> bw_state
  -> bw_state

val api_bw_finalize_call : base_id0 list -> bw_state -> bw_state

val api_ov_merge_split_rem_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val api_ov_read_bit_upstream : bool -> offsetmap -> Zarith_shim.z -> bit_info

val api_ov_signed_default_upstream :
  bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> offsetmap

val api_ov_bnot_float_upstream : bool -> offsetmap -> offsetmap option

val api_ov_merge_mismatch_upstream :
  bool -> bw_binop -> offsetmap -> offsetmap -> offsetmap option

val api_ov_reduced_shift_upstream :
  bool -> scalar_type -> bw_binop -> prod_val -> prod_val -> cval -> prod_val

val api_bw_store_top_size_upstream :
  model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
  bw_state option

val api_bw_store_size0_garbled_upstream :
  model_env -> bool -> bool -> location -> offsm_or_top -> bw_state ->
  bw_state

val api_exported_ops : Zarith_shim.z
