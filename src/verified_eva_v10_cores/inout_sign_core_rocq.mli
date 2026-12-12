
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Nat :
 sig
  val compare : int -> int -> int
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
  val pred_N : Zarith_shim.z -> Zarith_shim.z

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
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

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val find : ('a1 -> bool) -> 'a1 list -> 'a1 option

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type sign = { s_pos : bool; s_zero : bool; s_neg : bool }

val s_top : sign

val s_pos_or_zero : sign

val s_posv : sign

val s_neg_or_zero : sign

val s_negv : sign

val s_zerov : sign

val s_non_zero : sign

val s_empty : sign

val sign_eqb : sign -> sign -> bool

val ge_zero : sign -> bool

val le_zero : sign -> bool

val s_is_included : sign -> sign -> bool

val s_join : sign -> sign -> sign

val s_narrow : sign -> sign -> sign option

val inject_int : Zarith_shim.z -> sign

val neg_unop : sign -> sign

val bitwise_not_signed : sign -> sign

val logical_not : sign -> sign

val plus : sign -> sign -> sign

val mul : sign -> sign -> sign

val cdiv : sign -> sign -> sign

val cmod : sign -> sign -> sign

val bitwise_and : sign -> sign -> sign

val bitwise_or : sign -> sign -> sign

val bitwise_xor : sign -> sign -> sign

val logical_and : sign -> sign -> sign

val logical_or : sign -> sign -> sign

type irange = { ir_bits : Zarith_shim.z; ir_signed : bool }

val ir_min : irange -> Zarith_shim.z

val ir_max : irange -> Zarith_shim.z

val range_inclusion : irange -> irange -> bool

val wrap : irange -> Zarith_shim.z -> Zarith_shim.z

type unop =
| UNeg
| UBNot
| ULNot

type binop =
| BPlusA
| BMinusA
| BMult
| BDiv
| BMod
| BShiftlt
| BShiftrt
| BLt
| BGt
| BLe
| BGe
| BEq
| BNe
| BBAnd
| BBXor
| BBOr
| BLAnd
| BLOr
| BOther

val bitwise_not : irange option -> sign -> sign

val forward_binop : binop -> sign -> sign -> sign option

val rewrap_integer : irange -> sign -> sign

type scalar_typ =
| TSInt of irange
| TSOther

val forward_cast : scalar_typ -> scalar_typ -> sign -> sign

type sign_truth =
| STFalse
| STUnknown of sign
| STTrue

val assume_non_zero : sign -> sign_truth

type rel =
| RLt
| RGt
| RLe
| RGe
| REq
| RNe

val rel_opposite : rel -> rel

val rel_symmetric : rel -> rel

val reduced : sign option -> sign option option

val backward_comp_right : rel -> sign -> sign -> sign option option

val binop_rel : binop -> rel option

val backward_binop :
  binop -> sign -> sign -> sign -> (sign option * sign option) option

val cmp_value : rel -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val math_binop :
  binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val set_sign : Zarith_shim.z list -> sign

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

val pt_is_empty : 'a1 ptree -> bool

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

val pt_filter_map_hc :
  ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2 option) -> 'a1
  ptree -> 'a2 ptree

val pt_to_list_acc :
  'a1 ptree -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

val pt_to_list : 'a1 ptree -> (Zarith_shim.z * 'a1) list

val pt_of_list_hc :
  ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z * 'a1) list -> 'a1 ptree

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

val pt_merge :
  ('a1 ptree -> 'a1 ptree -> bool) -> bool -> (Zarith_shim.z -> 'a1 -> 'a1 ->
  'a1 option) -> 'a1 homo_empty_action -> 'a1 homo_empty_action -> 'a1 ptree
  -> 'a1 ptree -> 'a1 ptree

val pt_join_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1
  -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1 ptree
  -> 'a1 ptree

val pt_inter_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1
  -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option) -> 'a1 ptree -> 'a1
  ptree -> 'a1 ptree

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

val decide_fast_inclusion :
  ('a1 ptree -> 'a1 ptree -> bool) -> 'a1 ptree -> 'a1 ptree -> fast_decision

val pt_is_included :
  ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 ->
  bool) -> 'a1 ptree -> 'a1 ptree -> bool

val decide_fast_intersection :
  ('a1 ptree -> 'a2 ptree -> bool) -> 'a1 ptree -> 'a2 ptree -> fast_decision

val pt_intersects :
  ('a1 ptree -> 'a1 ptree -> bool) -> 'a1 ptree -> 'a1 ptree -> bool

type pset = unit ptree

val ps_empty : pset

val ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset

val ps_add : Zarith_shim.z -> pset -> pset

val ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset

val ps_of_list : Zarith_shim.z list -> pset

val sm_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

type 'v vops = { v_top : 'v; v_join : ('v -> 'v -> 'v);
                 v_narrow : ('v -> 'v -> 'v option);
                 v_is_included : ('v -> 'v -> bool);
                 v_eqb : ('v -> 'v -> bool) }

type var_info = { vi_size : Zarith_shim.z; vi_typ : Zarith_shim.z;
                  vi_tracked : bool; vi_volatile : bool }

type env = (Zarith_shim.z * var_info) list

type offsets = Zarith_shim.z list option

type addr =
| ATopAll
| ATopBases of Zarith_shim.z list
| AMap of (Zarith_shim.z * offsets) list

type sloc = { sl_addr : addr; sl_size : Zarith_shim.z option }

val exact_addr : addr -> bool

val is_zero_offsets : offsets -> bool

val size_eqb : Zarith_shim.z option -> Zarith_shim.z -> bool

val covers_base :
  env -> Zarith_shim.z -> offsets -> Zarith_shim.z option -> Zarith_shim.z ->
  bool

type 'v state = 'v ptree

val sm_top : 'a1 state

val sm_bindings : 'a1 state -> (Zarith_shim.z * 'a1) list

val sm_of_list_hc :
  ('a1 state -> 'a1 state) -> (Zarith_shim.z * 'a1) list -> 'a1 state

val sm_of_list : (Zarith_shim.z * 'a1) list -> 'a1 state

val add_renamed_hc :
  ('a1 state -> 'a1 state) -> (Zarith_shim.z -> Zarith_shim.z) ->
  (Zarith_shim.z * 'a1) list -> 'a1 state -> 'a1 state

val find_or_top : 'a1 vops -> Zarith_shim.z -> 'a1 state -> 'a1

val store_canon_hc :
  ('a1 state -> 'a1 state) -> 'a1 vops -> Zarith_shim.z -> 'a1 -> 'a1 state ->
  'a1 state

val add_base_hc :
  ('a1 state -> 'a1 state) -> 'a1 vops -> env -> Zarith_shim.z option ->
  Zarith_shim.z -> bool -> 'a1 -> 'a1 state -> (Zarith_shim.z * offsets) ->
  'a1 state

val remove_bases_hc :
  ('a1 state -> 'a1 state) -> Zarith_shim.z list -> 'a1 state -> 'a1 state

val sm_add_hc :
  ('a1 state -> 'a1 state) -> 'a1 vops -> env -> sloc -> Zarith_shim.z -> 'a1
  -> 'a1 state -> 'a1 state

val sm_add :
  'a1 vops -> env -> sloc -> Zarith_shim.z -> 'a1 -> 'a1 state -> 'a1 state

val find_base :
  'a1 vops -> env -> Zarith_shim.z option -> Zarith_shim.z -> 'a1 state -> 'a1
  option -> (Zarith_shim.z * offsets) -> 'a1 option

val sm_find_loc : 'a1 vops -> env -> sloc -> Zarith_shim.z -> 'a1 state -> 'a1

val sm_remove_loc_hc :
  ('a1 state -> 'a1 state) -> sloc -> 'a1 state -> 'a1 state option

val sm_remove_loc : sloc -> 'a1 state -> 'a1 state option

val sm_remove_loc_fixed_hc :
  ('a1 state -> 'a1 state) -> sloc -> 'a1 state -> 'a1 state

val sm_remove_loc_fixed : sloc -> 'a1 state -> 'a1 state

val sm_remove_variables_hc :
  ('a1 state -> 'a1 state) -> Zarith_shim.z list -> 'a1 state -> 'a1 state

val sm_remove_variables : Zarith_shim.z list -> 'a1 state -> 'a1 state

val join_decide_hc : 'a1 vops -> Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option

val sm_join_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> ('a1 -> 'a1
  -> bool) -> 'a1 vops -> 'a1 state -> 'a1 state -> 'a1 state

val sm_widen_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> ('a1 -> 'a1
  -> bool) -> 'a1 vops -> 'a1 state -> 'a1 state -> 'a1 state

val sm_join : 'a1 vops -> 'a1 state -> 'a1 state -> 'a1 state

val sm_is_included_hc :
  ('a1 state -> 'a1 state -> bool) -> ('a1 -> 'a1 -> bool) -> 'a1 vops -> 'a1
  state -> 'a1 state -> bool

val sm_is_included : 'a1 vops -> 'a1 state -> 'a1 state -> bool

val sm_narrow_compat_hc :
  ('a1 state -> 'a1 state -> bool) -> ('a1 -> 'a1 -> bool) -> 'a1 vops -> 'a1
  state -> 'a1 state -> bool

val narrow_decide_hc : 'a1 vops -> Zarith_shim.z -> 'a1 -> 'a1 -> 'a1

val sm_narrow_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> ('a1 -> 'a1
  -> bool) -> 'a1 vops -> 'a1 state -> 'a1 state -> 'a1 state option

val sm_narrow_compat_plain : 'a1 vops -> 'a1 state -> 'a1 state -> bool

val sm_narrow : 'a1 vops -> 'a1 state -> 'a1 state -> 'a1 state option

type subst = (Zarith_shim.z * Zarith_shim.z) list

val subst_key : subst -> Zarith_shim.z -> Zarith_shim.z

val in_dom : Zarith_shim.z -> subst -> bool

val replace_key_hc :
  ('a1 state -> 'a1 state) -> subst -> 'a1 state -> 'a1 state option

val revert_subst : subst -> subst

val sm_start_recursive_call_hc :
  ('a1 state -> 'a1 state) -> Zarith_shim.z list -> subst -> 'a1 state -> 'a1
  state option

val sm_start_recursive_call :
  Zarith_shim.z list -> subst -> 'a1 state -> 'a1 state option

val sm_filter_shape_hc :
  ('a1 state -> 'a1 state) -> pset -> 'a1 state -> 'a1 state

val sm_disjoint_union_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> 'a1 state ->
  'a1 state -> 'a1 state option

val sm_finalize_recursive_call_shape_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> pset ->
  subst -> 'a1 state -> 'a1 state -> 'a1 state option

val sm_finalize_recursive_call :
  Zarith_shim.z list -> subst -> 'a1 state -> 'a1 state -> 'a1 state option

val sm_overwrite_shape_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> pset -> 'a1
  state -> 'a1 state -> 'a1 state

val sm_reuse_shape_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> pset -> 'a1
  state -> 'a1 state -> 'a1 state

val sm_overwrite : Zarith_shim.z list -> 'a1 state -> 'a1 state -> 'a1 state

val sm_reuse : Zarith_shim.z list -> 'a1 state -> 'a1 state -> 'a1 state

val sign_vops : sign vops

val sc_sign_code : sign -> int

val sc_sign_cmp : sign -> sign -> int

val sc_constant : Zarith_shim.z option -> sign

val sc_forward_unop : irange option -> unop -> sign -> sign

type sc_loc_entry = { sc_le_env : env; sc_le_loc : sloc;
                      sc_le_typ : Zarith_shim.z; sc_le_val : sign option }

val sc_find_hc : env -> sloc -> Zarith_shim.z -> sign state -> sign

val sc_bind_loc_hc :
  (sign state -> sign state) -> env -> sloc -> Zarith_shim.z -> sign option ->
  sign state -> sign state

val sc_bind_entries_hc :
  (sign state -> sign state) -> sc_loc_entry list -> sign state -> sign state

val sc_assign_hc :
  (sign state -> sign state) -> sc_loc_entry list -> env -> sloc ->
  Zarith_shim.z -> sign option -> sign state -> sign state

val sc_start_call_hc :
  (sign state -> sign state) -> (Zarith_shim.z
  list * (Zarith_shim.z * Zarith_shim.z) list) option -> sc_loc_entry list ->
  sign state -> sign state * bool

val sc_finalize_call_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) ->
  (pset * (Zarith_shim.z * Zarith_shim.z) list) option -> sign state -> sign
  state -> sign state * bool

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

val itv_is_bottom : int_intervals -> bool

val insert_itv :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_of_list : (Zarith_shim.z * Zarith_shim.z) list -> int_intervals

val itv_contained_in_list :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  bool

val itv_list_included :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_is_included : int_intervals -> int_intervals -> bool

val itv_list_union :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_join : int_intervals -> int_intervals -> int_intervals

val intersect_one :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_list_inter :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_narrow : int_intervals -> int_intervals -> int_intervals

val diff_one :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_list_diff :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_diff : int_intervals -> int_intervals -> int_intervals

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

val bs_memb : base_id0 -> base_set0 -> bool

val am_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

val am_filter_map :
  (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list

val am_filter :
  (Zarith_shim.z -> 'a1 -> bool) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a1) list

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

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list

val ls_union : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val ls_inter : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val ls_filter :
  (Zarith_shim.z -> bool) -> Zarith_shim.z list -> Zarith_shim.z list

val bs_union : base_set0 -> base_set0 -> base_set0

val bs_inter : base_set0 -> base_set0 -> base_set0

val bs_included : base_set0 -> base_set0 -> bool

val itv_nonbot : int_intervals -> int_intervals option

val z_bottom : zone

val z_top : zone

val z_inject : base_id0 -> int_intervals -> zone

val z_mem_base : base_id0 -> zone -> bool

val z_is_included : zone -> zone -> bool

val z_join_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_join : zone -> zone -> zone

val z_narrow_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_narrow : zone -> zone -> zone

val z_diff_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_diff : zone -> zone -> zone

val z_filter_base : (base_id0 -> bool) -> zone -> zone

val z_link : zone -> zone -> zone

type inout = { over_outputs : zone; over_inputs : zone; under_outputs : 
               zone; operational_inputs : zone }

val io_empty : inout

val io_top : inout

val io_join : inout -> inout -> inout

val io_narrow : inout -> inout -> inout

val io_is_included : inout -> inout -> bool

val catenate : inout -> inout -> inout

val effects_assume : zone -> inout

val effects_assign : zone -> zone -> bool -> inout

val io_remove_variables : Zarith_shim.z list -> inout -> inout

val io_assign : zone -> zone -> bool -> inout -> inout

val io_assume : zone -> inout -> inout

val io_finalize_call_upstream : inout -> inout -> inout

val z_rename_over : (Zarith_shim.z -> Zarith_shim.z) -> zone -> zone

val z_rename_under : (Zarith_shim.z -> Zarith_shim.z) -> zone -> zone

val io_rename : (Zarith_shim.z -> Zarith_shim.z) -> inout -> inout

val io_finalize_call_fixed :
  zone -> (Zarith_shim.z -> Zarith_shim.z) option -> inout -> inout -> inout

val io_entry_state_upstream : inout list -> inout

val io_entry_state_fixed : inout list -> inout

type constant =
| CInt of Zarith_shim.z * Zarith_shim.z
| CReal of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z option
| COther of Zarith_shim.z

type unop0 =
| UNeg0
| UBNot0
| ULNot0

type binop0 =
| BPlus
| BMinus
| BMult0
| BOtherOp of Zarith_shim.z

type exp =
| EConst of constant
| ELval of lval
| EUnOp of unop0 * exp
| EBinOp of binop0 * exp * exp
| ECast of Zarith_shim.z * exp
| EAddrOf of lval
| EStartOf of lval
and lval =
| LVar of Zarith_shim.z
| LMem of exp
| LIndex of lval * exp

val pow52 : Zarith_shim.z

val sign_bit64 : Zarith_shim.z

val is_nan_bits : Zarith_shim.z -> bool

val is_zero_bits : Zarith_shim.z -> bool

val float_eq_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val float_eq_fixed : Zarith_shim.z -> Zarith_shim.z -> bool

val opt_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val const_eqb :
  (Zarith_shim.z -> Zarith_shim.z -> bool) -> constant -> constant -> bool

val unop_eqb : unop0 -> unop0 -> bool

val binop_eqb : binop0 -> binop0 -> bool

val exp_eqb : (Zarith_shim.z -> Zarith_shim.z -> bool) -> exp -> exp -> bool

val lval_eqb :
  (Zarith_shim.z -> Zarith_shim.z -> bool) -> lval -> lval -> bool

val exp_eqb_upstream : exp -> exp -> bool

val exp_eqb_fixed : exp -> exp -> bool

val lval_eqb_upstream : lval -> lval -> bool

val lval_eqb_fixed : lval -> lval -> bool

val hashcons : (exp -> exp -> bool) -> exp list -> exp -> exp list * exp

val hashcons_upstream : exp list -> exp -> exp list * exp

val hashcons_fixed : exp list -> exp -> exp list * exp

val syntactic_lvalues : exp -> lval list * lval list

type kill_type =
| Modified
| Deleted

val replace :
  (lval -> lval -> bool) -> kill_type -> lval -> exp -> exp -> exp option

val replace_upstream : kill_type -> lval -> exp -> exp -> exp option

val replace_fixed : kill_type -> lval -> exp -> exp -> exp option

val api_sign : bool -> bool -> bool -> sign

val api_sign_flags : sign -> bool * (bool * bool)

val api_sign_top : sign

val api_sign_join : sign -> sign -> sign

val api_sign_narrow : sign -> sign -> sign option

val api_sign_is_included : sign -> sign -> bool

val api_sign_eqb : sign -> sign -> bool

val api_inject_int : Zarith_shim.z -> sign

val api_neg_unop : sign -> sign

val api_bitwise_not : bool -> Zarith_shim.z -> sign -> sign

val api_logical_not : sign -> sign

val api_plus : sign -> sign -> sign

val api_mul : sign -> sign -> sign

val api_cdiv : sign -> sign -> sign

val api_cmod : sign -> sign -> sign

val api_bitwise_and : sign -> sign -> sign

val api_bitwise_or : sign -> sign -> sign

val api_bitwise_xor : sign -> sign -> sign

val api_logical_and : sign -> sign -> sign

val api_logical_or : sign -> sign -> sign

val binop_of_code : Zarith_shim.z -> binop

val api_forward_binop : Zarith_shim.z -> sign -> sign -> sign option

val api_math_binop :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_rewrap_integer : Zarith_shim.z -> bool -> sign -> sign

val api_wrap : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z

val api_forward_cast :
  Zarith_shim.z -> bool -> Zarith_shim.z -> bool -> sign -> sign

val api_assume_non_zero : sign -> Zarith_shim.z * sign

val rel_of_code : Zarith_shim.z -> rel

val api_backward_comp_right :
  Zarith_shim.z -> sign -> sign -> sign option option

val api_backward_binop :
  Zarith_shim.z -> sign -> sign -> sign -> (sign option * sign option) option

val api_cmp_value :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_sign_of_ints : Zarith_shim.z list -> sign

val api_reduce_with_ints : Zarith_shim.z list -> sign -> sign option

val api_sign_mem : sign -> Zarith_shim.z -> bool

val api_var_info : Zarith_shim.z -> Zarith_shim.z -> bool -> bool -> var_info

val api_loc_map :
  (Zarith_shim.z * Zarith_shim.z list option) list -> Zarith_shim.z option ->
  sloc

val api_loc_garbled : Zarith_shim.z list -> Zarith_shim.z option -> sloc

val api_loc_top : Zarith_shim.z option -> sloc

val api_sm_top : sign state

val api_ps_empty : pset

val api_ps_add : Zarith_shim.z -> pset -> pset

val api_sm_add :
  env -> sloc -> Zarith_shim.z -> sign -> sign state -> sign state

val api_sm_add_hc :
  (sign state -> sign state) -> env -> sloc -> Zarith_shim.z -> sign -> sign
  state -> sign state

val api_sm_find : env -> sloc -> Zarith_shim.z -> sign state -> sign

val api_sm_binding : Zarith_shim.z -> sign state -> sign option

val api_sm_bindings : sign state -> (Zarith_shim.z * sign) list

val api_sm_of_list : (Zarith_shim.z * sign) list -> sign state

val api_sm_of_list_hc :
  (sign state -> sign state) -> (Zarith_shim.z * sign) list -> sign state

val api_sm_remove_upstream : sloc -> sign state -> sign state option

val api_sm_remove : sloc -> sign state -> sign state

val api_sm_remove_hc :
  (sign state -> sign state) -> sloc -> sign state -> sign state

val api_sm_remove_variables : Zarith_shim.z list -> sign state -> sign state

val api_sm_remove_variables_hc :
  (sign state -> sign state) -> Zarith_shim.z list -> sign state -> sign state

val api_sm_join : sign state -> sign state -> sign state

val api_sm_join_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) -> (sign ->
  sign -> bool) -> sign state -> sign state -> sign state

val api_sm_widen_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) -> (sign ->
  sign -> bool) -> sign state -> sign state -> sign state

val api_sm_is_included : sign state -> sign state -> bool

val api_sm_is_included_hc :
  (sign state -> sign state -> bool) -> (sign -> sign -> bool) -> sign state
  -> sign state -> bool

val api_sm_narrow : sign state -> sign state -> sign state option

val api_sm_narrow_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) -> (sign ->
  sign -> bool) -> sign state -> sign state -> sign state option

val api_sm_filter_shape_hc :
  (sign state -> sign state) -> pset -> sign state -> sign state

val api_sm_overwrite_shape_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) -> pset ->
  sign state -> sign state -> sign state

val api_sm_reuse :
  Zarith_shim.z list -> sign state -> sign state -> sign state

val api_sm_reuse_shape_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) -> pset ->
  sign state -> sign state -> sign state

val api_sm_start_recursive_call :
  Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z) list -> sign state ->
  sign state option

val api_sm_start_recursive_call_hc :
  (sign state -> sign state) -> Zarith_shim.z list ->
  (Zarith_shim.z * Zarith_shim.z) list -> sign state -> sign state option

val api_sm_finalize_recursive_call :
  Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z) list -> sign state ->
  sign state -> sign state option

val api_sm_finalize_recursive_call_shape_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) -> pset ->
  (Zarith_shim.z * Zarith_shim.z) list -> sign state -> sign state -> sign
  state option

val api_zone_bottom : zone

val api_zone_top : zone

val api_zone_var : Zarith_shim.z -> zone

val api_zone_join : zone -> zone -> zone

val api_zone_mem_base : Zarith_shim.z -> zone -> bool

val api_zone_is_included : zone -> zone -> bool

val api_io : zone -> zone -> zone -> zone -> inout

val api_io_view : inout -> zone * (zone * (zone * zone))

val api_io_empty : inout

val api_io_top : inout

val api_io_join : inout -> inout -> inout

val api_io_narrow : inout -> inout -> inout

val api_io_is_included : inout -> inout -> bool

val api_catenate : inout -> inout -> inout

val api_io_assign : zone -> zone -> bool -> inout -> inout

val api_io_assume : zone -> inout -> inout

val api_io_remove_variables : Zarith_shim.z list -> inout -> inout

val api_io_finalize_call_upstream : inout -> inout -> inout

val api_io_finalize_call :
  zone -> (Zarith_shim.z * Zarith_shim.z) list -> inout -> inout -> inout

val api_io_entry_state_upstream : inout list -> inout

val api_io_entry_state : inout list -> inout

val api_ecint : Zarith_shim.z -> Zarith_shim.z -> exp

val api_ecreal : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> exp

val api_evar : Zarith_shim.z -> exp

val api_emul : exp -> exp -> exp

val api_eplus : exp -> exp -> exp

val api_eaddrof_var : Zarith_shim.z -> exp

val api_eindex_var : Zarith_shim.z -> exp -> exp

val api_float_eq_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_exp_eqb_upstream : exp -> exp -> bool

val api_exp_eqb : exp -> exp -> bool

val api_hashcons_upstream : exp list -> exp -> exp list * exp

val api_hashcons : exp list -> exp -> exp list * exp

val api_replace_upstream : bool -> Zarith_shim.z -> exp -> exp -> exp option

val api_replace : bool -> Zarith_shim.z -> exp -> exp -> exp option

val api_syntactic_read_count : exp -> int

val api_syntactic_addr_count : exp -> int

val api_sc_sign_code : sign -> int

val api_sc_sign_cmp : sign -> sign -> int

val api_sc_constant : Zarith_shim.z option -> sign

val api_sc_forward_unop : irange option -> unop -> sign -> sign

val api_sc_find_hc : env -> sloc -> Zarith_shim.z -> sign state -> sign

val api_sc_bind_loc_hc :
  (sign state -> sign state) -> env -> sloc -> Zarith_shim.z -> sign option ->
  sign state -> sign state

val api_sc_bind_entries_hc :
  (sign state -> sign state) -> sc_loc_entry list -> sign state -> sign state

val api_sc_assign_hc :
  (sign state -> sign state) -> sc_loc_entry list -> env -> sloc ->
  Zarith_shim.z -> sign option -> sign state -> sign state

val api_sc_start_call_hc :
  (sign state -> sign state) -> (Zarith_shim.z
  list * (Zarith_shim.z * Zarith_shim.z) list) option -> sc_loc_entry list ->
  sign state -> sign state * bool

val api_sc_finalize_call_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) ->
  (pset * (Zarith_shim.z * Zarith_shim.z) list) option -> sign state -> sign
  state -> sign state * bool
