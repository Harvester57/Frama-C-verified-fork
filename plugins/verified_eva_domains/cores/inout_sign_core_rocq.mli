
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2



val eqb : bool -> bool -> bool

module Nat :
 sig
  val compare : int -> int -> int
 end

module Pos :
 sig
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
 end

module Coq_N :
 sig
  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module Z :
 sig
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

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

val bitwise_and : sign -> sign -> sign

val bitwise_or : sign -> sign -> sign

val bitwise_xor : sign -> sign -> sign

val logical_and : sign -> sign -> sign

val logical_or : sign -> sign -> sign

type irange = { ir_bits : Zarith_shim.z; ir_signed : bool }

val ir_min : irange -> Zarith_shim.z

val ir_max : irange -> Zarith_shim.z

val range_inclusion : irange -> irange -> bool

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

val ps_add : Zarith_shim.z -> pset -> pset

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

val find_base :
  'a1 vops -> env -> Zarith_shim.z option -> Zarith_shim.z -> 'a1 state -> 'a1
  option -> (Zarith_shim.z * offsets) -> 'a1 option

val sm_find_loc : 'a1 vops -> env -> sloc -> Zarith_shim.z -> 'a1 state -> 'a1

val sm_remove_loc_hc :
  ('a1 state -> 'a1 state) -> sloc -> 'a1 state -> 'a1 state option

val sm_remove_loc_fixed_hc :
  ('a1 state -> 'a1 state) -> sloc -> 'a1 state -> 'a1 state

val sm_remove_variables_hc :
  ('a1 state -> 'a1 state) -> Zarith_shim.z list -> 'a1 state -> 'a1 state

val join_decide_hc : 'a1 vops -> Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option

val sm_join_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> ('a1 -> 'a1
  -> bool) -> 'a1 vops -> 'a1 state -> 'a1 state -> 'a1 state

val sm_widen_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> ('a1 -> 'a1
  -> bool) -> 'a1 vops -> 'a1 state -> 'a1 state -> 'a1 state

val sm_is_included_hc :
  ('a1 state -> 'a1 state -> bool) -> ('a1 -> 'a1 -> bool) -> 'a1 vops -> 'a1
  state -> 'a1 state -> bool

val sm_narrow_compat_hc :
  ('a1 state -> 'a1 state -> bool) -> ('a1 -> 'a1 -> bool) -> 'a1 vops -> 'a1
  state -> 'a1 state -> bool

val narrow_decide_hc : 'a1 vops -> Zarith_shim.z -> 'a1 -> 'a1 -> 'a1

val sm_narrow_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> ('a1 -> 'a1
  -> bool) -> 'a1 vops -> 'a1 state -> 'a1 state -> 'a1 state option

type subst = (Zarith_shim.z * Zarith_shim.z) list

val subst_key : subst -> Zarith_shim.z -> Zarith_shim.z

val in_dom : Zarith_shim.z -> subst -> bool

val replace_key_hc :
  ('a1 state -> 'a1 state) -> subst -> 'a1 state -> 'a1 state option

val revert_subst : subst -> subst

val sm_start_recursive_call_hc :
  ('a1 state -> 'a1 state) -> Zarith_shim.z list -> subst -> 'a1 state -> 'a1
  state option

val sm_filter_shape_hc :
  ('a1 state -> 'a1 state) -> pset -> 'a1 state -> 'a1 state

val sm_disjoint_union_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> 'a1 state ->
  'a1 state -> 'a1 state option

val sm_finalize_recursive_call_shape_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> pset ->
  subst -> 'a1 state -> 'a1 state -> 'a1 state option

val sm_overwrite_shape_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> pset -> 'a1
  state -> 'a1 state -> 'a1 state

val sm_reuse_shape_hc :
  ('a1 state -> 'a1 state) -> ('a1 state -> 'a1 state -> bool) -> pset -> 'a1
  state -> 'a1 state -> 'a1 state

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

val itv_list_union :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_join : int_intervals -> int_intervals -> int_intervals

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

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list

val ls_union : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val bs_union : base_set0 -> base_set0 -> base_set0

val itv_nonbot : int_intervals -> int_intervals option

val z_bottom : zone

val z_top : zone

val z_inject : base_id0 -> int_intervals -> zone

val z_join_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_join : zone -> zone -> zone

val z_diff_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_diff : zone -> zone -> zone

val z_link : zone -> zone -> zone

type inout = { over_outputs : zone; over_inputs : zone; under_outputs : 
               zone; operational_inputs : zone }

val io_empty : inout

val catenate : inout -> inout -> inout

val effects_assume : zone -> inout

val io_assume : zone -> inout -> inout

val z_rename_over : (Zarith_shim.z -> Zarith_shim.z) -> zone -> zone

val z_rename_under : (Zarith_shim.z -> Zarith_shim.z) -> zone -> zone

val io_rename : (Zarith_shim.z -> Zarith_shim.z) -> inout -> inout

val io_finalize_call_fixed :
  zone -> (Zarith_shim.z -> Zarith_shim.z) option -> inout -> inout -> inout

val io_entry_state_fixed : inout list -> inout

val api_sm_top : sign state

val api_ps_empty : pset

val api_ps_add : Zarith_shim.z -> pset -> pset

val api_sm_bindings : sign state -> (Zarith_shim.z * sign) list

val api_sm_remove_hc :
  (sign state -> sign state) -> sloc -> sign state -> sign state

val api_sm_remove_variables_hc :
  (sign state -> sign state) -> Zarith_shim.z list -> sign state -> sign state

val api_sm_join_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) -> (sign ->
  sign -> bool) -> sign state -> sign state -> sign state

val api_sm_widen_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) -> (sign ->
  sign -> bool) -> sign state -> sign state -> sign state

val api_sm_is_included_hc :
  (sign state -> sign state -> bool) -> (sign -> sign -> bool) -> sign state
  -> sign state -> bool

val api_sm_narrow_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) -> (sign ->
  sign -> bool) -> sign state -> sign state -> sign state option

val api_sm_filter_shape_hc :
  (sign state -> sign state) -> pset -> sign state -> sign state

val api_sm_overwrite_shape_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) -> pset ->
  sign state -> sign state -> sign state

val api_sm_reuse_shape_hc :
  (sign state -> sign state) -> (sign state -> sign state -> bool) -> pset ->
  sign state -> sign state -> sign state

val api_io : zone -> zone -> zone -> zone -> inout

val api_io_view : inout -> zone * (zone * (zone * zone))

val api_catenate : inout -> inout -> inout

val api_io_assume : zone -> inout -> inout

val api_io_finalize_call :
  zone -> (Zarith_shim.z * Zarith_shim.z) list -> inout -> inout -> inout

val api_io_entry_state : inout list -> inout

val api_sc_sign_code : sign -> int

val api_sc_sign_cmp : sign -> sign -> int

val api_sc_constant : Zarith_shim.z option -> sign

val api_sc_forward_unop : irange option -> unop -> sign -> sign

val api_sc_find_hc : env -> sloc -> Zarith_shim.z -> sign state -> sign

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
