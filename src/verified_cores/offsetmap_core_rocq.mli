
val implb : bool -> bool -> bool

val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2



module Pos :
 sig
  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

  val to_nat : Zarith_shim.z -> int
 end

module N :
 sig
 end

module Z :
 sig
  val to_nat : Zarith_shim.z -> int

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type 'a or_bottom =
| Bottom
| Value of 'a

type ival_in =
| IBot
| IRange of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z

val round_up_mod :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_down_mod :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

val itv_is_top : int_intervals -> bool

val insert_itv :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_inject_bounds : Zarith_shim.z -> Zarith_shim.z -> int_intervals

val inject_list_aux :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_of_list : (Zarith_shim.z * Zarith_shim.z) list -> int_intervals

val itv_inject_list : (Zarith_shim.z * Zarith_shim.z) list -> int_intervals

val itv_contained_in_list :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  bool

val itv_list_included :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_is_included : int_intervals -> int_intervals -> bool

val itv_list_intersects :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_intersects : int_intervals -> int_intervals -> bool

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

val itv_project_singleton :
  int_intervals -> (Zarith_shim.z * Zarith_shim.z) option

val enum_strided :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int ->
  (Zarith_shim.z * Zarith_shim.z) list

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

val vou_flags_make : bool -> bool -> v_flags

val vou_flags_bottom : v_flags

val vou_flags_uninitialized : v_flags

val vou_flags_top : v_flags

val vou_flags_is_initialized : v_flags -> bool

val vou_flags_is_noesc : v_flags -> bool

val vou_flags_is_indeterminate : v_flags -> bool

val vou_flags_is_bottom : v_flags -> bool -> bool

val vou_flags_cardinal_zero_or_one : v_flags -> bool -> bool -> bool

val vou_flags_is_included : v_flags -> v_flags -> bool

val vou_flags_join : v_flags -> v_flags -> v_flags

val vou_flags_narrow : v_flags -> v_flags -> v_flags

val vou_flags_link : v_flags -> v_flags -> v_flags

val vou_flags_meet : v_flags -> v_flags -> v_flags

val vou_flags_widen : v_flags -> v_flags -> v_flags

val vou_flags_reduce_by_initializedness : bool -> v_flags -> v_flags

val vou_flags_reduce_by_danglingness : bool -> v_flags -> v_flags

val vou_flags_remove_indeterminateness : v_flags -> v_flags

val vou_flags_extract_bits : v_flags -> v_flags

val vou_flags_shift_bits : v_flags -> v_flags

val vou_flags_merge_distinct_bits : v_flags -> v_flags -> v_flags

val vou_flags_anisotropic_cast : v_flags -> v_flags

val vou_flags_unspecify_escaping_locals :
  bool -> bool -> v_flags -> v_flags * bool

type ival_in_ext =
| IExtBot
| IExtSet of Zarith_shim.z list
| IExtItv of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z

val itv_inject_itv : (Zarith_shim.z * Zarith_shim.z) -> int_intervals

val itv_link : int_intervals -> int_intervals -> int_intervals

val itv_meet : int_intervals -> int_intervals -> int_intervals

val itv_from_ival_size_ext :
  Zarith_shim.z -> ival_in_ext -> Zarith_shim.z -> int_intervals

val itv_from_ival_size_under_ext :
  Zarith_shim.z -> ival_in_ext -> Zarith_shim.z -> int_intervals

val trim_by_validity_ext :
  ival_in_ext -> Zarith_shim.z -> base_validity -> tr_offset

type tr_offset_plan =
| TrPlanInvalid
| TrPlanExactSet of Zarith_shim.z list
| TrPlanExactInterval of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| TrPlanImpreciseInterval of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
   * Zarith_shim.z * bool
| TrPlanOverlap of Zarith_shim.z * Zarith_shim.z

val om_trim_by_validity_ext :
  Zarith_shim.z -> ival_in_ext -> Zarith_shim.z -> base_validity ->
  tr_offset_plan

type 'v v_ops = { vop_equal : ('v -> 'v -> bool);
                  vop_is_isotropic : ('v -> bool);
                  vop_cardinal_zero_or_one : ('v -> bool);
                  vop_is_included : ('v -> 'v -> bool);
                  vop_join : ('v -> 'v -> 'v); vop_topify : ('v -> 'v);
                  vop_anisotropic_cast : (Zarith_shim.z -> 'v -> 'v);
                  vop_extract_bits : (Zarith_shim.z -> Zarith_shim.z ->
                                     Zarith_shim.z -> 'v -> 'v);
                  vop_shift_bits : (Zarith_shim.z -> Zarith_shim.z -> 'v ->
                                   'v);
                  vop_merge_distinct_bits : (bool -> 'v -> 'v -> 'v);
                  vop_merge_neutral : 'v }

val om_extract_bits_bounds :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val om_merge_bits_offset :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val om_realign :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val om_is_above :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val om_normalize_rem_modu :
  ('a1 -> bool) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ->
  Zarith_shim.z * Zarith_shim.z

val om_copy_node_params :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z ->
  (Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z

val om_subspan_params :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  (Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z

val om_are_mergeable_nodes :
  ('a1 -> 'a1 -> bool) -> ('a1 -> bool) -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> 'a1 -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  'a1 -> bool

val om_is_included_node_step :
  ('a1 -> bool) -> ('a1 -> 'a1 -> bool) -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val om_extract_and_stitch_step :
  'a1 v_ops -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> Zarith_shim.z -> 'a1 -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ->
  Zarith_shim.z * 'a1

val om_extract_and_stitch_loop :
  int -> 'a1 v_ops -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z -> Zarith_shim.z ->
  'a1 -> 'a1

val om_extract_and_stitch :
  'a1 v_ops -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z -> 'a1 -> 'a1

type merge_mode =
| MergeGeneric
| MergeJoin
| MergeNarrowReinterpret

val om_merge_node_generic :
  'a1 v_ops -> bool -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> Zarith_shim.z
  -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z
  -> Zarith_shim.z -> 'a1 -> (Zarith_shim.z * Zarith_shim.z) * 'a1

val om_merge_node_decision :
  'a1 v_ops -> bool -> merge_mode -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ->
  Zarith_shim.z -> Zarith_shim.z -> 'a1 ->
  (Zarith_shim.z * Zarith_shim.z) * 'a1

val om_widen_node_step :
  'a1 v_ops -> bool -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> Zarith_shim.z
  -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> Zarith_shim.z
  -> Zarith_shim.z -> 'a1 -> (Zarith_shim.z * Zarith_shim.z) * 'a1

val om_weak_update_node_step :
  'a1 v_ops -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> 'a1 -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> 'a1 ->
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) * 'a1

val om_tr_offset_approximates :
  Zarith_shim.z -> tr_offset -> Zarith_shim.z -> bool

val om_update_under_approx : base_validity -> tr_offset_plan -> bool

type copy_slice_plan =
| CopyBottom
| CopyEmpty
| CopyOffsets of tr_offset

val om_copy_slice_plan :
  base_validity -> ival_in_ext -> Zarith_shim.z -> copy_slice_plan

type paste_slice_plan =
| PasteBottom
| PasteNoop
| PasteFastSingleUpdate
| PasteExactOffsets of bool * Zarith_shim.z list
| PasteExactStride of bool * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| PasteApproxFind of bool

val ival_ext_size_ok : ival_in_ext -> Zarith_shim.z -> bool

val om_paste_slice_plan :
  Zarith_shim.z -> base_validity -> bool -> bool -> Zarith_shim.z ->
  ival_in_ext -> paste_slice_plan
