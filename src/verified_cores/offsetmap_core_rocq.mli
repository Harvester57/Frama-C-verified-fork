
val implb : bool -> bool -> bool

val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2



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

val ival_in_is_bottom : ival_in -> bool

val round_up_mod :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_down_mod :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val extract_shift :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val place_shift :
  bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

val itv_bottom : int_intervals

val itv_top : int_intervals

val itv_is_top : int_intervals -> bool

val itv_is_bottom : int_intervals -> bool

val itv_list_mem :
  Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list -> bool

val itv_mem : Zarith_shim.z -> int_intervals -> bool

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

val itv_enum_limit : Zarith_shim.z

val enum_strided :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_from_ival_size : ival_in -> Zarith_shim.z -> int_intervals

val itv_from_ival_size_under : ival_in -> Zarith_shim.z -> int_intervals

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

val vou_uninitialized : v_or_uninit

val vou_zero : v_or_uninit

val vou_top : v_or_uninit

val vou_merge_neutral_element : v_or_uninit

val vou_singleton : Zarith_shim.z -> v_or_uninit

val vou_of_ival : ival_in -> v_or_uninit

val vou_is_bottom : v_or_uninit -> bool

val vou_is_isotropic : v_or_uninit -> bool

val vou_topify : v_or_uninit -> v_or_uninit

val vou_anisotropic_cast : Zarith_shim.z -> v_or_uninit -> v_or_uninit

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

val vou_reduce_by_initializedness : bool -> v_or_uninit -> v_or_uninit

val vou_reduce_by_danglingness : bool -> v_or_uninit -> v_or_uninit

val vou_remove_indeterminateness : v_or_uninit -> v_or_uninit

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

val ival_in_to_ext : ival_in -> ival_in_ext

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

val om_bounds : offsetmap -> (Zarith_shim.z * Zarith_shim.z) option

val om_empty : offsetmap

val om_create : Zarith_shim.z -> v_or_uninit -> Zarith_shim.z -> offsetmap

val om_create_isotropic : Zarith_shim.z -> v_or_uninit -> offsetmap

val om_is_single_interval : offsetmap -> bool

val om_single_interval_value : offsetmap -> v_or_uninit option

val om_is_same_value : offsetmap -> v_or_uninit -> bool

val om_cardinal_zero_or_one : offsetmap -> bool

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

val slice_narrow : slice -> slice -> slice or_bottom

val om_narrow : offsetmap -> offsetmap -> offsetmap or_bottom

val slice_full_windows : slice -> bool

val slice_narrow_reinterpret : bool -> slice -> slice -> slice or_bottom

val om_narrow_reinterpret :
  bool -> offsetmap -> offsetmap -> offsetmap or_bottom

val om_map_on_values : (v_or_uninit -> v_or_uninit) -> offsetmap -> offsetmap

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
  Zarith_shim.z -> offsetmap -> offsetmap or_bottom

val om_update_under :
  bool -> bool -> base_validity -> ival_in -> Zarith_shim.z -> v_or_uninit ->
  Zarith_shim.z -> offsetmap -> offsetmap or_bottom

val om_update_imprecise_everywhere :
  base_validity -> v_or_uninit -> offsetmap -> offsetmap or_bottom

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

val om_find_slice_fold_aux :
  'a1 v_ops -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
  ((((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) * 'a1)
  list -> 'a1 -> 'a1

val om_find_slice_fold :
  'a1 v_ops -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
  ((((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) * 'a1)
  list -> 'a1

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
