
val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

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

module Z :
 sig
  val to_nat : Zarith_shim.z -> int

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

type 'a or_bottom =
| Bottom
| Value of 'a

type ival_in =
| IBot
| IRange of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z

val ival_in_is_bottom : ival_in -> bool

val ival_in_singleton : Zarith_shim.z -> ival_in

val ival_in_project_singleton : ival_in -> Zarith_shim.z option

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

val itv_is_bottom : int_intervals -> bool

val insert_itv :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_inject_bounds : Zarith_shim.z -> Zarith_shim.z -> int_intervals

val itv_list_intersects :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_intersects : int_intervals -> int_intervals -> bool

val itv_list_union :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_join : int_intervals -> int_intervals -> int_intervals

val itv_enum_limit : Zarith_shim.z

val enum_strided :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_from_ival_size : ival_in -> Zarith_shim.z -> int_intervals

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

val vou_of_ival : ival_in -> v_or_uninit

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

val om_empty : offsetmap

val om_create : Zarith_shim.z -> v_or_uninit -> Zarith_shim.z -> offsetmap

val om_create_isotropic : Zarith_shim.z -> v_or_uninit -> offsetmap

type base_id = Zarith_shim.z

val base_null : base_id

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type base_id0 = base_id

val base_null0 : base_id0

type origin0 = origin

type base_set0 = base_set

val bs_memb : base_id0 -> base_set0 -> bool

val am_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

val am_add :
  Zarith_shim.z -> 'a1 -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1)
  list

val am_filter_map :
  (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list

val am_filter :
  (Zarith_shim.z -> 'a1 -> bool) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a1) list

val am_map :
  (Zarith_shim.z -> 'a1 -> 'a2) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list

val opt_cons :
  Zarith_shim.z -> 'a1 option -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a1) list

val am_merge :
  (Zarith_shim.z -> 'a1 -> 'a2 -> 'a3 option) -> (Zarith_shim.z -> 'a1 -> 'a3
  option) -> (Zarith_shim.z -> 'a2 -> 'a3 option) -> (Zarith_shim.z * 'a1)
  list -> (Zarith_shim.z * 'a2) list -> (Zarith_shim.z * 'a3) list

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

val bi_is_weak : base_info -> bool

val bi_is_null : base_info -> bool

val default_value : base_kind -> v_or_uninit

val default_offsetmap : base_info -> offsetmap or_bottom

type model =
| MBottom
| MTop
| MMap of (base_id0 * offsetmap) list

val find_or_default :
  model_env -> base_id0 -> (base_id0 * offsetmap) list -> offsetmap or_bottom

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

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

val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list

val ls_union : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val ls_add : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val bs_union : base_set0 -> base_set0 -> base_set0

val itv_nonbot : int_intervals -> int_intervals option

val z_bottom : zone

val z_top : zone

val z_join_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_join : zone -> zone -> zone

val ii_top : ival_in

val ii_nonbot : ival_in -> ival_in option

val lo_meet :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val hi_meet :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val lo_join :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val hi_join :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val mk_range :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> ival_in

val ii_narrow : ival_in -> ival_in -> ival_in

val ii_hull : ival_in -> ival_in -> ival_in

val ii_card01 : ival_in -> bool

val ii_scale8 : ival_in -> ival_in

val ii_div8 : ival_in -> ival_in

val ii_mult8 : ival_in

val afm :
  (Zarith_shim.z -> 'a1 -> ival_in) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * ival_in) list

val zfm :
  (Zarith_shim.z -> 'a1 -> int_intervals) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * int_intervals) list

val ab_bottom : addr_bits

val ab_inject : base_id0 -> ival_in -> addr_bits

val ab_add : base_id0 -> ival_in -> addr_bits -> addr_bits

val ab_cardinal_zero_or_one : model_env -> addr_bits -> bool

val ab_map_ival : (ival_in -> ival_in) -> addr_bits -> addr_bits

val ab_of_bytes : addr_bytes -> addr_bits

val ab_to_bytes : addr_bits -> addr_bytes

val is_write : access_kind -> bool

val is_anyptr : access_kind -> bool

val is_empty_access : access_kind -> Zarith_shim.z -> bool

val last_valid_offset :
  access_kind -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val last_valid_offset_under :
  access_kind -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val offset_for_validity :
  bool -> access_kind -> Zarith_shim.z -> base_validity -> ival_in

val valid_offset :
  model_env -> bool -> access_kind -> Zarith_shim.z -> base_id0 -> ival_in

val proj_size : size_or_top -> Zarith_shim.z

val loc_make : addr_bits -> size_or_top -> location

val ii_is_zero : ival_in -> bool

val bounds_ok :
  access_kind -> Zarith_shim.z -> ival_in -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val offset_is_in_validity :
  access_kind -> Zarith_shim.z -> base_validity -> ival_in -> bool

val is_valid_offset :
  model_env -> access_kind -> Zarith_shim.z -> base_id0 -> ival_in -> bool

val loc_is_valid : model_env -> access_kind -> location -> bool

val vp_ival :
  model_env -> access_kind -> bool -> Zarith_shim.z -> base_id0 -> ival_in ->
  ival_in

val loc_valid_part : model_env -> access_kind -> bool -> location -> location

val bits_of : size_or_top -> ival_in -> int_intervals

val loc_enumerate_valid_bits : model_env -> access_kind -> location -> zone

val sweep2_map :
  (slice -> slice -> slice) -> offsetmap -> offsetmap -> offsetmap

val slice_join : slice -> slice -> slice

val om_join : offsetmap -> offsetmap -> offsetmap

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

val model_plevel : Zarith_shim.z

val vou_make_initialized : v_or_uninit -> v_or_uninit

val ival_top : ival_in

val m_bottom : model

val m_is_reachable : model -> bool

val vou_join_list : v_or_uninit list -> v_or_uninit

val ob_join :
  offsetmap or_bottom -> offsetmap or_bottom -> offsetmap or_bottom

val ob_join_list : offsetmap or_bottom list -> offsetmap or_bottom

type base_lookup =
| BLBottom
| BLTop
| BLValue of offsetmap
| BLUnbound

val m_find_base : base_id0 -> model -> base_lookup

val m_find_base_or_default : model_env -> base_id0 -> model -> base_lookup

val m_add_base : base_id0 -> offsetmap -> model -> model

val m_filter_base : (base_id0 -> bool) -> model -> model

val m_remove_variables : base_id0 list -> model -> model

val addr_top_all : addr_bits -> bool

val addr_is_map : addr_bits -> bool

val loc_keys : addr_bits -> (base_id0 * ival_in) list

val single_key : (Zarith_shim.z * 'a1) list -> bool

val mm_update_keys :
  model_env -> (base_id0 * offsetmap) list -> (base_id0 * 'a1) list ->
  (base_id0 -> 'a1 -> offsetmap -> offsetmap or_bottom) ->
  (base_id0 * offsetmap) list

val write_nb :
  model_env -> (base_id0 * offsetmap) list -> (base_id0 * 'a1) list ->
  (base_id0 -> 'a1 -> offsetmap -> offsetmap or_bottom) -> bool

val mm_write :
  model_env -> (base_id0 * offsetmap) list -> (base_id0 * 'a1) list ->
  (base_id0 -> 'a1 -> offsetmap -> offsetmap or_bottom) -> model

val find_imprecise_base :
  model_env -> (base_id0 * offsetmap) list -> base_id0 -> v_or_uninit

val find_value_base :
  model_env -> bool -> bool -> Zarith_shim.z -> (base_id0 * offsetmap) list ->
  base_id0 -> ival_in -> v_or_uninit

val m_find_indeterminate :
  model_env -> bool -> bool -> model -> location -> v_or_uninit

val upd_value :
  model_env -> bool -> bool -> v_or_uninit -> Zarith_shim.z -> base_id0 ->
  ival_in -> offsetmap -> offsetmap or_bottom

val upd_imprecise :
  model_env -> v_or_uninit -> base_id0 -> ival_in -> offsetmap -> offsetmap
  or_bottom

val m_add_indeterminate_binding :
  model_env -> bool -> bool -> model -> location -> v_or_uninit -> model

val m_add_binding :
  model_env -> bool -> bool -> model -> location -> v_or_uninit -> model

val offsets_from : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val copy_imprecise : Zarith_shim.z -> offsetmap -> offsetmap or_bottom

val copy_at_list :
  Zarith_shim.z -> offsetmap -> Zarith_shim.z list -> offsetmap or_bottom

val copy_one :
  base_validity -> ival_in -> Zarith_shim.z -> offsetmap -> offsetmap
  or_bottom

val copy_keys :
  model_env -> (base_id0 * offsetmap) list -> (base_id0 * ival_in) list ->
  Zarith_shim.z -> offsetmap or_bottom

val top_offsetmap : Zarith_shim.z -> offsetmap

val m_copy_offsetmap :
  model_env -> bool -> model -> addr_bits -> Zarith_shim.z -> offsetmap
  or_bottom

val upd_paste :
  model_env -> bool -> offsetmap -> Zarith_shim.z -> base_id0 -> ival_in ->
  offsetmap -> offsetmap or_bottom

val m_paste_offsetmap :
  model_env -> bool -> bool -> model -> offsetmap -> addr_bits ->
  Zarith_shim.z -> model

val ii_zero : ival_in

val ii_one : ival_in

val ii_zero_or_one : ival_in

val ii_nonneg : ival_in

val ii_min : ival_in -> Zarith_shim.z option

val ii_max : ival_in -> Zarith_shim.z option

val ii_mk_range :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> ival_in

val ii_contains_zero : ival_in -> bool

val ii_eqb : ival_in -> ival_in -> bool

val ii_add_singleton : Zarith_shim.z -> ival_in -> ival_in

val opt_add0 :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val opt_sub :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val ii_add : ival_in -> ival_in -> ival_in

val ii_sub : ival_in -> ival_in -> ival_in

val ii_scale : Zarith_shim.z -> ival_in -> ival_in

val ii_scale_div_pos : Zarith_shim.z -> ival_in -> ival_in

val ii_mul_nonneg : ival_in -> ival_in -> ival_in

val ii_backward_le : ival_in -> Zarith_shim.z -> ival_in

val ii_backward_ge : ival_in -> Zarith_shim.z -> ival_in

val ii_backward_gt : ival_in -> Zarith_shim.z -> ival_in

val ii_intersects : ival_in -> ival_in -> bool

val opt_le_lo : Zarith_shim.z option -> Zarith_shim.z option -> bool

val opt_le_hi : Zarith_shim.z option -> Zarith_shim.z option -> bool

val ii_is_included : ival_in -> ival_in -> bool

val c_wrap_int : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z

val ii_cast_int : Zarith_shim.z -> bool -> ival_in -> ival_in

val ab_is_imprecise : addr_bits -> bool

val ab_inject_ival : ival_in -> addr_bits

val ab_project_ival : addr_bits -> ival_in option

val ab_singleton_zero : addr_bits

val ab_singleton_one : addr_bits

val ab_zero_or_one : addr_bits

val ab_top_int : addr_bits

val ab_shift : ival_in -> addr_bits -> addr_bits

val ab_add_null_zero : addr_bits -> addr_bits

type mem_builtin_res = { mbr_ret : addr_bytes option; mbr_state : model;
                         mbr_sure_zone : zone; mbr_over_zone : zone }

type str_search_kind = { sk_search : ival_in; sk_stop_at_0 : bool;
                         sk_char_bits : Zarith_shim.z; sk_signed : bool;
                         sk_limit : ival_in option }

type str_search_res = { sr_null : bool; sr_offset : ival_in;
                        sr_length : ival_in; sr_alarm : bool }

type str_builtin_res = { sbr_val : addr_bytes; sbr_alarm : bool }

type alloc_region =
| AR_Malloc
| AR_VLA
| AR_Alloca

val alloc_region_eqb : alloc_region -> alloc_region -> bool

val is_auto_region : alloc_region -> bool

type alloc_mode =
| AM_Fresh
| AM_FreshWeak
| AM_ByStack
| AM_Imprecise

type alloc_meta = { am_region : alloc_region; am_weak : bool;
                    am_min_alloc : Zarith_shim.z;
                    am_max_alloc : Zarith_shim.z; am_stack_id : Zarith_shim.z }

val alloc_meta_to_base_info : alloc_meta -> base_info

type heap_env = { he_base : model_env; he_dyn : (base_id0 * alloc_meta) list;
                  he_next_base : base_id0;
                  he_weakest_malloc : base_id0 option;
                  he_weakest_vla : base_id0 option;
                  he_weakest_alloca : base_id0 option;
                  he_max_byte_size : Zarith_shim.z; he_mlevel : Zarith_shim.z;
                  he_alloc_returns_null : bool;
                  he_alignof : (base_id0 -> Zarith_shim.z) }

val heap_model_env : heap_env -> model_env

type alloc_state = { as_heap : heap_env; as_model : model }

type alloc_outcome = { ao_ret : addr_bytes option; ao_state : alloc_state }

type alloc_builtin_res = { abr_outcomes : alloc_outcome list; abr_alarm : bool }

type freeable_truth =
| FT_True
| FT_False
| FT_Unknown

val reduce_to_valid_loc :
  model_env -> addr_bits -> ival_in -> access_kind -> addr_bits

val min_max_size : Zarith_shim.z -> ival_in -> Zarith_shim.z * Zarith_shim.z

val char_location : addr_bits -> Zarith_shim.z -> Zarith_shim.z -> location

val compute_memcpy :
  model_env -> bool -> Zarith_shim.z -> addr_bits -> addr_bits -> ival_in ->
  model -> (model * zone) * zone

val builtin_memcpy :
  model_env -> bool -> Zarith_shim.z -> model -> addr_bytes -> addr_bytes ->
  addr_bytes -> mem_builtin_res

val builtin_memmove :
  model_env -> bool -> Zarith_shim.z -> model -> addr_bytes -> addr_bytes ->
  addr_bytes -> mem_builtin_res

val memset_byte_val : addr_bytes -> v_or_uninit

val compute_memset :
  model_env -> bool -> Zarith_shim.z -> addr_bits -> v_or_uninit -> ival_in ->
  model -> (model * zone) * zone

val builtin_memset :
  model_env -> bool -> Zarith_shim.z -> model -> addr_bytes -> addr_bytes ->
  addr_bytes -> mem_builtin_res

val check_align_steps :
  int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val builtin_is_base_aligned :
  (base_id0 -> Zarith_shim.z) -> addr_bytes -> addr_bytes -> addr_bytes

val builtin_offset : addr_bytes -> addr_bytes

val split_aux : int -> Zarith_shim.z -> addr_bytes list

val builtin_interval_split :
  addr_bytes -> addr_bytes -> Zarith_shim.z -> addr_bytes list option

val builtin_ungarble : addr_bytes -> addr_bytes

val sr_empty : str_search_res

val sr_join : str_search_res -> str_search_res -> str_search_res

type str_search_acc = { sa_read : str_search_res; sa_from : ival_in;
                        sa_stop : bool }

val pos_min_int : ival_in -> Zarith_shim.z

val v_scalar_to_ival : v_scalar -> ival_in

val str_break : ival_in -> ival_in -> str_search_res -> str_search_acc

val read_exact_char : ival_in -> ival_in -> ival_in * ival_in

val check_limit :
  str_search_kind -> ival_in -> ival_in -> str_search_res -> str_search_res

val read_one_char :
  str_search_kind -> ival_in -> ival_in -> v_or_uninit -> str_search_acc

val read_char :
  str_search_kind -> ival_in -> v_or_uninit -> str_search_acc ->
  str_search_acc

val search_phases :
  int -> bool -> str_search_kind -> offsetmap -> base_validity ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> str_search_acc ->
  str_search_acc -> str_search_acc

val search_range_once :
  bool -> str_search_kind -> offsetmap -> base_validity -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> str_search_acc -> str_search_acc

val search_offsetmap_range :
  bool -> str_search_kind -> offsetmap -> base_validity -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> str_search_acc -> str_search_acc

val fold_offsm_slices :
  bool -> str_search_kind -> offsetmap -> base_validity -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> offsetmap -> str_search_acc ->
  str_search_acc

val search_offsm :
  bool -> str_search_kind -> base_validity -> ival_in -> Zarith_shim.z ->
  offsetmap -> str_search_res

val search_all_rems :
  int -> bool -> str_search_kind -> base_validity -> ival_in -> offsetmap ->
  Zarith_shim.z -> str_search_res -> str_search_res

val search_base :
  model_env -> bool -> str_search_kind -> ival_in -> base_id0 -> model ->
  str_search_res

val search_by_base :
  model_env -> bool -> str_search_kind -> (base_id0 * ival_in) list -> model
  -> (base_id0 * str_search_res) list

val return_length :
  str_search_kind -> bool -> (base_id0 * str_search_res) list -> addr_bytes

val return_pointer : bool -> (base_id0 * str_search_res) list -> addr_bytes

val return_top : bool -> addr_bytes -> addr_bytes

val reduce_by_validity :
  model_env -> Zarith_shim.z -> addr_bytes -> addr_bits * bool

val searched_char : Zarith_shim.z -> bool -> addr_bytes -> ival_in option

val search_char :
  model_env -> bool -> bool -> str_search_kind -> model -> addr_bytes ->
  addr_bits -> bool -> str_builtin_res

val do_search :
  model_env -> bool -> ival_in -> bool -> Zarith_shim.z -> bool -> bool ->
  model -> addr_bytes -> addr_bytes option -> addr_bytes option ->
  str_builtin_res

val builtin_strlen :
  model_env -> bool -> bool -> model -> addr_bytes -> str_builtin_res

val builtin_strnlen :
  model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
  str_builtin_res

val builtin_memchr :
  model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes -> addr_bytes
  -> str_builtin_res

val builtin_memchr_off :
  model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes -> addr_bytes
  -> str_builtin_res

val builtin_rawmemchr :
  model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
  str_builtin_res

val builtin_strchr :
  model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
  str_builtin_res

val builtin_wcslen :
  model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
  str_builtin_res

val builtin_wcschr :
  model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
  addr_bytes -> str_builtin_res

val builtin_wmemchr :
  model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
  addr_bytes -> addr_bytes -> str_builtin_res

val builtin_wmemchr_off :
  model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
  addr_bytes -> addr_bytes -> str_builtin_res

val ii_is_zero0 : ival_in -> bool

val extract_size :
  Zarith_shim.z -> addr_bytes -> Zarith_shim.z * Zarith_shim.z

val zero_to_max_bytes : Zarith_shim.z -> ival_in

val ab_mul_nonneg : addr_bytes -> addr_bytes -> addr_bytes

val alloc_size_ok : Zarith_shim.z -> addr_bytes -> freeable_truth

val ab_narrow_ok_size : Zarith_shim.z -> addr_bytes -> addr_bytes

val om_extend_top : Zarith_shim.z -> offsetmap -> offsetmap

val offsm_with_v : v_or_uninit -> base_validity -> Zarith_shim.z -> offsetmap

val make_escaping_vou : v_or_uninit -> v_or_uninit

val make_escaping_offsm : offsetmap -> offsetmap

val make_escaping_model : model -> model

val vou_mark_uninit : v_or_uninit -> v_or_uninit

val om_mark_uninit : offsetmap -> offsetmap

val add_v :
  v_or_uninit -> alloc_state -> base_id0 -> Zarith_shim.z -> alloc_state

val add_uninitialized :
  alloc_state -> base_id0 -> Zarith_shim.z -> alloc_state

val add_zeroes : alloc_state -> base_id0 -> Zarith_shim.z -> alloc_state

val is_dyn_base : heap_env -> base_id0 -> bool

val is_malloc_base : heap_env -> base_id0 -> bool

val is_weak_base : heap_env -> base_id0 -> bool

val get_weakest_base : heap_env -> alloc_region -> base_id0 option

val set_weakest_base : heap_env -> alloc_region -> base_id0 option -> heap_env

val he_with_dyn :
  heap_env -> (base_id0 * alloc_meta) list -> base_id0 -> heap_env

val alloc_fresh :
  bool -> alloc_region -> Zarith_shim.z -> addr_bytes -> alloc_state ->
  (base_id0 * Zarith_shim.z) * alloc_state

val update_variable_validity :
  bool -> base_id0 -> addr_bytes -> alloc_state ->
  (base_id0 * Zarith_shim.z) * alloc_state

val alloc_weakest_base :
  alloc_region -> alloc_state -> (base_id0 * Zarith_shim.z) * alloc_state

val alloc_by_stack_loop :
  Zarith_shim.z -> base_id0 list -> alloc_region -> Zarith_shim.z ->
  addr_bytes -> alloc_state -> (base_id0 * Zarith_shim.z) * alloc_state

val alloc_by_stack :
  alloc_region -> Zarith_shim.z -> addr_bytes -> alloc_state ->
  (base_id0 * Zarith_shim.z) * alloc_state

val choose_base_allocation :
  alloc_mode -> alloc_region -> Zarith_shim.z -> addr_bytes -> alloc_state ->
  (base_id0 * Zarith_shim.z) * alloc_state

val freeable : heap_env -> addr_bytes -> freeable_truth

type resolved_free = { rf_bases : base_id0 list; rf_card : Zarith_shim.z;
                       rf_has_null : bool }

val resolve_step :
  heap_env -> resolved_free -> (base_id0 * ival_in) -> resolved_free

val resolve_bases_to_free : heap_env -> addr_bytes -> resolved_free

val free_bases : bool -> base_id0 list -> alloc_state -> alloc_state

val wrap_fallible_alloc :
  bool option -> addr_bytes -> alloc_state -> alloc_state -> alloc_outcome
  list

val builtin_malloc_aux :
  alloc_mode -> alloc_region -> bool option -> Zarith_shim.z -> addr_bytes ->
  alloc_state -> alloc_builtin_res

val builtin_malloc :
  alloc_mode -> Zarith_shim.z -> addr_bytes -> alloc_state ->
  alloc_builtin_res

val builtin_vla_alloc :
  alloc_mode -> Zarith_shim.z -> addr_bytes -> alloc_state ->
  alloc_builtin_res

val builtin_alloca :
  alloc_mode -> Zarith_shim.z -> addr_bytes -> alloc_state ->
  alloc_builtin_res

val builtin_calloc :
  alloc_mode -> Zarith_shim.z -> addr_bytes -> addr_bytes -> alloc_state ->
  alloc_builtin_res

val builtin_free : addr_bytes -> alloc_state -> alloc_builtin_res

val builtin_vla_free : addr_bytes -> alloc_state -> alloc_builtin_res

val auto_bases_at_stack :
  Zarith_shim.z -> heap_env -> base_id0 list * base_id0 list

val builtin_free_automatic_bases : Zarith_shim.z -> alloc_state -> alloc_state

val base_size_bits : model_env -> base_id0 -> Zarith_shim.z

val realloc_copy_one :
  bool -> Zarith_shim.z -> alloc_state -> alloc_state -> base_id0 -> base_id0
  -> alloc_state

val realloc_copy_exact_single :
  bool -> Zarith_shim.z -> Zarith_shim.z -> alloc_state -> alloc_state ->
  base_id0 -> base_id0 -> alloc_state

val realloc_alloc_copy :
  bool -> alloc_mode -> Zarith_shim.z -> base_id0 list -> bool -> addr_bytes
  -> alloc_state -> base_id0 * alloc_state

val builtin_realloc :
  bool -> alloc_mode -> Zarith_shim.z -> addr_bytes -> addr_bytes ->
  alloc_state -> alloc_builtin_res

val builtin_reallocarray :
  bool -> alloc_mode -> Zarith_shim.z -> addr_bytes -> addr_bytes ->
  addr_bytes -> alloc_state -> alloc_builtin_res

val vou_may_contain_ptr : v_or_uninit -> bool

val om_may_contain_ptr : offsetmap -> bool

val check_if_base_is_leaked : base_id0 -> model -> bool

val builtin_check_leak : alloc_state -> base_id0 list * alloc_state

val api_reduce_to_valid_loc :
  model_env -> addr_bits -> ival_in -> access_kind -> addr_bits

val api_char_location :
  addr_bits -> Zarith_shim.z -> Zarith_shim.z -> location

val api_compute_memcpy :
  model_env -> bool -> Zarith_shim.z -> addr_bits -> addr_bits -> ival_in ->
  model -> (model * zone) * zone

val api_builtin_memcpy :
  model_env -> bool -> Zarith_shim.z -> model -> addr_bytes -> addr_bytes ->
  addr_bytes -> mem_builtin_res

val api_builtin_memmove :
  model_env -> bool -> Zarith_shim.z -> model -> addr_bytes -> addr_bytes ->
  addr_bytes -> mem_builtin_res

val api_memset_byte_val : addr_bytes -> v_or_uninit

val api_compute_memset :
  model_env -> bool -> Zarith_shim.z -> addr_bits -> v_or_uninit -> ival_in ->
  model -> (model * zone) * zone

val api_builtin_memset :
  model_env -> bool -> Zarith_shim.z -> model -> addr_bytes -> addr_bytes ->
  addr_bytes -> mem_builtin_res

val api_builtin_is_base_aligned :
  (base_id0 -> Zarith_shim.z) -> addr_bytes -> addr_bytes -> addr_bytes

val api_builtin_offset : addr_bytes -> addr_bytes

val api_builtin_interval_split :
  addr_bytes -> addr_bytes -> Zarith_shim.z -> addr_bytes list option

val api_builtin_ungarble : addr_bytes -> addr_bytes

val api_read_exact_char : ival_in -> ival_in -> ival_in * ival_in

val api_check_limit :
  str_search_kind -> ival_in -> ival_in -> str_search_res -> str_search_res

val api_return_length :
  str_search_kind -> bool -> (base_id0 * str_search_res) list -> addr_bytes

val api_return_pointer :
  bool -> (base_id0 * str_search_res) list -> addr_bytes

val api_return_top : bool -> addr_bytes -> addr_bytes

val api_reduce_by_validity :
  model_env -> Zarith_shim.z -> addr_bytes -> addr_bits * bool

val api_do_search :
  model_env -> bool -> ival_in -> bool -> Zarith_shim.z -> bool -> bool ->
  model -> addr_bytes -> addr_bytes option -> addr_bytes option ->
  str_builtin_res

val api_builtin_strlen :
  model_env -> bool -> bool -> model -> addr_bytes -> str_builtin_res

val api_builtin_strnlen :
  model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
  str_builtin_res

val api_builtin_memchr :
  model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes -> addr_bytes
  -> str_builtin_res

val api_builtin_memchr_off :
  model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes -> addr_bytes
  -> str_builtin_res

val api_builtin_rawmemchr :
  model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
  str_builtin_res

val api_builtin_strchr :
  model_env -> bool -> bool -> model -> addr_bytes -> addr_bytes ->
  str_builtin_res

val api_builtin_wcslen :
  model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
  str_builtin_res

val api_builtin_wcschr :
  model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
  addr_bytes -> str_builtin_res

val api_builtin_wmemchr :
  model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
  addr_bytes -> addr_bytes -> str_builtin_res

val api_builtin_wmemchr_off :
  model_env -> bool -> Zarith_shim.z -> bool -> model -> addr_bytes ->
  addr_bytes -> addr_bytes -> str_builtin_res

val api_heap_model_env : heap_env -> model_env

val api_extract_size :
  Zarith_shim.z -> addr_bytes -> Zarith_shim.z * Zarith_shim.z

val api_zero_to_max_bytes : Zarith_shim.z -> ival_in

val api_alloc_size_ok : Zarith_shim.z -> addr_bytes -> freeable_truth

val api_make_escaping_model : model -> model

val api_freeable : heap_env -> addr_bytes -> freeable_truth

val api_resolve_bases_to_free : heap_env -> addr_bytes -> resolved_free

val api_free_bases : bool -> base_id0 list -> alloc_state -> alloc_state

val api_builtin_malloc :
  alloc_mode -> Zarith_shim.z -> addr_bytes -> alloc_state ->
  alloc_builtin_res

val api_builtin_vla_alloc :
  alloc_mode -> Zarith_shim.z -> addr_bytes -> alloc_state ->
  alloc_builtin_res

val api_builtin_alloca :
  alloc_mode -> Zarith_shim.z -> addr_bytes -> alloc_state ->
  alloc_builtin_res

val api_builtin_calloc :
  alloc_mode -> Zarith_shim.z -> addr_bytes -> addr_bytes -> alloc_state ->
  alloc_builtin_res

val api_builtin_free : addr_bytes -> alloc_state -> alloc_builtin_res

val api_builtin_vla_free : addr_bytes -> alloc_state -> alloc_builtin_res

val api_builtin_free_automatic_bases :
  Zarith_shim.z -> alloc_state -> alloc_state

val api_builtin_realloc :
  bool -> alloc_mode -> Zarith_shim.z -> addr_bytes -> addr_bytes ->
  alloc_state -> alloc_builtin_res

val api_builtin_reallocarray :
  bool -> alloc_mode -> Zarith_shim.z -> addr_bytes -> addr_bytes ->
  addr_bytes -> alloc_state -> alloc_builtin_res

val api_check_if_base_is_leaked : base_id0 -> model -> bool

val api_builtin_check_leak : alloc_state -> base_id0 list * alloc_state

val api_exported_ops : Zarith_shim.z
