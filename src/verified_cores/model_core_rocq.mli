
val implb : bool -> bool -> bool

val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Nat :
 sig
  val leb : int -> int -> bool
 end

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

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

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

val vou_remove_indeterminateness : v_or_uninit -> v_or_uninit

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

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

val bs_memb : base_id0 -> base_set0 -> bool

val am_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

val am_add :
  Zarith_shim.z -> 'a1 -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1)
  list

val am_remove :
  Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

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

val bi_is_weak : base_info -> bool

val bi_is_null : base_info -> bool

val bi_is_static : base_info -> bool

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

type 'v lat_ops = { lo_join : ('v -> 'v -> 'v);
                    lo_is_included : ('v -> 'v -> bool);
                    lo_eqb : ('v -> 'v -> bool); lo_top : 'v; lo_bottom : 
                    'v; lo_default : 'v; lo_default_is_bottom : bool }

type 'v bit_offsetmap = ((Zarith_shim.z * Zarith_shim.z) * 'v) list

type 'v lmap_bitwise =
| LMBBottom
| LMBTop
| LMBMap of (base_id0 * 'v bit_offsetmap) list

val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list

val ls_union : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val ls_inter : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val ls_add : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val ls_remove : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val ls_filter :
  (Zarith_shim.z -> bool) -> Zarith_shim.z list -> Zarith_shim.z list

val bs_union : base_set0 -> base_set0 -> base_set0

val bs_inter : base_set0 -> base_set0 -> base_set0

val bs_included : base_set0 -> base_set0 -> bool

val bs_intersects : base_set0 -> base_set0 -> bool

val itv_nonbot : int_intervals -> int_intervals option

val z_bottom : zone

val z_top : zone

val z_is_bottom : zone -> bool

val z_is_top : zone -> bool

val z_inject : base_id0 -> int_intervals -> zone

val z_add : base_id0 -> int_intervals -> zone -> zone

val z_find : base_id0 -> zone -> int_intervals

val z_mem_base : base_id0 -> zone -> bool

val z_get_bases : zone -> base_set0

val base_bits : model_env -> base_id0 -> int_intervals option

val zob : model_env -> base_id0 list -> (base_id0 * int_intervals) list

val z_of_bases : model_env -> base_id0 list -> zone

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

val zmap_intersects :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list -> bool

val z_intersects : zone -> zone -> bool

val valid_itvs : model_env -> base_id0 -> int_intervals

val z_valid_intersects : model_env -> zone -> zone -> bool

val z_filter_base : (base_id0 -> bool) -> zone -> zone

val z_link : zone -> zone -> zone

val ii_top : ival_in

val ii_nonbot : ival_in -> ival_in option

val lo_meet :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val hi_meet :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val lo_join0 :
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

val ii_div8_under : ival_in -> ival_in

val ii_mult8 : ival_in

val afm :
  (Zarith_shim.z -> 'a1 -> ival_in) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * ival_in) list

val zfm :
  (Zarith_shim.z -> 'a1 -> int_intervals) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * int_intervals) list

val ab_bottom : addr_bits

val ab_top : addr_bits

val ab_inject : base_id0 -> ival_in -> addr_bits

val ab_add : base_id0 -> ival_in -> addr_bits -> addr_bits

val ab_filter_base : (base_id0 -> bool) -> addr_bits -> addr_bits

val ab_cardinal_zero_or_one : model_env -> addr_bits -> bool

val ab_map_ival : (ival_in -> ival_in) -> addr_bits -> addr_bits

val ab_of_bytes : addr_bytes -> addr_bits

val ab_to_bytes : addr_bits -> addr_bytes

val ab_to_bytes_under : addr_bits -> addr_bytes

val ab_intersects : addr_bits -> addr_bits -> bool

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

val loc_bottom : location

val loc_top : location

val loc_make : addr_bits -> size_or_top -> location

val loc_addr_bytes : location -> addr_bytes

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

val loc_cardinal_zero_or_one : model_env -> location -> bool

val loc_valid_cardinal_zero_or_one : model_env -> bool -> location -> bool

val loc_filter_base : (base_id0 -> bool) -> location -> location

val gap_ok :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z -> bool

val same_single :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option ->
  Zarith_shim.z option -> bool

val diff_may_be_small : ival_in -> ival_in -> Zarith_shim.z -> bool -> bool

val loc_overlaps : bool -> location -> location -> bool

val bits_of : size_or_top -> ival_in -> int_intervals

val loc_enumerate_bits : location -> zone

val loc_enumerate_bits_under : model_env -> location -> zone

val loc_enumerate_valid_bits : model_env -> access_kind -> location -> zone

val loc_enumerate_valid_bits_under :
  model_env -> access_kind -> location -> zone

type ival_in_ext =
| IExtBot
| IExtSet of Zarith_shim.z list
| IExtItv of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z

val ival_in_to_ext : ival_in -> ival_in_ext

val itv_from_ival_size_ext :
  Zarith_shim.z -> ival_in_ext -> Zarith_shim.z -> int_intervals

val itv_from_ival_size_under_ext :
  Zarith_shim.z -> ival_in_ext -> Zarith_shim.z -> int_intervals

val trim_by_validity_ext :
  ival_in_ext -> Zarith_shim.z -> base_validity -> tr_offset

val ii_ext_is_bottom : ival_in_ext -> bool

val ii_ext_nonbot : ival_in_ext -> ival_in_ext option

val ii_ext_top : ival_in_ext

val ii_memb_ival_in : ival_in -> Zarith_shim.z -> bool

val ii_ext_is_zero : ival_in_ext -> bool

val ii_ext_card01 : ival_in_ext -> bool

val ii_ext_narrow_ival : ival_in_ext -> ival_in -> ival_in_ext

val ii_ext_bounds_ok :
  access_kind -> Zarith_shim.z -> ival_in_ext -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val offset_is_in_validity_ext :
  access_kind -> Zarith_shim.z -> base_validity -> ival_in_ext -> bool

val is_valid_offset_ext :
  model_env -> access_kind -> Zarith_shim.z -> base_id0 -> ival_in_ext -> bool

val pair_may_overlap :
  Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z -> bool

val diff_may_be_small_ext :
  ival_in_ext -> ival_in_ext -> Zarith_shim.z -> bool -> bool

type addr_bits_ext =
| ABExtTop of base_set0 * origin0
| ABExtMap of (base_id0 * ival_in_ext) list

type location_ext = { loc_ext_addr : addr_bits_ext; loc_ext_size : size_or_top }

val addr_to_ext : addr_bits -> addr_bits_ext

val loc_to_ext : location -> location_ext

val afm_ext :
  (Zarith_shim.z -> 'a1 -> ival_in_ext) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * ival_in_ext) list

val ab_filter_base_ext : (base_id0 -> bool) -> addr_bits_ext -> addr_bits_ext

val ab_cardinal_zero_or_one_ext : model_env -> addr_bits_ext -> bool

val ab_intersects_ext : addr_bits_ext -> addr_bits_ext -> bool

val loc_is_valid_ext : model_env -> access_kind -> location_ext -> bool

val vp_ival_ext :
  model_env -> access_kind -> bool -> Zarith_shim.z -> base_id0 -> ival_in_ext
  -> ival_in_ext

val loc_valid_part_ext :
  model_env -> access_kind -> bool -> location_ext -> location_ext

val loc_cardinal_zero_or_one_ext : model_env -> location_ext -> bool

val loc_valid_cardinal_zero_or_one_ext :
  model_env -> bool -> location_ext -> bool

val loc_filter_base_ext : (base_id0 -> bool) -> location_ext -> location_ext

val loc_overlaps_ext : bool -> location_ext -> location_ext -> bool

val bits_of_ext : Zarith_shim.z -> size_or_top -> ival_in_ext -> int_intervals

val loc_enumerate_bits_ext : Zarith_shim.z -> location_ext -> zone

val loc_enumerate_bits_under_ext :
  Zarith_shim.z -> model_env -> location_ext -> zone

val loc_enumerate_valid_bits_ext :
  Zarith_shim.z -> model_env -> access_kind -> location_ext -> zone

val loc_enumerate_valid_bits_under_ext :
  Zarith_shim.z -> model_env -> access_kind -> location_ext -> zone

val bo_get : Zarith_shim.z -> 'a1 bit_offsetmap -> 'a1 option

val bo_create : Zarith_shim.z -> 'a1 -> 'a1 bit_offsetmap

val bo_map : ('a1 -> 'a1) -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap

val bo_newval : 'a1 lat_ops -> bool -> 'a1 -> 'a1 -> 'a1

val seg_add :
  'a1 lat_ops -> bool -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ->
  Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1 bit_offsetmap

val bo_add :
  'a1 lat_ops -> bool -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1
  bit_offsetmap -> 'a1 bit_offsetmap

val opt_join : 'a1 lat_ops -> 'a1 option -> 'a1 option -> 'a1 option

val bo_find_itv :
  'a1 lat_ops -> Zarith_shim.z -> Zarith_shim.z -> 'a1 bit_offsetmap -> 'a1
  option

val bo_join_all : 'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 option

val bo_find_list :
  'a1 lat_ops -> (Zarith_shim.z * Zarith_shim.z) list -> 'a1 bit_offsetmap ->
  'a1 option

val bo_find_iset :
  'a1 lat_ops -> int_intervals -> 'a1 bit_offsetmap -> 'a1 option

val itvl_memb : (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> bool

val itvs_memb : int_intervals -> Zarith_shim.z -> bool

val bo_add_list :
  'a1 lat_ops -> bool -> (Zarith_shim.z * Zarith_shim.z) list -> 'a1 -> 'a1
  bit_offsetmap -> 'a1 bit_offsetmap

val bo_add_iset :
  'a1 lat_ops -> bool -> int_intervals -> 'a1 -> 'a1 bit_offsetmap -> 'a1
  bit_offsetmap

val bo_join_aux :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap

val bo_join :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap

val seg_overlap :
  ((Zarith_shim.z * Zarith_shim.z) * 'a1) ->
  ((Zarith_shim.z * Zarith_shim.z) * 'a1) -> bool

val bo_is_included :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> bool

val bo_is_default : 'a1 lat_ops -> 'a1 bit_offsetmap -> bool

val lmb_default_bo :
  'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap option

val lmb_find_bo :
  'a1 lat_ops -> model_env -> base_id0 -> (base_id0 * 'a1 bit_offsetmap) list
  -> 'a1 bit_offsetmap option

val lmb_get :
  'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list -> base_id0
  -> Zarith_shim.z -> 'a1 option

val bo_canon : 'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option

val lmb_bottom : 'a1 lmap_bitwise

val lmb_top : 'a1 lmap_bitwise

val lmb_empty : 'a1 lmap_bitwise

val lmb_is_bottom : 'a1 lmap_bitwise -> bool

val lmb_is_empty : 'a1 lmap_bitwise -> bool

val zm_memb :
  (base_id0 * int_intervals) list -> base_id0 -> Zarith_shim.z -> bool

val zone_memb : zone -> base_id0 -> Zarith_shim.z -> bool

val zone_zm : zone -> (base_id0 * int_intervals) list option

val lmb_add_zm :
  'a1 lat_ops -> model_env -> bool -> (base_id0 * int_intervals) list -> 'a1
  -> (base_id0 * 'a1 bit_offsetmap) list -> (base_id0 * 'a1 bit_offsetmap)
  list

val lmb_add_binding :
  'a1 lat_ops -> model_env -> bool -> 'a1 lmap_bitwise -> zone -> 'a1 -> 'a1
  lmap_bitwise

val lmb_find_zm :
  'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list ->
  (base_id0 * int_intervals) list -> 'a1 option

val lmb_find :
  'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> zone -> 'a1 option

val lmb_join_one :
  'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap -> 'a1
  bit_offsetmap

val lmb_join_map :
  'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list ->
  (base_id0 * 'a1 bit_offsetmap) list -> (base_id0 * 'a1 bit_offsetmap) list

val lmb_join :
  'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise -> 'a1
  lmap_bitwise

val lmb_incl_left :
  'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap -> bool

val lmb_incl_right :
  'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap -> bool

val lmb_is_included_map :
  'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list ->
  (base_id0 * 'a1 bit_offsetmap) list -> bool

val am_is_nil : (Zarith_shim.z * 'a1) list -> bool

val lmb_is_included :
  'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise -> bool

val lmb_add_base :
  base_id0 -> 'a1 bit_offsetmap -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise

val lmb_remove_base : base_id0 -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise

val lmb_filter_base :
  (base_id0 -> bool) -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise

val lmb_map : ('a1 -> 'a1) -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise

val ival_meets : ival_in -> Zarith_shim.z -> Zarith_shim.z -> bool

val loc_memb : location -> base_id0 -> Zarith_shim.z -> bool

val loc_itvs : size_or_top -> ival_in -> int_intervals

val loc_zone : location -> zone

val loc_is_single : location -> bool

val lmb_loc_exact : model_env -> location -> bool

val lmb_add_binding_loc :
  'a1 lat_ops -> model_env -> bool -> 'a1 lmap_bitwise -> location -> 'a1 ->
  'a1 lmap_bitwise

val bool_lat_ops : bool -> bool lat_ops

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

val m_top : model

val m_empty : model

val m_is_reachable : model -> bool

val m_is_top : model -> bool

val m_is_empty : model -> bool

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
  list -> (base_id0 * offsetmap or_bottom) list

val narrow_collapses :
  model_env -> (base_id0 * offsetmap or_bottom) list -> bool

val narrow_values :
  (base_id0 * offsetmap or_bottom) list -> (base_id0 * offsetmap) list

val m_narrow : model_env -> bool -> model -> model -> model

val m_merge : model -> model -> model

val m_add_base : base_id0 -> offsetmap -> model -> model

val m_add_base_value :
  base_id0 -> Zarith_shim.z -> v_or_uninit -> Zarith_shim.z -> model -> model

val m_remove_base : base_id0 -> model -> model

val m_filter_base : (base_id0 -> bool) -> model -> model

val m_remove_variables : base_id0 list -> model -> model

val m_replace_base : model_env -> base_id0 -> base_id0 -> model -> model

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

val m_find : model_env -> bool -> bool -> model -> location -> v_or_uninit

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

val reduce_applies : model_env -> location -> bool

val m_reduce_indeterminate_binding :
  model_env -> bool -> model -> location -> v_or_uninit -> model

val m_reduce_previous_binding :
  model_env -> bool -> model -> location -> v_or_uninit -> model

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

type 'v default_contents =
| DCBottom
| DCTop of 'v
| DCConstant of 'v
| DCOther

type 'm lmap_state =
| LMBottom
| LMTop
| LMMap of 'm

type 'oM lm_lookup =
| LMLBottom
| LMLTop
| LMLValue of 'oM

type 'oM lm_update_action =
| LMKeep
| LMSet of 'oM
| LMRemove

type 'oM lm_narrow_decision =
| LMNBottom
| LMNNone
| LMNSome of 'oM

val lm_is_top : 'a1 lmap_state -> bool

val lm_is_bottom : 'a1 lmap_state -> bool

val lm_is_reachable : 'a1 lmap_state -> bool

val lm_is_empty_map : ('a1 -> bool) -> 'a1 lmap_state -> bool

val lm_join_top_bot :
  ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1
  lmap_state -> 'a1 lmap_state

val lm_is_included_top_bot :
  ('a1 -> 'a1 -> bool) -> 'a1 lmap_state -> 'a1 lmap_state -> bool

val lm_narrow_top_bot :
  ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 -> 'a1 option) -> 'a1 lmap_state -> 'a1
  lmap_state -> 'a1 lmap_state

val lm_widen_top_bot :
  ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state

val lm_merge_top_bot :
  ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state

val lm_find_base_or_default :
  ('a1 -> 'a2 option) -> 'a2 or_bottom -> 'a1 lmap_state -> 'a2 lm_lookup

val lm_decide_combine_base :
  'a1 default_contents -> ('a2 -> 'a2 -> 'a2) -> ('a2 -> 'a1 -> bool) -> ('a2
  -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 option

val lm_decide_join_base :
  'a1 default_contents -> ('a2 -> 'a2 -> 'a2) -> ('a2 -> 'a1 -> bool) -> ('a2
  -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 option

val lm_decide_widen_base :
  'a1 default_contents -> ('a2 -> 'a2 -> 'a2) -> ('a2 -> 'a1 -> bool) -> ('a2
  -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 option

val lm_decide_is_included_base :
  'a1 default_contents -> ('a2 -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2
  option -> bool

val lm_decide_narrow_base :
  'a1 default_contents -> ('a2 -> 'a2 -> 'a2 option) -> ('a2 -> 'a2 -> bool)
  -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 lm_narrow_decision

val lm_add_base_step :
  'a1 default_contents -> ('a2 -> 'a1 -> bool) -> ('a2 -> 'a2 -> bool) -> 'a2
  -> 'a2 -> 'a2 lm_update_action

val lm_remove_base_step : ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val lm_filter_base_step : ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val lm_or_bottom_join :
  ('a1 -> 'a1 -> 'a1) -> 'a1 or_bottom -> 'a1 or_bottom -> 'a1 or_bottom

val lm_find_step :
  ('a1 -> 'a1 -> 'a1) -> ('a2 -> 'a1 or_bottom) -> 'a2 or_bottom -> 'a1
  or_bottom -> 'a1 or_bottom

val lm_copy_offsetmap_step :
  ('a1 -> 'a1 -> 'a1) -> ('a1 -> 'a1 or_bottom) -> 'a1 or_bottom -> 'a1
  or_bottom -> 'a1 or_bottom

val lm_add_binding_step :
  bool -> bool -> ('a1 -> 'a1 -> bool) -> (bool -> 'a1 -> 'a1 or_bottom) ->
  'a1 or_bottom -> bool -> bool * 'a1 lm_update_action

val lm_paste_offsetmap_step :
  bool -> bool -> Zarith_shim.z -> ('a1 -> 'a1 -> bool) -> (bool -> 'a1 -> 'a1
  or_bottom) -> 'a1 or_bottom -> bool -> bool * 'a1 lm_update_action

val lm_finalize_binding : bool -> 'a1 -> 'a1 lmap_state

val bo_is_single_interval : 'a1 bit_offsetmap -> bool

val bo_single_interval_value : 'a1 bit_offsetmap -> 'a1 option

val bo_is_same_value : 'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 -> bool

val tr_offset_is_single : tr_offset -> bool

val bo_add_binding_ival :
  'a1 lat_ops -> Zarith_shim.z -> bool -> base_validity -> ival_in_ext ->
  size_or_top -> 'a1 -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap or_bottom

val lmb_top_bot_is_bottom : 'a1 lmap_state -> bool

val lmb_top_bot_is_empty : ('a1 -> bool) -> 'a1 lmap_state -> bool

val lmb_top_bot_join :
  ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state

val lmb_top_bot_is_included :
  ('a1 -> 'a1 -> bool) -> 'a1 lmap_state -> 'a1 lmap_state -> bool

val lmb_top_bot_add_base : ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val lmb_top_bot_remove_base : ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val lmb_top_bot_filter_base : ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val lmb_top_bot_map : ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val lmb_join_base_step :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option -> 'a1
  bit_offsetmap option -> 'a1 bit_offsetmap option

val lmb_is_included_base_step :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option -> 'a1
  bit_offsetmap option -> bool

val lmb_add_binding_base_step :
  'a1 lat_ops -> bool -> int_intervals -> 'a1 -> 'a1 bit_offsetmap option ->
  'a1 bit_offsetmap option

val lmb_find_base_step :
  'a1 lat_ops -> int_intervals -> 'a1 bit_offsetmap option -> 'a1 option ->
  'a1 option

val api_bs_union : base_set0 -> base_set0 -> base_set0

val api_bs_inter : base_set0 -> base_set0 -> base_set0

val api_bs_included : base_set0 -> base_set0 -> bool

val api_bs_intersects : base_set0 -> base_set0 -> bool

val api_z_bottom : zone

val api_z_top : zone

val api_z_is_bottom : zone -> bool

val api_z_is_top : zone -> bool

val api_z_inject : base_id0 -> int_intervals -> zone

val api_z_add : base_id0 -> int_intervals -> zone -> zone

val api_z_find : base_id0 -> zone -> int_intervals

val api_z_mem_base : base_id0 -> zone -> bool

val api_z_get_bases : zone -> base_set0

val api_z_of_bases : model_env -> base_id0 list -> zone

val api_z_is_included : zone -> zone -> bool

val api_z_join : zone -> zone -> zone

val api_z_narrow : zone -> zone -> zone

val api_z_diff : zone -> zone -> zone

val api_z_intersects : zone -> zone -> bool

val api_valid_itvs : model_env -> base_id0 -> int_intervals

val api_z_valid_intersects : model_env -> zone -> zone -> bool

val api_z_filter_base : (base_id0 -> bool) -> zone -> zone

val api_z_link : zone -> zone -> zone

val api_ab_bottom : addr_bits

val api_ab_top : addr_bits

val api_ab_inject : base_id0 -> ival_in -> addr_bits

val api_ab_add : base_id0 -> ival_in -> addr_bits -> addr_bits

val api_ab_filter_base : (base_id0 -> bool) -> addr_bits -> addr_bits

val api_ab_cardinal_zero_or_one : model_env -> addr_bits -> bool

val api_ab_map_ival : (ival_in -> ival_in) -> addr_bits -> addr_bits

val api_ab_of_bytes : addr_bytes -> addr_bits

val api_ab_to_bytes : addr_bits -> addr_bytes

val api_ab_to_bytes_under : addr_bits -> addr_bytes

val api_ab_intersects : addr_bits -> addr_bits -> bool

val api_offset_for_validity :
  bool -> access_kind -> Zarith_shim.z -> base_validity -> ival_in

val api_valid_offset :
  model_env -> bool -> access_kind -> Zarith_shim.z -> base_id0 -> ival_in

val api_offset_is_in_validity :
  access_kind -> Zarith_shim.z -> base_validity -> ival_in -> bool

val api_is_valid_offset :
  model_env -> access_kind -> Zarith_shim.z -> base_id0 -> ival_in -> bool

val api_loc_bottom : location

val api_loc_top : location

val api_loc_make : addr_bits -> size_or_top -> location

val api_loc_addr_bytes : location -> addr_bytes

val api_loc_is_valid : model_env -> access_kind -> location -> bool

val api_loc_valid_part :
  model_env -> access_kind -> bool -> location -> location

val api_loc_cardinal_zero_or_one : model_env -> location -> bool

val api_loc_valid_cardinal_zero_or_one : model_env -> bool -> location -> bool

val api_loc_filter_base : (base_id0 -> bool) -> location -> location

val api_loc_overlaps : bool -> location -> location -> bool

val api_loc_enumerate_bits : location -> zone

val api_loc_enumerate_bits_under : model_env -> location -> zone

val api_loc_enumerate_valid_bits :
  model_env -> access_kind -> location -> zone

val api_loc_enumerate_valid_bits_under :
  model_env -> access_kind -> location -> zone

val api_bo_create : Zarith_shim.z -> 'a1 -> 'a1 bit_offsetmap

val api_bo_get : Zarith_shim.z -> 'a1 bit_offsetmap -> 'a1 option

val api_bo_map : ('a1 -> 'a1) -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap

val api_bo_add :
  'a1 lat_ops -> bool -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1
  bit_offsetmap -> 'a1 bit_offsetmap

val api_bo_find_itv :
  'a1 lat_ops -> Zarith_shim.z -> Zarith_shim.z -> 'a1 bit_offsetmap -> 'a1
  option

val api_bo_join_all : 'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 option

val api_bo_find_iset :
  'a1 lat_ops -> int_intervals -> 'a1 bit_offsetmap -> 'a1 option

val api_bo_add_iset :
  'a1 lat_ops -> bool -> int_intervals -> 'a1 -> 'a1 bit_offsetmap -> 'a1
  bit_offsetmap

val api_bo_join :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap

val api_bo_is_included :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> bool

val api_bo_is_default : 'a1 lat_ops -> 'a1 bit_offsetmap -> bool

val api_bo_canon :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option

val api_lmb_bottom : 'a1 lmap_bitwise

val api_lmb_top : 'a1 lmap_bitwise

val api_lmb_empty : 'a1 lmap_bitwise

val api_lmb_is_bottom : 'a1 lmap_bitwise -> bool

val api_lmb_is_empty : 'a1 lmap_bitwise -> bool

val api_lmb_default_bo :
  'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap option

val api_lmb_find_bo :
  'a1 lat_ops -> model_env -> base_id0 -> (base_id0 * 'a1 bit_offsetmap) list
  -> 'a1 bit_offsetmap option

val api_lmb_get :
  'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list -> base_id0
  -> Zarith_shim.z -> 'a1 option

val api_zone_memb : zone -> base_id0 -> Zarith_shim.z -> bool

val api_lmb_add_binding :
  'a1 lat_ops -> model_env -> bool -> 'a1 lmap_bitwise -> zone -> 'a1 -> 'a1
  lmap_bitwise

val api_lmb_find :
  'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> zone -> 'a1 option

val api_lmb_join :
  'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise -> 'a1
  lmap_bitwise

val api_lmb_is_included :
  'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise -> bool

val api_lmb_add_base :
  base_id0 -> 'a1 bit_offsetmap -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise

val api_lmb_remove_base : base_id0 -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise

val api_lmb_filter_base :
  (base_id0 -> bool) -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise

val api_lmb_map : ('a1 -> 'a1) -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise

val api_loc_memb : location -> base_id0 -> Zarith_shim.z -> bool

val api_loc_zone : location -> zone

val api_loc_is_single : location -> bool

val api_lmb_loc_exact : model_env -> location -> bool

val api_lmb_add_binding_loc :
  'a1 lat_ops -> model_env -> bool -> 'a1 lmap_bitwise -> location -> 'a1 ->
  'a1 lmap_bitwise

val api_bool_lat_ops : bool -> bool lat_ops

val api_model_plevel : Zarith_shim.z

val api_vou_make_initialized : v_or_uninit -> v_or_uninit

val api_m_bottom : model

val api_m_top : model

val api_m_empty : model

val api_m_is_reachable : model -> bool

val api_m_is_top : model -> bool

val api_m_is_empty : model -> bool

val api_m_find_base : base_id0 -> model -> base_lookup

val api_m_find_base_or_default : model_env -> base_id0 -> model -> base_lookup

val api_m_join : model_env -> model -> model -> model

val api_m_widen : model_env -> model -> model -> model

val api_m_is_included : model_env -> model -> model -> bool

val api_m_narrow : model_env -> bool -> model -> model -> model

val api_m_merge : model -> model -> model

val api_m_add_base : base_id0 -> offsetmap -> model -> model

val api_m_add_base_value :
  base_id0 -> Zarith_shim.z -> v_or_uninit -> Zarith_shim.z -> model -> model

val api_m_remove_base : base_id0 -> model -> model

val api_m_filter_base : (base_id0 -> bool) -> model -> model

val api_m_remove_variables : base_id0 list -> model -> model

val api_m_replace_base : model_env -> base_id0 -> base_id0 -> model -> model

val api_m_find_indeterminate :
  model_env -> bool -> bool -> model -> location -> v_or_uninit

val api_m_find : model_env -> bool -> bool -> model -> location -> v_or_uninit

val api_m_add_indeterminate_binding :
  model_env -> bool -> bool -> model -> location -> v_or_uninit -> model

val api_m_add_binding :
  model_env -> bool -> bool -> model -> location -> v_or_uninit -> model

val api_m_reduce_indeterminate_binding :
  model_env -> bool -> model -> location -> v_or_uninit -> model

val api_m_reduce_previous_binding :
  model_env -> bool -> model -> location -> v_or_uninit -> model

val api_m_copy_offsetmap :
  model_env -> bool -> model -> addr_bits -> Zarith_shim.z -> offsetmap
  or_bottom

val api_m_paste_offsetmap :
  model_env -> bool -> bool -> model -> offsetmap -> addr_bits ->
  Zarith_shim.z -> model

val api_addr_to_ext : addr_bits -> addr_bits_ext

val api_loc_to_ext : location -> location_ext

val api_loc_is_valid_ext : model_env -> access_kind -> location_ext -> bool

val api_loc_valid_part_ext :
  model_env -> access_kind -> bool -> location_ext -> location_ext

val api_loc_cardinal_zero_or_one_ext : model_env -> location_ext -> bool

val api_loc_valid_cardinal_zero_or_one_ext :
  model_env -> bool -> location_ext -> bool

val api_loc_filter_base_ext :
  (base_id0 -> bool) -> location_ext -> location_ext

val api_loc_overlaps_ext : bool -> location_ext -> location_ext -> bool

val api_loc_enumerate_bits_ext : Zarith_shim.z -> location_ext -> zone

val api_loc_enumerate_bits_under_ext :
  Zarith_shim.z -> model_env -> location_ext -> zone

val api_loc_enumerate_valid_bits_ext :
  Zarith_shim.z -> model_env -> access_kind -> location_ext -> zone

val api_loc_enumerate_valid_bits_under_ext :
  Zarith_shim.z -> model_env -> access_kind -> location_ext -> zone

val api_lm_is_top : 'a1 lmap_state -> bool

val api_lm_is_bottom : 'a1 lmap_state -> bool

val api_lm_is_reachable : 'a1 lmap_state -> bool

val api_lm_is_empty_map : ('a1 -> bool) -> 'a1 lmap_state -> bool

val api_lm_join_top_bot :
  ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1
  lmap_state -> 'a1 lmap_state

val api_lm_is_included_top_bot :
  ('a1 -> 'a1 -> bool) -> 'a1 lmap_state -> 'a1 lmap_state -> bool

val api_lm_narrow_top_bot :
  ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 -> 'a1 option) -> 'a1 lmap_state -> 'a1
  lmap_state -> 'a1 lmap_state

val api_lm_widen_top_bot :
  ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state

val api_lm_merge_top_bot :
  ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state

val api_lm_find_base_or_default :
  ('a1 -> 'a2 option) -> 'a2 or_bottom -> 'a1 lmap_state -> 'a2 lm_lookup

val api_lm_decide_join_base :
  'a1 default_contents -> ('a2 -> 'a2 -> 'a2) -> ('a2 -> 'a1 -> bool) -> ('a2
  -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 option

val api_lm_decide_is_included_base :
  'a1 default_contents -> ('a2 -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2
  option -> bool

val api_lm_decide_narrow_base :
  'a1 default_contents -> ('a2 -> 'a2 -> 'a2 option) -> ('a2 -> 'a2 -> bool)
  -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 lm_narrow_decision

val api_lm_decide_widen_base :
  'a1 default_contents -> ('a2 -> 'a2 -> 'a2) -> ('a2 -> 'a1 -> bool) -> ('a2
  -> 'a2 -> bool) -> 'a2 -> 'a2 option -> 'a2 option -> 'a2 option

val api_lm_add_base_step :
  'a1 default_contents -> ('a2 -> 'a1 -> bool) -> ('a2 -> 'a2 -> bool) -> 'a2
  -> 'a2 -> 'a2 lm_update_action

val api_lm_remove_base_step : ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val api_lm_filter_base_step : ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val api_lm_find_step :
  ('a1 -> 'a1 -> 'a1) -> ('a2 -> 'a1 or_bottom) -> 'a2 or_bottom -> 'a1
  or_bottom -> 'a1 or_bottom

val api_lm_copy_offsetmap_step :
  ('a1 -> 'a1 -> 'a1) -> ('a1 -> 'a1 or_bottom) -> 'a1 or_bottom -> 'a1
  or_bottom -> 'a1 or_bottom

val api_lm_add_binding_step :
  bool -> bool -> ('a1 -> 'a1 -> bool) -> (bool -> 'a1 -> 'a1 or_bottom) ->
  'a1 or_bottom -> bool -> bool * 'a1 lm_update_action

val api_lm_paste_offsetmap_step :
  bool -> bool -> Zarith_shim.z -> ('a1 -> 'a1 -> bool) -> (bool -> 'a1 -> 'a1
  or_bottom) -> 'a1 or_bottom -> bool -> bool * 'a1 lm_update_action

val api_lm_finalize_binding : bool -> 'a1 -> 'a1 lmap_state

val api_bo_add_binding_ival :
  'a1 lat_ops -> Zarith_shim.z -> bool -> base_validity -> ival_in_ext ->
  size_or_top -> 'a1 -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap or_bottom

val api_bo_is_single_interval : 'a1 bit_offsetmap -> bool

val api_bo_single_interval_value : 'a1 bit_offsetmap -> 'a1 option

val api_bo_is_same_value : 'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 -> bool

val api_lmb_join_base_step :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option -> 'a1
  bit_offsetmap option -> 'a1 bit_offsetmap option

val api_lmb_is_included_base_step :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option -> 'a1
  bit_offsetmap option -> bool

val api_lmb_add_binding_base_step :
  'a1 lat_ops -> bool -> int_intervals -> 'a1 -> 'a1 bit_offsetmap option ->
  'a1 bit_offsetmap option

val api_lmb_find_base_step :
  'a1 lat_ops -> int_intervals -> 'a1 bit_offsetmap option -> 'a1 option ->
  'a1 option

val api_lmb_top_bot_is_bottom : 'a1 lmap_state -> bool

val api_lmb_top_bot_is_empty : ('a1 -> bool) -> 'a1 lmap_state -> bool

val api_lmb_top_bot_join :
  ('a1 -> 'a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state -> 'a1 lmap_state

val api_lmb_top_bot_is_included :
  ('a1 -> 'a1 -> bool) -> 'a1 lmap_state -> 'a1 lmap_state -> bool

val api_lmb_top_bot_add_base :
  ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val api_lmb_top_bot_remove_base :
  ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val api_lmb_top_bot_filter_base :
  ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val api_lmb_top_bot_map : ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val api_exported_ops : Zarith_shim.z
