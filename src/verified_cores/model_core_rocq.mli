
val implb : bool -> bool -> bool

val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



module Pos :
 sig
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

  val to_nat : Zarith_shim.z -> int

  val of_succ_nat : int -> Zarith_shim.z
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

  val of_nat : int -> Zarith_shim.z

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

val ival_in_singleton : Zarith_shim.z -> ival_in

val ival_in_project_singleton : ival_in -> Zarith_shim.z option

val round_up_mod :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_down_mod :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

val itv_is_bottom : int_intervals -> bool

val insert_itv :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val inject_list_aux :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_of_list : (Zarith_shim.z * Zarith_shim.z) list -> int_intervals

val itv_inject_list : (Zarith_shim.z * Zarith_shim.z) list -> int_intervals

val itv_list_union :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val intersect_one :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_list_inter :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_narrow : int_intervals -> int_intervals -> int_intervals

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

type v_scalar =
| VBot
| VZero
| VInt of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z
| VTop

type v_or_uninit = { vou_flags : v_flags; vou_val : v_scalar }

val vou_bottom : v_or_uninit

val vou_uninitialized : v_or_uninit

val vou_is_isotropic : v_or_uninit -> bool

val vou_topify : v_or_uninit -> v_or_uninit

type slice = { sl_lo : Zarith_shim.z; sl_hi : Zarith_shim.z;
               sl_rem : Zarith_shim.z; sl_modu : Zarith_shim.z;
               sl_val : v_or_uninit }

type offsetmap = slice list

val om_create_isotropic : Zarith_shim.z -> v_or_uninit -> offsetmap

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom0 =
| Bottom0
| Value0 of 'a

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

val make_or_bottom :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> itv or_bottom0

val mem : Zarith_shim.z -> itv -> bool

val rem_is_included :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val is_included : itv -> itv -> bool

type flt = binary_float

val flt_zero : Zarith_shim.z -> Zarith_shim.z -> bool -> flt

val flt_pos_zero : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_is_nan : Zarith_shim.z -> Zarith_shim.z -> flt -> bool

val flt_total_compare : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> int

val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_eqb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

type fval =
| FNaN
| FItv of flt * flt * bool

type 'a or_bottom1 =
| Bottom1
| Value1 of 'a

val singleton : Zarith_shim.z -> Zarith_shim.z -> flt -> fval

val contains_pos_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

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

val bi_is_weak : base_info -> bool

val bi_is_null : base_info -> bool

val default_value : base_kind -> v_or_uninit

val default_offsetmap : base_info -> offsetmap or_bottom

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

type addr_bits =
| ABTop of base_set0 * origin0
| ABMap of (base_id0 * ival_in) list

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

val is_singleton : Zarith_shim.z -> int_set

val is_mem : Zarith_shim.z -> int_set -> bool

val is_subset_aux : int_set -> int_set -> bool

val is_subset : int_set -> int_set -> bool

val is_union : int_set -> int_set -> int_set

val is_inter : int_set -> int_set -> int_set

val is_filter : (Zarith_shim.z -> bool) -> int_set -> int_set

val is_last : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val gcd_diffs :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val is_to_itv : int_set -> itv

val gen_arith : int -> Zarith_shim.z -> Zarith_shim.z -> int_set

val is_of_itv_opt : Zarith_shim.z -> itv -> int_set option

val is_promote_or_set : Zarith_shim.z -> int_set -> ival

val is_included0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool

val join0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val narrow0 :
  Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom1

val iv_of_itv : Zarith_shim.z -> itv -> ival

val iv_of_itv_or_bottom : Zarith_shim.z -> itv or_bottom0 -> ival

val iv_bottom : ival

val iv_top : ival

val iv_inject_singleton : Zarith_shim.z -> Zarith_shim.z -> ival

val iv_is_bottom : ival -> bool

val iv_is_zero : ival -> bool

val iv_is_top : ival -> bool

val fval_is_pos_zero_only : Zarith_shim.z -> Zarith_shim.z -> fval -> bool

val iv_is_included : ival -> ival -> bool

val iv_narrow : Zarith_shim.z -> ival -> ival -> ival

val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool

val sorted_union :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_inter :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_subset_b : Zarith_shim.z list -> Zarith_shim.z list -> bool

val bs_mem_b : base_id -> base_set -> bool

val bs_subset_b : base_set -> base_set -> bool

val bs_union : base_set -> base_set -> base_set

val bs_inter : base_set -> base_set -> base_set

val bs_filter : (base_id -> bool) -> base_set -> base_set

val cv_map_filter :
  (base_id -> bool) -> (base_id * ival) list -> (base_id * ival) list

val cv_map_bases_list : (base_id * ival) list -> base_id list

val cv_map_bases : (base_id * ival) list -> base_set

val ival_is_bottom_b : ival -> bool

val cv_bottom : cval

val cv_top : cval

val cv_singleton_zero : cval

val cv_filter_base : (base_id -> bool) -> cval -> cval

val cv_remove_escaping_locals : (base_id -> bool) -> cval -> cval

val cv_map_merge_opt :
  (ival -> ival -> ival option) -> (base_id * ival) list -> (base_id * ival)
  list -> (base_id * ival) list option

type cval_or_uninit = { cvou_flags : v_flags; cvou_val : cval }

val cvou_bottom : cval_or_uninit

val cvou_uninitialized : cval_or_uninit

val cvou_zero : cval_or_uninit

val cvou_top : cval_or_uninit

val flags_is_included : v_flags -> v_flags -> bool

val flags_join : v_flags -> v_flags -> v_flags

val flags_narrow : v_flags -> v_flags -> v_flags

val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list

val ls_filter :
  (Zarith_shim.z -> bool) -> Zarith_shim.z list -> Zarith_shim.z list

val bs_intersects : base_set0 -> base_set0 -> bool

val itv_nonbot : int_intervals -> int_intervals option

val z_bottom : zone

val z_top : zone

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

val ii_mult8 : ival_in

val zfm :
  (Zarith_shim.z -> 'a1 -> int_intervals) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * int_intervals) list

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

val bounds_ok :
  access_kind -> Zarith_shim.z -> ival_in -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val gap_ok :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z -> bool

val same_single :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option ->
  Zarith_shim.z option -> bool

val diff_may_be_small : ival_in -> ival_in -> Zarith_shim.z -> bool -> bool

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

val bo_add_list :
  'a1 lat_ops -> bool -> (Zarith_shim.z * Zarith_shim.z) list -> 'a1 -> 'a1
  bit_offsetmap -> 'a1 bit_offsetmap

val bo_add_iset :
  'a1 lat_ops -> bool -> int_intervals -> 'a1 -> 'a1 bit_offsetmap -> 'a1
  bit_offsetmap

val bo_add_iset_valid :
  'a1 lat_ops -> bool -> base_validity -> int_intervals -> 'a1 -> 'a1
  bit_offsetmap -> 'a1 bit_offsetmap or_bottom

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

val bo_canon : 'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option

val loc_is_single : location -> bool

val lmb_loc_exact : model_env -> location -> bool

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

val api_offset_for_validity :
  bool -> access_kind -> Zarith_shim.z -> base_validity -> ival_in

val api_bo_create : Zarith_shim.z -> 'a1 -> 'a1 bit_offsetmap

val api_bo_map : ('a1 -> 'a1) -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap

val api_bo_add_iset :
  'a1 lat_ops -> bool -> base_validity -> int_intervals -> 'a1 -> 'a1
  bit_offsetmap -> 'a1 bit_offsetmap or_bottom

val api_bo_join :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap

val api_lmb_loc_exact : model_env -> location -> bool

val api_loc_is_valid_ext : model_env -> access_kind -> location_ext -> bool

val api_loc_valid_part_ext :
  model_env -> access_kind -> bool -> location_ext -> location_ext

val api_loc_cardinal_zero_or_one_ext : model_env -> location_ext -> bool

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

val api_lm_is_reachable : 'a1 lmap_state -> bool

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

val api_lmb_top_bot_remove_base :
  ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val api_lmb_top_bot_filter_base :
  ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val api_lmb_top_bot_map : ('a1 -> 'a1) -> 'a1 lmap_state -> 'a1 lmap_state

val iv_is_top0 : ival -> bool

val ival_narrow_full : Zarith_shim.z -> ival -> ival -> ival

val cv_has_escaping_base : (base_id -> bool) -> cval -> bool

val pmv_unspecify_escaping_locals :
  (base_id -> bool) -> cval_or_uninit -> cval_or_uninit

val itv_norm_rm : itv -> Zarith_shim.z * Zarith_shim.z

val itv_is_included_v2 : itv -> itv -> bool

val itv_join_v2 : itv -> itv -> itv

val iv_is_included_v2 : ival -> ival -> bool

val iv_join_v2 : Zarith_shim.z -> ival -> ival -> ival

val cv_map_is_included_v2 :
  (base_id * ival) list -> (base_id * ival) list -> bool

val cv_map_narrow_v2 :
  Zarith_shim.z -> (base_id * ival) list -> (base_id * ival) list ->
  (base_id * ival) list

val cv_is_included_v2 : cval -> cval -> bool

val cv_join_v2 : Zarith_shim.z -> cval -> cval -> cval

val cv_narrow_v2 : Zarith_shim.z -> cval -> cval -> cval

val pmv_is_included_v2 : cval_or_uninit -> cval_or_uninit -> bool

val pmv_join_v2 :
  Zarith_shim.z -> cval_or_uninit -> cval_or_uninit -> cval_or_uninit

val pmv_narrow_v2 :
  Zarith_shim.z -> cval_or_uninit -> cval_or_uninit -> cval_or_uninit

val pmv_cvou_bottom : cval_or_uninit

val pmv_cvou_uninitialized : cval_or_uninit

val pmv_cvou_zero : cval_or_uninit

val pmv_cvou_top : cval_or_uninit
