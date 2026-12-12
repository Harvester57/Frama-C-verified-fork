
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Pos :
 sig
  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

  val to_nat : Zarith_shim.z -> int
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
  val to_nat : Zarith_shim.z -> int

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val odd : Zarith_shim.z -> bool

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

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

val pt_mem : Zarith_shim.z -> 'a1 ptree -> bool

val pt_empty : 'a1 ptree

val pt_is_empty : 'a1 ptree -> bool

val pt_singleton_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 -> 'a1 ptree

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

val pt_filter_hc :
  ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z -> 'a1 -> bool) -> 'a1 ptree ->
  'a1 ptree

val pt_mapi_hc :
  ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2) -> 'a1 ptree ->
  'a2 ptree

val pt_mapi : (Zarith_shim.z -> 'a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree

val pt_map_hc :
  ('a2 ptree -> 'a2 ptree) -> ('a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree

val pt_map : ('a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree

val pt_to_list_acc :
  'a1 ptree -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

val pt_to_list : 'a1 ptree -> (Zarith_shim.z * 'a1) list

val pt_generic_merge_hc :
  ('a3 ptree -> 'a3 ptree) -> ('a1 ptree -> 'a2 ptree -> 'a3 ptree option) ->
  ('a1 ptree -> 'a3 ptree) -> ('a2 ptree -> 'a3 ptree) -> (Zarith_shim.z ->
  'a1 -> 'a2 -> 'a3 option) -> 'a1 ptree -> 'a2 ptree -> 'a3 ptree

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

type pset = unit ptree

val ps_empty : pset

val ps_is_empty : pset -> bool

val ps_mem : Zarith_shim.z -> pset -> bool

val ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset

val ps_add : Zarith_shim.z -> pset -> pset

val ps_union_hc :
  (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset

val ps_union : (pset -> pset -> bool) -> pset -> pset -> pset

val ps_inter_hc :
  (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset

val ps_inter : (pset -> pset -> bool) -> pset -> pset -> pset

val ps_subset : (pset -> pset -> bool) -> pset -> pset -> bool

val ps_filter_hc : (pset -> pset) -> (Zarith_shim.z -> bool) -> pset -> pset

val ps_filter : (Zarith_shim.z -> bool) -> pset -> pset

val ps_elements : pset -> Zarith_shim.z list

val ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset

val ps_of_list : Zarith_shim.z list -> pset

type 'a or_bottom =
| Bottom
| Value of 'a

type ival_in =
| IBot
| IRange of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z

val ival_in_project_singleton : ival_in -> Zarith_shim.z option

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

type base_validity =
| VInvalid
| VEmpty
| VKnown of Zarith_shim.z * Zarith_shim.z
| VUnknown of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| VVariable of bool * Zarith_shim.z * Zarith_shim.z

val is_weak_validity : base_validity -> bool

val size_from_validity : base_validity -> Zarith_shim.z or_bottom

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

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

val z_add : base_id0 -> int_intervals -> zone -> zone

val base_bits : model_env -> base_id0 -> int_intervals option

val zob : model_env -> base_id0 list -> (base_id0 * int_intervals) list

val z_of_bases : model_env -> base_id0 list -> zone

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

val bo_canon : 'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option

val lmb_bottom : 'a1 lmap_bitwise

val lmb_top : 'a1 lmap_bitwise

val lmb_empty : 'a1 lmap_bitwise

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

val lmb_remove_base : base_id0 -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise

val lmb_filter_base :
  (base_id0 -> bool) -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise

val loc_itvs : size_or_top -> ival_in -> int_intervals

val loc_zone : location -> zone

val loc_is_single : location -> bool

val lmb_loc_exact : model_env -> location -> bool

val lmb_add_binding_loc :
  'a1 lat_ops -> model_env -> bool -> 'a1 lmap_bitwise -> location -> 'a1 ->
  'a1 lmap_bitwise

val itv_list_eqb :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_eqb : int_intervals -> int_intervals -> bool

val ls_of_list : Zarith_shim.z list -> Zarith_shim.z list

val bs_of_ptree : 'a1 ptree -> base_set0

type tzone =
| TZTop of base_set0 * origin0
| TZMap of int_intervals ptree

val itv_memb : Zarith_shim.z -> int_intervals -> bool

val tzone_memb : tzone -> base_id0 -> Zarith_shim.z -> bool

val tzone_to_zone : tzone -> zone

val zone_to_tzone_hc :
  (int_intervals ptree -> int_intervals ptree) -> zone -> tzone

val zone_to_tzone : zone -> tzone

val tz_bottom : tzone

val tz_top : tzone

val tz_is_bottom : tzone -> bool

val tz_inject_hc :
  (int_intervals ptree -> int_intervals ptree) -> base_id0 -> int_intervals ->
  tzone

val tz_inject : base_id0 -> int_intervals -> tzone

val tz_add_hc :
  (int_intervals ptree -> int_intervals ptree) -> base_id0 -> int_intervals ->
  tzone -> tzone

val tz_add : base_id0 -> int_intervals -> tzone -> tzone

val tz_find : base_id0 -> tzone -> int_intervals

val itv_join_op : int_intervals -> int_intervals -> int_intervals

val itv_narrow_op : int_intervals -> int_intervals -> int_intervals option

val itv_diff_op : int_intervals -> int_intervals -> int_intervals option

val itv_intersects_op : int_intervals -> int_intervals -> bool

val tz_join_hc :
  (int_intervals ptree -> int_intervals ptree) -> (int_intervals ptree ->
  int_intervals ptree -> bool) -> (int_intervals -> int_intervals -> bool) ->
  tzone -> tzone -> tzone

val tz_join : tzone -> tzone -> tzone

val tz_narrow_hc :
  (int_intervals ptree -> int_intervals ptree) -> (int_intervals ptree ->
  int_intervals ptree -> bool) -> (int_intervals -> int_intervals -> bool) ->
  tzone -> tzone -> tzone

val tz_narrow : tzone -> tzone -> tzone

val tz_diff_hc :
  (int_intervals ptree -> int_intervals ptree) -> (int_intervals ptree ->
  int_intervals ptree -> bool) -> (int_intervals -> int_intervals -> bool) ->
  tzone -> tzone -> tzone

val tz_diff : tzone -> tzone -> tzone

val tz_is_included_hc :
  (int_intervals ptree -> int_intervals ptree -> bool) -> (int_intervals ->
  int_intervals -> bool) -> tzone -> tzone -> bool

val tz_is_included : tzone -> tzone -> bool

val tz_intersects_hc :
  (int_intervals ptree -> int_intervals ptree -> bool) -> (int_intervals ->
  int_intervals -> bool) -> tzone -> tzone -> bool

val tz_intersects : tzone -> tzone -> bool

val tz_filter_base_hc :
  (int_intervals ptree -> int_intervals ptree) -> (base_id0 -> bool) -> tzone
  -> tzone

val tz_filter_base : (base_id0 -> bool) -> tzone -> tzone

val tz_filter_pset_hc :
  (int_intervals ptree -> int_intervals ptree) -> pset -> tzone -> tzone

val tz_remove_pset_hc :
  (int_intervals ptree -> int_intervals ptree) -> pset -> tzone -> tzone

val tz_of_bases_hc :
  (int_intervals ptree -> int_intervals ptree) -> model_env -> base_id0 list
  -> tzone

val tz_of_bases : model_env -> base_id0 list -> tzone

type taint_kind =
| Untainted
| Indirect
| Direct

val taint_rank : taint_kind -> Zarith_shim.z

val taint_leb : taint_kind -> taint_kind -> bool

val taint_eqb : taint_kind -> taint_kind -> bool

val taint_join : taint_kind -> taint_kind -> taint_kind

val taint_meet : taint_kind -> taint_kind -> taint_kind

val taint_lat_ops : taint_kind lat_ops

type taint_lmb = taint_kind lmap_bitwise

val tlmb_empty : taint_lmb

val tlmb_top : taint_lmb

val tlmb_bottom : taint_lmb

val tlmb_find : model_env -> taint_lmb -> tzone -> taint_kind

val tlmb_add_binding :
  model_env -> bool -> taint_lmb -> tzone -> taint_kind -> taint_lmb

val tlmb_add_binding_loc :
  model_env -> bool -> taint_lmb -> location -> taint_kind -> taint_lmb

val tlmb_join : model_env -> taint_lmb -> taint_lmb -> taint_lmb

val tlmb_is_included : model_env -> taint_lmb -> taint_lmb -> bool

val tlmb_remove_base : base_id0 -> taint_lmb -> taint_lmb

val tlmb_filter_base : (base_id0 -> bool) -> taint_lmb -> taint_lmb

type stmt_id = Zarith_shim.z

type taint_ns = Zarith_shim.z

val ns_private : taint_ns

type stmt_set = pset

val ss_empty : stmt_set

val ss_is_empty : stmt_set -> bool

val ss_mem : stmt_id -> stmt_set -> bool

val ss_elements : stmt_set -> stmt_id list

val ss_add_hc : (stmt_set -> stmt_set) -> stmt_id -> stmt_set -> stmt_set

val ss_add : stmt_id -> stmt_set -> stmt_set

val ss_union_hc :
  (stmt_set -> stmt_set) -> (stmt_set -> stmt_set -> bool) -> stmt_set ->
  stmt_set -> stmt_set

val ss_union : stmt_set -> stmt_set -> stmt_set

val ss_inter_hc :
  (stmt_set -> stmt_set) -> (stmt_set -> stmt_set -> bool) -> stmt_set ->
  stmt_set -> stmt_set

val ss_inter : stmt_set -> stmt_set -> stmt_set

val ss_filter_hc :
  (stmt_set -> stmt_set) -> (stmt_id -> bool) -> stmt_set -> stmt_set

val ss_filter : (stmt_id -> bool) -> stmt_set -> stmt_set

val ss_included_hc :
  (stmt_set -> stmt_set -> bool) -> stmt_set -> stmt_set -> bool

val ss_included : stmt_set -> stmt_set -> bool

type single_taint_state = { ts_data : tzone; ts_control : tzone;
                            ts_assumes : stmt_set; ts_tainted_call : 
                            bool }

val ts_is_in_tainted_scope : single_taint_state -> bool

val ts_bit_taint :
  single_taint_state -> base_id0 -> Zarith_shim.z -> taint_kind

type multi_taint_state =
| MTTop
| MTMap of single_taint_state ptree

type 'a or_top =
| OTTop
| OTValue of 'a

type taint_names_by_kind = { direct_taint_names : taint_ns list;
                             indirect_taint_names : taint_ns list }

type taint_hc_hooks = { thc_intern_tz : (int_intervals ptree -> int_intervals
                                        ptree);
                        thc_fast_eq_tz : (int_intervals ptree -> int_intervals
                                         ptree -> bool);
                        thc_val_eq_itv : (int_intervals -> int_intervals ->
                                         bool);
                        thc_intern_ss : (stmt_set -> stmt_set);
                        thc_fast_eq_ss : (stmt_set -> stmt_set -> bool);
                        thc_intern_mt : (single_taint_state ptree ->
                                        single_taint_state ptree);
                        thc_fast_eq_mt : (single_taint_state ptree ->
                                         single_taint_state ptree -> bool);
                        thc_val_eq_ts : (single_taint_state ->
                                        single_taint_state -> bool) }

val ts_empty : single_taint_state

val mt_find_or_empty :
  taint_ns -> single_taint_state ptree -> single_taint_state

val ts_to_lmb : model_env -> single_taint_state -> taint_lmb

val ts_top : single_taint_state

val ts_join_hc :
  taint_hc_hooks -> single_taint_state -> single_taint_state ->
  single_taint_state

val ts_join : single_taint_state -> single_taint_state -> single_taint_state

val ts_widen : single_taint_state -> single_taint_state -> single_taint_state

val ts_narrow_hc :
  taint_hc_hooks -> single_taint_state -> single_taint_state ->
  single_taint_state

val ts_narrow : single_taint_state -> single_taint_state -> single_taint_state

val ts_is_included_hc :
  taint_hc_hooks -> single_taint_state -> single_taint_state -> bool

val ts_is_included : single_taint_state -> single_taint_state -> bool

val ts_intersects_hc : taint_hc_hooks -> single_taint_state -> tzone -> bool

val ts_intersects : single_taint_state -> tzone -> bool

val ts_is_empty : single_taint_state -> bool

val ts_update_zone_hc :
  taint_hc_hooks -> bool -> bool -> tzone -> tzone -> tzone

val ts_update_zone : bool -> bool -> tzone -> tzone -> tzone

val ts_write_hc :
  taint_hc_hooks -> bool -> bool -> bool -> tzone -> single_taint_state ->
  single_taint_state

val ts_write :
  bool -> bool -> bool -> tzone -> single_taint_state -> single_taint_state

val base_in_list : base_id0 list -> base_id0 -> bool

val ts_remove_bases_hc :
  taint_hc_hooks -> base_id0 list -> single_taint_state -> single_taint_state

val ts_remove_bases :
  base_id0 list -> single_taint_state -> single_taint_state

val ts_filter_memexec_hc :
  taint_hc_hooks -> base_id0 list -> single_taint_state -> single_taint_state

val ts_filter_memexec :
  base_id0 list -> single_taint_state -> single_taint_state

val ts_reuse_memexec_hc :
  taint_hc_hooks -> base_id0 list -> single_taint_state -> single_taint_state
  -> single_taint_state

val ts_reuse_memexec :
  base_id0 list -> single_taint_state -> single_taint_state ->
  single_taint_state

val mt_empty : multi_taint_state

val mt_top : multi_taint_state

val mt_join_map_hc :
  taint_hc_hooks -> single_taint_state ptree -> single_taint_state ptree ->
  single_taint_state ptree

val mt_join_map :
  single_taint_state ptree -> single_taint_state ptree -> single_taint_state
  ptree

val mt_join_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val mt_join : multi_taint_state -> multi_taint_state -> multi_taint_state

val mt_widen_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val mt_widen : multi_taint_state -> multi_taint_state -> multi_taint_state

val mt_narrow_map_hc :
  taint_hc_hooks -> single_taint_state ptree -> single_taint_state ptree ->
  single_taint_state ptree

val mt_narrow_map :
  single_taint_state ptree -> single_taint_state ptree -> single_taint_state
  ptree

val mt_narrow_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val mt_narrow : multi_taint_state -> multi_taint_state -> multi_taint_state

val mt_is_included_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state -> bool

val mt_is_included : multi_taint_state -> multi_taint_state -> bool

val mt_fold_single :
  taint_ns list -> single_taint_state ptree -> single_taint_state

val mt_is_tainted_hc :
  taint_hc_hooks -> taint_ns list -> multi_taint_state -> tzone -> taint_kind

val mt_is_tainted : taint_ns list -> multi_taint_state -> tzone -> taint_kind

val mt_names_by_kind_aux :
  tzone -> (taint_ns * single_taint_state) list -> taint_ns list * taint_ns
  list

val mt_taint_names_by_kind :
  multi_taint_state -> tzone -> taint_names_by_kind or_top

val mt_relate : base_id0 list -> multi_taint_state -> base_set0

val mt_remove_bases_hc :
  taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state

val mt_remove_bases : base_id0 list -> multi_taint_state -> multi_taint_state

val mt_filter_hc :
  taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state

val mt_filter : base_id0 list -> multi_taint_state -> multi_taint_state

val mt_reuse_hc :
  taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val mt_reuse :
  base_id0 list -> multi_taint_state -> multi_taint_state -> multi_taint_state

type deps = { deps_data : tzone; deps_indirect : tzone }

type eval_taint = { et_data : bool; et_ctrl : bool }

val ts_eval_deps : single_taint_state -> deps -> eval_taint

val et_kind : eval_taint -> taint_kind

val ts_filter_assumes :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> single_taint_state ->
  single_taint_state

val ts_assume :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone -> single_taint_state ->
  single_taint_state

type lval_info = { lv_data : tzone; lv_indirect : tzone;
                   lv_is_singleton : bool }

val ts_assign_aux :
  lval_info -> deps -> single_taint_state -> single_taint_state

val ts_assign :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
  single_taint_state -> single_taint_state

val ts_assign_loc :
  model_env -> (stmt_id -> stmt_id -> bool) -> stmt_id -> location -> tzone ->
  deps -> single_taint_state -> single_taint_state

val ts_start_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone -> (tzone * deps) list ->
  single_taint_state -> single_taint_state

val ts_finalize_call :
  single_taint_state -> single_taint_state -> single_taint_state

val z_rename_bases : (base_id0 * base_id0) list -> tzone -> tzone

val ts_rename_bases :
  (base_id0 * base_id0) list -> single_taint_state -> single_taint_state

val ts_bind_evaled_args :
  bool -> (tzone * eval_taint) list -> single_taint_state ->
  single_taint_state

val ts_start_recursive_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone -> (base_id0 * base_id0)
  list -> (tzone * deps) list -> single_taint_state -> single_taint_state

val ts_finalize_recursive_call :
  (base_id0 * base_id0) list -> base_id0 list -> single_taint_state ->
  single_taint_state -> single_taint_state

val mt_merge_opt_hc :
  ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option) ->
  (Zarith_shim.z -> 'a1 -> 'a1 option) -> (Zarith_shim.z -> 'a1 -> 'a1 option)
  -> 'a1 ptree -> 'a1 ptree -> 'a1 ptree

val mt_merge_opt :
  (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option) -> (Zarith_shim.z -> 'a1 -> 'a1
  option) -> (Zarith_shim.z -> 'a1 -> 'a1 option) -> 'a1 ptree -> 'a1 ptree ->
  'a1 ptree

val mt_start_recursive_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone -> (base_id0 * base_id0)
  list -> (tzone * deps) list -> multi_taint_state -> multi_taint_state

val mt_finalize_recursive_call :
  (base_id0 * base_id0) list -> base_id0 list -> multi_taint_state ->
  multi_taint_state -> multi_taint_state

val mt_assign :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
  multi_taint_state -> multi_taint_state

val mt_assume :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone -> multi_taint_state ->
  multi_taint_state

val mt_start_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone -> (tzone * deps) list ->
  multi_taint_state -> multi_taint_state

val mt_finalize_call :
  multi_taint_state -> multi_taint_state -> multi_taint_state

val mt_enter_scope :
  bool -> tzone list -> multi_taint_state -> multi_taint_state

val mt_leave_scope :
  bool -> base_id0 list -> multi_taint_state -> multi_taint_state

type acsl_taint_kind =
| ATBoth
| ATDirect
| ATIndirect

val ts_acsl_taint :
  acsl_taint_kind -> tzone -> single_taint_state -> single_taint_state

val ts_acsl_untaint :
  acsl_taint_kind -> tzone -> single_taint_state -> single_taint_state

val mt_acsl_taint :
  taint_ns list -> acsl_taint_kind -> tzone -> multi_taint_state ->
  multi_taint_state

val mt_acsl_untaint :
  taint_ns list -> acsl_taint_kind -> tzone -> multi_taint_state ->
  multi_taint_state

val ts_logic_assign :
  tzone list -> tzone -> tzone -> single_taint_state -> single_taint_state ->
  single_taint_state

val mt_logic_assign :
  tzone list -> tzone -> tzone -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val ts_auto_taint_buf :
  model_env -> base_id0 -> single_taint_state -> single_taint_state

val mt_auto_taint_buf :
  model_env -> taint_ns -> base_id0 list -> multi_taint_state ->
  multi_taint_state

val mt_leave_scope_upstream :
  base_id0 list -> multi_taint_state -> multi_taint_state

val ts_filter_upstream :
  base_id0 list -> single_taint_state -> single_taint_state

val ts_is_included_upstream : single_taint_state -> single_taint_state -> bool

val ts_start_call_upstream :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> (tzone * deps) list ->
  single_taint_state -> single_taint_state

val ts_logic_assign_upstream :
  tzone list -> tzone -> single_taint_state -> single_taint_state ->
  single_taint_state

val ts_auto_taint_buf_upstream :
  base_id0 -> single_taint_state -> single_taint_state

val ts_slevel_postdom_fixed :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> lval_info -> deps ->
  single_taint_state -> single_taint_state -> single_taint_state

val memexec_extend_bases : base_id0 list -> base_id0 list -> base_id0 list

val ss_scope_closes_at_list :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_id list -> bool

val ss_scope_closes_at :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_set -> bool

val ts_scope_closes_at :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> single_taint_state -> bool

val mt_scope_closes_at :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> multi_taint_state -> bool

val partitions_must_merge :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_id list list -> bool

val ts_merge_partitions : single_taint_state list -> single_taint_state

val ts_partition_merge_assign :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
  single_taint_state list -> single_taint_state

val ts_eval_deps_hc :
  taint_hc_hooks -> single_taint_state -> deps -> eval_taint

val ts_filter_assumes_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id ->
  single_taint_state -> single_taint_state

val ts_assume_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  single_taint_state -> single_taint_state

val ts_assign_aux_hc :
  taint_hc_hooks -> lval_info -> deps -> single_taint_state ->
  single_taint_state

val ts_assign_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info ->
  deps -> single_taint_state -> single_taint_state

val ts_start_call_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  (tzone * deps) list -> single_taint_state -> single_taint_state

val z_rename_bases_hc :
  taint_hc_hooks -> (base_id0 * base_id0) list -> tzone -> tzone

val ts_rename_bases_hc :
  taint_hc_hooks -> (base_id0 * base_id0) list -> single_taint_state ->
  single_taint_state

val ts_bind_evaled_args_hc :
  taint_hc_hooks -> bool -> (tzone * eval_taint) list -> single_taint_state ->
  single_taint_state

val ts_start_recursive_call_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  (base_id0 * base_id0) list -> (tzone * deps) list -> single_taint_state ->
  single_taint_state

val ts_finalize_recursive_call_hc :
  taint_hc_hooks -> (base_id0 * base_id0) list -> base_id0 list ->
  single_taint_state -> single_taint_state -> single_taint_state

val ts_acsl_taint_hc :
  taint_hc_hooks -> acsl_taint_kind -> tzone -> single_taint_state ->
  single_taint_state

val ts_acsl_untaint_hc :
  taint_hc_hooks -> acsl_taint_kind -> tzone -> single_taint_state ->
  single_taint_state

val ts_logic_assign_hc :
  taint_hc_hooks -> tzone list -> tzone -> tzone -> single_taint_state ->
  single_taint_state -> single_taint_state

val mt_assign_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info ->
  deps -> multi_taint_state -> multi_taint_state

val mt_assume_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  multi_taint_state -> multi_taint_state

val mt_start_call_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  (tzone * deps) list -> multi_taint_state -> multi_taint_state

val mt_finalize_call_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val mt_start_recursive_call_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  (base_id0 * base_id0) list -> (tzone * deps) list -> multi_taint_state ->
  multi_taint_state

val mt_finalize_recursive_call_hc :
  taint_hc_hooks -> (base_id0 * base_id0) list -> base_id0 list ->
  multi_taint_state -> multi_taint_state -> multi_taint_state

val mt_enter_scope_hc :
  taint_hc_hooks -> bool -> tzone list -> multi_taint_state ->
  multi_taint_state

val mt_leave_scope_hc :
  taint_hc_hooks -> bool -> base_id0 list -> multi_taint_state ->
  multi_taint_state

val mt_acsl_taint_hc :
  taint_hc_hooks -> taint_ns list -> acsl_taint_kind -> tzone ->
  multi_taint_state -> multi_taint_state

val mt_acsl_untaint_hc :
  taint_hc_hooks -> taint_ns list -> acsl_taint_kind -> tzone ->
  multi_taint_state -> multi_taint_state

val mt_logic_assign_hc :
  taint_hc_hooks -> tzone list -> tzone -> tzone -> multi_taint_state ->
  multi_taint_state -> multi_taint_state

val mt_auto_taint_buf_hc :
  taint_hc_hooks -> model_env -> taint_ns -> base_id0 list ->
  multi_taint_state -> multi_taint_state

val mt_all_assumes : multi_taint_state -> stmt_id list list

val mt_bindings :
  multi_taint_state -> (taint_ns * single_taint_state) list option

val mt_find_ns : taint_ns -> multi_taint_state -> single_taint_state

val mt_assign_interference_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  lval_info -> deps -> multi_taint_state -> bool * bool

val mt_assume_interference_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  multi_taint_state -> bool

type logic_dep_item =
| LDAddress
| LDDirect of tzone
| LDIndirect of tzone

val collect_logic_deps_hc :
  taint_hc_hooks -> logic_dep_item list -> tzone list -> tzone -> tzone
  list * tzone

val mt_logic_assign_deps_hc :
  taint_hc_hooks -> logic_dep_item list -> tzone option -> tzone ->
  multi_taint_state -> multi_taint_state -> multi_taint_state

type auto_target =
| AutoNone
| AutoTop
| AutoBases of base_id0 list

val join_auto_target : auto_target -> auto_target -> auto_target

val mt_apply_auto_taint_hc :
  taint_hc_hooks -> model_env -> taint_ns -> auto_target -> multi_taint_state
  -> multi_taint_state

type taint_truth =
| TTrue
| TFalse
| TUnknown

val inv_taint_truth : taint_truth -> taint_truth

type taint_pred =
| TPTrue
| TPFalse
| TPUnknown
| TPNot of taint_pred
| TPAnd of taint_pred * taint_pred
| TPOr of taint_pred * taint_pred
| TPLeaf of bool * taint_ns list * acsl_taint_kind * tzone * tzone

val eval_taint_leaf_hc :
  taint_hc_hooks -> multi_taint_state -> bool -> taint_ns list ->
  acsl_taint_kind -> tzone -> taint_truth

val eval_taint_pred_hc :
  taint_hc_hooks -> multi_taint_state -> taint_pred -> taint_truth

val reduce_taint_pred_hc :
  taint_hc_hooks -> bool -> taint_pred -> multi_taint_state ->
  multi_taint_state

val tzone_of_map_hc :
  (int_intervals ptree -> int_intervals ptree) -> (base_id0 * int_intervals)
  list -> tzone

val api_taint_leb : taint_kind -> taint_kind -> bool

val api_taint_eqb : taint_kind -> taint_kind -> bool

val api_taint_join : taint_kind -> taint_kind -> taint_kind

val api_taint_meet : taint_kind -> taint_kind -> taint_kind

val api_taint_lat_ops : taint_kind lat_ops

val api_tlmb_empty : taint_lmb

val api_tlmb_top : taint_lmb

val api_tlmb_bottom : taint_lmb

val api_tlmb_find : model_env -> taint_lmb -> tzone -> taint_kind

val api_tlmb_add_binding :
  model_env -> bool -> taint_lmb -> tzone -> taint_kind -> taint_lmb

val api_tlmb_add_binding_loc :
  model_env -> bool -> taint_lmb -> location -> taint_kind -> taint_lmb

val api_tlmb_join : model_env -> taint_lmb -> taint_lmb -> taint_lmb

val api_tlmb_is_included : model_env -> taint_lmb -> taint_lmb -> bool

val api_tlmb_remove_base : base_id0 -> taint_lmb -> taint_lmb

val api_tlmb_filter_base : (base_id0 -> bool) -> taint_lmb -> taint_lmb

val api_ts_to_lmb : model_env -> single_taint_state -> taint_lmb

val api_z_bottom : tzone

val api_z_top : tzone

val api_z_inject : base_id0 -> int_intervals -> tzone

val api_z_add : base_id0 -> int_intervals -> tzone -> tzone

val api_z_join : tzone -> tzone -> tzone

val api_z_diff : tzone -> tzone -> tzone

val api_z_narrow : tzone -> tzone -> tzone

val api_z_is_included : tzone -> tzone -> bool

val api_z_intersects : tzone -> tzone -> bool

val api_z_of_bases : model_env -> base_id0 list -> tzone

val api_zone_memb : tzone -> base_id0 -> Zarith_shim.z -> bool

val api_ss_empty : stmt_set

val api_ss_add : stmt_id -> stmt_set -> stmt_set

val api_ss_union : stmt_set -> stmt_set -> stmt_set

val api_ss_inter : stmt_set -> stmt_set -> stmt_set

val api_ss_included : stmt_set -> stmt_set -> bool

val api_ss_mem : stmt_id -> stmt_set -> bool

val api_ts_empty : single_taint_state

val api_ts_top : single_taint_state

val api_ts_join :
  single_taint_state -> single_taint_state -> single_taint_state

val api_ts_widen :
  single_taint_state -> single_taint_state -> single_taint_state

val api_ts_narrow :
  single_taint_state -> single_taint_state -> single_taint_state

val api_ts_is_included : single_taint_state -> single_taint_state -> bool

val api_ts_intersects : single_taint_state -> tzone -> bool

val api_ts_is_in_tainted_scope : single_taint_state -> bool

val api_ts_bit_taint :
  single_taint_state -> base_id0 -> Zarith_shim.z -> taint_kind

val api_ts_write :
  bool -> bool -> bool -> tzone -> single_taint_state -> single_taint_state

val api_ts_remove_bases :
  base_id0 list -> single_taint_state -> single_taint_state

val api_ts_filter_memexec :
  base_id0 list -> single_taint_state -> single_taint_state

val api_ts_reuse_memexec :
  base_id0 list -> single_taint_state -> single_taint_state ->
  single_taint_state

val api_mt_empty : multi_taint_state

val api_mt_top : multi_taint_state

val api_mt_join : multi_taint_state -> multi_taint_state -> multi_taint_state

val api_mt_widen : multi_taint_state -> multi_taint_state -> multi_taint_state

val api_mt_narrow :
  multi_taint_state -> multi_taint_state -> multi_taint_state

val api_mt_is_included : multi_taint_state -> multi_taint_state -> bool

val api_mt_is_tainted :
  taint_ns list -> multi_taint_state -> tzone -> taint_kind

val api_mt_taint_names_by_kind :
  multi_taint_state -> tzone -> taint_names_by_kind or_top

val api_mt_remove_bases :
  base_id0 list -> multi_taint_state -> multi_taint_state

val api_mt_relate : base_id0 list -> multi_taint_state -> base_set0

val api_mt_filter : base_id0 list -> multi_taint_state -> multi_taint_state

val api_mt_reuse :
  base_id0 list -> multi_taint_state -> multi_taint_state -> multi_taint_state

val api_ts_eval_deps : single_taint_state -> deps -> eval_taint

val api_et_kind : eval_taint -> taint_kind

val api_ts_filter_assumes :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> single_taint_state ->
  single_taint_state

val api_ts_assume :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone -> single_taint_state ->
  single_taint_state

val api_ts_assign_aux :
  lval_info -> deps -> single_taint_state -> single_taint_state

val api_ts_assign :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
  single_taint_state -> single_taint_state

val api_ts_assign_loc :
  model_env -> (stmt_id -> stmt_id -> bool) -> stmt_id -> location -> tzone ->
  deps -> single_taint_state -> single_taint_state

val api_ts_start_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone -> (tzone * deps) list ->
  single_taint_state -> single_taint_state

val api_ts_finalize_call :
  single_taint_state -> single_taint_state -> single_taint_state

val api_ts_rename_bases :
  (base_id0 * base_id0) list -> single_taint_state -> single_taint_state

val api_ts_start_recursive_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone -> (base_id0 * base_id0)
  list -> (tzone * deps) list -> single_taint_state -> single_taint_state

val api_ts_finalize_recursive_call :
  (base_id0 * base_id0) list -> base_id0 list -> single_taint_state ->
  single_taint_state -> single_taint_state

val api_mt_assign :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
  multi_taint_state -> multi_taint_state

val api_mt_assume :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone -> multi_taint_state ->
  multi_taint_state

val api_mt_start_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone -> (tzone * deps) list ->
  multi_taint_state -> multi_taint_state

val api_mt_finalize_call :
  multi_taint_state -> multi_taint_state -> multi_taint_state

val api_mt_start_recursive_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone -> (base_id0 * base_id0)
  list -> (tzone * deps) list -> multi_taint_state -> multi_taint_state

val api_mt_finalize_recursive_call :
  (base_id0 * base_id0) list -> base_id0 list -> multi_taint_state ->
  multi_taint_state -> multi_taint_state

val api_mt_enter_scope :
  bool -> tzone list -> multi_taint_state -> multi_taint_state

val api_mt_leave_scope :
  bool -> base_id0 list -> multi_taint_state -> multi_taint_state

val api_ts_acsl_taint :
  acsl_taint_kind -> tzone -> single_taint_state -> single_taint_state

val api_ts_acsl_untaint :
  acsl_taint_kind -> tzone -> single_taint_state -> single_taint_state

val api_mt_acsl_taint :
  taint_ns list -> acsl_taint_kind -> tzone -> multi_taint_state ->
  multi_taint_state

val api_mt_acsl_untaint :
  taint_ns list -> acsl_taint_kind -> tzone -> multi_taint_state ->
  multi_taint_state

val api_ts_logic_assign :
  tzone list -> tzone -> tzone -> single_taint_state -> single_taint_state ->
  single_taint_state

val api_mt_logic_assign :
  tzone list -> tzone -> tzone -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val api_ts_auto_taint_buf :
  model_env -> base_id0 -> single_taint_state -> single_taint_state

val api_mt_auto_taint_buf :
  model_env -> taint_ns -> base_id0 list -> multi_taint_state ->
  multi_taint_state

val api_mt_leave_scope_upstream :
  base_id0 list -> multi_taint_state -> multi_taint_state

val api_ts_filter_upstream :
  base_id0 list -> single_taint_state -> single_taint_state

val api_ts_is_included_upstream :
  single_taint_state -> single_taint_state -> bool

val api_ts_start_call_upstream :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> (tzone * deps) list ->
  single_taint_state -> single_taint_state

val api_ts_logic_assign_upstream :
  tzone list -> tzone -> single_taint_state -> single_taint_state ->
  single_taint_state

val api_ts_auto_taint_buf_upstream :
  base_id0 -> single_taint_state -> single_taint_state

val api_memexec_extend_bases : base_id0 list -> base_id0 list -> base_id0 list

val api_ss_scope_closes_at :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_set -> bool

val api_ts_scope_closes_at :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> single_taint_state -> bool

val api_mt_scope_closes_at :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> multi_taint_state -> bool

val api_partitions_must_merge :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_id list list -> bool

val api_ts_merge_partitions : single_taint_state list -> single_taint_state

val api_ts_partition_merge_assign :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
  single_taint_state list -> single_taint_state

val api_ts_slevel_postdom_fixed :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> lval_info -> deps ->
  single_taint_state -> single_taint_state -> single_taint_state

val api_mk_taint_hc_hooks :
  (int_intervals ptree -> int_intervals ptree) -> (int_intervals ptree ->
  int_intervals ptree -> bool) -> (int_intervals -> int_intervals -> bool) ->
  (stmt_set -> stmt_set) -> (stmt_set -> stmt_set -> bool) ->
  (single_taint_state ptree -> single_taint_state ptree) ->
  (single_taint_state ptree -> single_taint_state ptree -> bool) ->
  (single_taint_state -> single_taint_state -> bool) -> taint_hc_hooks

val api_tzone_of_map_hc :
  taint_hc_hooks -> (base_id0 * int_intervals) list -> tzone

val api_tz_add_hc :
  taint_hc_hooks -> base_id0 -> int_intervals -> tzone -> tzone

val api_tz_join_hc : taint_hc_hooks -> tzone -> tzone -> tzone

val api_tz_narrow_hc : taint_hc_hooks -> tzone -> tzone -> tzone

val api_tz_diff_hc : taint_hc_hooks -> tzone -> tzone -> tzone

val api_tz_is_included_hc : taint_hc_hooks -> tzone -> tzone -> bool

val api_tz_intersects_hc : taint_hc_hooks -> tzone -> tzone -> bool

val api_tz_to_list : tzone -> (base_id0 * int_intervals) list option

val api_ss_elements : stmt_set -> stmt_id list

val api_mt_all_assumes : multi_taint_state -> stmt_id list list

val api_mt_bindings :
  multi_taint_state -> (taint_ns * single_taint_state) list option

val api_mt_find_ns : taint_ns -> multi_taint_state -> single_taint_state

val api_mt_join_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val api_mt_widen_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val api_mt_narrow_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val api_mt_is_included_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state -> bool

val api_mt_is_tainted_hc :
  taint_hc_hooks -> taint_ns list -> multi_taint_state -> tzone -> taint_kind

val api_mt_remove_bases_hc :
  taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state

val api_mt_filter_hc :
  taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state

val api_mt_reuse_hc :
  taint_hc_hooks -> base_id0 list -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val api_mt_assign_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info ->
  deps -> multi_taint_state -> multi_taint_state

val api_mt_assume_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  multi_taint_state -> multi_taint_state

val api_mt_start_call_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  (tzone * deps) list -> multi_taint_state -> multi_taint_state

val api_mt_finalize_call_hc :
  taint_hc_hooks -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val api_mt_start_recursive_call_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  (base_id0 * base_id0) list -> (tzone * deps) list -> multi_taint_state ->
  multi_taint_state

val api_mt_finalize_recursive_call_hc :
  taint_hc_hooks -> (base_id0 * base_id0) list -> base_id0 list ->
  multi_taint_state -> multi_taint_state -> multi_taint_state

val api_mt_enter_scope_hc :
  taint_hc_hooks -> bool -> tzone list -> multi_taint_state ->
  multi_taint_state

val api_mt_leave_scope_hc :
  taint_hc_hooks -> bool -> base_id0 list -> multi_taint_state ->
  multi_taint_state

val api_mt_acsl_taint_hc :
  taint_hc_hooks -> taint_ns list -> acsl_taint_kind -> tzone ->
  multi_taint_state -> multi_taint_state

val api_mt_acsl_untaint_hc :
  taint_hc_hooks -> taint_ns list -> acsl_taint_kind -> tzone ->
  multi_taint_state -> multi_taint_state

val api_mt_logic_assign_hc :
  taint_hc_hooks -> tzone list -> tzone -> tzone -> multi_taint_state ->
  multi_taint_state -> multi_taint_state

val api_mt_auto_taint_buf_hc :
  taint_hc_hooks -> model_env -> taint_ns -> base_id0 list ->
  multi_taint_state -> multi_taint_state

val api_mt_assign_interference_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  lval_info -> deps -> multi_taint_state -> bool * bool

val api_mt_assume_interference_hc :
  taint_hc_hooks -> (stmt_id -> stmt_id -> bool) -> stmt_id -> tzone ->
  multi_taint_state -> bool

val api_mt_logic_assign_deps_hc :
  taint_hc_hooks -> logic_dep_item list -> tzone option -> tzone ->
  multi_taint_state -> multi_taint_state -> multi_taint_state

val api_join_auto_target : auto_target -> auto_target -> auto_target

val api_mt_apply_auto_taint_hc :
  taint_hc_hooks -> model_env -> taint_ns -> auto_target -> multi_taint_state
  -> multi_taint_state

val api_eval_taint_pred_hc :
  taint_hc_hooks -> multi_taint_state -> taint_pred -> taint_truth

val api_reduce_taint_pred_hc :
  taint_hc_hooks -> bool -> taint_pred -> multi_taint_state ->
  multi_taint_state

val api_exported_ops : Zarith_shim.z
