
val fst : ('a1 * 'a2) -> 'a1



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

val encode_key : Zarith_shim.z -> Zarith_shim.z

val decode_key : Zarith_shim.z -> Zarith_shim.z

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

val pt_singleton : Zarith_shim.z -> 'a1 -> 'a1 ptree

val pt_is_singleton : 'a1 ptree -> (Zarith_shim.z * 'a1) option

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

val pt_remove : Zarith_shim.z -> 'a1 ptree -> 'a1 ptree

val pt_replace_aux :
  ('a1 ptree -> 'a1 ptree) -> ('a1 option -> 'a1 option) -> Zarith_shim.z ->
  Zarith_shim.z -> 'a1 ptree -> 'a1 ptree

val pt_replace_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 option -> 'a1 option) -> Zarith_shim.z ->
  'a1 ptree -> 'a1 ptree

val pt_replace :
  ('a1 option -> 'a1 option) -> Zarith_shim.z -> 'a1 ptree -> 'a1 ptree

val pt_filter_map_hc :
  ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2 option) -> 'a1
  ptree -> 'a2 ptree

val pt_filter_map :
  (Zarith_shim.z -> 'a1 -> 'a2 option) -> 'a1 ptree -> 'a2 ptree

val pt_filter_hc :
  ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z -> 'a1 -> bool) -> 'a1 ptree ->
  'a1 ptree

val pt_filter : (Zarith_shim.z -> 'a1 -> bool) -> 'a1 ptree -> 'a1 ptree

val pt_mapi_hc :
  ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2) -> 'a1 ptree ->
  'a2 ptree

val pt_mapi : (Zarith_shim.z -> 'a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree

val pt_map_hc :
  ('a2 ptree -> 'a2 ptree) -> ('a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree

val pt_map : ('a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree

val pt_fold : (Zarith_shim.z -> 'a1 -> 'a2 -> 'a2) -> 'a1 ptree -> 'a2 -> 'a2

val pt_fold_rev :
  (Zarith_shim.z -> 'a1 -> 'a2 -> 'a2) -> 'a1 ptree -> 'a2 -> 'a2

val pt_cardinal : 'a1 ptree -> int

val pt_min_binding : 'a1 ptree -> (Zarith_shim.z * 'a1) option

val pt_max_binding : 'a1 ptree -> (Zarith_shim.z * 'a1) option

val pt_to_list_acc :
  'a1 ptree -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

val pt_to_list : 'a1 ptree -> (Zarith_shim.z * 'a1) list

val pt_of_list_hc :
  ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z * 'a1) list -> 'a1 ptree

val pt_of_list : (Zarith_shim.z * 'a1) list -> 'a1 ptree

val pt_generic_merge_hc :
  ('a3 ptree -> 'a3 ptree) -> ('a1 ptree -> 'a2 ptree -> 'a3 ptree option) ->
  ('a1 ptree -> 'a3 ptree) -> ('a2 ptree -> 'a3 ptree) -> (Zarith_shim.z ->
  'a1 -> 'a2 -> 'a3 option) -> 'a1 ptree -> 'a2 ptree -> 'a3 ptree

val pt_generic_merge :
  ('a1 ptree -> 'a2 ptree -> 'a3 ptree option) -> ('a1 ptree -> 'a3 ptree) ->
  ('a2 ptree -> 'a3 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2 -> 'a3 option) ->
  'a1 ptree -> 'a2 ptree -> 'a3 ptree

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

val pt_join :
  ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> bool) -> (Zarith_shim.z
  -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1 ptree -> 'a1 ptree

val pt_generic_join_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> bool ->
  (Zarith_shim.z -> 'a1 option -> 'a1 option -> 'a1 option) -> 'a1 ptree ->
  'a1 ptree -> 'a1 ptree

val pt_generic_join :
  ('a1 ptree -> 'a1 ptree -> bool) -> bool -> (Zarith_shim.z -> 'a1 option ->
  'a1 option -> 'a1 option) -> 'a1 ptree -> 'a1 ptree -> 'a1 ptree

val pt_inter_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1
  -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option) -> 'a1 ptree -> 'a1
  ptree -> 'a1 ptree

val pt_inter :
  ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> bool) -> (Zarith_shim.z
  -> 'a1 -> 'a1 -> 'a1 option) -> 'a1 ptree -> 'a1 ptree -> 'a1 ptree

val pt_diff_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> 'a1 ptree ->
  'a1 ptree -> 'a1 ptree

val pt_diff :
  ('a1 ptree -> 'a1 ptree -> bool) -> 'a1 ptree -> 'a1 ptree -> 'a1 ptree

val pt_inter_with_shape_hc :
  ('a2 ptree -> 'a2 ptree) -> 'a1 ptree -> 'a2 ptree -> 'a2 ptree

val pt_inter_with_shape : 'a1 ptree -> 'a2 ptree -> 'a2 ptree

val pt_diff_with_shape_hc :
  ('a2 ptree -> 'a2 ptree) -> 'a1 ptree -> 'a2 ptree -> 'a2 ptree

val pt_diff_with_shape : 'a1 ptree -> 'a2 ptree -> 'a2 ptree

val pt_partition_with_shape_hc :
  ('a2 ptree -> 'a2 ptree) -> 'a1 ptree -> 'a2 ptree -> 'a2 ptree * 'a2 ptree

val pt_partition_with_shape : 'a1 ptree -> 'a2 ptree -> 'a2 ptree * 'a2 ptree

val pt_widen_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1
  -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1 ptree
  -> 'a1 ptree

val pt_widen :
  ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> bool) -> (Zarith_shim.z
  -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1 ptree -> 'a1 ptree

val pt_add_with_hc :
  ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) ->
  Zarith_shim.z -> 'a1 -> 'a1 ptree -> 'a1 ptree

val pt_replace_key_hc :
  ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) ->
  Zarith_shim.z ptree -> 'a1 ptree -> 'a1 ptree

val pt_replace_key :
  (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> Zarith_shim.z ptree -> 'a1 ptree ->
  'a1 ptree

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

val pt_equal :
  ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 ->
  bool) -> 'a1 ptree -> 'a1 ptree -> bool

val decide_fast_intersection :
  ('a1 ptree -> 'a2 ptree -> bool) -> 'a1 ptree -> 'a2 ptree -> fast_decision

val pt_intersects :
  ('a1 ptree -> 'a1 ptree -> bool) -> 'a1 ptree -> 'a1 ptree -> bool

val pt_compare :
  ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> int) -> 'a1 ptree -> 'a1
  ptree -> int

type pset = unit ptree

val ps_empty : pset

val ps_is_empty : pset -> bool

val ps_singleton_hc : (pset -> pset) -> Zarith_shim.z -> pset

val ps_singleton : Zarith_shim.z -> pset

val ps_is_singleton : pset -> Zarith_shim.z option

val ps_mem : Zarith_shim.z -> pset -> bool

val ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset

val ps_add : Zarith_shim.z -> pset -> pset

val ps_remove_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset

val ps_remove : Zarith_shim.z -> pset -> pset

val ps_union_hc :
  (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset

val ps_union : (pset -> pset -> bool) -> pset -> pset -> pset

val ps_inter_hc :
  (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset

val ps_inter : (pset -> pset -> bool) -> pset -> pset -> pset

val ps_diff_hc :
  (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset

val ps_diff : (pset -> pset -> bool) -> pset -> pset -> pset

val ps_subset : (pset -> pset -> bool) -> pset -> pset -> bool

val ps_intersects : (pset -> pset -> bool) -> pset -> pset -> bool

val ps_equal : (pset -> pset -> bool) -> pset -> pset -> bool

val ps_compare : (pset -> pset -> bool) -> pset -> pset -> int

val ps_cardinal : pset -> int

val ps_min_elt : pset -> Zarith_shim.z option

val ps_max_elt : pset -> Zarith_shim.z option

val ps_filter_hc : (pset -> pset) -> (Zarith_shim.z -> bool) -> pset -> pset

val ps_filter : (Zarith_shim.z -> bool) -> pset -> pset

val ps_fold : (Zarith_shim.z -> 'a1 -> 'a1) -> pset -> 'a1 -> 'a1

val ps_fold_rev : (Zarith_shim.z -> 'a1 -> 'a1) -> pset -> 'a1 -> 'a1

val ps_elements : pset -> Zarith_shim.z list

val ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset

val ps_of_list : Zarith_shim.z list -> pset

val pt_replace_buggy_aux :
  ('a1 option -> 'a1 option) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree ->
  'a1 ptree

val pt_replace_buggy :
  ('a1 option -> 'a1 option) -> Zarith_shim.z -> 'a1 ptree -> 'a1 ptree

val ptree_struct_eqb : Zarith_shim.z ptree -> Zarith_shim.z ptree -> bool

val pt_join_buggy_sym_idem :
  (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) ->
  Zarith_shim.z ptree -> Zarith_shim.z ptree -> Zarith_shim.z ptree

val pt_replace_key_buggy :
  (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) ->
  Zarith_shim.z ptree -> Zarith_shim.z ptree -> Zarith_shim.z ptree

val pt_initial_values_buggy : (Zarith_shim.z * 'a1) list -> 'a1 ptree option

val pt_pretty_prefix_match_buggy :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

type pt_prefix =
| Prefix_Empty
| Prefix_Leaf of Zarith_shim.z
| Prefix_Branch of Zarith_shim.z * Zarith_shim.z

val pt_comp_prefixes : 'a1 ptree -> 'a1 ptree -> pt_prefix

val pt_prefix_match : Zarith_shim.z -> pt_prefix -> bool
