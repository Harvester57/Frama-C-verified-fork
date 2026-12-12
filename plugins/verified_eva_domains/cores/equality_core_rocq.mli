
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Nat :
 sig
  val leb : int -> int -> bool

  val ltb : int -> int -> bool

  val max : int -> int -> int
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

val pt_replace_aux :
  ('a1 ptree -> 'a1 ptree) -> ('a1 option -> 'a1 option) -> Zarith_shim.z ->
  Zarith_shim.z -> 'a1 ptree -> 'a1 ptree

val pt_replace_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 option -> 'a1 option) -> Zarith_shim.z ->
  'a1 ptree -> 'a1 ptree

val pt_filter_map_hc :
  ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2 option) -> 'a1
  ptree -> 'a2 ptree

val pt_fold : (Zarith_shim.z -> 'a1 -> 'a2 -> 'a2) -> 'a1 ptree -> 'a2 -> 'a2

val pt_min_binding : 'a1 ptree -> (Zarith_shim.z * 'a1) option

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

val bs_union : base_set0 -> base_set0 -> base_set0

val bs_inter : base_set0 -> base_set0 -> base_set0

val bs_included : base_set0 -> base_set0 -> bool

val bs_intersects : base_set0 -> base_set0 -> bool

val itv_nonbot : int_intervals -> int_intervals option

val z_bottom : zone

val z_top : zone

val z_inject : base_id0 -> int_intervals -> zone

val z_find : base_id0 -> zone -> int_intervals

val z_get_bases : zone -> base_set0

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

type scalar_ty =
| TyInt of Zarith_shim.z * bool
| TyFloat of bool
| TyPtr

type unop =
| UNeg
| UBitNot
| ULNot

type binop =
| BAdd
| BSub
| BMul
| BDiv
| BMod
| BBitAnd
| BBitOr
| BBitXor
| BShl
| BShr
| BEq
| BNe
| BLt
| BLe
| BGt
| BGe

type sym_expr =
| EConstInt of Zarith_shim.z * Zarith_shim.z * bool
| EConstFloat of Zarith_shim.z * bool
| ELVar of Zarith_shim.z * scalar_ty * bool
| ELMem of sym_expr * scalar_ty * bool
| EAddrOf of sym_expr
| EUnOp of unop * sym_expr * scalar_ty
| EBinOp of binop * sym_expr * sym_expr * scalar_ty
| ECast of scalar_ty * sym_expr

type kill_type =
| KModified
| KDeleted

type call_init_mode =
| CallISCaller
| CallISFormals
| CallISEmpty

type 'a trivial =
| Trivial
| NonTrivial of 'a

val is_lval : sym_expr -> bool

val expr_ty : sym_expr -> scalar_ty

val expr_height : sym_expr -> int

val expr_is_volatile : sym_expr -> bool

val bool_cmp : bool -> bool -> int

val lex_cmp : int -> int -> int

val scalar_ty_cmp : scalar_ty -> scalar_ty -> int

val scalar_ty_eqb : scalar_ty -> scalar_ty -> bool

val unop_tag : unop -> Zarith_shim.z

val unop_cmp : unop -> unop -> int

val binop_tag : binop -> Zarith_shim.z

val binop_cmp : binop -> binop -> int

val expr_ctor_tag : sym_expr -> Zarith_shim.z

val sym_expr_cmp : sym_expr -> sym_expr -> int

val sym_expr_eqb : sym_expr -> sym_expr -> bool

type cval =
| CVInt of Zarith_shim.z * Zarith_shim.z * bool
| CVFloat of Zarith_shim.z * bool
| CVPtr of Zarith_shim.z * Zarith_shim.z

val ieee_neg_zero : bool -> Zarith_shim.z

val ieee_is_nan : Zarith_shim.z -> bool -> bool

val ieee_is_zero : Zarith_shim.z -> bool -> bool

val cval_c99_eq : cval -> cval -> bool option

val hash_mask : Zarith_shim.z

val hash_mix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val hash_z64 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val hash_bool : bool -> Zarith_shim.z

val hash_scalar_ty : scalar_ty -> Zarith_shim.z

val sym_expr_hash : sym_expr -> Zarith_shim.z

val zpair_list_eqb :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itvs_eqb : int_intervals -> int_intervals -> bool

val zlist_eqb : Zarith_shim.z list -> Zarith_shim.z list -> bool

val bs_eqb : base_set0 -> base_set0 -> bool

val zmap_eqb :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list -> bool

val zone_eqb : zone -> zone -> bool

val alist_find : sym_expr -> (sym_expr * 'a1) list -> 'a1 option

val alist_add :
  sym_expr -> 'a1 -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list

val alist_remove : sym_expr -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list

type dep_bucket = (sym_expr * zone) list

type dep_map = dep_bucket ptree

val dep_empty : dep_map

val dep_find : sym_expr -> dep_map -> zone option

val dep_add_hc :
  (dep_map -> dep_map) -> sym_expr -> zone -> dep_map -> dep_map

val dep_add : sym_expr -> zone -> dep_map -> dep_map

val dep_remove_hc : (dep_map -> dep_map) -> sym_expr -> dep_map -> dep_map

val dep_remove : sym_expr -> dep_map -> dep_map

val dep_bucket_eqb : dep_bucket -> dep_bucket -> bool

val dep_merge_sorted : dep_bucket -> dep_bucket -> dep_bucket

val dep_bindings : dep_map -> (sym_expr * zone) list

val expr_deps : dep_map -> sym_expr -> zone

type eq_class = sym_expr list

type eq_bucket = (sym_expr * eq_class) list

type eq_set = eq_bucket ptree

val eqs_find : sym_expr -> eq_set -> eq_class option

type rev_map = sym_expr list ptree

type eq_rev_index = { eri_by_base : rev_map; eri_top : sym_expr list }

type eq_hc_hooks = { hc_intern_eqs : (eq_set -> eq_set);
                     hc_fast_eq_eqs : (eq_set -> eq_set -> bool);
                     hc_val_eq_eqs : (eq_bucket -> eq_bucket -> bool);
                     hc_intern_dep : (dep_map -> dep_map);
                     hc_fast_eq_dep : (dep_map -> dep_map -> bool);
                     hc_val_eq_dep : (dep_bucket -> dep_bucket -> bool);
                     hc_intern_rev : (rev_map -> rev_map);
                     hc_fast_eq_rev : (rev_map -> rev_map -> bool);
                     hc_val_eq_rev : (sym_expr list -> sym_expr list -> bool);
                     hc_intern_zone : (zone -> zone);
                     hc_fast_eq_zone : (zone -> zone -> bool) }

val eq_hc_default : eq_hc_hooks

type eq_domain_state = { eds_eqs : eq_set; eds_deps : dep_map;
                         eds_modified : zone; eds_rev : eq_rev_index }

val to_trivial_class : sym_expr list -> eq_class trivial

val eq_pair : sym_expr -> sym_expr -> eq_class trivial

val eq_mem : sym_expr -> eq_class -> bool

val eq_add : sym_expr -> eq_class -> eq_class

val eq_remove_raw : sym_expr -> eq_class -> sym_expr list

val eq_remove : sym_expr -> eq_class -> eq_class trivial

val eq_union : eq_class -> eq_class -> eq_class

val eq_inter_raw : eq_class -> eq_class -> sym_expr list

val eq_inter : eq_class -> eq_class -> eq_class trivial

val eq_intersects : eq_class -> eq_class -> bool

val eq_subset : eq_class -> eq_class -> bool

val eq_equal : eq_class -> eq_class -> bool

val eq_filter : (sym_expr -> bool) -> eq_class -> eq_class trivial

val eq_choose : eq_class -> sym_expr option

val eq_cardinal : eq_class -> int

val eqs_put_hc :
  (eq_set -> eq_set) -> sym_expr -> eq_class -> eq_set -> eq_set

val eqs_del_hc : (eq_set -> eq_set) -> sym_expr -> eq_set -> eq_set

val eqs_put_class_hc :
  (eq_set -> eq_set) -> sym_expr list -> eq_class -> eq_set -> eq_set

val eqs_del_list_hc : (eq_set -> eq_set) -> sym_expr list -> eq_set -> eq_set

val eq_bucket_eqb : eq_bucket -> eq_bucket -> bool

val eq_bucket_subset : eq_bucket -> eq_bucket -> bool

val eq_bucket_subset_idem : eq_bucket -> eq_bucket -> bool

val eq_bucket_inter_raw : eq_bucket -> eq_bucket -> eq_bucket

val eq_bucket_inter : eq_bucket -> eq_bucket -> eq_bucket option

val eq_bucket_inter_idem : eq_bucket -> eq_bucket -> eq_bucket option

val eq_bucket_filter_raw : (sym_expr -> bool) -> eq_bucket -> eq_bucket

val eq_bucket_filter : (sym_expr -> bool) -> eq_bucket -> eq_bucket option

val classes_insert : eq_class -> eq_class list -> eq_class list

val eqs_classes : eq_set -> eq_class list

val eqs_empty : eq_set

val eqs_is_empty : eq_set -> bool

val eqs_contains : sym_expr -> eq_set -> bool

val eqs_mem : eq_class -> eq_set -> bool

val eqs_collect_merged : sym_expr list -> eq_set -> eq_class -> eq_class

val eqs_add_class_hc : eq_hc_hooks -> eq_class -> eq_set -> eq_set

val eqs_unite_hc : eq_hc_hooks -> sym_expr -> sym_expr -> eq_set -> eq_set

val eqs_unite : sym_expr -> sym_expr -> eq_set -> eq_set

val eqs_diff_for_union_hc : eq_hc_hooks -> eq_set -> eq_set -> eq_set

val eqs_union_hc : eq_hc_hooks -> eq_set -> eq_set -> eq_set

val eqs_union : eq_set -> eq_set -> eq_set

val eqs_inter_hc : eq_hc_hooks -> eq_set -> eq_set -> eq_set

val eqs_inter : eq_set -> eq_set -> eq_set

val eqs_subset_fast :
  (eq_set -> eq_set -> bool) -> (eq_bucket -> eq_bucket -> bool) -> eq_set ->
  eq_set -> bool

val eqs_subset : eq_set -> eq_set -> bool

val eqs_equal_fast :
  (eq_set -> eq_set -> bool) -> (eq_bucket -> eq_bucket -> bool) -> eq_set ->
  eq_set -> bool

val eqs_equal : eq_set -> eq_set -> bool

val eqs_remove_found_tracked_hc :
  eq_hc_hooks -> sym_expr -> eq_class -> eq_set -> eq_set * sym_expr list

val eqs_remove_expr_tracked_hc :
  eq_hc_hooks -> sym_expr -> eq_set -> eq_set * sym_expr list

val eqs_remove_expr_hc : eq_hc_hooks -> sym_expr -> eq_set -> eq_set

val eqs_remove_expr : sym_expr -> eq_set -> eq_set

val eqs_filter_exprs_hc :
  eq_hc_hooks -> (sym_expr -> bool) -> eq_set -> eq_set

val eqs_filter_exprs : (sym_expr -> bool) -> eq_set -> eq_set

val eqs_kill_zone_hc : eq_hc_hooks -> dep_map -> zone -> eq_set -> eq_set

val eqs_kill_zone : dep_map -> zone -> eq_set -> eq_set

val eqs_cardinal : eq_set -> int

val eqs_choose_set : eq_set -> eq_class option

val rev_empty : eq_rev_index

val rev_add_base_hc :
  eq_hc_hooks -> sym_expr -> base_id0 -> rev_map -> rev_map

val rev_add_expr_hc :
  eq_hc_hooks -> dep_map -> sym_expr -> eq_rev_index -> eq_rev_index

val rev_remove_base_hc :
  eq_hc_hooks -> sym_expr -> base_id0 -> rev_map -> rev_map

val rev_remove_expr_hc :
  eq_hc_hooks -> dep_map -> sym_expr -> eq_rev_index -> eq_rev_index

val rev_build_hc : eq_hc_hooks -> eq_set -> dep_map -> eq_rev_index

val rev_build : eq_set -> dep_map -> eq_rev_index

val kill_cands_hc :
  eq_hc_hooks -> dep_map -> zone -> sym_expr list -> (eq_set * eq_rev_index)
  -> eq_set * eq_rev_index

val kill_bases_hc :
  eq_hc_hooks -> dep_map -> zone -> rev_map -> base_id0 list ->
  (eq_set * eq_rev_index) -> eq_set * eq_rev_index

val kill_zmap_hc :
  eq_hc_hooks -> dep_map -> zone -> rev_map -> (base_id0 * int_intervals) list
  -> (eq_set * eq_rev_index) -> eq_set * eq_rev_index

val eqs_kill_zone_indexed_hc :
  eq_hc_hooks -> dep_map -> zone -> eq_set -> eq_rev_index ->
  eq_set * eq_rev_index

val eqs_kill_zone_indexed :
  dep_map -> zone -> eq_set -> eq_rev_index -> eq_set * eq_rev_index

val dep_bucket_join_raw : dep_bucket -> dep_bucket -> dep_bucket

val dep_bucket_join : dep_bucket -> dep_bucket -> dep_bucket option

val dep_bucket_join_idem : dep_bucket -> dep_bucket -> dep_bucket option

val dep_join_hc : eq_hc_hooks -> dep_map -> dep_map -> dep_map

val dep_join : dep_map -> dep_map -> dep_map

val rev_bucket_union_idem : sym_expr list -> sym_expr list -> sym_expr list

val rev_filter_live : eq_set -> sym_expr list -> sym_expr list option

val rev_join_hc :
  eq_hc_hooks -> eq_set -> eq_rev_index -> eq_rev_index -> eq_rev_index

val rev_union_hc : eq_hc_hooks -> eq_rev_index -> eq_rev_index -> eq_rev_index

val rev_add_from_eqs_hc :
  eq_hc_hooks -> dep_map -> eq_set -> eq_rev_index -> eq_rev_index

val state_make : eq_set -> dep_map -> zone -> eq_domain_state

val eqd_empty : eq_domain_state

val eqd_top : eq_domain_state

val eqd_kill_zone_hc :
  eq_hc_hooks -> kill_type -> zone -> eq_domain_state -> eq_domain_state

val eqd_kill_zone : kill_type -> zone -> eq_domain_state -> eq_domain_state

val eqd_is_included_hc :
  eq_hc_hooks -> eq_domain_state -> eq_domain_state -> bool

val eqd_is_included : eq_domain_state -> eq_domain_state -> bool

val eqd_prune_empty_deps : eq_domain_state -> eq_domain_state

val eqd_join_hc :
  eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state

val eqd_join : eq_domain_state -> eq_domain_state -> eq_domain_state

val eqd_widen_hc :
  eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state

val eqd_widen : eq_domain_state -> eq_domain_state -> eq_domain_state

val eqd_narrow_hc :
  eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state

val eqd_narrow : eq_domain_state -> eq_domain_state -> eq_domain_state

val eqd_concat_hc :
  eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state

val eqd_concat : eq_domain_state -> eq_domain_state -> eq_domain_state

val eqd_add_dep_hc :
  eq_hc_hooks -> sym_expr -> zone -> eq_domain_state -> eq_domain_state

val eqd_add_dep : sym_expr -> zone -> eq_domain_state -> eq_domain_state

val eqd_unite_state_hc :
  eq_hc_hooks -> sym_expr -> sym_expr -> eq_domain_state -> eq_domain_state

val lval_indirect_deps : dep_map -> sym_expr -> zone

val eqd_assign_hc :
  eq_hc_hooks -> sym_expr -> sym_expr -> zone -> eq_domain_state ->
  eq_domain_state

val eqd_assign :
  sym_expr -> sym_expr -> zone -> eq_domain_state -> eq_domain_state

val is_float_ty : scalar_ty -> bool

val eqd_assume_eq_hc :
  eq_hc_hooks -> sym_expr -> sym_expr -> bool -> eq_domain_state ->
  eq_domain_state

val eqd_assume_eq :
  sym_expr -> sym_expr -> bool -> eq_domain_state -> eq_domain_state

val eqd_find_equivalents : sym_expr -> eq_domain_state -> sym_expr list

val min_height_expr : sym_expr -> sym_expr list -> sym_expr

val eqd_substitute : sym_expr -> eq_domain_state -> sym_expr

val eqs_choose : eq_domain_state -> eq_class option

val eqd_enter_scope_hc :
  eq_hc_hooks -> zone -> eq_domain_state -> eq_domain_state

val eqd_enter_scope : zone -> eq_domain_state -> eq_domain_state

val eqd_leave_scope_hc :
  eq_hc_hooks -> zone -> eq_domain_state -> eq_domain_state

val eqd_leave_scope : zone -> eq_domain_state -> eq_domain_state

val eqd_bind_formals_hc :
  eq_hc_hooks -> ((sym_expr * sym_expr) * zone) list -> eq_domain_state ->
  eq_domain_state

val eqd_start_call_hc :
  eq_hc_hooks -> call_init_mode -> ((sym_expr * sym_expr) * zone) list ->
  eq_domain_state -> eq_domain_state

val eqd_start_call :
  call_init_mode -> ((sym_expr * sym_expr) * zone) list -> eq_domain_state ->
  eq_domain_state

val eqd_finalize_call_hc :
  eq_hc_hooks -> call_init_mode -> eq_domain_state -> eq_domain_state ->
  eq_domain_state

val eqd_finalize_call :
  call_init_mode -> eq_domain_state -> eq_domain_state -> eq_domain_state

val z_add_all_bits : base_id0 list -> zone -> zone

val z_revert_subst : (base_id0 * base_id0) list -> zone -> zone

val eqd_start_recursive_call_hc :
  eq_hc_hooks -> call_init_mode -> (base_id0 * base_id0) list -> base_id0 list
  -> eq_domain_state -> eq_domain_state

val eqd_start_recursive_call :
  call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
  eq_domain_state -> eq_domain_state

val eqd_finalize_recursive_call_hc :
  eq_hc_hooks -> call_init_mode -> (base_id0 * base_id0) list -> base_id0 list
  -> eq_domain_state -> eq_domain_state -> eq_domain_state

val eqd_finalize_recursive_call :
  call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
  eq_domain_state -> eq_domain_state -> eq_domain_state

val eqd_relate : eq_domain_state -> base_set0

val is_addr_of : sym_expr -> bool

val eqd_kill_zone_upstream :
  kill_type -> zone -> eq_domain_state -> eq_domain_state

val eqd_leave_scope_upstream : zone -> eq_domain_state -> eq_domain_state

val eqd_finalize_call_upstream :
  call_init_mode -> eq_domain_state -> eq_domain_state -> eq_domain_state

val eqs_add_class_upstream : eq_class -> eq_set -> eq_set

val eqs_union_upstream : eq_set -> eq_set -> eq_set

val eqs_choose_upstream : eq_domain_state -> eq_class option

val eqd_finalize_recursive_call_upstream :
  call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
  eq_domain_state -> eq_domain_state -> eq_domain_state

val eq_aty : scalar_ty

val eq_sentinel : base_id0 -> zone

val eq_zone_of_vars : (base_id0 * zone) list -> zone

type eq_coffset =
| ECOffNo
| ECOffField of Zarith_shim.z * eq_coffset
| ECOffIndex of eq_cexp * Zarith_shim.z * eq_coffset
and eq_clval =
| ECLVar of base_id0 * eq_coffset * scalar_ty * bool * zone
| ECLMem of eq_cexp * eq_coffset * scalar_ty * bool * zone
and eq_cexp =
| ECConstInt of Zarith_shim.z * Zarith_shim.z * bool
| ECConstF32 of Zarith_shim.z
| ECConstF64 of Zarith_shim.z
| ECLval of eq_clval
| ECAddrOf of eq_clval
| ECStartOf of eq_clval
| ECUnop of unop * eq_cexp * scalar_ty
| ECBinop of binop * eq_cexp * eq_cexp * scalar_ty
| ECPtrArith of bool * eq_cexp * eq_cexp * Zarith_shim.z
| ECCast of scalar_ty * eq_cexp

val eq_as_ptr : sym_expr -> sym_expr

val eq_scaled : sym_expr -> Zarith_shim.z -> sym_expr

val eq_scalar_ty_valid : scalar_ty -> bool

val eq_encode_cexp : eq_cexp -> (sym_expr * (sym_expr * zone) list) option

val eq_encode_clval : eq_clval -> (sym_expr * (sym_expr * zone) list) option

val eq_encode_addr : eq_clval -> (sym_expr * (sym_expr * zone) list) option

val eq_encode_offset :
  sym_expr -> eq_coffset -> (sym_expr * (sym_expr * zone) list) option

val eq_register_deps_hc :
  eq_hc_hooks -> (sym_expr * zone) list -> eq_domain_state -> eq_domain_state

val eq_register_deps :
  (sym_expr * zone) list -> eq_domain_state -> eq_domain_state

val api_ty_int : Zarith_shim.z -> bool -> scalar_ty

val api_ty_float : bool -> scalar_ty

val api_ty_ptr : scalar_ty

val api_econst_int : Zarith_shim.z -> Zarith_shim.z -> bool -> sym_expr

val api_econst_float : Zarith_shim.z -> bool -> sym_expr

val api_elvar : Zarith_shim.z -> scalar_ty -> bool -> sym_expr

val api_elmem : sym_expr -> scalar_ty -> bool -> sym_expr

val api_eaddrof : sym_expr -> sym_expr

val api_eunop : unop -> sym_expr -> scalar_ty -> sym_expr

val api_ebinop : binop -> sym_expr -> sym_expr -> scalar_ty -> sym_expr

val api_ecast : scalar_ty -> sym_expr -> sym_expr

val api_is_lval : sym_expr -> bool

val api_expr_ty : sym_expr -> scalar_ty

val api_expr_height : sym_expr -> int

val api_expr_is_volatile : sym_expr -> bool

val api_scalar_ty_cmp : scalar_ty -> scalar_ty -> int

val api_scalar_ty_eqb : scalar_ty -> scalar_ty -> bool

val api_sym_expr_cmp : sym_expr -> sym_expr -> int

val api_sym_expr_eqb : sym_expr -> sym_expr -> bool

val api_sym_expr_hash : sym_expr -> Zarith_shim.z

val api_zone_eqb : zone -> zone -> bool

val api_ieee_neg_zero : bool -> Zarith_shim.z

val api_ieee_is_nan : Zarith_shim.z -> bool -> bool

val api_ieee_is_zero : Zarith_shim.z -> bool -> bool

val api_cval_c99_eq : cval -> cval -> bool option

val api_eq_hc_default : eq_hc_hooks

val api_mk_eq_hc_hooks :
  (eq_set -> eq_set) -> (eq_set -> eq_set -> bool) -> (eq_bucket -> eq_bucket
  -> bool) -> (dep_map -> dep_map) -> (dep_map -> dep_map -> bool) ->
  (dep_bucket -> dep_bucket -> bool) -> (rev_map -> rev_map) -> (rev_map ->
  rev_map -> bool) -> (sym_expr list -> sym_expr list -> bool) -> (zone ->
  zone) -> (zone -> zone -> bool) -> eq_hc_hooks

val api_dep_empty : dep_map

val api_dep_bindings : dep_map -> (sym_expr * zone) list

val api_dep_find : sym_expr -> dep_map -> zone option

val api_dep_add : sym_expr -> zone -> dep_map -> dep_map

val api_dep_add_hc :
  (dep_map -> dep_map) -> sym_expr -> zone -> dep_map -> dep_map

val api_dep_remove : sym_expr -> dep_map -> dep_map

val api_dep_remove_hc : (dep_map -> dep_map) -> sym_expr -> dep_map -> dep_map

val api_dep_join : dep_map -> dep_map -> dep_map

val api_dep_join_hc : eq_hc_hooks -> dep_map -> dep_map -> dep_map

val api_expr_deps : dep_map -> sym_expr -> zone

val api_eq_pair : sym_expr -> sym_expr -> eq_class trivial

val api_eq_mem : sym_expr -> eq_class -> bool

val api_eq_add : sym_expr -> eq_class -> eq_class

val api_eq_remove : sym_expr -> eq_class -> eq_class trivial

val api_eq_union : eq_class -> eq_class -> eq_class

val api_eq_inter : eq_class -> eq_class -> eq_class trivial

val api_eq_intersects : eq_class -> eq_class -> bool

val api_eq_subset : eq_class -> eq_class -> bool

val api_eq_equal : eq_class -> eq_class -> bool

val api_eq_filter : (sym_expr -> bool) -> eq_class -> eq_class trivial

val api_eq_choose : eq_class -> sym_expr option

val api_eq_cardinal : eq_class -> int

val api_eqs_empty : eq_set

val api_eqs_is_empty : eq_set -> bool

val api_eqs_find : sym_expr -> eq_set -> eq_class option

val api_eqs_contains : sym_expr -> eq_set -> bool

val api_eqs_mem : eq_class -> eq_set -> bool

val api_eqs_classes : eq_set -> eq_class list

val api_eqs_unite : sym_expr -> sym_expr -> eq_set -> eq_set

val api_eqs_unite_hc : eq_hc_hooks -> sym_expr -> sym_expr -> eq_set -> eq_set

val api_eqs_union : eq_set -> eq_set -> eq_set

val api_eqs_union_hc : eq_hc_hooks -> eq_set -> eq_set -> eq_set

val api_eqs_inter : eq_set -> eq_set -> eq_set

val api_eqs_inter_hc : eq_hc_hooks -> eq_set -> eq_set -> eq_set

val api_eqs_subset : eq_set -> eq_set -> bool

val api_eqs_subset_fast :
  (eq_set -> eq_set -> bool) -> (eq_bucket -> eq_bucket -> bool) -> eq_set ->
  eq_set -> bool

val api_eqs_equal : eq_set -> eq_set -> bool

val api_eqs_equal_fast :
  (eq_set -> eq_set -> bool) -> (eq_bucket -> eq_bucket -> bool) -> eq_set ->
  eq_set -> bool

val api_eqs_remove_expr : sym_expr -> eq_set -> eq_set

val api_eqs_remove_expr_hc : eq_hc_hooks -> sym_expr -> eq_set -> eq_set

val api_eqs_filter_exprs : (sym_expr -> bool) -> eq_set -> eq_set

val api_eqs_filter_exprs_hc :
  eq_hc_hooks -> (sym_expr -> bool) -> eq_set -> eq_set

val api_eqs_kill_zone : dep_map -> zone -> eq_set -> eq_set

val api_eqs_kill_zone_hc : eq_hc_hooks -> dep_map -> zone -> eq_set -> eq_set

val api_rev_empty : eq_rev_index

val api_rev_build : eq_set -> dep_map -> eq_rev_index

val api_rev_build_hc : eq_hc_hooks -> eq_set -> dep_map -> eq_rev_index

val api_eqs_kill_zone_indexed :
  dep_map -> zone -> eq_set -> eq_rev_index -> eq_set * eq_rev_index

val api_eqs_kill_zone_indexed_hc :
  eq_hc_hooks -> dep_map -> zone -> eq_set -> eq_rev_index ->
  eq_set * eq_rev_index

val api_eqs_cardinal : eq_set -> int

val api_eqs_choose : eq_domain_state -> eq_class option

val api_state_make : eq_set -> dep_map -> zone -> eq_domain_state

val api_state_eqs : eq_domain_state -> eq_set

val api_state_deps : eq_domain_state -> dep_map

val api_state_modified : eq_domain_state -> zone

val api_state_rev : eq_domain_state -> eq_rev_index

val api_eqd_empty : eq_domain_state

val api_eqd_top : eq_domain_state

val api_eqd_prune_empty_deps : eq_domain_state -> eq_domain_state

val api_eqd_add_dep : sym_expr -> zone -> eq_domain_state -> eq_domain_state

val api_eqd_add_dep_hc :
  eq_hc_hooks -> sym_expr -> zone -> eq_domain_state -> eq_domain_state

val api_eqd_is_included : eq_domain_state -> eq_domain_state -> bool

val api_eqd_is_included_hc :
  eq_hc_hooks -> eq_domain_state -> eq_domain_state -> bool

val api_eqd_join : eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqd_join_hc :
  eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqd_widen : eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqd_widen_hc :
  eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqd_narrow : eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqd_narrow_hc :
  eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqd_concat : eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqd_concat_hc :
  eq_hc_hooks -> eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqd_kill_zone :
  kill_type -> zone -> eq_domain_state -> eq_domain_state

val api_eqd_kill_zone_hc :
  eq_hc_hooks -> kill_type -> zone -> eq_domain_state -> eq_domain_state

val api_eqd_assign :
  sym_expr -> sym_expr -> zone -> eq_domain_state -> eq_domain_state

val api_eqd_assign_hc :
  eq_hc_hooks -> sym_expr -> sym_expr -> zone -> eq_domain_state ->
  eq_domain_state

val api_eqd_assume_eq :
  sym_expr -> sym_expr -> bool -> eq_domain_state -> eq_domain_state

val api_eqd_assume_eq_hc :
  eq_hc_hooks -> sym_expr -> sym_expr -> bool -> eq_domain_state ->
  eq_domain_state

val api_eqd_find_equivalents : sym_expr -> eq_domain_state -> sym_expr list

val api_eqd_substitute : sym_expr -> eq_domain_state -> sym_expr

val api_eqd_enter_scope : zone -> eq_domain_state -> eq_domain_state

val api_eqd_enter_scope_hc :
  eq_hc_hooks -> zone -> eq_domain_state -> eq_domain_state

val api_eqd_leave_scope : zone -> eq_domain_state -> eq_domain_state

val api_eqd_leave_scope_hc :
  eq_hc_hooks -> zone -> eq_domain_state -> eq_domain_state

val api_eqd_start_call :
  call_init_mode -> ((sym_expr * sym_expr) * zone) list -> eq_domain_state ->
  eq_domain_state

val api_eqd_start_call_hc :
  eq_hc_hooks -> call_init_mode -> ((sym_expr * sym_expr) * zone) list ->
  eq_domain_state -> eq_domain_state

val api_eqd_finalize_call :
  call_init_mode -> eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqd_finalize_call_hc :
  eq_hc_hooks -> call_init_mode -> eq_domain_state -> eq_domain_state ->
  eq_domain_state

val api_eqd_start_recursive_call :
  call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
  eq_domain_state -> eq_domain_state

val api_eqd_start_recursive_call_hc :
  eq_hc_hooks -> call_init_mode -> (base_id0 * base_id0) list -> base_id0 list
  -> eq_domain_state -> eq_domain_state

val api_eqd_finalize_recursive_call :
  call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
  eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqd_finalize_recursive_call_hc :
  eq_hc_hooks -> call_init_mode -> (base_id0 * base_id0) list -> base_id0 list
  -> eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqd_relate : eq_domain_state -> base_set0

val api_eq_sentinel : base_id0 -> zone

val api_eq_zone_of_vars : (base_id0 * zone) list -> zone

val api_eq_encode_cexp : eq_cexp -> (sym_expr * (sym_expr * zone) list) option

val api_eq_encode_clval :
  eq_clval -> (sym_expr * (sym_expr * zone) list) option

val api_eq_register_deps :
  (sym_expr * zone) list -> eq_domain_state -> eq_domain_state

val api_eq_register_deps_hc :
  eq_hc_hooks -> (sym_expr * zone) list -> eq_domain_state -> eq_domain_state

val api_eqd_kill_zone_upstream :
  kill_type -> zone -> eq_domain_state -> eq_domain_state

val api_eqd_leave_scope_upstream : zone -> eq_domain_state -> eq_domain_state

val api_eqd_finalize_call_upstream :
  call_init_mode -> eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqd_finalize_recursive_call_upstream :
  call_init_mode -> (base_id0 * base_id0) list -> base_id0 list ->
  eq_domain_state -> eq_domain_state -> eq_domain_state

val api_eqs_union_upstream : eq_set -> eq_set -> eq_set

val api_eqs_choose_upstream : eq_domain_state -> eq_class option
