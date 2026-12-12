
val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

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

  val of_succ_nat : int -> Zarith_shim.z
 end

module Coq_Pos :
 sig
  val pred_N : Zarith_shim.z -> Zarith_shim.z

  type mask = Pos.mask =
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

  val size_nat : Zarith_shim.z -> int

  val gcdn : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val shiftl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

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
 end

module Coq_Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val odd : Zarith_shim.z -> bool
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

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

val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val mem : Zarith_shim.z -> itv -> bool

val rem_is_included :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val is_included : itv -> itv -> bool

type flt = float

val flt_pos_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_min_fin : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ltb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_eqb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

type fval =
| FNaN
| FItv of flt * flt * bool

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

type cval_conc =
| CCInt of Zarith_shim.z
| CCFloat32 of flt
| CCFloat64 of flt
| CCPtr of base_id * Zarith_shim.z
| CCGarbled of base_set

val join : itv -> itv -> itv

val nearest_le_acc :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> Zarith_shim.z
  option

val nearest_le : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option

val nearest_ge_acc :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> Zarith_shim.z
  option

val nearest_ge : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option

val widen : Zarith_shim.z list -> itv -> itv -> itv

val is_included0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool

val join0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval

val nearest_le_flt_acc :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt option -> flt list -> flt
  option

val nearest_le_flt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt list -> flt option

val nearest_ge_flt_acc :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt option -> flt list -> flt
  option

val nearest_ge_flt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt list -> flt option

val widen_down_bound :
  Zarith_shim.z -> Zarith_shim.z -> flt list -> flt -> flt

val widen_up_bound : Zarith_shim.z -> Zarith_shim.z -> flt list -> flt -> flt

val widen0 :
  Zarith_shim.z -> Zarith_shim.z -> flt list -> fval -> fval -> fval

val sorted_union :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val sorted_subset_b : Zarith_shim.z list -> Zarith_shim.z list -> bool

val bs_subset_b : base_set -> base_set -> bool

val bs_union : base_set -> base_set -> base_set

val cv_map_bases_list : (base_id * ival) list -> base_id list

val cv_map_bases : (base_id * ival) list -> base_set

val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val int_set_to_itv : int_set -> itv

val cv_inject_int : Zarith_shim.z -> cval

val iv_is_included : ival -> ival -> bool

val iv_join : Zarith_shim.z -> ival -> ival -> ival option

val iv_widen :
  Zarith_shim.z -> Zarith_shim.z list -> ival -> ival -> ival option

val cv_map_is_included :
  (base_id * ival) list -> (base_id * ival) list -> bool

val cv_map_merge_opt :
  (ival -> ival -> ival option) -> (base_id * ival) list -> (base_id * ival)
  list -> (base_id * ival) list option

val cv_is_included : cval -> cval -> bool

val cv_join : Zarith_shim.z -> cval -> cval -> cval

val cv_widen : Zarith_shim.z -> Zarith_shim.z list -> cval -> cval -> cval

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

val pt_filter : (Zarith_shim.z -> 'a1 -> bool) -> 'a1 ptree -> 'a1 ptree

val pt_fold : (Zarith_shim.z -> 'a1 -> 'a2 -> 'a2) -> 'a1 ptree -> 'a2 -> 'a2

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

val pt_join :
  ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> bool) -> (Zarith_shim.z
  -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1 ptree -> 'a1 ptree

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

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

val itv_is_bottom : int_intervals -> bool

val insert_itv :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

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

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

val am_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

val am_filter_map :
  (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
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

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list

val ls_union : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val bs_union0 : base_set0 -> base_set0 -> base_set0

val bs_included : base_set0 -> base_set0 -> bool

val bs_intersects : base_set0 -> base_set0 -> bool

val z_bottom : zone

val z_inject : base_id0 -> int_intervals -> zone

val z_is_included : zone -> zone -> bool

val z_join_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_join : zone -> zone -> zone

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

val is_lval : sym_expr -> bool

val expr_ty : sym_expr -> scalar_ty

val expr_is_volatile : sym_expr -> bool

val bool_cmp : bool -> bool -> int

val lex_cmp : int -> int -> int

val scalar_ty_cmp : scalar_ty -> scalar_ty -> int

val unop_tag : unop -> Zarith_shim.z

val unop_cmp : unop -> unop -> int

val binop_tag : binop -> Zarith_shim.z

val binop_cmp : binop -> binop -> int

val expr_ctor_tag : sym_expr -> Zarith_shim.z

val sym_expr_cmp : sym_expr -> sym_expr -> int

val sym_expr_eqb : sym_expr -> sym_expr -> bool

val wrap_int : Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z

val float_of_bits : Zarith_shim.z -> bool -> cval_conc

val conc_eq : cval_conc -> cval_conc -> bool option

val eval_unop : unop -> cval_conc -> scalar_ty -> cval_conc option

val eval_binop :
  binop -> cval_conc -> cval_conc -> scalar_ty -> cval_conc option

val eval_cast : scalar_ty -> cval_conc -> cval_conc option

type cmem = { cm_cell : (base_id0 -> Zarith_shim.z -> cval_conc option);
              cm_live : (base_id0 -> bool) }

val cell : cmem -> base_id0 -> Zarith_shim.z -> cval_conc option

val cm_write : cmem -> base_id0 -> Zarith_shim.z -> cval_conc -> cmem

val cm_kill : base_id0 list -> cmem -> cmem

val raw_eval : cmem -> sym_expr -> cval_conc option

val eval_addr : cmem -> sym_expr -> (base_id0 * Zarith_shim.z) option

val key_vars : sym_expr -> base_id0 list

val aval_base_list : cval -> base_id0 list

val is_cvmap : cval -> bool

val is_zmap : zone -> bool

val zone_base_list : zone -> base_id0 list

val hash_mask : Zarith_shim.z

val hash_mix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val hash_z64 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val hash_bool : bool -> Zarith_shim.z

val hash_scalar_ty : scalar_ty -> Zarith_shim.z

val sym_expr_hash : sym_expr -> Zarith_shim.z

val list_eqb : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list -> bool

val opt_Z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val fval_eqb : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool

val ival_eqb : ival -> ival -> bool

val base_set_eqb : base_set -> base_set -> bool

val pair_eqb :
  ('a1 -> 'a1 -> bool) -> ('a2 -> 'a2 -> bool) -> ('a1 * 'a2) -> ('a1 * 'a2)
  -> bool

val aval_eqb : cval -> cval -> bool

val itvs_eqb : int_intervals -> int_intervals -> bool

val zone_eqb : zone -> zone -> bool

val klist_eqb : sym_expr list -> sym_expr list -> bool

val bkt_find : sym_expr -> (sym_expr * 'a1) list -> 'a1 option

val bkt_add :
  sym_expr -> 'a1 -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list

val bkt_remove :
  sym_expr -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list option

val bkt_filter :
  (sym_expr -> bool) -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list option

val bkt_eqb :
  ('a1 -> 'a1 -> bool) -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list ->
  bool

val bkt_inter_raw :
  (sym_expr -> 'a1 -> 'a1 -> 'a1 option) -> (sym_expr * 'a1) list ->
  (sym_expr * 'a1) list -> (sym_expr * 'a1) list

val bkt_inter_opt :
  ('a1 -> 'a1 -> bool) -> (sym_expr -> 'a1 -> 'a1 -> 'a1 option) ->
  (sym_expr * 'a1) list -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list
  option

val bkt_included :
  ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 -> bool) -> (sym_expr * 'a1) list ->
  (sym_expr * 'a1) list -> bool

type 'a kmap = (sym_expr * 'a) list ptree

val kempty : 'a1 kmap

val kfind : sym_expr -> 'a1 kmap -> 'a1 option

val kadd_hc :
  ('a1 kmap -> 'a1 kmap) -> sym_expr -> 'a1 -> 'a1 kmap -> 'a1 kmap

val kadd : sym_expr -> 'a1 -> 'a1 kmap -> 'a1 kmap

val kremove_hc : ('a1 kmap -> 'a1 kmap) -> sym_expr -> 'a1 kmap -> 'a1 kmap

val kfilter_hc :
  ('a1 kmap -> 'a1 kmap) -> (sym_expr -> bool) -> 'a1 kmap -> 'a1 kmap

val kfilter : (sym_expr -> bool) -> 'a1 kmap -> 'a1 kmap

val kto_list : 'a1 kmap -> (sym_expr * 'a1) list

val kcardinal : 'a1 kmap -> int

val kmem : sym_expr -> sym_expr list -> bool

val klist_insert : sym_expr -> sym_expr list -> sym_expr list

val klist_remove : sym_expr -> sym_expr list -> sym_expr list option

val klist_union_raw : sym_expr list -> sym_expr list -> sym_expr list

val klist_union : sym_expr list -> sym_expr list -> sym_expr list

type bmap = sym_expr list ptree

val bempty : bmap

val bfind : base_id0 -> bmap -> sym_expr list

val badd_hc : (bmap -> bmap) -> base_id0 -> sym_expr -> bmap -> bmap

val badd_all_hc : (bmap -> bmap) -> base_id0 list -> sym_expr -> bmap -> bmap

val bremove_at_hc : (bmap -> bmap) -> base_id0 -> sym_expr -> bmap -> bmap

val bremove_bases_hc :
  (bmap -> bmap) -> base_id0 list -> sym_expr -> bmap -> bmap

type sl_hc_hooks = { slhc_intern_val : (cval kmap -> cval kmap);
                     slhc_fast_eq_val : (cval kmap -> cval kmap -> bool);
                     slhc_val_eq_val : ((sym_expr * cval) list ->
                                       (sym_expr * cval) list -> bool);
                     slhc_intern_zone : (zone kmap -> zone kmap);
                     slhc_fast_eq_zone : (zone kmap -> zone kmap -> bool);
                     slhc_val_eq_zone : ((sym_expr * zone) list ->
                                        (sym_expr * zone) list -> bool);
                     slhc_intern_bmap : (bmap -> bmap);
                     slhc_fast_eq_bmap : (bmap -> bmap -> bool);
                     slhc_val_eq_bmap : (sym_expr list -> sym_expr list ->
                                        bool) }

val sl_hc_default : sl_hc_hooks

type sl_state = { sl_values : cval kmap; sl_zones : zone kmap; sl_deps : 
                  bmap; sl_syn : bmap }

val sl_top : sl_state

val sl_empty : sl_state

val sl_find : sym_expr -> sl_state -> cval option

val sl_remove_key_hc : sl_hc_hooks -> sym_expr -> sl_state -> sl_state

val sl_remove_key : sym_expr -> sl_state -> sl_state

val sl_remove_keys_hc : sl_hc_hooks -> sym_expr list -> sl_state -> sl_state

val sl_add_key_hc :
  sl_hc_hooks -> sym_expr -> cval -> zone -> sl_state -> sl_state

val sl_add_key : sym_expr -> cval -> zone -> sl_state -> sl_state

val sl_kill_candidates : zone -> sl_state -> sym_expr list

val sl_overwritten : zone -> sl_state -> sym_expr -> bool

val sl_kill_hc : sl_hc_hooks -> zone -> sl_state -> sl_state

val sl_kill : zone -> sl_state -> sl_state

val sl_gather_keys : base_id0 list -> sl_state -> sym_expr list

val sl_gather_deps : base_id0 list -> sl_state -> sym_expr list

val sl_gather_syn : base_id0 list -> sl_state -> sym_expr list

val sl_remove_bases_hc : sl_hc_hooks -> base_id0 list -> sl_state -> sl_state

val sl_remove_bases : base_id0 list -> sl_state -> sl_state

val sl_remove_by_deps_hc :
  sl_hc_hooks -> base_id0 list -> sl_state -> sl_state

val sl_remove_by_deps : base_id0 list -> sl_state -> sl_state

val sl_remove_by_syn_hc : sl_hc_hooks -> base_id0 list -> sl_state -> sl_state

val sl_remove_by_syn : base_id0 list -> sl_state -> sl_state

val sl_prune_hc : sl_hc_hooks -> (sym_expr -> bool) -> sl_state -> sl_state

val sl_prune : (sym_expr -> bool) -> sl_state -> sl_state

val aval_combine_opt :
  (cval -> cval -> cval) -> sym_expr -> cval -> cval -> cval option

val zone_combine_opt : sym_expr -> zone -> zone -> zone option

val sl_combine_hc :
  sl_hc_hooks -> (cval -> cval -> cval) -> sl_state -> sl_state -> sl_state

val sl_join_hc :
  sl_hc_hooks -> Zarith_shim.z -> sl_state -> sl_state -> sl_state

val sl_join : Zarith_shim.z -> sl_state -> sl_state -> sl_state

val sl_widen_hc :
  sl_hc_hooks -> Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state
  -> sl_state

val sl_widen :
  Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state

val sl_narrow : sl_state -> sl_state -> sl_state

val sl_is_included_hc : sl_hc_hooks -> sl_state -> sl_state -> bool

val sl_is_included : sl_state -> sl_state -> bool

val is_comparison : binop -> bool

val has_imprecise_lvalue : (sym_expr -> bool) -> sym_expr -> bool

val interesting_exp :
  (sym_expr -> bool) -> (sym_expr -> bool) -> sym_expr -> bool

type val_entry = { ve_key : sym_expr; ve_val : cval; ve_zone : zone }

val sl_update_one : val_entry -> sl_state -> sl_state

val sl_update : val_entry list -> sl_state -> sl_state

val sl_assume : val_entry list -> sl_state -> sl_state

val sl_extract : sym_expr -> sl_state -> cval option

val sl_store_value :
  sym_expr -> zone -> zone -> cval -> bool -> sl_state -> sl_state

val sl_store_indeterminate : zone -> sl_state -> sl_state

val sl_assign :
  val_entry list -> sym_expr -> zone -> zone -> cval option -> bool -> bool ->
  bool -> sl_state -> sl_state

val sl_logic_assign : zone -> sl_state -> sl_state

val sl_enter_scope : base_id0 list -> sl_state -> sl_state

val sl_leave_scope : base_id0 list -> sl_state -> sl_state

val sl_leave_scope_upstream : base_id0 list -> sl_state -> sl_state

val sl_free : base_id0 list -> sl_state -> sl_state

val sl_free_upstream : base_id0 list -> sl_state -> sl_state

val sl_overwrite : base_id0 list -> sl_state -> sl_state

val sl_start_call :
  val_entry list -> base_id0 list option -> sl_state -> sl_state

val sl_start_call_upstream :
  val_entry list -> base_id0 list option -> sl_state -> sl_state

val sl_finalize_call : base_id0 list option -> sl_state -> sl_state

val sl_finalize_call_upstream : base_id0 list option -> sl_state -> sl_state

val sl_filter_hc : sl_hc_hooks -> base_id0 list -> sl_state -> sl_state

val sl_filter : base_id0 list -> sl_state -> sl_state

val sl_rebuild_list_hc :
  sl_hc_hooks -> sl_state -> (sym_expr * cval) list -> sl_state

val sl_rebuild_hc : sl_hc_hooks -> sl_state -> sl_state

val sl_rebuild : sl_state -> sl_state

val base_mem : base_id0 -> base_id0 list -> bool

val zone_within : base_id0 list -> zone -> bool

val aval_within : base_id0 list -> cval -> bool

val sl_reuse_list_hc :
  sl_hc_hooks -> base_id0 list -> sl_state -> (sym_expr * cval) list ->
  sl_state -> sl_state

val sl_reuse_hc :
  sl_hc_hooks -> base_id0 list -> sl_state -> sl_state -> sl_state

val sl_reuse : base_id0 list -> sl_state -> sl_state -> sl_state

val sl_diff_upstream : base_id0 list -> sl_state -> sl_state

val kmap_merge : 'a1 kmap -> 'a1 kmap -> 'a1 kmap

val sl_merge_upstream : sl_state -> sl_state -> sl_state option

val sl_reuse_upstream :
  base_id0 list -> sl_state -> sl_state -> sl_state option

val sl_widen_upstream :
  Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state

val sl_update_one_hc : sl_hc_hooks -> val_entry -> sl_state -> sl_state

val sl_update_hc : sl_hc_hooks -> val_entry list -> sl_state -> sl_state

val sl_assume_hc : sl_hc_hooks -> val_entry list -> sl_state -> sl_state

val sl_store_value_hc :
  sl_hc_hooks -> sym_expr -> zone -> zone -> cval -> bool -> sl_state ->
  sl_state

val sl_store_indeterminate_hc : sl_hc_hooks -> zone -> sl_state -> sl_state

val sl_assign_hc :
  sl_hc_hooks -> val_entry list -> sym_expr -> zone -> zone -> cval option ->
  bool -> bool -> bool -> sl_state -> sl_state

val sl_assign_lval_hc :
  sl_hc_hooks -> val_entry list -> sym_expr option -> zone -> zone -> cval
  option -> bool -> bool -> bool -> sl_state -> sl_state

val sl_logic_assign_hc : sl_hc_hooks -> zone -> sl_state -> sl_state

val sl_enter_scope_hc : sl_hc_hooks -> base_id0 list -> sl_state -> sl_state

val sl_leave_scope_hc : sl_hc_hooks -> base_id0 list -> sl_state -> sl_state

val sl_free_hc : sl_hc_hooks -> base_id0 list -> sl_state -> sl_state

val sl_overwrite_hc : sl_hc_hooks -> base_id0 list -> sl_state -> sl_state

val sl_logic_assign_dispatch_hc :
  sl_hc_hooks -> bool -> base_id0 list option -> zone -> sl_state -> sl_state

val sl_start_call_hc :
  sl_hc_hooks -> val_entry list -> base_id0 list option -> sl_state ->
  sl_state

val sl_finalize_call_hc :
  sl_hc_hooks -> base_id0 list option -> sl_state -> sl_state

type sl_raw_typ =
| SRTInt of Zarith_shim.z * bool * bool
| SRTFloat of bool
| SRTPtr of Zarith_shim.z option
| SRTOther

type sl_raw_unop =
| SRUNeg
| SRUBNot
| SRULNot

type sl_raw_binop =
| SRBPlusA
| SRBMinusA
| SRBMult
| SRBDiv
| SRBMod
| SRBBAnd
| SRBBOr
| SRBBXor
| SRBLt
| SRBGt
| SRBLe
| SRBGe
| SRBEq
| SRBNe
| SRBPlusPI of Zarith_shim.z option
| SRBMinusPI of Zarith_shim.z option
| SRBOther

type sl_cexp =
| SCEConstInt of Zarith_shim.z * Zarith_shim.z * bool
| SCEConstFloat of Zarith_shim.z * bool * bool
| SCELval of Zarith_shim.z * sl_clval
| SCEUnOp of sl_raw_unop * sl_cexp * sl_raw_typ
| SCEBinOp of sl_raw_binop * sl_cexp * sl_cexp * sl_raw_typ
| SCECast of sl_raw_typ * sl_cexp
| SCEAddrOf of sl_clval
| SCEOther
and sl_clval =
| SCLVar of base_id0 * sl_raw_typ * bool * sl_coffset
| SCLMem of sl_cexp * bool * sl_raw_typ * bool * sl_coffset
and sl_coffset =
| SCONoOffset
| SCOField of bool * Zarith_shim.z option * sl_coffset
| SCOIndex of sl_cexp * Zarith_shim.z option * sl_coffset

val sl_i64 : scalar_ty

val sl_zconst : Zarith_shim.z -> sym_expr

val sl_scale : sym_expr -> Zarith_shim.z -> sym_expr

val is_int_scalar_ty : scalar_ty -> bool

val is_ptr_scalar_ty : scalar_ty -> bool

val sl_raw_typ_is_bool : sl_raw_typ -> bool

val lower_raw_typ : sl_raw_typ -> scalar_ty option

val lower_raw_unop : sl_raw_unop -> unop

val lower_arith_binop : sl_raw_binop -> binop option

val lower_cexp_tagged :
  sl_cexp -> (sym_expr * (sym_expr * Zarith_shim.z) list) option

val lower_caddr_tagged :
  sl_clval -> (sym_expr * (sym_expr * Zarith_shim.z) list) option

val lower_coffset_tagged :
  sym_expr -> (sym_expr * Zarith_shim.z) list -> sl_coffset ->
  (sym_expr * (sym_expr * Zarith_shim.z) list) option

val lower_clval_tagged :
  sl_clval -> (sym_expr * (sym_expr * Zarith_shim.z) list) option

val lower_cexp : sl_cexp -> sym_expr option

val lower_clval : sl_clval -> sym_expr option

val byte_of_bit : Zarith_shim.z -> Zarith_shim.z

val zone_of_bit_entry :
  base_id0 -> (Zarith_shim.z * Zarith_shim.z) list option -> zone

val zone_of_bit_entries :
  (base_id0 * (Zarith_shim.z * Zarith_shim.z) list option) list -> zone

val cmp_list : ('a1 -> 'a1 -> int) -> 'a1 list -> 'a1 list -> int

val cmp_opt : ('a1 -> 'a1 -> int) -> 'a1 option -> 'a1 option -> int

val cmp_pair :
  ('a1 -> 'a1 -> int) -> ('a2 -> 'a2 -> int) -> ('a1 * 'a2) -> ('a1 * 'a2) ->
  int

val fval_cmp : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> int

val ival_tag : ival -> Zarith_shim.z

val ival_cmp : ival -> ival -> int

val base_set_cmp : base_set -> base_set -> int

val aval_cmp : cval -> cval -> int

val itvs_cmp : int_intervals -> int_intervals -> int

val zone_cmp : zone -> zone -> int

val sl_state_cmp : sl_state -> sl_state -> int

val sl_state_eqb : sl_state -> sl_state -> bool

val sl_state_hash : sl_state -> Zarith_shim.z

val insert_sorted_kv :
  (sym_expr * 'a1) -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list

val sl_values_sorted : sl_state -> (sym_expr * cval) list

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

val api_expr_is_volatile : sym_expr -> bool

val api_sym_expr_cmp : sym_expr -> sym_expr -> int

val api_sym_expr_eqb : sym_expr -> sym_expr -> bool

val api_sym_expr_hash : sym_expr -> Zarith_shim.z

val api_key_vars : sym_expr -> Zarith_shim.z list

val api_conc_int : Zarith_shim.z -> cval_conc

val api_conc_ptr : Zarith_shim.z -> Zarith_shim.z -> cval_conc

val api_conc_float : Zarith_shim.z -> bool -> cval_conc

val api_conc_view :
  cval_conc -> Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z)

val api_wrap_int : Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z

val api_eval_unop : unop -> cval_conc -> scalar_ty -> cval_conc option

val api_eval_binop :
  binop -> cval_conc -> cval_conc -> scalar_ty -> cval_conc option

val api_eval_cast : scalar_ty -> cval_conc -> cval_conc option

val api_conc_eq : cval_conc -> cval_conc -> bool option

val mem_lookup :
  Zarith_shim.z -> Zarith_shim.z ->
  ((Zarith_shim.z * Zarith_shim.z) * cval_conc) list -> cval_conc option

val api_mem_make :
  ((Zarith_shim.z * Zarith_shim.z) * cval_conc) list -> Zarith_shim.z list ->
  cmem

val api_mem_write :
  cmem -> Zarith_shim.z -> Zarith_shim.z -> cval_conc -> cmem

val api_mem_kill : Zarith_shim.z list -> cmem -> cmem

val api_mem_cell : cmem -> Zarith_shim.z -> Zarith_shim.z -> cval_conc option

val api_raw_eval : cmem -> sym_expr -> cval_conc option

val api_eval_addr : cmem -> sym_expr -> (Zarith_shim.z * Zarith_shim.z) option

val api_aval_int : Zarith_shim.z -> cval

val api_aval_ints : Zarith_shim.z list -> cval

val api_aval_ptr : Zarith_shim.z -> Zarith_shim.z -> cval

val api_aval_join : Zarith_shim.z -> cval -> cval -> cval

val api_aval_is_included : cval -> cval -> bool

val api_aval_bases : cval -> Zarith_shim.z list

val api_zone_bottom : zone

val api_zone_base : Zarith_shim.z -> zone

val api_zone_range : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> zone

val api_zone_join : zone -> zone -> zone

val api_zone_intersects : zone -> zone -> bool

val api_zone_bases : zone -> Zarith_shim.z list

val api_top : sl_state

val api_empty : sl_state

val api_find : sym_expr -> sl_state -> cval option

val api_find_zone : sym_expr -> sl_state -> zone option

val api_keys : sl_state -> sym_expr list

val api_cardinal : sl_state -> Zarith_shim.z

val api_deps_of : Zarith_shim.z -> sl_state -> sym_expr list

val api_syn_of : Zarith_shim.z -> sl_state -> sym_expr list

val api_add_key : sym_expr -> cval -> zone -> sl_state -> sl_state

val api_remove_key : sym_expr -> sl_state -> sl_state

val api_kill : zone -> sl_state -> sl_state

val api_remove_bases : Zarith_shim.z list -> sl_state -> sl_state

val api_prune : (sym_expr -> bool) -> sl_state -> sl_state

val api_join : Zarith_shim.z -> sl_state -> sl_state -> sl_state

val api_widen :
  Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state

val api_narrow : sl_state -> sl_state -> sl_state

val api_is_included : sl_state -> sl_state -> bool

val api_entry : sym_expr -> cval -> zone -> val_entry

val api_interesting_exp :
  (sym_expr -> bool) -> (sym_expr -> bool) -> sym_expr -> bool

val api_update : val_entry list -> sl_state -> sl_state

val api_assume : val_entry list -> sl_state -> sl_state

val api_extract : sym_expr -> sl_state -> cval option

val api_store_value :
  sym_expr -> zone -> zone -> cval -> bool -> sl_state -> sl_state

val api_store_indeterminate : zone -> sl_state -> sl_state

val api_assign :
  val_entry list -> sym_expr -> zone -> zone -> cval option -> bool -> bool ->
  bool -> sl_state -> sl_state

val api_logic_assign : zone -> sl_state -> sl_state

val api_enter_scope : Zarith_shim.z list -> sl_state -> sl_state

val api_leave_scope : Zarith_shim.z list -> sl_state -> sl_state

val api_free : Zarith_shim.z list -> sl_state -> sl_state

val api_overwrite : Zarith_shim.z list -> sl_state -> sl_state

val api_start_call :
  val_entry list -> Zarith_shim.z list option -> sl_state -> sl_state

val api_finalize_call : Zarith_shim.z list option -> sl_state -> sl_state

val api_filter : Zarith_shim.z list -> sl_state -> sl_state

val api_rebuild : sl_state -> sl_state

val api_reuse : Zarith_shim.z list -> sl_state -> sl_state -> sl_state

val api_leave_scope_upstream : Zarith_shim.z list -> sl_state -> sl_state

val api_free_upstream : Zarith_shim.z list -> sl_state -> sl_state

val api_start_call_upstream :
  val_entry list -> Zarith_shim.z list option -> sl_state -> sl_state

val api_finalize_call_upstream :
  Zarith_shim.z list option -> sl_state -> sl_state

val api_reuse_upstream :
  Zarith_shim.z list -> sl_state -> sl_state -> sl_state option

val api_widen_upstream :
  Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state

val api_hc_default : sl_hc_hooks

val api_add_key_hc :
  sl_hc_hooks -> sym_expr -> cval -> zone -> sl_state -> sl_state

val api_remove_key_hc : sl_hc_hooks -> sym_expr -> sl_state -> sl_state

val api_kill_hc : sl_hc_hooks -> zone -> sl_state -> sl_state

val api_remove_bases_hc :
  sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state

val api_prune_hc : sl_hc_hooks -> (sym_expr -> bool) -> sl_state -> sl_state

val api_join_hc :
  sl_hc_hooks -> Zarith_shim.z -> sl_state -> sl_state -> sl_state

val api_widen_hc :
  sl_hc_hooks -> Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state
  -> sl_state

val api_is_included_hc : sl_hc_hooks -> sl_state -> sl_state -> bool

val api_update_hc : sl_hc_hooks -> val_entry list -> sl_state -> sl_state

val api_assume_hc : sl_hc_hooks -> val_entry list -> sl_state -> sl_state

val api_store_value_hc :
  sl_hc_hooks -> sym_expr -> zone -> zone -> cval -> bool -> sl_state ->
  sl_state

val api_store_indeterminate_hc : sl_hc_hooks -> zone -> sl_state -> sl_state

val api_assign_hc :
  sl_hc_hooks -> val_entry list -> sym_expr -> zone -> zone -> cval option ->
  bool -> bool -> bool -> sl_state -> sl_state

val api_assign_lval_hc :
  sl_hc_hooks -> val_entry list -> sym_expr option -> zone -> zone -> cval
  option -> bool -> bool -> bool -> sl_state -> sl_state

val api_logic_assign_hc : sl_hc_hooks -> zone -> sl_state -> sl_state

val api_logic_assign_dispatch_hc :
  sl_hc_hooks -> bool -> Zarith_shim.z list option -> zone -> sl_state ->
  sl_state

val api_enter_scope_hc :
  sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state

val api_leave_scope_hc :
  sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state

val api_free_hc : sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state

val api_overwrite_hc :
  sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state

val api_start_call_hc :
  sl_hc_hooks -> val_entry list -> Zarith_shim.z list option -> sl_state ->
  sl_state

val api_finalize_call_hc :
  sl_hc_hooks -> Zarith_shim.z list option -> sl_state -> sl_state

val api_filter_hc : sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state

val api_rebuild_hc : sl_hc_hooks -> sl_state -> sl_state

val api_reuse_hc :
  sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state

val api_lower_cexp_tagged :
  sl_cexp -> (sym_expr * (sym_expr * Zarith_shim.z) list) option

val api_lower_cexp : sl_cexp -> sym_expr option

val api_lower_clval_tagged :
  sl_clval -> (sym_expr * (sym_expr * Zarith_shim.z) list) option

val api_lower_clval : sl_clval -> sym_expr option

val api_zone_of_bit_entries :
  (Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) list option) list -> zone

val api_state_cmp : sl_state -> sl_state -> int

val api_state_eqb : sl_state -> sl_state -> bool

val api_state_hash : sl_state -> Zarith_shim.z

val api_values_sorted : sl_state -> (sym_expr * cval) list
