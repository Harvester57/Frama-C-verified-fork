
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Pos :
 sig
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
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

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val size_nat : Zarith_shim.z -> int

  val gcdn : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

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

module Coq_Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val find : ('a1 -> bool) -> 'a1 list -> 'a1 option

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

val pt_replace_aux :
  ('a1 ptree -> 'a1 ptree) -> ('a1 option -> 'a1 option) -> Zarith_shim.z ->
  Zarith_shim.z -> 'a1 ptree -> 'a1 ptree

val pt_replace_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 option -> 'a1 option) -> Zarith_shim.z ->
  'a1 ptree -> 'a1 ptree

val pt_filter_map_hc :
  ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2 option) -> 'a1
  ptree -> 'a2 ptree

val pt_mapi_hc :
  ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2) -> 'a1 ptree ->
  'a2 ptree

val pt_map_hc :
  ('a2 ptree -> 'a2 ptree) -> ('a1 -> 'a2) -> 'a1 ptree -> 'a2 ptree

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

val pt_inter_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1
  -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option) -> 'a1 ptree -> 'a1
  ptree -> 'a1 ptree

val pt_inter_with_shape_hc :
  ('a2 ptree -> 'a2 ptree) -> 'a1 ptree -> 'a2 ptree -> 'a2 ptree

val pt_widen_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1
  -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1 ptree
  -> 'a1 ptree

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

type pset = unit ptree

val ps_empty : pset

val ps_is_empty : pset -> bool

val ps_mem : Zarith_shim.z -> pset -> bool

val ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset

val ps_remove_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset

val ps_union_hc :
  (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset

val ps_fold : (Zarith_shim.z -> 'a1 -> 'a1) -> pset -> 'a1 -> 'a1

val ps_elements : pset -> Zarith_shim.z list

val ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

val z_cast : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val opt_map2 : ('a1 -> 'a2 -> 'a3) -> 'a1 option -> 'a2 option -> 'a3 option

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

val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val make_or_bottom :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> itv or_bottom

val rem_is_included :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val is_included : itv -> itv -> bool

type fprec =
| Single
| Double

val prec_of : fprec -> Zarith_shim.z

val emax_of : fprec -> Zarith_shim.z

type flt = float

type relation =
| Lt
| Le
| Gt
| Ge
| Eq
| Ne

val flt_pos_zero : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg_zero : Zarith_shim.z -> Zarith_shim.z -> flt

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

type truth =
| True
| False
| Unknown

val singleton : Zarith_shim.z -> Zarith_shim.z -> flt -> fval

val top0 : Zarith_shim.z -> Zarith_shim.z -> fval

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

val narrow : itv -> itv -> itv or_bottom

val nearest_le_acc :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> Zarith_shim.z
  option

val nearest_le : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option

val nearest_ge_acc :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> Zarith_shim.z
  option

val nearest_ge : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option

val widen : Zarith_shim.z list -> itv -> itv -> itv

val neg : itv -> itv

val add_singleton_int : Zarith_shim.z -> itv -> itv

val add : itv -> itv -> itv

val sub : itv -> itv -> itv

val scale : Zarith_shim.z -> itv -> itv

val cast : Zarith_shim.z -> bool -> itv -> itv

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

val neg0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval

type var_id = Zarith_shim.z

type zone_id = Zarith_shim.z

val prec64 : Zarith_shim.z

val emax64 : Zarith_shim.z

type flt64 = flt

type fval64 = fval

type var_kind =
| VKInt
| VKFloat

val var_kind_eqb : var_kind -> var_kind -> bool

type operation =
| OpAdd
| OpSub

type oct_rel_op =
| RLt
| RLe
| RGt
| RGe
| REq
| RNe

val invert_rel_op : oct_rel_op -> oct_rel_op

type oct_truth =
| OTrue
| OFalse
| OUnknown

type 'a oct_result =
| OBot
| OVal of 'a

type var_pair = { vp_fst : var_id; vp_snd : var_id }

val make_pair : var_id -> var_id -> (var_pair * bool) option

type oct_val =
| OVInt of itv
| OVFloat of fval64

val ov_kind : oct_val -> var_kind

val itv_is_top : itv -> bool

val fval_is_top : fval64 -> bool

val ov_top : var_kind -> oct_val

val ov_is_top : oct_val -> bool

type diamond = { d_add : oct_val; d_sub : oct_val }

val diamond_kind : diamond -> var_kind

val opt_Z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val itv_eqb0 : itv -> itv -> bool

val fval_eqb : fval64 -> fval64 -> bool

val ov_eqb : oct_val -> oct_val -> bool

val diamond_eqb : diamond -> diamond -> bool

type bit_ranges = (Zarith_shim.z * Zarith_shim.z) list option

val bit_list_eqb :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val bit_ranges_eqb : bit_ranges -> bit_ranges -> bool

type omz_map = bit_ranges ptree

type oct_mzone =
| OMZTop
| OMZMap of omz_map

type oct_vdep = { vd_var : var_id; vd_data : oct_mzone;
                  vd_indirect : oct_mzone }

val omz_eqb_fast :
  (omz_map -> omz_map -> bool) -> (bit_ranges -> bit_ranges -> bool) ->
  oct_mzone -> oct_mzone -> bool

val vdep_eqb_fast :
  (omz_map -> omz_map -> bool) -> (bit_ranges -> bit_ranges -> bool) ->
  oct_vdep -> oct_vdep -> bool

type oct_row = diamond ptree

type oct_map = oct_row ptree

type itv_map = oct_val ptree

type rel_map = pset ptree

type dep_map = pset ptree

type vdep_map = oct_vdep ptree

type rev_map = pset ptree

type oct_entry = { oe_pair : var_pair; oe_diamond : diamond }

type itv_entry = { ie_var : var_id; ie_val : oct_val }

type oct_state = { os_octs : oct_map; os_itvs : itv_map; os_rels : rel_map;
                   os_deps : dep_map }

type oct_hc_hooks = { hc_intern_row : (oct_row -> oct_row);
                      hc_fast_eq_row : (oct_row -> oct_row -> bool);
                      hc_val_eq_diam : (diamond -> diamond -> bool);
                      hc_intern_oct : (oct_map -> oct_map);
                      hc_fast_eq_oct : (oct_map -> oct_map -> bool);
                      hc_intern_itv : (itv_map -> itv_map);
                      hc_fast_eq_itv : (itv_map -> itv_map -> bool);
                      hc_val_eq_ov : (oct_val -> oct_val -> bool);
                      hc_intern_pset : (pset -> pset);
                      hc_fast_eq_pset : (pset -> pset -> bool);
                      hc_intern_pmap : (pset ptree -> pset ptree);
                      hc_fast_eq_pmap : (pset ptree -> pset ptree -> bool);
                      hc_intern_omz : (omz_map -> omz_map);
                      hc_fast_eq_omz : (omz_map -> omz_map -> bool);
                      hc_val_eq_br : (bit_ranges -> bit_ranges -> bool);
                      hc_intern_vdep : (vdep_map -> vdep_map);
                      hc_fast_eq_vdep : (vdep_map -> vdep_map -> bool);
                      hc_val_eq_vdep : (oct_vdep -> oct_vdep -> bool) }

val oct_hc_default : oct_hc_hooks

val oct_find : var_pair -> oct_state -> diamond option

val itv_find : var_id -> oct_state -> oct_val option

val rel_find_set : var_id -> oct_state -> pset

val rel_find : var_id -> oct_state -> var_id list

val dep_find_set : var_id -> oct_state -> pset

val dep_find : var_id -> oct_state -> zone_id list

val oct_entries : oct_state -> oct_entry list

val itv_entries : oct_state -> itv_entry list

val ov_is_included : oct_val -> oct_val -> bool

val ov_join : oct_val -> oct_val -> oct_val

val fval_narrow_real : fval64 -> fval64 -> fval64 oct_result

val ov_narrow : oct_val -> oct_val -> oct_val oct_result

val ov_widen : Zarith_shim.z list -> oct_val -> oct_val -> oct_val

val ov_neg : oct_val -> oct_val

val fval_add_real : fval64 -> fval64 -> fval64

val fval_sub_real : fval64 -> fval64 -> fval64

val ov_add : oct_val -> oct_val -> oct_val

val ov_sub : oct_val -> oct_val -> oct_val

val ov_apply : operation -> oct_val -> oct_val -> oct_val

val ov_singleton_int : Zarith_shim.z -> oct_val

val ov_range_int : Zarith_shim.z option -> Zarith_shim.z option -> oct_val

val ov_singleton_float : flt64 -> oct_val

val diamond_top : var_kind -> diamond

val diamond_is_top : diamond -> bool

val diamond_make : operation -> oct_val -> diamond

val diamond_swap : bool -> diamond -> diamond

val diamond_neg : diamond -> diamond

val diamond_is_included : diamond -> diamond -> bool

val diamond_join : diamond -> diamond -> diamond

val diamond_narrow : diamond -> diamond -> diamond oct_result

val diamond_widen : Zarith_shim.z list -> diamond -> diamond -> diamond

val diamond_from_intervals : oct_val -> oct_val -> diamond

val diamond_transitive : diamond -> diamond -> diamond oct_result

val pt_narrow_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1
  -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 oct_result) -> 'a1 ptree ->
  'a1 ptree -> 'a1 ptree oct_result

val rel_add_edge_hc : oct_hc_hooks -> var_id -> var_id -> rel_map -> rel_map

val rel_remove_edge_hc :
  oct_hc_hooks -> var_id -> var_id -> rel_map -> rel_map

val oct_insert_hc : oct_hc_hooks -> var_pair -> diamond -> oct_map -> oct_map

val oct_remove_entry_hc :
  oct_hc_hooks -> var_id -> var_id -> oct_map -> oct_map

val rels_from_octs_hc : oct_hc_hooks -> oct_map -> rel_map

val oct_top : oct_state

val oct_is_top : oct_state -> bool

val oct_set_interval_hc :
  oct_hc_hooks -> var_id -> oct_val -> oct_state -> oct_state

val oct_set_interval : var_id -> oct_val -> oct_state -> oct_state

val oct_narrow_interval_hc :
  oct_hc_hooks -> var_id -> oct_val -> oct_state -> oct_state oct_result

val oct_narrow_interval :
  var_id -> oct_val -> oct_state -> oct_state oct_result

val oct_set_deps_hc :
  oct_hc_hooks -> var_id -> zone_id list -> oct_state -> oct_state

val oct_set_deps : var_id -> zone_id list -> oct_state -> oct_state

val oct_add_diamond_nosat_hc :
  oct_hc_hooks -> var_pair -> diamond -> oct_state -> oct_state oct_result

val oct_related_diamonds_aux :
  var_id -> var_id list -> oct_state -> (var_id * diamond) list

val oct_related_diamonds : var_id -> oct_state -> (var_id * diamond) list

val oct_saturate_list_hc :
  oct_hc_hooks -> var_id -> diamond -> (var_id * diamond) list -> oct_state ->
  oct_state oct_result

val oct_add_diamond_hc :
  oct_hc_hooks -> bool -> var_id -> var_id -> diamond -> oct_state ->
  oct_state oct_result

val oct_add_diamond :
  bool -> var_id -> var_id -> diamond -> oct_state -> oct_state oct_result

val oct_add_hc :
  oct_hc_hooks -> bool -> var_id -> var_id -> operation -> oct_val ->
  oct_state -> oct_state oct_result

val oct_add :
  bool -> var_id -> var_id -> operation -> oct_val -> oct_state -> oct_state
  oct_result

val diamond_le_refl : diamond -> diamond -> bool

val ov_le_refl : oct_val -> oct_val -> bool

val oct_row_included_hc : oct_hc_hooks -> oct_row -> oct_row -> bool

val oct_is_included_hc : oct_hc_hooks -> oct_state -> oct_state -> bool

val oct_is_included : oct_state -> oct_state -> bool

val infer_row_with_other_hc :
  oct_hc_hooks -> (diamond -> diamond -> diamond) -> bool -> oct_state ->
  var_id -> oct_row -> oct_row

val infer_octs_with_other_hc :
  oct_hc_hooks -> (diamond -> diamond -> diamond) -> bool -> oct_state ->
  oct_map -> oct_map

val oct_diamond_comb_opt :
  oct_hc_hooks -> (diamond -> diamond -> diamond) -> diamond -> diamond ->
  diamond option

val merge_row_join_like_hc :
  oct_hc_hooks -> (diamond -> diamond -> diamond) -> bool -> oct_state ->
  oct_state -> var_id -> oct_row -> oct_row -> oct_row option

val merge_octs_join_like_hc :
  oct_hc_hooks -> (diamond -> diamond -> diamond) -> bool -> oct_state ->
  oct_state -> oct_map

val oct_ov_comb_opt :
  oct_hc_hooks -> (oct_val -> oct_val -> oct_val) -> oct_val -> oct_val ->
  oct_val option

val merge_itvs_join_like_hc :
  oct_hc_hooks -> (oct_val -> oct_val -> oct_val) -> itv_map -> itv_map ->
  itv_map

val dep_union_hc : oct_hc_hooks -> dep_map -> dep_map -> dep_map

val oct_join_hc : oct_hc_hooks -> bool -> oct_state -> oct_state -> oct_state

val oct_join : bool -> oct_state -> oct_state -> oct_state

val oct_widen_hc :
  oct_hc_hooks -> bool -> Zarith_shim.z list -> oct_state -> oct_state ->
  oct_state

val oct_widen :
  bool -> Zarith_shim.z list -> oct_state -> oct_state -> oct_state

val merge_octs_narrow_hc :
  oct_hc_hooks -> oct_map -> oct_map -> oct_map oct_result

val merge_itvs_narrow_hc :
  oct_hc_hooks -> itv_map -> itv_map -> itv_map oct_result

val oct_narrow_hc :
  oct_hc_hooks -> oct_state -> oct_state -> oct_state oct_result

val oct_narrow : oct_state -> oct_state -> oct_state oct_result

val oct_forget_var_hc : oct_hc_hooks -> var_id -> oct_state -> oct_state

val oct_forget_var : var_id -> oct_state -> oct_state

val oct_kill_zone_hc : oct_hc_hooks -> zone_id -> oct_state -> oct_state

val oct_kill_zone : zone_id -> oct_state -> oct_state

val oct_kill_zones_hc : oct_hc_hooks -> zone_id list -> oct_state -> oct_state

val oct_kill_zones : zone_id list -> oct_state -> oct_state

val diff_if_one : itv -> itv -> itv or_bottom

val flt_ieee_ltb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ieee_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_ieee_eqb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val inv_truth : truth -> truth

val forward_eq :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth

val forward_le :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth

val forward_lt :
  Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth

val forward_comp :
  Zarith_shim.z -> Zarith_shim.z -> relation -> fval -> fval -> truth

val comparison_range : oct_rel_op -> Zarith_shim.z -> itv

val fval_rel_of_oct_rel : oct_rel_op -> relation

val oct_truth_of_fval_truth : truth -> oct_truth

val eval_rel_op_Z_bool : oct_rel_op -> Zarith_shim.z -> Zarith_shim.z -> bool

val ov_narrow_or_left : oct_val -> oct_val -> oct_val

val oct_eval_add : var_id -> var_id -> var_kind -> oct_state -> oct_val

val oct_eval_sub : var_id -> var_id -> var_kind -> oct_state -> oct_val

val oct_eval_cmp :
  oct_rel_op -> var_id -> var_id -> var_kind -> oct_state -> oct_truth

val oct_infer_var_aux :
  var_kind -> oct_val -> (var_id * diamond) list -> oct_state -> oct_val

val oct_infer_var_interval : var_id -> var_kind -> oct_state -> oct_val

val oct_assume_double_hc :
  oct_hc_hooks -> var_id -> oct_rel_op -> Zarith_shim.z -> oct_state ->
  oct_state oct_result

val oct_assume_rel_hc :
  oct_hc_hooks -> bool -> var_id -> var_id -> operation -> oct_rel_op ->
  Zarith_shim.z -> oct_state -> oct_state oct_result

val oct_assume_rel :
  bool -> var_id -> var_id -> operation -> oct_rel_op -> Zarith_shim.z ->
  oct_state -> oct_state oct_result

val oct_assume_cmp_hc :
  oct_hc_hooks -> bool -> var_id -> var_id -> oct_rel_op -> oct_state ->
  oct_state oct_result

val oct_assume_cmp :
  bool -> var_id -> var_id -> oct_rel_op -> oct_state -> oct_state oct_result

val oct_reduce_from_intervals_aux_hc :
  oct_hc_hooks -> var_kind -> oct_val -> (var_id * diamond) list -> oct_state
  -> oct_state oct_result

val oct_reduce_from_intervals_hc :
  oct_hc_hooks -> var_id -> var_kind -> oct_state -> oct_state oct_result

val oct_reduce_from_intervals :
  var_id -> var_kind -> oct_state -> oct_state oct_result

val oct_assign_unknown_hc : oct_hc_hooks -> var_id -> oct_state -> oct_state

val oct_assign_unknown : var_id -> oct_state -> oct_state

val oct_assign_const_hc :
  oct_hc_hooks -> var_id -> oct_val -> oct_state -> oct_state

val oct_assign_const : var_id -> oct_val -> oct_state -> oct_state

val diamond_self_shift : bool -> bool -> oct_val -> diamond -> diamond

val oct_self_shift_col_hc :
  oct_hc_hooks -> var_id -> bool -> oct_val -> var_id -> oct_map -> oct_map

val oct_self_shift_octs_hc :
  oct_hc_hooks -> var_id -> bool -> oct_val -> oct_state -> oct_map

val oct_assign_self_shift_hc :
  oct_hc_hooks -> var_id -> bool -> oct_val -> oct_state -> oct_state

val oct_assign_self_shift :
  var_id -> bool -> oct_val -> oct_state -> oct_state

val oct_assign_copy_offset_hc :
  oct_hc_hooks -> bool -> var_id -> var_id -> bool -> oct_val -> oct_state ->
  oct_state oct_result

val oct_assign_copy_offset :
  bool -> var_id -> var_id -> bool -> oct_val -> oct_state -> oct_state
  oct_result

val int_min_bound : Zarith_shim.z -> bool -> Zarith_shim.z

val int_max_bound : Zarith_shim.z -> bool -> Zarith_shim.z

val itv_fits_bounds : Zarith_shim.z -> bool -> itv -> bool

val oct_assign_int_checked_hc :
  oct_hc_hooks -> bool -> Zarith_shim.z -> bool -> var_id -> var_id -> bool ->
  Zarith_shim.z -> oct_state -> oct_state oct_result

val oct_assign_int_checked :
  bool -> Zarith_shim.z -> bool -> var_id -> var_id -> bool -> Zarith_shim.z
  -> oct_state -> oct_state oct_result

val ov_scale_int : Zarith_shim.z -> oct_val -> oct_val

val omz_bottom : oct_mzone

val omz_top : oct_mzone

val bit_list_insert :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val bit_list_join :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val bit_ranges_join : bit_ranges -> bit_ranges -> bit_ranges

val bit_list_intersects_one :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  bool

val bit_list_intersects :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val bit_ranges_is_empty : bit_ranges -> bool

val bit_ranges_intersects : bit_ranges -> bit_ranges -> bool

val bit_list_inter_one :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val bit_list_inter :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val bit_ranges_narrow : bit_ranges -> bit_ranges -> bit_ranges

val bit_range_covered :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  bool

val bit_list_subset :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val bit_ranges_subset : bit_ranges -> bit_ranges -> bool

val bit_ranges_normalize : bit_ranges -> bit_ranges option

val omz_map_of_list_hc :
  oct_hc_hooks -> (zone_id * bit_ranges) list -> omz_map

val omz_of_list_hc : oct_hc_hooks -> (zone_id * bit_ranges) list -> oct_mzone

val omz_of_list : (zone_id * bit_ranges) list -> oct_mzone

val omz_map_join_hc : oct_hc_hooks -> omz_map -> omz_map -> omz_map

val omz_join_hc : oct_hc_hooks -> oct_mzone -> oct_mzone -> oct_mzone

val omz_join : oct_mzone -> oct_mzone -> oct_mzone

val omz_map_narrow_hc : oct_hc_hooks -> omz_map -> omz_map -> omz_map

val omz_narrow_hc : oct_hc_hooks -> oct_mzone -> oct_mzone -> oct_mzone

val omz_narrow : oct_mzone -> oct_mzone -> oct_mzone

val omz_map_is_empty : omz_map -> bool

val omz_map_intersects_fast :
  (omz_map -> omz_map -> bool) -> omz_map -> omz_map -> bool

val omz_intersects_hc : oct_hc_hooks -> oct_mzone -> oct_mzone -> bool

val omz_intersects : oct_mzone -> oct_mzone -> bool

val omz_is_included_hc : oct_hc_hooks -> oct_mzone -> oct_mzone -> bool

val omz_is_included : oct_mzone -> oct_mzone -> bool

val vdep_intersects_mzone_hc : oct_hc_hooks -> oct_vdep -> oct_mzone -> bool

val vdeps_list_find : var_id -> oct_vdep list -> oct_vdep option

val vdeps_union_hc : oct_hc_hooks -> vdep_map -> vdep_map -> vdep_map

val vdeps_inter_hc : oct_hc_hooks -> vdep_map -> vdep_map -> vdep_map

val vdeps_is_included_hc : oct_hc_hooks -> vdep_map -> vdep_map -> bool

val rev_add_omz_hc :
  oct_hc_hooks -> var_id -> oct_mzone -> rev_map -> pset -> rev_map * pset

val rev_add_vdep_hc :
  oct_hc_hooks -> oct_vdep -> rev_map -> pset -> rev_map * pset

val rev_remove_omz_hc :
  oct_hc_hooks -> var_id -> oct_mzone -> rev_map -> pset -> rev_map * pset

val rev_remove_vdep_hc :
  oct_hc_hooks -> oct_vdep -> rev_map -> pset -> rev_map * pset

val rev_merge_restrict_hc :
  oct_hc_hooks -> vdep_map -> vdep_map -> vdep_map -> rev_map -> pset ->
  rev_map -> pset -> rev_map * pset

type oct_ext_state = { oes_core : oct_state; oes_modified : oct_mzone;
                       oes_vdeps : vdep_map; oes_rev : rev_map;
                       oes_top_deps : pset }

val oct_ext_top : oct_ext_state

val oct_ext_empty : oct_ext_state

val rev_candidates_for_shape :
  oct_hc_hooks -> 'a1 ptree -> oct_ext_state -> pset

val oct_ext_is_included_hc :
  oct_hc_hooks -> oct_ext_state -> oct_ext_state -> bool

val oct_ext_is_included : oct_ext_state -> oct_ext_state -> bool

val oct_ext_join_hc :
  oct_hc_hooks -> bool -> oct_ext_state -> oct_ext_state -> oct_ext_state

val oct_ext_join : bool -> oct_ext_state -> oct_ext_state -> oct_ext_state

val oct_ext_widen_hc :
  oct_hc_hooks -> bool -> Zarith_shim.z list -> oct_ext_state -> oct_ext_state
  -> oct_ext_state

val oct_ext_widen :
  bool -> Zarith_shim.z list -> oct_ext_state -> oct_ext_state ->
  oct_ext_state

val oct_ext_narrow_hc :
  oct_hc_hooks -> oct_ext_state -> oct_ext_state -> oct_ext_state oct_result

val oct_ext_narrow :
  oct_ext_state -> oct_ext_state -> oct_ext_state oct_result

val oct_ext_remove_var_hc :
  oct_hc_hooks -> var_id -> oct_ext_state -> oct_ext_state

val oct_ext_remove_var : var_id -> oct_ext_state -> oct_ext_state

val oct_ext_register_var_hc :
  oct_hc_hooks -> oct_vdep -> oct_ext_state -> oct_ext_state

val oct_ext_register_var : oct_vdep -> oct_ext_state -> oct_ext_state

val oct_ext_set_interval_hc :
  oct_hc_hooks -> bool -> oct_vdep -> oct_val -> oct_ext_state ->
  oct_ext_state

val oct_ext_set_interval :
  bool -> oct_vdep -> oct_val -> oct_ext_state -> oct_ext_state

val oct_is_redundant :
  bool -> oct_state -> var_id -> var_id -> operation -> oct_val -> bool

val oct_ext_add_rel_hc :
  oct_hc_hooks -> bool -> bool -> oct_vdep option -> oct_vdep option -> var_id
  -> var_id -> operation -> oct_val -> oct_ext_state -> oct_ext_state
  oct_result

val oct_ext_add_rel :
  bool -> bool -> oct_vdep option -> oct_vdep option -> var_id -> var_id ->
  operation -> oct_val -> oct_ext_state -> oct_ext_state oct_result

val oct_ext_kill_mzone_hc :
  oct_hc_hooks -> oct_mzone -> oct_ext_state -> oct_ext_state

val oct_ext_kill_mzone : oct_mzone -> oct_ext_state -> oct_ext_state

val oct_ext_kill_varinfos_hc :
  oct_hc_hooks -> zone_id list -> oct_mzone -> oct_ext_state -> oct_ext_state

val oct_ext_kill_varinfos :
  zone_id list -> oct_mzone -> oct_ext_state -> oct_ext_state

val oct_ext_relate_bases_hc :
  oct_hc_hooks -> pset -> oct_ext_state -> pset option

val omz_bases_subset : oct_mzone -> pset -> bool

val oct_ext_filter_bases_hc :
  oct_hc_hooks -> pset -> oct_ext_state -> oct_ext_state

val oct_ext_reuse_hc :
  oct_hc_hooks -> bool -> oct_ext_state -> oct_ext_state ->
  oct_ext_state * bool

type oct_ctyp =
| OTInt of Zarith_shim.z * Zarith_shim.z * bool * bool
| OTPtr of Zarith_shim.z * Zarith_shim.z * bool * bool
| OTFloat
| OTOther

val oct_ctyp_is_int : oct_ctyp -> bool

val oct_ctyp_is_ptr : oct_ctyp -> bool

val oct_ctyp_is_int_or_ptr : oct_ctyp -> bool

val oct_ctyp_kind : oct_ctyp -> var_kind

val oct_may_overflow : bool -> oct_ctyp -> oct_val -> bool

type oct_unop =
| OUNeg

type oct_binop =
| OBPlusA
| OBMinusA
| OBPlusPI of Zarith_shim.z option
| OBMinusPI of Zarith_shim.z option
| OBMinusPP of Zarith_shim.z option
| OBCmp of oct_rel_op

type oct_cexp =
| OConst of oct_val option * oct_ctyp
| OLval of var_id * oct_val * oct_val option * oct_ctyp
| OUnop of oct_unop * oct_cexp * oct_val option * oct_ctyp
| OBinop of oct_binop * oct_cexp * oct_cexp * oct_val option * oct_ctyp
| OCast of oct_ctyp * oct_cexp * oct_val option

val oct_cexp_val : oct_cexp -> oct_val option

val oct_cexp_typ : oct_cexp -> oct_ctyp

type oct_lin = { ol_var : var_id; ol_sign : bool; ol_coeff : oct_val }

val neg_lin : oct_lin -> oct_lin

type oct_rewritten = { ro_sign : bool; ro_x : var_id; ro_y : var_id;
                       ro_op : operation; ro_val : oct_val }

type oct_constraint = { oc_x : var_id; oc_y : var_id; oc_op : operation;
                        oc_val : oct_val }

val oct_binop_arith_op :
  oct_binop -> (operation * Zarith_shim.z option option) option

val oct_binop_guard : oct_ctyp -> operation -> oct_cexp -> oct_cexp -> bool

val oct_rewrite_exp : oct_cexp -> oct_lin list

val oct_rewrite_binop :
  operation -> oct_cexp -> oct_cexp -> oct_rewritten list

val oct_comparison_range : oct_rel_op -> oct_val

val oct_constraints_from_binop :
  oct_cexp -> operation -> oct_cexp -> oct_val -> oct_constraint list

val ov_contains_zero_int : oct_val -> bool

val oct_make_octagons : oct_cexp -> oct_val -> oct_constraint list

val oct_eval_rewritten : oct_state -> oct_rewritten -> oct_val option

val oct_eval_rewritten_list :
  oct_state -> var_kind -> oct_rewritten list -> oct_val oct_result

val ov_is_zero_int : oct_val -> bool

val oct_eval_cexp : oct_state -> oct_cexp -> oct_val oct_result option

val oct_assign_cexp_hc :
  oct_hc_hooks -> bool -> bool -> var_id -> oct_mzone -> oct_mzone -> oct_val
  option -> oct_cexp -> oct_cexp -> oct_vdep list -> oct_ext_state ->
  oct_ext_state oct_result

val oct_assign_cexp :
  bool -> bool -> var_id -> oct_mzone -> oct_mzone -> oct_val option ->
  oct_cexp -> oct_cexp -> oct_vdep list -> oct_ext_state -> oct_ext_state
  oct_result

val oct_revert_recursion_mzone_hc :
  oct_hc_hooks -> (oct_mzone * oct_mzone) list -> oct_mzone -> oct_mzone

val oct_finalize_recursive_hc :
  oct_hc_hooks -> bool -> (oct_mzone * oct_mzone) list -> oct_ext_state ->
  oct_ext_state -> oct_ext_state

val oct_finalize_recursive :
  bool -> (oct_mzone * oct_mzone) list -> oct_ext_state -> oct_ext_state ->
  oct_ext_state

val api_make_pair : var_id -> var_id -> (var_pair * bool) option

val api_ov_top : var_kind -> oct_val

val api_ov_is_top : oct_val -> bool

val api_ov_kind : oct_val -> var_kind

val api_ov_singleton_int : Zarith_shim.z -> oct_val

val api_ov_range_int : Zarith_shim.z option -> Zarith_shim.z option -> oct_val

val api_ov_singleton_float : flt64 -> oct_val

val api_ov_is_included : oct_val -> oct_val -> bool

val api_ov_join : oct_val -> oct_val -> oct_val

val api_ov_narrow : oct_val -> oct_val -> oct_val oct_result

val api_ov_widen : Zarith_shim.z list -> oct_val -> oct_val -> oct_val

val api_ov_neg : oct_val -> oct_val

val api_ov_add : oct_val -> oct_val -> oct_val

val api_ov_sub : oct_val -> oct_val -> oct_val

val api_ov_apply : operation -> oct_val -> oct_val -> oct_val

val api_diamond_top : var_kind -> diamond

val api_diamond_is_top : diamond -> bool

val api_diamond_make : operation -> oct_val -> diamond

val api_diamond_swap : bool -> diamond -> diamond

val api_diamond_neg : diamond -> diamond

val api_diamond_is_included : diamond -> diamond -> bool

val api_diamond_join : diamond -> diamond -> diamond

val api_diamond_narrow : diamond -> diamond -> diamond oct_result

val api_diamond_widen : Zarith_shim.z list -> diamond -> diamond -> diamond

val api_diamond_from_intervals : oct_val -> oct_val -> diamond

val api_diamond_transitive : diamond -> diamond -> diamond oct_result

val api_oct_top : oct_state

val api_oct_is_top : oct_state -> bool

val api_oct_find : var_pair -> oct_state -> diamond option

val api_itv_find : var_id -> oct_state -> oct_val option

val api_rel_find : var_id -> oct_state -> var_id list

val api_dep_find : var_id -> oct_state -> zone_id list

val api_oct_related_diamonds : var_id -> oct_state -> (var_id * diamond) list

val api_oct_set_interval : var_id -> oct_val -> oct_state -> oct_state

val api_oct_narrow_interval :
  var_id -> oct_val -> oct_state -> oct_state oct_result

val api_oct_set_deps : var_id -> zone_id list -> oct_state -> oct_state

val api_oct_add_diamond :
  bool -> var_id -> var_id -> diamond -> oct_state -> oct_state oct_result

val api_oct_add :
  bool -> var_id -> var_id -> operation -> oct_val -> oct_state -> oct_state
  oct_result

val api_oct_is_included : oct_state -> oct_state -> bool

val api_oct_join : bool -> oct_state -> oct_state -> oct_state

val api_oct_narrow : oct_state -> oct_state -> oct_state oct_result

val api_oct_widen :
  bool -> Zarith_shim.z list -> oct_state -> oct_state -> oct_state

val api_oct_forget_var : var_id -> oct_state -> oct_state

val api_oct_kill_zone : zone_id -> oct_state -> oct_state

val api_oct_kill_zones : zone_id list -> oct_state -> oct_state

val api_oct_eval_add : var_id -> var_id -> var_kind -> oct_state -> oct_val

val api_oct_eval_sub : var_id -> var_id -> var_kind -> oct_state -> oct_val

val api_oct_eval_cmp :
  oct_rel_op -> var_id -> var_id -> var_kind -> oct_state -> oct_truth

val api_oct_infer_var_interval : var_id -> var_kind -> oct_state -> oct_val

val api_oct_assume_rel :
  bool -> var_id -> var_id -> operation -> oct_rel_op -> Zarith_shim.z ->
  oct_state -> oct_state oct_result

val api_oct_assume_cmp :
  bool -> var_id -> var_id -> oct_rel_op -> oct_state -> oct_state oct_result

val api_oct_reduce_from_intervals :
  var_id -> var_kind -> oct_state -> oct_state oct_result

val api_oct_assign_const : var_id -> oct_val -> oct_state -> oct_state

val api_oct_assign_copy_offset :
  bool -> var_id -> var_id -> bool -> oct_val -> oct_state -> oct_state
  oct_result

val api_oct_assign_self_shift :
  var_id -> bool -> oct_val -> oct_state -> oct_state

val api_oct_assign_unknown : var_id -> oct_state -> oct_state

val api_oct_assign_int_checked :
  bool -> Zarith_shim.z -> bool -> var_id -> var_id -> bool -> Zarith_shim.z
  -> oct_state -> oct_state oct_result

val api_ov_scale_int : Zarith_shim.z -> oct_val -> oct_val

val api_omz_bottom : oct_mzone

val api_omz_top : oct_mzone

val api_omz_join : oct_mzone -> oct_mzone -> oct_mzone

val api_omz_narrow : oct_mzone -> oct_mzone -> oct_mzone

val api_omz_intersects : oct_mzone -> oct_mzone -> bool

val api_omz_is_included : oct_mzone -> oct_mzone -> bool

val api_oct_ext_top : oct_ext_state

val api_oct_ext_empty : oct_ext_state

val api_oct_ext_is_included : oct_ext_state -> oct_ext_state -> bool

val api_oct_ext_join : bool -> oct_ext_state -> oct_ext_state -> oct_ext_state

val api_oct_ext_widen :
  bool -> Zarith_shim.z list -> oct_ext_state -> oct_ext_state ->
  oct_ext_state

val api_oct_ext_narrow :
  oct_ext_state -> oct_ext_state -> oct_ext_state oct_result

val api_oct_ext_remove_var : var_id -> oct_ext_state -> oct_ext_state

val api_oct_ext_register_var : oct_vdep -> oct_ext_state -> oct_ext_state

val api_oct_ext_set_interval :
  bool -> oct_vdep -> oct_val -> oct_ext_state -> oct_ext_state

val api_oct_ext_add_rel :
  bool -> bool -> oct_vdep option -> oct_vdep option -> var_id -> var_id ->
  operation -> oct_val -> oct_ext_state -> oct_ext_state oct_result

val api_oct_ext_kill_mzone : oct_mzone -> oct_ext_state -> oct_ext_state

val api_oct_ext_kill_varinfos :
  zone_id list -> oct_mzone -> oct_ext_state -> oct_ext_state

val api_oct_rewrite_exp : oct_cexp -> oct_lin list

val api_oct_rewrite_binop :
  operation -> oct_cexp -> oct_cexp -> oct_rewritten list

val api_oct_make_octagons : oct_cexp -> oct_val -> oct_constraint list

val api_oct_eval_cexp : oct_state -> oct_cexp -> oct_val oct_result option

val api_oct_assign_cexp :
  bool -> bool -> var_id -> oct_mzone -> oct_mzone -> oct_val option ->
  oct_cexp -> oct_cexp -> oct_vdep list -> oct_ext_state -> oct_ext_state
  oct_result

val api_oct_finalize_recursive :
  bool -> (oct_mzone * oct_mzone) list -> oct_ext_state -> oct_ext_state ->
  oct_ext_state

val api_oct_hc_default : oct_hc_hooks

val api_mk_oct_hc_hooks :
  (oct_row -> oct_row) -> (oct_row -> oct_row -> bool) -> (diamond -> diamond
  -> bool) -> (oct_map -> oct_map) -> (oct_map -> oct_map -> bool) -> (itv_map
  -> itv_map) -> (itv_map -> itv_map -> bool) -> (oct_val -> oct_val -> bool)
  -> (pset -> pset) -> (pset -> pset -> bool) -> (pset ptree -> pset ptree) ->
  (pset ptree -> pset ptree -> bool) -> (omz_map -> omz_map) -> (omz_map ->
  omz_map -> bool) -> (bit_ranges -> bit_ranges -> bool) -> (vdep_map ->
  vdep_map) -> (vdep_map -> vdep_map -> bool) -> (oct_vdep -> oct_vdep ->
  bool) -> oct_hc_hooks

val api_ov_eqb : oct_val -> oct_val -> bool

val api_diamond_eqb : diamond -> diamond -> bool

val api_bit_ranges_eqb : bit_ranges -> bit_ranges -> bool

val api_omz_eqb_fast :
  (omz_map -> omz_map -> bool) -> (bit_ranges -> bit_ranges -> bool) ->
  oct_mzone -> oct_mzone -> bool

val api_vdep_eqb_fast :
  (omz_map -> omz_map -> bool) -> (bit_ranges -> bit_ranges -> bool) ->
  oct_vdep -> oct_vdep -> bool

val api_oct_entries : oct_state -> oct_entry list

val api_itv_entries : oct_state -> itv_entry list

val api_ps_empty : pset

val api_ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset

val api_ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset

val api_ps_elements : pset -> Zarith_shim.z list

val api_omz_of_list_hc :
  oct_hc_hooks -> (zone_id * bit_ranges) list -> oct_mzone

val api_omz_of_list : (zone_id * bit_ranges) list -> oct_mzone

val api_omz_join_hc : oct_hc_hooks -> oct_mzone -> oct_mzone -> oct_mzone

val api_omz_narrow_hc : oct_hc_hooks -> oct_mzone -> oct_mzone -> oct_mzone

val api_omz_intersects_hc : oct_hc_hooks -> oct_mzone -> oct_mzone -> bool

val api_omz_is_included_hc : oct_hc_hooks -> oct_mzone -> oct_mzone -> bool

val api_oct_set_interval_hc :
  oct_hc_hooks -> var_id -> oct_val -> oct_state -> oct_state

val api_oct_narrow_interval_hc :
  oct_hc_hooks -> var_id -> oct_val -> oct_state -> oct_state oct_result

val api_oct_set_deps_hc :
  oct_hc_hooks -> var_id -> zone_id list -> oct_state -> oct_state

val api_oct_add_diamond_hc :
  oct_hc_hooks -> bool -> var_id -> var_id -> diamond -> oct_state ->
  oct_state oct_result

val api_oct_add_hc :
  oct_hc_hooks -> bool -> var_id -> var_id -> operation -> oct_val ->
  oct_state -> oct_state oct_result

val api_oct_is_included_hc : oct_hc_hooks -> oct_state -> oct_state -> bool

val api_oct_join_hc :
  oct_hc_hooks -> bool -> oct_state -> oct_state -> oct_state

val api_oct_narrow_hc :
  oct_hc_hooks -> oct_state -> oct_state -> oct_state oct_result

val api_oct_widen_hc :
  oct_hc_hooks -> bool -> Zarith_shim.z list -> oct_state -> oct_state ->
  oct_state

val api_oct_forget_var_hc : oct_hc_hooks -> var_id -> oct_state -> oct_state

val api_oct_kill_zone_hc : oct_hc_hooks -> zone_id -> oct_state -> oct_state

val api_oct_kill_zones_hc :
  oct_hc_hooks -> zone_id list -> oct_state -> oct_state

val api_oct_assume_rel_hc :
  oct_hc_hooks -> bool -> var_id -> var_id -> operation -> oct_rel_op ->
  Zarith_shim.z -> oct_state -> oct_state oct_result

val api_oct_assume_cmp_hc :
  oct_hc_hooks -> bool -> var_id -> var_id -> oct_rel_op -> oct_state ->
  oct_state oct_result

val api_oct_reduce_from_intervals_hc :
  oct_hc_hooks -> var_id -> var_kind -> oct_state -> oct_state oct_result

val api_oct_assign_const_hc :
  oct_hc_hooks -> var_id -> oct_val -> oct_state -> oct_state

val api_oct_assign_copy_offset_hc :
  oct_hc_hooks -> bool -> var_id -> var_id -> bool -> oct_val -> oct_state ->
  oct_state oct_result

val api_oct_assign_self_shift_hc :
  oct_hc_hooks -> var_id -> bool -> oct_val -> oct_state -> oct_state

val api_oct_assign_unknown_hc :
  oct_hc_hooks -> var_id -> oct_state -> oct_state

val api_oct_assign_int_checked_hc :
  oct_hc_hooks -> bool -> Zarith_shim.z -> bool -> var_id -> var_id -> bool ->
  Zarith_shim.z -> oct_state -> oct_state oct_result

val api_oct_ext_is_included_hc :
  oct_hc_hooks -> oct_ext_state -> oct_ext_state -> bool

val api_oct_ext_join_hc :
  oct_hc_hooks -> bool -> oct_ext_state -> oct_ext_state -> oct_ext_state

val api_oct_ext_widen_hc :
  oct_hc_hooks -> bool -> Zarith_shim.z list -> oct_ext_state -> oct_ext_state
  -> oct_ext_state

val api_oct_ext_narrow_hc :
  oct_hc_hooks -> oct_ext_state -> oct_ext_state -> oct_ext_state oct_result

val api_oct_ext_remove_var_hc :
  oct_hc_hooks -> var_id -> oct_ext_state -> oct_ext_state

val api_oct_ext_register_var_hc :
  oct_hc_hooks -> oct_vdep -> oct_ext_state -> oct_ext_state

val api_oct_ext_set_interval_hc :
  oct_hc_hooks -> bool -> oct_vdep -> oct_val -> oct_ext_state ->
  oct_ext_state

val api_oct_ext_add_rel_hc :
  oct_hc_hooks -> bool -> bool -> oct_vdep option -> oct_vdep option -> var_id
  -> var_id -> operation -> oct_val -> oct_ext_state -> oct_ext_state
  oct_result

val api_oct_ext_kill_mzone_hc :
  oct_hc_hooks -> oct_mzone -> oct_ext_state -> oct_ext_state

val api_oct_ext_kill_varinfos_hc :
  oct_hc_hooks -> zone_id list -> oct_mzone -> oct_ext_state -> oct_ext_state

val api_oct_assign_cexp_hc :
  oct_hc_hooks -> bool -> bool -> var_id -> oct_mzone -> oct_mzone -> oct_val
  option -> oct_cexp -> oct_cexp -> oct_vdep list -> oct_ext_state ->
  oct_ext_state oct_result

val api_oct_finalize_recursive_hc :
  oct_hc_hooks -> bool -> (oct_mzone * oct_mzone) list -> oct_ext_state ->
  oct_ext_state -> oct_ext_state

val api_oct_ext_relate_bases_hc :
  oct_hc_hooks -> pset -> oct_ext_state -> pset option

val api_oct_ext_filter_bases_hc :
  oct_hc_hooks -> pset -> oct_ext_state -> oct_ext_state

val api_oct_ext_reuse_hc :
  oct_hc_hooks -> bool -> oct_ext_state -> oct_ext_state ->
  oct_ext_state * bool

val api_vdeps_list_find : var_id -> oct_vdep list -> oct_vdep option
