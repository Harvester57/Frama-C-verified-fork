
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
 end

module Coq_Pos :
 sig
  type mask = Pos.mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg
 end

module Z :
 sig
 end

module Coq_Z :
 sig
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val find : ('a1 -> bool) -> 'a1 list -> 'a1 option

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

val pair_compare : var_pair -> var_pair -> int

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

type oct_entry = { oe_pair : var_pair; oe_diamond : diamond }

type itv_entry = { ie_var : var_id; ie_val : oct_val }

type rel_entry = { re_var : var_id; re_adj : var_id list }

type dep_entry = { de_var : var_id; de_zones : zone_id list }

type oct_state = { os_octs : oct_entry list; os_itvs : itv_entry list;
                   os_rels : rel_entry list; os_deps : dep_entry list }

val z_mem : Zarith_shim.z -> Zarith_shim.z list -> bool

val oct_find_aux : var_pair -> oct_entry list -> diamond option

val oct_find : var_pair -> oct_state -> diamond option

val itv_find_aux : var_id -> itv_entry list -> oct_val option

val itv_find : var_id -> oct_state -> oct_val option

val rel_find_aux : var_id -> rel_entry list -> var_id list

val rel_find : var_id -> oct_state -> var_id list

val dep_find_aux : var_id -> dep_entry list -> zone_id list

val dep_find : var_id -> oct_state -> zone_id list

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

val z_insert : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val z_union : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val z_sort_dedup : Zarith_shim.z list -> Zarith_shim.z list

val rel_add_edge : var_id -> var_id -> rel_entry list -> rel_entry list

val rels_from_octs_acc : oct_entry list -> rel_entry list -> rel_entry list

val rels_from_octs : oct_entry list -> rel_entry list

val oct_insert : var_pair -> diamond -> oct_entry list -> oct_entry list

val itv_insert : var_id -> oct_val -> itv_entry list -> itv_entry list

val itv_remove : var_id -> itv_entry list -> itv_entry list

val dep_insert : var_id -> zone_id list -> dep_entry list -> dep_entry list

val dep_remove : var_id -> dep_entry list -> dep_entry list

val dep_union_aux : dep_entry list -> dep_entry list -> dep_entry list

val oct_top : oct_state

val oct_is_top : oct_state -> bool

val oct_set_interval : var_id -> oct_val -> oct_state -> oct_state

val oct_narrow_interval :
  var_id -> oct_val -> oct_state -> oct_state oct_result

val oct_set_deps : var_id -> zone_id list -> oct_state -> oct_state

val oct_add_diamond_nosat :
  var_pair -> diamond -> oct_state -> oct_state oct_result

val oct_related_diamonds_aux :
  var_id -> var_id list -> oct_state -> (var_id * diamond) list

val oct_related_diamonds : var_id -> oct_state -> (var_id * diamond) list

val oct_saturate_list :
  var_id -> diamond -> (var_id * diamond) list -> oct_state -> oct_state
  oct_result

val oct_add_diamond :
  bool -> var_id -> var_id -> diamond -> oct_state -> oct_state oct_result

val oct_add :
  bool -> var_id -> var_id -> operation -> oct_val -> oct_state -> oct_state
  oct_result

val oct_octs_included : oct_state -> oct_entry list -> bool

val oct_itvs_included : oct_state -> itv_entry list -> bool

val oct_is_included : oct_state -> oct_state -> bool

val infer_diamond_opt : var_pair -> oct_state -> diamond option

val merge_octs_join_like :
  (diamond -> diamond -> diamond) -> bool -> oct_state -> oct_state ->
  oct_entry list -> oct_entry list -> oct_entry list

val merge_itvs_join_like :
  (oct_val -> oct_val -> oct_val) -> itv_entry list -> itv_entry list ->
  itv_entry list

val oct_join : bool -> oct_state -> oct_state -> oct_state

val oct_widen :
  bool -> Zarith_shim.z list -> oct_state -> oct_state -> oct_state

val merge_octs_narrow :
  oct_entry list -> oct_entry list -> oct_entry list oct_result

val merge_itvs_narrow :
  itv_entry list -> itv_entry list -> itv_entry list oct_result

val oct_narrow : oct_state -> oct_state -> oct_state oct_result

val oct_forget_var : var_id -> oct_state -> oct_state

val oct_kill_zone : zone_id -> oct_state -> oct_state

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

val oct_assume_double :
  var_id -> oct_rel_op -> Zarith_shim.z -> oct_state -> oct_state oct_result

val oct_assume_rel :
  bool -> var_id -> var_id -> operation -> oct_rel_op -> Zarith_shim.z ->
  oct_state -> oct_state oct_result

val oct_assume_cmp :
  bool -> var_id -> var_id -> oct_rel_op -> oct_state -> oct_state oct_result

val oct_reduce_from_intervals_aux :
  var_kind -> oct_val -> (var_id * diamond) list -> oct_state -> oct_state
  oct_result

val oct_reduce_from_intervals :
  var_id -> var_kind -> oct_state -> oct_state oct_result

val oct_assign_unknown : var_id -> oct_state -> oct_state

val oct_assign_const : var_id -> oct_val -> oct_state -> oct_state

val diamond_self_shift : bool -> bool -> oct_val -> diamond -> diamond

val oct_self_shift_entry : var_id -> bool -> oct_val -> oct_entry -> oct_entry

val oct_assign_self_shift :
  var_id -> bool -> oct_val -> oct_state -> oct_state

val oct_assign_copy_offset :
  bool -> var_id -> var_id -> bool -> oct_val -> oct_state -> oct_state
  oct_result

val int_min_bound : Zarith_shim.z -> bool -> Zarith_shim.z

val int_max_bound : Zarith_shim.z -> bool -> Zarith_shim.z

val itv_fits_bounds : Zarith_shim.z -> bool -> itv -> bool

val oct_assign_int_checked :
  bool -> Zarith_shim.z -> bool -> var_id -> var_id -> bool -> Zarith_shim.z
  -> oct_state -> oct_state oct_result

val ov_scale_int : Zarith_shim.z -> oct_val -> oct_val

type bit_ranges = (Zarith_shim.z * Zarith_shim.z) list option

type oct_mzone =
| OMZTop
| OMZMap of (zone_id * bit_ranges) list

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

val omz_map_join :
  (zone_id * bit_ranges) list -> (zone_id * bit_ranges) list ->
  (zone_id * bit_ranges) list

val omz_join : oct_mzone -> oct_mzone -> oct_mzone

val omz_map_narrow :
  (zone_id * bit_ranges) list -> (zone_id * bit_ranges) list ->
  (zone_id * bit_ranges) list

val omz_narrow : oct_mzone -> oct_mzone -> oct_mzone

val omz_map_is_empty : (zone_id * bit_ranges) list -> bool

val omz_map_intersects :
  (zone_id * bit_ranges) list -> (zone_id * bit_ranges) list -> bool

val omz_intersects : oct_mzone -> oct_mzone -> bool

val omz_map_is_included :
  (zone_id * bit_ranges) list -> (zone_id * bit_ranges) list -> bool

val omz_is_included : oct_mzone -> oct_mzone -> bool

val omz_bases : oct_mzone -> zone_id list

type oct_vdep = { vd_var : var_id; vd_data : oct_mzone;
                  vd_indirect : oct_mzone }

val vdep_all_zone : oct_vdep -> oct_mzone

val vdep_intersects_mzone : oct_vdep -> oct_mzone -> bool

val vdeps_find : var_id -> oct_vdep list -> oct_vdep option

val vdeps_add : oct_vdep -> oct_vdep list -> oct_vdep list

val vdeps_remove : var_id -> oct_vdep list -> oct_vdep list

val vdeps_union : oct_vdep list -> oct_vdep list -> oct_vdep list

val zlist_merge : var_id list -> var_id list -> var_id list

val active_vars_in_core : oct_state -> var_id list

val vdeps_restrict : var_id list -> oct_vdep list -> oct_vdep list

val vdeps_is_included : oct_vdep list -> oct_vdep list -> bool

type oct_ext_state = { oes_core : oct_state; oes_modified : oct_mzone;
                       oes_vdeps : oct_vdep list }

val oct_ext_top : oct_ext_state

val oct_ext_empty : oct_ext_state

val oct_ext_is_included : oct_ext_state -> oct_ext_state -> bool

val oct_ext_join : bool -> oct_ext_state -> oct_ext_state -> oct_ext_state

val oct_ext_widen :
  bool -> Zarith_shim.z list -> oct_ext_state -> oct_ext_state ->
  oct_ext_state

val oct_ext_narrow :
  oct_ext_state -> oct_ext_state -> oct_ext_state oct_result

val oct_ext_remove_var : var_id -> oct_ext_state -> oct_ext_state

val oct_ext_register_var : oct_vdep -> oct_ext_state -> oct_ext_state

val oct_ext_set_interval :
  bool -> oct_vdep -> oct_val -> oct_ext_state -> oct_ext_state

val oct_is_redundant :
  bool -> oct_state -> var_id -> var_id -> operation -> oct_val -> bool

val oct_ext_add_rel :
  bool -> bool -> oct_vdep option -> oct_vdep option -> var_id -> var_id ->
  operation -> oct_val -> oct_ext_state -> oct_ext_state oct_result

val oct_ext_kill_mzone : oct_mzone -> oct_ext_state -> oct_ext_state

val oct_ext_kill_varinfos :
  zone_id list -> oct_mzone -> oct_ext_state -> oct_ext_state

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

val oct_assign_cexp :
  bool -> bool -> var_id -> oct_mzone -> oct_mzone -> oct_val option ->
  oct_cexp -> oct_cexp -> oct_vdep list -> oct_ext_state -> oct_ext_state
  oct_result

val oct_revert_recursion_mzone :
  (oct_mzone * oct_mzone) list -> oct_mzone -> oct_mzone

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
