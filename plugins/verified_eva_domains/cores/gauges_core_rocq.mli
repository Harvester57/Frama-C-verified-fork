
val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2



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
  val to_nat : Zarith_shim.z -> int

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val hd : 'a1 -> 'a1 list -> 'a1

val tl : 'a1 list -> 'a1 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

val option_map0 : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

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

val inject_singleton : Zarith_shim.z -> itv

val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val rem_is_included :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val is_included : itv -> itv -> bool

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

val pt_cardinal : 'a1 ptree -> int

val pt_to_list_acc :
  'a1 ptree -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

val pt_to_list : 'a1 ptree -> (Zarith_shim.z * 'a1) list

val pt_generic_merge_hc :
  ('a3 ptree -> 'a3 ptree) -> ('a1 ptree -> 'a2 ptree -> 'a3 ptree option) ->
  ('a1 ptree -> 'a3 ptree) -> ('a2 ptree -> 'a3 ptree) -> (Zarith_shim.z ->
  'a1 -> 'a2 -> 'a3 option) -> 'a1 ptree -> 'a2 ptree -> 'a3 ptree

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

val pt_equal :
  ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 ->
  bool) -> 'a1 ptree -> 'a1 ptree -> bool

type pset = unit ptree

val ps_empty : pset

val ps_is_empty : pset -> bool

val ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset

val ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset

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

val neg : itv -> itv

val add : itv -> itv -> itv

val sub : itv -> itv -> itv

val scale : Zarith_shim.z -> itv -> itv

type base_id = Zarith_shim.z

val base_null : base_id

type loop_id = Zarith_shim.z

type base_id0 = base_id

val base_null0 : base_id0

type 'a amap = 'a ptree

val am_empty : 'a1 amap

val am_find : base_id0 -> 'a1 amap -> 'a1 option

val am_remove_hc :
  ('a1 ptree -> 'a1 ptree) -> base_id0 -> 'a1 amap -> 'a1 amap

val am_add_hc :
  ('a1 ptree -> 'a1 ptree) -> base_id0 -> 'a1 -> 'a1 amap -> 'a1 amap

val am_to_list : 'a1 amap -> (base_id0 * 'a1) list

type gbounds = { gb_lo : Zarith_shim.z option; gb_hi : Zarith_shim.z option }

val opt2 : ('a1 -> 'a1 -> 'a1) -> 'a1 option -> 'a1 option -> 'a1 option

val opt_z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val gb_zero : gbounds

val gb_singleton : Zarith_shim.z -> gbounds

val gb_inject_range : Zarith_shim.z -> Zarith_shim.z -> gbounds

val gb_enlarge : Zarith_shim.z -> gbounds -> gbounds

val gb_lift :
  (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> (Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z) -> gbounds -> gbounds -> gbounds

val gb_equal : gbounds -> gbounds -> bool

val gb_is_included : gbounds -> gbounds -> bool

val gb_delta : gbounds -> gbounds -> gbounds

val gb_join : gbounds -> gbounds -> gbounds

val gb_add : gbounds -> gbounds -> gbounds

val gb_narrow : gbounds -> gbounds -> gbounds option

val gb_succ : gbounds -> gbounds

val gb_neg : gbounds -> gbounds

val gb_mul_ct : Zarith_shim.z -> gbounds -> gbounds

val gb_mul_inf : Zarith_shim.z option -> Zarith_shim.z option

val gb_mul : gbounds -> gbounds -> gbounds

val gb_widen : Zarith_shim.z option -> gbounds -> gbounds -> gbounds

val gb_to_itv : gbounds -> itv

val gb_from_itv : itv -> gbounds

type gb_sign =
| GSContainsZero
| GSPositive of Zarith_shim.z * Zarith_shim.z option
| GSNegative of Zarith_shim.z option * Zarith_shim.z

val gb_classify_sign : gbounds -> gb_sign

val div_towards_minus_infty : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val div_towards_plus_infty : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val gb_backward_nb : gbounds -> gbounds -> gbounds

type gval = { gv_base : base_id0; gv_itv : itv }

val gv_add : gval -> gval -> gval option

val gv_neg : gval -> gval option

val gv_scale : Zarith_shim.z -> gval -> gval option

val gv_shift : gval -> gbounds -> gval

val gv_project_int : gval -> Zarith_shim.z option

type gauges_hc_hooks = { gh_mv_intern : (gval ptree -> gval ptree);
                         gh_mv_fast_eq : (gval ptree -> gval ptree -> bool);
                         gh_gv_fast_eq : (gval -> gval -> bool);
                         gh_mc_intern : (gbounds ptree -> gbounds ptree);
                         gh_mc_fast_eq : (gbounds ptree -> gbounds ptree ->
                                         bool);
                         gh_gb_fast_eq : (gbounds -> gbounds -> bool) }

type iter_info =
| PreciseIteration of Zarith_shim.z
| MultipleIterations of gbounds * gbounds amap

type gstate = { gs_mv : gval amap; gs_loops : (loop_id * iter_info) list }

val coeff_of : base_id0 -> iter_info -> gbounds

val nb_of : iter_info -> gbounds

val coeffs_of : base_id0 -> (loop_id * iter_info) list -> gbounds list

type gauge = { g_ct : gval; g_coeffs : gbounds list }

val coeffs_map2 :
  (gbounds -> gbounds -> gbounds) -> gbounds list -> gbounds list -> gbounds
  list

val gauge_ct : gval -> gauge

val gauge_neg : gauge -> gauge option

val gauge_mul_ct : Zarith_shim.z -> gauge -> gauge option

val gauge_mul : gauge -> gauge -> gauge option

val gauge_add : gauge -> gauge -> gauge option

val gauge_sub : gauge -> gauge -> gauge option

val g_empty : gstate

val g_top : gstate -> gstate

val g_extract_gauge : gstate -> base_id0 -> gauge option

val g_eval_shift : (loop_id * iter_info) list -> gbounds list -> gbounds

val g_eval_gauge : gstate -> gauge -> gval

val g_store_coeffs_hc :
  gauges_hc_hooks -> base_id0 -> (loop_id * iter_info) list -> gbounds list ->
  (loop_id * iter_info) list option

val g_store_gauge_hc :
  gauges_hc_hooks -> base_id0 -> gauge -> gstate -> gstate option

val g_kill_base_hc : gauges_hc_hooks -> base_id0 -> gstate -> gstate

val g_kill_pset_hc : gauges_hc_hooks -> pset -> gstate -> gstate

val pt_forall : ('a1 -> bool) -> 'a1 ptree -> bool

val gv_eqb : gval -> gval -> bool

val gv_join_same : gval -> gval -> gval option

val gv_join_same_idem : gval -> gval -> gval option

val mv_join_same_hc : gauges_hc_hooks -> gval amap -> gval amap -> gval amap

val gv_widen : Zarith_shim.z list -> gval -> gval -> gval option

val gv_widen_idem : Zarith_shim.z list -> gval -> gval -> gval option

val mv_widen_hc :
  gauges_hc_hooks -> Zarith_shim.z list -> gval amap -> gval amap -> gval amap

val gv_is_included : gval -> gval -> bool

val gv_is_included_refl_b : gval -> gval -> bool

val mv_is_included_hc : gauges_hc_hooks -> gval amap -> gval amap -> bool

val mv_equal_hc : gauges_hc_hooks -> gval amap -> gval amap -> bool

val mc_merge_hc :
  gauges_hc_hooks -> (gbounds -> gbounds -> gbounds) -> gbounds amap ->
  gbounds amap -> gbounds amap

val mc_join_hc :
  gauges_hc_hooks -> gbounds amap -> gbounds amap -> gbounds amap

val mc_widen_hc :
  gauges_hc_hooks -> gbounds amap -> gbounds amap -> gbounds amap

val mc_is_included_hc :
  gauges_hc_hooks -> gbounds amap -> gbounds amap -> bool

val mc_equal_hc : gauges_hc_hooks -> gbounds amap -> gbounds amap -> bool

val mc_restrict_hc :
  gauges_hc_hooks -> 'a1 amap -> gbounds amap -> gbounds amap

val delta_mv_hc : gauges_hc_hooks -> gval amap -> gval amap -> gbounds amap

val gv_minus_bounds : gval -> gbounds -> gval

val mv_minus_mc_hc : gauges_hc_hooks -> gval amap -> gbounds amap -> gval amap

val mv_forget_hc :
  gauges_hc_hooks -> gbounds -> gval amap -> gbounds amap -> gval amap

type gloops = (loop_id * iter_info) list

val g_enter_loop : loop_id -> gstate -> gstate

val g_inc_hc : gauges_hc_hooks -> gstate -> gstate option

val g_leave_loop_hc : gauges_hc_hooks -> loop_id -> gstate -> gstate option

val remove_coeffs_nat_hc :
  gauges_hc_hooks -> gbounds amap -> int -> gval amap -> gval amap

val remove_coeffs_hc :
  gauges_hc_hooks -> gbounds amap -> Zarith_shim.z -> gval amap -> gval amap

val restrict_ii_hc : gauges_hc_hooks -> gval amap -> iter_info -> iter_info

val restrict_hc : gauges_hc_hooks -> gval amap -> gloops -> gloops

val join_consecutive_lambda_hc :
  gauges_hc_hooks -> Zarith_shim.z -> gval amap -> gval amap -> (gbounds
  amap * gval amap) * gval amap

val join_same_lambda_hc :
  gauges_hc_hooks -> gval amap -> gval amap -> gval amap

val join_head_hc :
  gauges_hc_hooks -> bool -> iter_info -> iter_info -> gval amap -> gval amap
  -> bool -> ((gval amap * gval amap) * iter_info) * bool

val join_iterations_gen_hc :
  gauges_hc_hooks -> bool -> gval amap -> gloops -> gval amap -> gloops ->
  (((gval amap * gval amap) * gloops) * bool) option

val g_join_gen_hc :
  gauges_hc_hooks -> bool -> gstate -> gstate -> gstate option

val g_join_hc : gauges_hc_hooks -> gstate -> gstate -> gstate option

val ii_is_included_hc : gauges_hc_hooks -> iter_info -> iter_info -> bool

val loops_is_included_hc : gauges_hc_hooks -> gloops -> gloops -> bool

val g_is_included_hc : gauges_hc_hooks -> gstate -> gstate -> bool

val iter_info_eqb_hc : gauges_hc_hooks -> iter_info -> iter_info -> bool

val nb_widen : bool -> gbounds -> gbounds -> gbounds

val widen_ii_hc :
  gauges_hc_hooks -> bool -> iter_info -> iter_info -> iter_info

val widen_l_hc :
  gauges_hc_hooks -> loop_id -> bool -> gloops -> gloops -> gloops

val g_widen_gen_hc :
  gauges_hc_hooks -> bool -> Zarith_shim.z list -> loop_id -> gstate -> gstate
  -> gstate option

val g_widen_hc :
  gauges_hc_hooks -> loop_id -> gstate -> gstate -> gstate option

val g_narrow : gstate -> gstate -> gstate

type gtyp =
| GTInt of Zarith_shim.z * bool
| GTPtr
| GTOther

type gconfig = { cfg_signed_overflow : bool; cfg_unsigned_overflow : 
                 bool; cfg_ptr_bits : Zarith_shim.z }

val cfg_overflow_alarm : gconfig -> bool -> bool

val gtyp_range : gconfig -> gtyp -> (Zarith_shim.z * bool) option

type gbinop =
| GPlusA
| GMinusA
| GMult
| GPlusPI of Zarith_shim.z
| GMinusPI of Zarith_shim.z

type gexp =
| GELeaf of gtyp * gval option
| GEVar of gtyp * gval option * base_id0
| GECast of gtyp * gval option * gexp
| GENeg of gtyp * gval option * gexp
| GEBin of gtyp * gval option * gbinop * gexp * gexp

val gexp_typ : gexp -> gtyp

val gexp_oracle : gexp -> gval option

val gt_range_lo : Zarith_shim.z -> bool -> Zarith_shim.z

val gt_range_hi : Zarith_shim.z -> bool -> Zarith_shim.z

val gt_range_itv : Zarith_shim.z -> bool -> itv

val gt_bind : 'a1 option -> ('a1 -> 'a2 option) -> 'a2 option

val gt_fallback : gval option -> gauge option -> gauge option

val g_coeffs_truncated :
  base_id0 -> (loop_id * iter_info) list -> gbounds list

val g_gauge_from_state_upstream : gstate -> base_id0 -> gauge option

val gt_is_ptr_typ : gtyp -> bool

val gt_keeps_ptr : gconfig -> gtyp -> bool

val gt_fits_skip : bool -> gconfig -> bool -> gtyp -> bool -> bool

val gt_fits_check :
  bool -> gconfig -> gstate -> bool -> gtyp -> Zarith_shim.z -> bool -> gauge
  -> gauge option

val g_fits_gen :
  bool -> gconfig -> gstate -> bool -> gtyp -> gauge -> gauge option

val g_binop_gauge : gbinop -> gauge -> gauge -> gauge option

val g_translate_gen : bool -> gconfig -> gstate -> gexp -> gauge option

type gdest =
| GDVar of base_id0
| GDBases of base_id0 list
| GDTop

val g_kill_list_hc : gauges_hc_hooks -> base_id0 list -> gstate -> gstate

val g_assign_gen_hc :
  gauges_hc_hooks -> bool -> gconfig -> gstate -> gdest -> gexp -> gstate

val g_assign_hc :
  gauges_hc_hooks -> gconfig -> gstate -> gdest -> gexp -> gstate

val g_eval_var : gstate -> base_id0 -> gval option

type gbackward =
| GBNone
| GBBottom
| GBReduced of gstate

val gt_nz_coeff : base_id0 -> iter_info -> (gbounds * gbounds) option

val g_gather :
  base_id0 -> (loop_id * iter_info) list -> ((loop_id * gbounds) * gbounds)
  list

val g_replace_nb :
  loop_id -> gbounds -> (loop_id * iter_info) list -> (loop_id * iter_info)
  list

val gt_single : 'a1 list -> 'a1 option

val g_backward_loop : gstate -> base_id0 -> gval -> gbackward

val g_assume : gstate -> base_id0 -> gval -> gstate option

val g_bind_arg_hc :
  gauges_hc_hooks -> base_id0 -> gval option -> gstate -> gstate

val g_bind_args_hc :
  gauges_hc_hooks -> (base_id0 * gval option) list -> gstate -> gstate

val g_start_call_hc :
  gauges_hc_hooks -> (base_id0 * gval option) list -> gstate

val canon_gstate : gstate -> gstate

type gstate_ext =
| GSTop
| GSVal of gstate

val gauges_ext_top : gstate_ext

val gauges_ext_empty : gstate_ext

val gauges_wrap : gstate -> gstate_ext

val gauges_wrap_opt : gstate option -> gstate_ext

val gauges_is_included_checked_hc :
  gauges_hc_hooks -> gstate_ext -> gstate_ext -> bool

val gauges_join_checked_hc :
  gauges_hc_hooks -> gstate_ext -> gstate_ext -> gstate_ext

val gauges_widen_checked_hc :
  gauges_hc_hooks -> loop_id -> gstate_ext -> gstate_ext -> gstate_ext

val gauges_narrow_checked : gstate_ext -> gstate_ext -> gstate_ext

val gauges_enter_loop_checked : loop_id -> gstate_ext -> gstate_ext * bool

val gauges_inc_checked_hc : gauges_hc_hooks -> gstate_ext -> gstate_ext

val gauges_leave_loop_checked_hc :
  gauges_hc_hooks -> loop_id -> gstate_ext -> gstate_ext

val gauges_kill_bases_checked_hc :
  gauges_hc_hooks -> base_id0 list -> gstate_ext -> gstate_ext

val gauges_kill_pset_checked_hc :
  gauges_hc_hooks -> pset -> gstate_ext -> gstate_ext

val gauges_top_preserve_loops : gstate_ext -> gstate_ext

val gauges_eval_var_checked : gstate_ext -> base_id0 -> gval option

val gauges_assume_checked :
  gstate_ext -> base_id0 -> gval -> gstate_ext option

val gauges_start_call_checked_hc :
  gauges_hc_hooks -> (base_id0 * gval option) list -> gstate_ext

val gauges_gv_make_checked : bool -> base_id0 -> itv -> gval option

type gauge_cbinop =
| GCPlusA
| GCMinusA
| GCMult
| GCPlusPI of Zarith_shim.z option
| GCMinusPI of Zarith_shim.z option

type gauge_cexp =
| GCLeaf of gtyp * gval option
| GCVar of gtyp * gval option * base_id0
| GCCast of gtyp * gval option * gauge_cexp
| GCNeg of gval option * gauge_cexp
| GCBin of gtyp * gval option * gauge_cbinop * gauge_cexp * gauge_cexp

val lower_gauge_cexp : gauge_cexp -> gexp

val gauges_assign_cexp_hc :
  gauges_hc_hooks -> gconfig -> gstate_ext -> gdest -> gauge_cexp ->
  gstate_ext

val api_gb_equal : gbounds -> gbounds -> bool

val api_gv_base : gval -> base_id0

val api_gv_itv : gval -> itv

val api_state_values : gstate -> (base_id0 * gval) list

val api_state_loops : gstate -> (loop_id * iter_info) list

val api_config_make : bool -> bool -> Zarith_shim.z -> gconfig

val api_typ_int : Zarith_shim.z -> bool -> gtyp

val api_typ_ptr : gtyp

val api_typ_other : gtyp

val api_dest_var : base_id0 -> gdest

val api_dest_bases : base_id0 list -> gdest

val api_dest_top : gdest

val api_gauges_ext_top : gstate_ext

val api_gauges_ext_empty : gstate_ext

val api_gauges_narrow_checked : gstate_ext -> gstate_ext -> gstate_ext

val api_gauges_enter_loop_checked : loop_id -> gstate_ext -> gstate_ext * bool

val api_gauges_top_preserve_loops : gstate_ext -> gstate_ext

val api_gauges_gv_make_checked : bool -> base_id0 -> itv -> gval option

val api_mk_gauges_hc_hooks :
  (gval ptree -> gval ptree) -> (gval ptree -> gval ptree -> bool) -> (gval ->
  gval -> bool) -> (gbounds ptree -> gbounds ptree) -> (gbounds ptree ->
  gbounds ptree -> bool) -> (gbounds -> gbounds -> bool) -> gauges_hc_hooks

val api_gv_eqb : gval -> gval -> bool

val api_mc_cardinal : gbounds amap -> int

val api_ps_empty : pset

val api_ps_of_list_hc : (pset -> pset) -> base_id0 list -> pset

val api_gauges_is_included_checked_hc :
  gauges_hc_hooks -> gstate_ext -> gstate_ext -> bool

val api_gauges_inc_checked_hc : gauges_hc_hooks -> gstate_ext -> gstate_ext

val api_gauges_leave_loop_checked_hc :
  gauges_hc_hooks -> loop_id -> gstate_ext -> gstate_ext

val api_gauges_kill_bases_checked_hc :
  gauges_hc_hooks -> base_id0 list -> gstate_ext -> gstate_ext

val api_gauges_kill_pset_checked_hc :
  gauges_hc_hooks -> pset -> gstate_ext -> gstate_ext

val api_gauges_start_call_checked_hc :
  gauges_hc_hooks -> (base_id0 * gval option) list -> gstate_ext

val api_gauges_join_checked_hc_fast :
  gauges_hc_hooks -> (gstate_ext -> gstate_ext -> bool) -> gstate_ext ->
  gstate_ext -> gstate_ext

val api_gauges_widen_checked_hc_fast :
  gauges_hc_hooks -> (gstate_ext -> gstate_ext -> bool) -> loop_id ->
  gstate_ext -> gstate_ext -> gstate_ext

val gauges_assume_list :
  gstate_ext -> (base_id0 * gval) list -> gstate_ext option

val api_gauges_assume_list :
  gstate_ext -> (base_id0 * gval) list -> gstate_ext option

val api_gauges_assign_cexp_after_assume_hc :
  gauges_hc_hooks -> gconfig -> gstate_ext -> (base_id0 * gval) list -> gdest
  -> gauge_cexp -> gstate_ext option

val api_gauges_eval_opt_var : gstate_ext -> base_id0 option -> gval option
