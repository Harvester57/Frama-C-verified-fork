
val xorb : bool -> bool -> bool

val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



module Nat :
 sig
  val leb : int -> int -> bool

  val min : int -> int -> int
 end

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

module N :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Z :
 sig
  val to_nat : Zarith_shim.z -> int

  val of_nat : int -> Zarith_shim.z

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val repeat : 'a1 -> int -> 'a1 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val wg_cabs : Zarith_shim.z -> Zarith_shim.z

val wg_pow_int_ok : Zarith_shim.z -> Zarith_shim.z -> bool

val wg_pow_int : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val wg_sqrt_lin1_ok : Zarith_shim.z -> Zarith_shim.z -> bool

val wg_sqrt_lin0_ok : Zarith_shim.z -> Zarith_shim.z -> bool

val wg_arctrig_domain_ok : Zarith_shim.z -> Zarith_shim.z -> bool

val to_uint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val to_sint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val is_uintb : Zarith_shim.z -> Zarith_shim.z -> bool

val encode_uint_bytes : int -> Zarith_shim.z -> Zarith_shim.z list

val encode_sint_bytes : int -> Zarith_shim.z -> Zarith_shim.z list

val decode_le_raw : Zarith_shim.z list -> Zarith_shim.z

val decode_uint_bytes : int -> Zarith_shim.z list -> Zarith_shim.z

val decode_sint_bytes : int -> Zarith_shim.z list -> Zarith_shim.z

val encode_init_bytes : int -> bool -> bool list

val wg_float_encode_decode_guard_upstream :
  Zarith_shim.z -> Zarith_shim.z -> bool

val wg_float_encode_decode_guard_fixed :
  Zarith_shim.z -> Zarith_shim.z -> bool

type ref_access =
| RANone
| RARef
| RAArray
| RAValue
| RAAddr

val ra_rank : ref_access -> int

val ra_cup : ref_access -> ref_access -> ref_access

val ra_eqb : ref_access -> ref_access -> bool

type fn_usage_info = { fn_id : int; fn_code_usage : (int * ref_access) list;
                       fn_spec_globals : (int * ref_access) list;
                       fn_callees : int list }

val lookup_ra : int -> (int * ref_access) list -> ref_access

val find_fn : int -> fn_usage_info list -> fn_usage_info option

type usage_map = int -> int -> ref_access

val callee_contrib :
  fn_usage_info list -> usage_map -> int -> int -> ref_access

val propagate_spec_once : fn_usage_info list -> usage_map -> usage_map

val refusage_init_spec_only : fn_usage_info list -> usage_map

val refusage_upstream_once : fn_usage_info list -> usage_map

val iterate_prop : int -> fn_usage_info list -> usage_map -> usage_map

val tu_global_addrof : fn_usage_info list -> int -> ref_access

val refusage_fixed : fn_usage_info list -> usage_map

type var_place =
| VP_CVAL
| VP_HEAP

val place_of_access : ref_access -> var_place

val prog_288 : fn_usage_info list

type arg_model =
| AMLocVar of int
| AMValVar of int
| AMEmpty

val arg_e_value : arg_model -> (int * ref_access) list

val arg_load : arg_model -> (int * ref_access) list

val wg_refusage_param_upstream :
  ref_access -> arg_model -> (int * ref_access) list

val wg_refusage_param_fixed :
  ref_access -> arg_model -> (int * ref_access) list

type vset_atom =
| VSEmpty
| VSSingle of Zarith_shim.z
| VSRange of Zarith_shim.z option * Zarith_shim.z option
| VSDescr of (Zarith_shim.z * bool) list

val vset_is_empty_fixed : vset_atom -> bool

val vset_is_empty_upstream : vset_atom -> bool

type ptr_seg = { ps_base : Zarith_shim.z; ps_lo : Zarith_shim.z;
                 ps_hi : Zarith_shim.z }

val seg_in : Zarith_shim.z -> Zarith_shim.z -> ptr_seg -> bool

val seg_included : ptr_seg -> ptr_seg -> bool

val ptr_set_mem : Zarith_shim.z -> Zarith_shim.z -> ptr_seg list -> bool

val wg_ptr_subset_upstream : ptr_seg list -> ptr_seg list -> bool

val seg_covered_points :
  Zarith_shim.z -> Zarith_shim.z -> int -> ptr_seg list -> bool

val seg_in_union : ptr_seg -> ptr_seg list -> bool

val wg_ptr_subset_fixed : ptr_seg list -> ptr_seg list -> bool

val wg_ptr_comparable_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

type rte_kind =
| RTE_MemAccess
| RTE_DivMod
| RTE_SignedOverflow
| RTE_FloatToInt
| RTE_SpecialFloat

val all_rtes : rte_kind list

val wprte_missing_fixed : (rte_kind -> bool) -> (rte_kind -> bool) -> bool

val wprte_status_upstream : (rte_kind -> bool) -> rte_kind -> bool

val wprte_missing_upstream : (rte_kind -> bool) -> (rte_kind -> bool) -> bool

type lb_kind =
| KB
| KZ
| KR
| KI of Zarith_shim.z
| KF of Zarith_shim.z
| KA

val lb_kind_eqb : lb_kind -> lb_kind -> bool

val lb_kinds_eqb : lb_kind list -> lb_kind list -> bool

type acsl_type =
| ATBool
| ATInt
| ATReal
| ATCInt of Zarith_shim.z
| ATCFloat of Zarith_shim.z
| ATOther

val lkind_of_acsl : acsl_type -> lb_kind

val driver_kind_upstream : acsl_type -> lb_kind

val driver_kind_fixed : acsl_type -> lb_kind

type driver_table = ((int * lb_kind list) * int) list

val driver_lookup : driver_table -> int -> lb_kind list -> int option

val driver_register :
  (acsl_type -> lb_kind) -> driver_table -> int -> acsl_type list -> int ->
  driver_table

val rec_ddata_entries_upstream :
  int -> int -> int list -> int list -> int list

val rec_ddata_entries_fixed : int -> int list -> int list -> int list

val count_nat : int -> int list -> int

val ocaml63_lsl1 : int -> Zarith_shim.z

type pverdict =
| PVValid
| PVUnknown
| PVTimeout
| PVFailed
| PVInvalid

type pscript =
| PSProver of pverdict
| PSTactic of int * pscript list
| PSError

val ps_pending : pscript -> int

val interval_sep_b :
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) ->
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) -> bool

val check_pairwise_sep_b :
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool

val caveat_main_sep_fixed :
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool

val caveat_main_sep_upstream :
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool

type dheap = { dh_alloc : (Zarith_shim.z -> Zarith_shim.z);
               dh_region : (Zarith_shim.z -> Zarith_shim.z);
               dh_mem : (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z);
               dh_next : Zarith_shim.z }

val is_freeable_b : dheap -> Zarith_shim.z -> bool

val is_valid_rw_b :
  dheap -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val dh_malloc : dheap -> Zarith_shim.z -> (dheap * Zarith_shim.z) option

val dh_free : dheap -> Zarith_shim.z -> dheap option

type rrange = { r_off : Zarith_shim.z; r_len : Zarith_shim.z; r_node : int }

val r_end : rrange -> Zarith_shim.z

val ranges_merge_fuel :
  (int -> int -> int) -> int -> rrange list -> rrange list -> rrange list

val ranges_merge :
  (int -> int -> int) -> rrange list -> rrange list -> rrange list

type rlayout =
| RBlob of Zarith_shim.z
| RCell of Zarith_shim.z * int option
| RCompound of Zarith_shim.z * rrange list

val rlayout_size : rlayout -> Zarith_shim.z

val merge_opt_node :
  (int -> int -> int) -> int option -> int option -> int option

val rmerge_layout : (int -> int -> int) -> rlayout -> rlayout -> rlayout

val radd_field_range_fixed :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int -> rlayout option

val radd_field_range_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int -> rlayout option

type cexpr =
| CEVar of int
| CECst of Zarith_shim.z
| CEAdd of cexpr * cexpr
| CESub of cexpr * cexpr

type cpred =
| CPTrue
| CPFalse
| CPEq of cexpr * cexpr
| CPLe of cexpr * cexpr
| CPLt of cexpr * cexpr
| CPNot of cpred
| CPAnd of cpred * cpred
| CPOr of cpred * cpred

type rpred =
| RPTrue
| RPFalse
| RPAtom of int
| RPNot of rpred
| RPAnd of rpred * rpred
| RPOr of rpred * rpred
| RPImp of rpred * rpred

val is_pred_const_fixed : bool -> rpred -> bool

val is_pred_const_upstream : bool -> rpred -> bool

type ctor_stmt =
| CSkip
| CWriteGlob of int * cexpr
| CWriteIndirect
| CSeq of ctor_stmt * ctor_stmt
| CIf of cpred * ctor_stmt * ctor_stmt
| CWhile of int * cpred * ctor_stmt

val ctor_may_write : ctor_stmt -> bool * int list

val ctors_may_write : (Zarith_shim.z * ctor_stmt) list -> bool * int list

val retained_inits_after_ctors :
  int list -> (int -> bool) -> (Zarith_shim.z * ctor_stmt) list -> int list

type ieee_round_result =
| IRR_Zero
| IRR_Finite of bool * Zarith_shim.z * Zarith_shim.z
| IRR_Inf of bool
| IRR_NaN

val q_is_finite : Zarith_shim.z -> Zarith_shim.z -> bool

val f64_bits_is_finite : Zarith_shim.z -> bool

val bin_exp_of_ratio : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_nearest_even_z : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_q_to_ieee :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  ieee_round_result

val round_q_to_f32 : Zarith_shim.z -> Zarith_shim.z -> ieee_round_result

val round_q_to_f64 : Zarith_shim.z -> Zarith_shim.z -> ieee_round_result

val round_q_to_f32_double_upstream :
  Zarith_shim.z -> Zarith_shim.z -> ieee_round_result

val probe_vc_vars_fixed :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val probe_vc_vars_upstream :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

type void_fun_obj =
| VFO_Char
| VFO_WarnChar
| VFO_CharArray of Zarith_shim.z
| VFO_FunPtr

val void_fun_object_kind :
  bool -> Zarith_shim.z -> Zarith_shim.z -> void_fun_obj

val allow_var_alloc_sizeof : bool -> bool

val memvar_fun_uses_mem : bool -> bool

type trunc_op =
| TR_Floor
| TR_Ceil
| TR_Truncate

val q_truncate_fixed :
  trunc_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val q_truncate_upstream :
  trunc_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

type range_comb_action =
| RC_Empty
| RC_Direct
| RC_GuardedDescr

val range_comb_action_fixed : bool option -> bool option -> range_comb_action

type polarity =
| Pol_Positive
| Pol_Negative
| Pol_NoPolarity

val pred_def_polarity : bool -> polarity

val api_cabs : Zarith_shim.z -> Zarith_shim.z

val api_pow_int_ok : Zarith_shim.z -> Zarith_shim.z -> bool

val api_pow_int : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_sqrt_lin1_ok : Zarith_shim.z -> Zarith_shim.z -> bool

val api_sqrt_lin0_ok : Zarith_shim.z -> Zarith_shim.z -> bool

val api_arctrig_domain_ok : Zarith_shim.z -> Zarith_shim.z -> bool

val api_encode_uint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val api_decode_uint : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val api_encode_sint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val api_decode_sint : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val api_encode_init : Zarith_shim.z -> bool -> bool list

val api_float_guard : Zarith_shim.z -> Zarith_shim.z -> bool

val api_float_guard_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val api_refusage_288_is_heap : bool

val api_refusage_288_is_heap_upstream : bool

val api_refusage_param_byaddr_ok : bool -> bool

val api_refusage_param_byaddr_ok_upstream : bool -> bool

val seg_of_triple :
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) -> ptr_seg

val api_ptr_subset :
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool

val api_ptr_subset_upstream :
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool

type ptr_comp_atom =
| PCNullA
| PCValidA
| PCNullB
| PCValidB
| PCSameBase

type ptr_comp_form =
| PCTrue
| PCFalse
| PCAtom of ptr_comp_atom
| PCNot of ptr_comp_form
| PCAnd of ptr_comp_form * ptr_comp_form
| PCOr of ptr_comp_form * ptr_comp_form

val pc_of_opt : ptr_comp_atom -> bool option -> ptr_comp_form

val pc_and : ptr_comp_form -> ptr_comp_form -> ptr_comp_form

val pc_or : ptr_comp_form -> ptr_comp_form -> ptr_comp_form

val api_ptr_comparable :
  bool option -> bool option -> bool option -> bool option -> bool option ->
  ptr_comp_form

val api_ptr_comparable_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_wprte_missing_sf : bool -> bool -> bool -> bool

val api_wprte_missing_sf_upstream : bool -> bool -> bool -> bool

val api_rec_ddata_count : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val api_rec_ddata_count_upstream :
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z

val api_driver_lookup_bool : bool -> bool

val api_driver_lookup_bool_upstream : bool -> bool

val api_vset_descr_is_empty : (Zarith_shim.z * bool) list -> bool

val api_vset_descr_is_empty_upstream : (Zarith_shim.z * bool) list -> bool

type land_leq_cond =
| LAndTrue
| LAndFalse
| LAndNotFound
| LAndAllNeg
| LAndAnyInRange of Zarith_shim.z
| LAndAnyInRangeOrAllNeg of Zarith_shim.z
| LAndAllNegAndAnyLeq of Zarith_shim.z

val opt_is_some : 'a1 option -> bool

val opt_in_range : Zarith_shim.z -> Zarith_shim.z option -> bool

val opt_is_neg : Zarith_shim.z option -> bool

val opt_is_nonneg : Zarith_shim.z option -> bool

val opt_is_le : Zarith_shim.z -> Zarith_shim.z option -> bool

val api_bitrange_land_leq_cond :
  bool -> Zarith_shim.z option list -> Zarith_shim.z -> land_leq_cond

val api_bitrange_land_leq_cond_upstream :
  bool -> Zarith_shim.z list -> Zarith_shim.z -> bool

val bitwised_check_exact : int -> Zarith_shim.z -> Zarith_shim.z -> bool

val bitwised_check_upstream : int -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_bitwised_mask : Zarith_shim.z -> Zarith_shim.z

val api_bitwised_mask_upstream : Zarith_shim.z -> Zarith_shim.z

val api_bitwised_eq : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_bitwised_eq_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_tac_range_covers :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_seq_repeat_len : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_proofscript_pending : bool list -> Zarith_shim.z

val api_caveat_main_sep :
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool

val api_caveat_main_sep_upstream :
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> bool

val api_heap_malloc_free_roundtrip : Zarith_shim.z -> bool

val api_heap_free_region_allowed : Zarith_shim.z -> Zarith_shim.z -> bool

val api_region_merge_size : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_region_add_field_range_strict :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_region_add_field_range_strict_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_wpreached_por_false_is_dead : bool -> bool -> bool

val api_wpreached_por_false_is_dead_upstream : bool -> bool -> bool

val api_ctor_retained_globs :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list -> bool ->
  Zarith_shim.z list

val api_q_to_float32 : Zarith_shim.z -> Zarith_shim.z -> ieee_round_result

val api_q_to_float32_upstream :
  Zarith_shim.z -> Zarith_shim.z -> ieee_round_result

val api_q_to_float64 : Zarith_shim.z -> Zarith_shim.z -> ieee_round_result

val api_f64_bits_is_finite : Zarith_shim.z -> bool

val api_q_is_finite : Zarith_shim.z -> Zarith_shim.z -> bool

val api_probe_vc_vars :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val api_probe_vc_vars_upstream :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val api_void_fun_object_kind :
  bool -> Zarith_shim.z -> Zarith_shim.z -> void_fun_obj

val api_allow_var_alloc_sizeof : bool -> bool

val api_memvar_fun_uses_mem : bool -> bool

val api_q_truncate :
  trunc_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_q_truncate_upstream :
  trunc_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_range_comb_action : bool option -> bool option -> range_comb_action

val api_pred_def_polarity : bool -> polarity
