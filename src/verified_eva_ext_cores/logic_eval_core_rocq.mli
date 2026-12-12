
val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val app : 'a1 list -> 'a1 list -> 'a1 list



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
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val nth_error : 'a1 list -> int -> 'a1 option

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

type relation =
| Lt
| Le
| Gt
| Ge
| Eq
| Ne

type truth =
| True
| False
| Unknown

val z_cast : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z

val option_map0 : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val opt_map2 : ('a1 -> 'a2 -> 'a3) -> 'a1 option -> 'a2 option -> 'a3 option

val min_le_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val max_ge_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val min_is_lower : Zarith_shim.z option -> Zarith_shim.z option -> bool

val max_is_greater : Zarith_shim.z option -> Zarith_shim.z option -> bool

val min_min :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val max_max :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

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

val mem : Zarith_shim.z -> itv -> bool

val rem_is_included :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val is_included : itv -> itv -> bool

type 'a or_bottom0 =
| Bottom0
| Value0 of 'a

type base_validity =
| VInvalid
| VEmpty
| VKnown of Zarith_shim.z * Zarith_shim.z
| VUnknown of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| VVariable of bool * Zarith_shim.z * Zarith_shim.z

val size_from_validity : base_validity -> Zarith_shim.z or_bottom0

val validity_bounds : base_validity -> (Zarith_shim.z * Zarith_shim.z) option

type base_id = Zarith_shim.z

type base_id0 = base_id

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

type lty =
| LInteger
| LInt of Zarith_shim.z * bool
| LPtr

type label =
| LHere
| LPre

type unop =
| UNeg
| UBNot
| ULNot

type binop =
| BAdd
| BSub
| BMul
| BDiv
| BMod

type rel =
| RLt
| RLe
| RGt
| RGe
| REq
| RNe

type term =
| TConst of Zarith_shim.z
| TVar of int
| TAddr of base_id0 * Zarith_shim.z
| TLoad of lty * term
| TUnop of unop * term
| TBinop of binop * term * term
| TPtrAdd of Zarith_shim.z * term * term
| TCast of Zarith_shim.z * bool * term
| TCoerce of term
| TBaseAddr of term
| TOffset of term
| TBlockLength of term
| TIf of pred * term * term
| TAt of label * term
and pred =
| PTrue
| PFalse
| PRel of rel * term * term
| PNot of pred
| PAnd of pred * pred
| POr of pred * pred
| PImplies of pred * pred
| PIf of pred * pred * pred
| PForall of Zarith_shim.z * Zarith_shim.z * pred
| PExists of Zarith_shim.z * Zarith_shim.z * pred
| PValid of bool * Zarith_shim.z * term * term * term
| PSeparated of Zarith_shim.z * term * term * term * Zarith_shim.z * 
   term * term * term
| PInitialized of term
| PAt of label * pred

val int_ty : lty

val etype : term -> lty

type lval =
| VInt of Zarith_shim.z
| VPtr of base_id0 * Zarith_shim.z

type cmem = base_id0 -> Zarith_shim.z -> lval option

type cenv = { ce_env : model_env; ce_here : cmem; ce_pre : cmem;
              ce_vars : Zarith_shim.z list }

val ce_at : label -> cenv -> cenv

val ce_push : Zarith_shim.z -> cenv -> cenv

val range_valid :
  model_env -> bool -> base_id0 -> Zarith_shim.z -> Zarith_shim.z -> bool

val block_length : model_env -> base_id0 -> Zarith_shim.z option

val c_unop : unop -> lval -> lval option

val c_binop : binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val rel_b : rel -> Zarith_shim.z -> Zarith_shim.z -> bool

val rel_neg : rel -> rel

val c_rel : rel -> lval -> lval -> bool option

val knot : bool option -> bool option

val kand : bool option -> bool option -> bool option

val kor : bool option -> bool option -> bool option

val c_valid :
  model_env -> bool -> Zarith_shim.z -> base_id0 -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val bytes_disjoint :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val c_separated :
  Zarith_shim.z -> base_id0 -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
  -> Zarith_shim.z -> base_id0 -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val ceval : cenv -> term -> lval option

val peval : cenv -> pred -> bool option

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

val neg : itv -> itv

val add_singleton_int : Zarith_shim.z -> itv -> itv

val add : itv -> itv -> itv

val sub : itv -> itv -> itv

type ext_value =
| Ninf
| Pinf
| Val of Zarith_shim.z

val inject_min : Zarith_shim.z option -> ext_value

val inject_max : Zarith_shim.z option -> ext_value

val ext_mul : ext_value -> ext_value -> ext_value

val ext_min : ext_value -> ext_value -> ext_value

val ext_max : ext_value -> ext_value -> ext_value

val ext_proj : ext_value -> Zarith_shim.z option

val mul : itv -> itv -> itv

val div_range :
  (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> itv -> Zarith_shim.z ->
  Zarith_shim.z -> itv

val bottom_join : itv or_bottom -> itv or_bottom -> itv or_bottom

val div_generic :
  (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> itv -> itv -> itv
  or_bottom

val div : itv -> itv -> itv or_bottom

val c_rem : itv -> itv -> itv or_bottom

val cast : Zarith_shim.z -> bool -> itv -> itv

val inv_truth : truth -> truth

val forward_le : itv -> itv -> truth

val forward_lt : itv -> itv -> truth

val forward_eq : itv -> itv -> truth

val forward_comp : relation -> itv -> itv -> truth

val diff_if_one : itv -> itv -> itv or_bottom

val backward_comp_left : relation -> itv -> itv -> itv or_bottom

val bitwise_signed_not : itv -> itv

val bitwise_unsigned_not : Zarith_shim.z -> itv -> itv

val is_singleton_val : itv -> Zarith_shim.z option

type status =
| STrue
| SFalse
| SUnknown

val status_of_bool : bool -> status

val status_of_truth : truth -> status

val snot : status -> status

val sand : status -> status -> status

val sor : status -> status -> status

val smerge : status -> status -> status

val sall : ('a1 -> status) -> 'a1 list -> status

type aval =
| AInt of itv
| APtr of (base_id0 * itv) list

val aval_join : aval -> aval -> aval option

val truth_is_true : truth -> bool

type acell =
| ACVal of aval
| ACUninit

type astate = ((base_id0 * Zarith_shim.z) * acell) list

val afind : base_id0 -> Zarith_shim.z -> astate -> acell option

val aset : base_id0 -> Zarith_shim.z -> acell -> astate -> astate

val akill : (base_id0 -> Zarith_shim.z -> bool) -> astate -> astate

val a_load : astate -> (base_id0 * itv) list -> aval option

val opt_add :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val opt_scale : Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option

val hull_lo : Zarith_shim.z -> itv -> itv -> Zarith_shim.z option

val hull_first_hi : Zarith_shim.z -> itv -> itv -> Zarith_shim.z option

val hull_hi : Zarith_shim.z -> itv -> itv -> Zarith_shim.z option

val hull_valid :
  model_env -> bool -> Zarith_shim.z -> base_id0 -> itv -> itv -> itv -> bool

val never_valid :
  model_env -> bool -> Zarith_shim.z -> base_id0 -> itv -> itv -> bool

val a_valid_base :
  model_env -> bool -> Zarith_shim.z -> bool -> itv -> itv -> (base_id0 * itv)
  -> status

val a_valid :
  model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list -> itv -> itv ->
  status

val hull :
  Zarith_shim.z -> itv -> itv -> itv -> (Zarith_shim.z * Zarith_shim.z) option

val a_sep_pair :
  Zarith_shim.z -> itv -> itv -> Zarith_shim.z -> itv -> itv ->
  (base_id0 * itv) -> (base_id0 * itv) -> bool

val a_sep_exact :
  Zarith_shim.z -> (base_id0 * itv) list -> itv -> itv -> Zarith_shim.z ->
  (base_id0 * itv) list -> itv -> itv -> bool option

val a_separated :
  Zarith_shim.z -> (base_id0 * itv) list -> itv -> itv -> Zarith_shim.z ->
  (base_id0 * itv) list -> itv -> itv -> status

val a_init_base : astate -> (base_id0 * itv) -> status

val a_initialized : astate -> (base_id0 * itv) list -> status

type aenv = { ae_env : model_env; ae_here : astate; ae_pre : astate;
              ae_vars : itv list }

val ae_at : label -> aenv -> aenv

val ae_push : itv -> aenv -> aenv

val lnot_itv : itv -> itv

val bnot_itv : bool -> lty -> itv -> itv

val a_unop : bool -> unop -> lty -> aval -> aval option

val a_binop : binop -> itv -> itv -> itv option

val to_irel : rel -> relation

val irel_status : rel -> itv -> itv -> status

val bases_disjoint : (base_id0 * itv) list -> (base_id0 * itv) list -> bool

val a_rel : rel -> aval -> aval -> status

val a_ptr_add :
  Zarith_shim.z -> (base_id0 * itv) list -> itv -> (base_id0 * itv) list

val a_base_addr : (base_id0 * itv) list -> (base_id0 * itv) list

val a_join_map :
  ((base_id0 * itv) -> itv option) -> (base_id0 * itv) list -> itv option

val f_offset : (base_id0 * itv) -> itv option

val f_block_length : model_env -> (base_id0 * itv) -> itv option

val aeval : bool -> aenv -> term -> aval option

val apred : bool -> aenv -> pred -> status

val rel_swap : rel -> rel

val set_here : aenv -> astate -> aenv

val reduce_side : aenv -> rel -> term -> term -> aenv option

val reduce_rec : aenv -> bool -> pred -> aenv option

val contradicts : bool -> status -> bool

val reduce : aenv -> bool -> pred -> aenv option

type annot_kind =
| KAssert
| KCheck
| KAdmit

val annot_transfer : annot_kind -> aenv -> pred -> status * aenv option

type behavior = { bh_assumes : pred; bh_ensures : pred }

type contract = { ct_requires : pred; ct_assigns : term list;
                  ct_behaviors : behavior list }

val locs_zone : aenv -> term list -> (base_id0 * itv) list option

val in_zone : (base_id0 * itv) list -> base_id0 -> Zarith_shim.z -> bool

val havoc : aenv -> term list -> astate

val call_env : aenv -> astate -> aenv

val reduce_behaviors : aenv -> behavior list -> aenv -> aenv option

val call_transfer : aenv -> contract -> aenv option

val complete_pred : behavior list -> pred

val disjoint_with : pred -> behavior list -> pred

val disjoint_pred : behavior list -> pred

val complete_status : aenv -> behavior list -> status

val disjoint_status : aenv -> behavior list -> status

val pop_var : aenv -> aenv -> aenv

val reduce_nexists_upstream :
  aenv -> Zarith_shim.z -> Zarith_shim.z -> pred -> aenv option

val reduce_nexists :
  aenv -> Zarith_shim.z -> Zarith_shim.z -> pred -> aenv option

val aligned_itv : Zarith_shim.z -> itv

val reduce_aligned : bool -> itv -> Zarith_shim.z -> itv or_bottom

val reduce_aligned_upstream : bool -> itv -> Zarith_shim.z -> itv or_bottom

type set_res = { sr_over : itv option; sr_under : itv option; sr_empty : bool }

val o_is_bottom : itv option -> bool

val o_included : itv option -> itv option -> bool

val o_intersects : itv option -> itv option -> bool

val o_mem : Zarith_shim.z -> itv option -> bool

val subset_upstream : set_res -> set_res -> status

val witness : itv -> Zarith_shim.z

val subset_status : set_res -> set_res -> status

val comprehension_upstream : set_res -> set_res

val comprehension : set_res -> set_res

val set_separated : set_res -> set_res -> status

type iflag =
| FInit
| FUninit
| FMaybe

val reduce_not_initialized_upstream : iflag list -> iflag list option

val reduce_not_initialized : iflag list -> iflag list option

val cast_bool : Zarith_shim.z -> bool -> itv -> itv

val cast_bool_upstream : Zarith_shim.z -> bool -> itv -> itv

val is_integral : lty -> bool

val int_only_res_type : lty -> lty option

val block_length_etype_upstream : lty

val block_length_etype : lty

val int_range : Zarith_shim.z -> itv

val cast_f2i_upstream : Zarith_shim.z -> itv -> itv option

val cast_f2i : Zarith_shim.z -> itv -> itv option

type num =
| NInt of itv
| NFloat

val narrow_by_real_upstream : num -> num

val narrow_by_real : num -> num

val num_add_int : num -> Zarith_shim.z -> num option

val valid_const_upstream :
  bool -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list -> itv
  -> itv -> status

val valid_const :
  bool -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list -> itv
  -> itv -> status

val valid_at_upstream :
  model_env -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list ->
  itv -> itv -> status

val valid_at :
  model_env -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list ->
  itv -> itv -> status

val behavior_clause_status_upstream : status -> status -> status

val behavior_clause_status : status -> status -> status

val api_itv_single : Zarith_shim.z -> itv

val api_itv_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val api_itv_mem : Zarith_shim.z -> itv -> bool

val api_itv_bounds : itv -> Zarith_shim.z option * Zarith_shim.z option

val api_aval_int : itv -> aval

val api_aval_ptr : (base_id0 * itv) list -> aval

val api_cell_val : aval -> acell

val api_cell_uninit : acell

val api_state_empty : astate

val api_state_set :
  Zarith_shim.z -> Zarith_shim.z -> acell -> astate -> astate

val api_state_find : Zarith_shim.z -> Zarith_shim.z -> astate -> acell option

val api_base_valid : Zarith_shim.z -> bool -> base_info

val api_base_invalid : base_info

val api_env_make : model_env -> astate -> astate -> itv list -> aenv

val api_env_here : aenv -> astate

val api_cenv_make : model_env -> cmem -> cmem -> Zarith_shim.z list -> cenv

val api_etype : term -> lty

val api_eval_term : aenv -> term -> aval option

val api_eval_pred : aenv -> pred -> status

val api_eval_term_upstream : aenv -> term -> aval option

val api_eval_pred_upstream : aenv -> pred -> status

val api_concrete_term : cenv -> term -> lval option

val api_concrete_pred : cenv -> pred -> bool option

val api_valid :
  model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list -> itv -> itv ->
  status

val api_separated :
  Zarith_shim.z -> (base_id0 * itv) list -> itv -> itv -> Zarith_shim.z ->
  (base_id0 * itv) list -> itv -> itv -> status

val api_initialized : astate -> (base_id0 * itv) list -> status

val api_concrete_valid :
  model_env -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_concrete_separated :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_reduce : aenv -> bool -> pred -> aenv option

val api_annot : annot_kind -> aenv -> pred -> status * aenv option

val api_locs_zone : aenv -> term list -> (base_id0 * itv) list option

val api_in_zone :
  (base_id0 * itv) list -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_call : aenv -> contract -> aenv option

val api_complete : aenv -> behavior list -> status

val api_disjoint : aenv -> behavior list -> status

val api_reduce_nexists :
  aenv -> Zarith_shim.z -> Zarith_shim.z -> pred -> aenv option

val api_reduce_nexists_upstream :
  aenv -> Zarith_shim.z -> Zarith_shim.z -> pred -> aenv option

val api_bottom_to_option : itv or_bottom -> itv option

val api_reduce_aligned : bool -> itv -> Zarith_shim.z -> itv option

val api_reduce_aligned_upstream : bool -> itv -> Zarith_shim.z -> itv option

val api_set_make : itv option -> itv option -> bool -> set_res

val api_subset : set_res -> set_res -> status

val api_subset_upstream : set_res -> set_res -> status

val api_comprehension : set_res -> set_res

val api_comprehension_upstream : set_res -> set_res

val api_set_separated : set_res -> set_res -> status

val api_reduce_not_initialized : iflag list -> iflag list option

val api_reduce_not_initialized_upstream : iflag list -> iflag list option

val api_cast_bool : Zarith_shim.z -> bool -> itv -> itv

val api_cast_bool_upstream : Zarith_shim.z -> bool -> itv -> itv

val api_int_only_res_type : lty -> lty option

val api_block_length_etype : lty

val api_block_length_etype_upstream : lty

val api_cast_f2i : Zarith_shim.z -> itv -> itv option

val api_cast_f2i_upstream : Zarith_shim.z -> itv -> itv option

val api_narrow_by_real : num -> num

val api_narrow_by_real_upstream : num -> num

val api_num_add_int : num -> Zarith_shim.z -> num option

val api_valid_const :
  bool -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list -> itv
  -> itv -> status

val api_valid_const_upstream :
  bool -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list -> itv
  -> itv -> status

val api_valid_at :
  model_env -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list ->
  itv -> itv -> status

val api_valid_at_upstream :
  model_env -> model_env -> bool -> Zarith_shim.z -> (base_id0 * itv) list ->
  itv -> itv -> status

val api_behavior_clause : status -> status -> status

val api_behavior_clause_upstream : status -> status -> status
