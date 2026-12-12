
val negb : bool -> bool

val fst : ('a1*'a2) -> 'a1

val snd : ('a1*'a2) -> 'a2

val app : 'a1 list -> 'a1 list -> 'a1 list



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
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z*Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val opt_map2 : ('a1 -> 'a2 -> 'a3) -> 'a1 option -> 'a2 option -> 'a3 option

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

type var_id = Zarith_shim.z

type int_range = { ir_bits : Zarith_shim.z; ir_signed : bool;
                   ir_is_bool : bool }

type overflow_cfg = { warn_signed_overflow : bool;
                      warn_unsigned_overflow : bool }

val default_overflow_cfg : overflow_cfg

val overflow_forbidden : overflow_cfg -> int_range -> bool

val range_inf : int_range -> Zarith_shim.z

val range_sup : int_range -> Zarith_shim.z

val range_size : int_range -> Zarith_shim.z

val range_inclusion : int_range -> int_range -> bool

val c99_wrap : int_range -> Zarith_shim.z -> Zarith_shim.z

type apron_itv =
| AItvBot
| AItv of Zarith_shim.z option * Zarith_shim.z option

val aitv_top : apron_itv

val aitv_is_bottom : apron_itv -> bool

val aitv_is_top : apron_itv -> bool

val aitv_of_bounds : Zarith_shim.z option -> Zarith_shim.z option -> apron_itv

val aitv_singleton : Zarith_shim.z -> apron_itv

type apron_unop =
| AUNeg

type apron_binop =
| ABAdd
| ABSub
| ABMul
| ABDiv
| ABMod

type apron_rel =
| AREq
| ARDiseq
| ARSupeq
| ARSup

type apron_texpr =
| ATCst of Zarith_shim.z
| ATItv of apron_itv
| ATVar of var_id
| ATUnop of apron_unop * apron_texpr
| ATBinop of apron_binop * apron_texpr * apron_texpr

type apron_tcons = { tc_expr : apron_texpr; tc_rel : apron_rel }

type c_typ =
| CTInt of int_range
| CTFloat
| CTPtr
| CTStruct

val is_integral_typ : c_typ -> bool

type c_lval =
| LVVar of var_id * int_range
| LVVolatile of var_id * int_range
| LVBitfield of var_id * int_range
| LVMem of c_typ

type c_unop =
| CUNeg
| CUBNot
| CULNot

type c_binop =
| CBPlus
| CBMinus
| CBMult
| CBDiv
| CBMod
| CBShl
| CBShr
| CBBAnd
| CBBOr
| CBBXor

type c_rel =
| CRLe
| CRLt
| CRGe
| CRGt
| CREq
| CRNe

val opposite_c_rel : c_rel -> c_rel

type c_exp =
| CEConst of Zarith_shim.z * int_range
| CELval of c_lval
| CEUnop of c_unop * c_exp * int_range
| CEBinop of c_binop * c_exp * c_exp * int_range
| CECmp of c_rel * c_exp * c_exp * int_range
| CECast of c_typ * c_exp
| CEAddrOf of var_id
| CEFloat

val c_exp_typ : c_exp -> c_typ

val euclid_ext_aux :
  Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z*(Zarith_shim.z*Zarith_shim.z)

val euclid_ext :
  Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z*(Zarith_shim.z*Zarith_shim.z)

val compute_first_common :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val compute_last_common :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val narrow : itv -> itv -> itv or_bottom

type var_ranges_t = var_id -> int_range option

type eval_fn_t = apron_texpr -> apron_itv

type oracle_fn_t = c_exp -> apron_itv option

val expr_fits_in_range : var_ranges_t -> apron_texpr -> int_range -> bool

val range_top_texpr : int_range -> apron_texpr

val reduce_fixed :
  var_ranges_t -> eval_fn_t -> apron_texpr -> int_range -> apron_texpr

val coerce_fixed :
  overflow_cfg -> bool -> var_ranges_t -> eval_fn_t -> int_range ->
  apron_texpr -> apron_texpr

val translate_binop_opt : c_binop -> apron_binop option

val fallback_oracle : oracle_fn_t -> c_exp -> apron_texpr option

val translate_expr_fixed :
  overflow_cfg -> var_ranges_t -> eval_fn_t -> oracle_fn_t -> c_exp ->
  apron_texpr option

val translate_relation_fixed : apron_texpr -> c_rel -> apron_tcons

val constraint_expr_fixed :
  overflow_cfg -> var_ranges_t -> eval_fn_t -> oracle_fn_t -> c_exp -> bool ->
  apron_tcons option

val aitv_meet_bounds :
  apron_itv -> Zarith_shim.z -> Zarith_shim.z -> apron_itv

val truncate_interval_fixed :
  overflow_cfg -> int_range -> apron_itv -> apron_itv

val ival_to_apron_itv_fixed : itv or_bottom -> apron_itv

val apron_itv_to_ival_fixed : apron_itv -> itv or_bottom

val reduce_apron_itv_fixed : itv -> itv option -> (itv*itv) or_bottom

type env_t = var_id list

val env_mem : var_id -> env_t -> bool

val env_add_nodup : var_id list -> env_t -> env_t

val env_remove : var_id list -> env_t -> env_t

val env_lce : env_t -> env_t -> env_t

type 's apronManager = { am_env : ('s -> env_t); am_top : (env_t -> 's);
                         am_bottom : (env_t -> 's);
                         am_is_bottom : ('s -> bool);
                         am_is_leq : ('s -> 's -> bool);
                         am_join : ('s -> 's -> 's);
                         am_widen : ('s -> 's -> 's);
                         am_meet : ('s -> 's -> 's);
                         am_change_env : ('s -> env_t -> 's);
                         am_forget : ('s -> var_id list -> 's);
                         am_assign : ('s -> var_id -> apron_texpr -> 's);
                         am_assign_array : ('s -> (var_id*apron_texpr) list ->
                                           's);
                         am_meet_tcons : ('s -> apron_tcons list -> 's);
                         am_bound_texpr : ('s -> apron_texpr -> apron_itv) }

val maybe_bottom : 'a1 apronManager -> 'a1 -> 'a1 or_bottom

val apron_reconcile : 'a1 apronManager -> 'a1 -> 'a1 -> 'a1*'a1

val apron_is_included_fixed : 'a1 apronManager -> 'a1 -> 'a1 -> bool

val apron_join_fixed : 'a1 apronManager -> 'a1 -> 'a1 -> 'a1

val apron_widen_fixed : 'a1 apronManager -> 'a1 -> 'a1 -> 'a1

val apron_narrow_fixed : 'a1 apronManager -> 'a1 -> 'a1 -> 'a1 or_bottom

val apron_enter_scope_fixed : 'a1 apronManager -> var_id list -> 'a1 -> 'a1

val apron_leave_scope_fixed : 'a1 apronManager -> var_id list -> 'a1 -> 'a1

val apron_kill_bases : 'a1 apronManager -> var_id list -> 'a1 -> 'a1

type loc_bases =
| LBSet of var_id list
| LBTop

val apron_kill_location : 'a1 apronManager -> loc_bases -> 'a1 -> 'a1

val apron_logic_assign : 'a1 apronManager -> loc_bases -> 'a1 -> 'a1

val constraint_reduction : apron_texpr -> apron_itv -> apron_tcons

val apron_update_fixed :
  'a1 apronManager -> overflow_cfg -> var_ranges_t -> oracle_fn_t ->
  (c_exp*apron_itv) list -> 'a1 -> 'a1 or_bottom

val apron_assign_fixed :
  'a1 apronManager -> overflow_cfg -> var_ranges_t -> oracle_fn_t -> c_lval ->
  loc_bases -> c_exp -> 'a1 -> 'a1 or_bottom

val apron_assume_fixed :
  'a1 apronManager -> overflow_cfg -> var_ranges_t -> oracle_fn_t -> c_exp ->
  bool -> 'a1 -> 'a1 or_bottom

type call_arg = { ca_formal : var_id; ca_formal_range : int_range;
                  ca_concrete : c_exp }

val apron_start_call_fixed :
  'a1 apronManager -> overflow_cfg -> var_ranges_t -> oracle_fn_t -> call_arg
  list -> 'a1 -> 'a1 or_bottom

val apron_finalize_call_fixed :
  'a1 apronManager -> var_id list -> 'a1 -> 'a1 or_bottom

val apron_memexec_overwrite :
  'a1 apronManager -> var_id list -> 'a1 -> 'a1 -> 'a1

type box_state =
| BBot of env_t
| BState of env_t * (var_id*apron_itv) list

val box_lookup : (var_id*apron_itv) list -> var_id -> apron_itv

val box_set :
  (var_id*apron_itv) list -> var_id -> apron_itv -> (var_id*apron_itv) list

val aitv_leq : apron_itv -> apron_itv -> bool

val aitv_join : apron_itv -> apron_itv -> apron_itv

val aitv_widen : apron_itv -> apron_itv -> apron_itv

val aitv_meet : apron_itv -> apron_itv -> apron_itv

val aitv_neg : apron_itv -> apron_itv

val aitv_add : apron_itv -> apron_itv -> apron_itv

val aitv_sub : apron_itv -> apron_itv -> apron_itv

val aitv_mul : apron_itv -> apron_itv -> apron_itv

val box_get : env_t -> (var_id*apron_itv) list -> var_id -> apron_itv

val box_eval_texpr :
  env_t -> (var_id*apron_itv) list -> apron_texpr -> apron_itv

val box_env : box_state -> env_t

val box_top : env_t -> box_state

val box_bottom : env_t -> box_state

val box_is_bottom : box_state -> bool

val box_is_leq : box_state -> box_state -> bool

val box_join : box_state -> box_state -> box_state

val box_widen : box_state -> box_state -> box_state

val box_meet : box_state -> box_state -> box_state

val box_change_env : box_state -> env_t -> box_state

val box_forget : box_state -> var_id list -> box_state

val box_assign : box_state -> var_id -> apron_texpr -> box_state

val box_assign_array : box_state -> (var_id*apron_texpr) list -> box_state

val box_refine_one :
  env_t -> (var_id*apron_itv) list -> apron_tcons -> box_state

val box_meet_tcons : box_state -> apron_tcons list -> box_state

val box_bound_texpr : box_state -> apron_texpr -> apron_itv

val box_manager : box_state apronManager

val cmp_option_Z : Zarith_shim.z option -> Zarith_shim.z option -> int

val cmp_lex : int -> int -> int

val cmp_aitv : apron_itv -> apron_itv -> int

val cmp_list : ('a1 -> 'a1 -> int) -> 'a1 list -> 'a1 list -> int

val cmp_binding : (var_id*apron_itv) -> (var_id*apron_itv) -> int

val box_compare : box_state -> box_state -> int

type 'c ctxAbs = { ca_top : 'c; ca_narrow : ('c -> 'c -> 'c or_bottom) }

val ctx_prod_top : 'a1 ctxAbs -> 'a2 ctxAbs -> 'a1*'a2

val ctx_prod_narrow :
  'a1 ctxAbs -> 'a2 ctxAbs -> ('a1*'a2) -> ('a1*'a2) -> ('a1*'a2) or_bottom

type 'a eva_truth =
| TrTrue
| TrTrueReduced of 'a
| TrFalse
| TrUnknown of 'a
| TrUnreachable

val narrow_any_truth :
  ('a1 -> 'a2 -> 'a3) -> 'a1 -> 'a1 eva_truth -> 'a2 -> 'a2 eva_truth -> 'a3
  eva_truth

val narrow_truth :
  ('a1*'a1 eva_truth) -> ('a2*'a2 eva_truth) -> ('a1*'a2) eva_truth

val narrow_truth_pair :
  (('a1*'a1)*('a1*'a1) eva_truth) -> (('a2*'a2)*('a2*'a2) eva_truth) ->
  (('a1*'a2)*('a1*'a2)) eva_truth

type z_or_top =
| ZTop
| ZVal of Zarith_shim.z

type 'v valAbs =
  'v -> 'v -> 'v or_bottom
  (* singleton inductive, whose constructor was mk_val_abs *)

type ('v, 'zon, 'l, 'o) locAbs = { la_top : 'l; la_size : ('l -> z_or_top);
                                   la_is_volatile : ('l -> bool);
                                   la_enum_valid_bits : ('l -> 'zon);
                                   la_replace_base : ((Zarith_shim.z ->
                                                     Zarith_shim.z) -> 'l ->
                                                     'l);
                                   la_assume_no_overlap : (bool -> 'l -> 'l ->
                                                          ('l*'l) eva_truth);
                                   la_assume_valid_loc : (bool -> bool -> 'l
                                                         -> 'l eva_truth);
                                   la_no_offset : 'o;
                                   la_forward_field : (Zarith_shim.z -> 'o ->
                                                      'o);
                                   la_forward_index : ('v -> 'o -> 'o);
                                   la_forward_var : (Zarith_shim.z -> 'o -> 'l
                                                    or_bottom);
                                   la_forward_ptr : ('v -> 'o -> 'l or_bottom);
                                   la_eval_varinfo : (Zarith_shim.z -> 'l);
                                   la_to_value : ('l -> 'v or_bottom);
                                   la_backward_var : (Zarith_shim.z -> 'l ->
                                                     'o or_bottom);
                                   la_backward_field : (Zarith_shim.z -> 'o ->
                                                       'o or_bottom);
                                   la_backward_ptr : ('v -> 'o -> 'l ->
                                                     ('v*'o) or_bottom);
                                   la_backward_index : ('v -> 'o -> 'o ->
                                                       ('v*'o) or_bottom) }

val loc_prod_size_checked :
  ('a1, 'a2, 'a3, 'a4) locAbs -> ('a1, 'a2, 'a5, 'a6) locAbs -> ('a3*'a5) ->
  z_or_top or_bottom

val loc_prod_is_volatile :
  ('a1, 'a2, 'a3, 'a4) locAbs -> ('a1, 'a2, 'a5, 'a6) locAbs -> ('a3*'a5) ->
  bool

val loc_prod_assume_no_overlap :
  ('a1, 'a2, 'a3, 'a4) locAbs -> ('a1, 'a2, 'a5, 'a6) locAbs -> bool ->
  ('a3*'a5) -> ('a3*'a5) -> (('a3*'a5)*('a3*'a5)) eva_truth

val loc_prod_assume_valid_loc :
  ('a1, 'a2, 'a3, 'a4) locAbs -> ('a1, 'a2, 'a5, 'a6) locAbs -> bool -> bool
  -> ('a3*'a5) -> ('a3*'a5) eva_truth

val loc_prod_to_value :
  'a1 valAbs -> ('a1, 'a2, 'a3, 'a4) locAbs -> ('a1, 'a2, 'a5, 'a6) locAbs ->
  ('a3*'a5) -> 'a1 or_bottom

type simple_ctx = itv

val simple_ctx_abs : simple_ctx ctxAbs

type simple_loc = { sl_base : Zarith_shim.z option; sl_offset : itv;
                    sl_size : z_or_top; sl_volatile : bool }

val simple_loc_top : simple_loc

val simple_loc_abs : (itv, itv, simple_loc, itv) locAbs

val api_apron_mk_range : Zarith_shim.z -> bool -> bool -> int_range

val api_apron_mk_cfg : bool -> bool -> overflow_cfg

val api_apron_default_cfg : overflow_cfg

val api_apron_range_inf : int_range -> Zarith_shim.z

val api_apron_range_sup : int_range -> Zarith_shim.z

val api_apron_range_size : int_range -> Zarith_shim.z

val api_apron_range_inclusion : int_range -> int_range -> bool

val api_apron_c99_wrap : int_range -> Zarith_shim.z -> Zarith_shim.z

val api_apron_reduce :
  var_ranges_t -> eval_fn_t -> apron_texpr -> int_range -> apron_texpr

val api_apron_coerce :
  overflow_cfg -> bool -> var_ranges_t -> eval_fn_t -> int_range ->
  apron_texpr -> apron_texpr

val api_apron_translate_expr :
  overflow_cfg -> var_ranges_t -> eval_fn_t -> oracle_fn_t -> c_exp ->
  apron_texpr option

val api_apron_constraint_expr :
  overflow_cfg -> var_ranges_t -> eval_fn_t -> oracle_fn_t -> c_exp -> bool ->
  apron_tcons option

val api_apron_truncate_interval :
  overflow_cfg -> int_range -> apron_itv -> apron_itv

val api_apron_ival_to_aitv : itv or_bottom -> apron_itv

val api_apron_aitv_to_ival : apron_itv -> itv or_bottom

val api_apron_reduce_itv : itv -> itv option -> (itv*itv) or_bottom

val api_apron_box_top : env_t -> box_state

val api_apron_box_bottom : env_t -> box_state

val api_apron_box_env : box_state -> env_t

val api_apron_box_is_bottom : box_state -> bool

val api_apron_box_bound : box_state -> apron_texpr -> apron_itv

val api_apron_box_compare : box_state -> box_state -> int

val api_apron_is_included : box_state -> box_state -> bool

val api_apron_join : box_state -> box_state -> box_state

val api_apron_widen : box_state -> box_state -> box_state

val api_apron_narrow : box_state -> box_state -> box_state or_bottom

val api_apron_enter_scope : var_id list -> box_state -> box_state

val api_apron_leave_scope : var_id list -> box_state -> box_state

val api_apron_kill_location : loc_bases -> box_state -> box_state

val api_apron_logic_assign : loc_bases -> box_state -> box_state

val api_apron_update :
  overflow_cfg -> var_ranges_t -> oracle_fn_t -> (c_exp*apron_itv) list ->
  box_state -> box_state or_bottom

val api_apron_assign :
  overflow_cfg -> var_ranges_t -> oracle_fn_t -> c_lval -> loc_bases -> c_exp
  -> box_state -> box_state or_bottom

val api_apron_assume :
  overflow_cfg -> var_ranges_t -> oracle_fn_t -> c_exp -> bool -> box_state ->
  box_state or_bottom

val api_apron_start_call :
  overflow_cfg -> var_ranges_t -> oracle_fn_t -> call_arg list -> box_state ->
  box_state or_bottom

val api_apron_finalize_call : var_id list -> box_state -> box_state or_bottom

val api_apron_memexec_overwrite :
  var_id list -> box_state -> box_state -> box_state

val api_ctx_prod_top : simple_ctx*simple_ctx

val api_ctx_prod_narrow :
  (simple_ctx*simple_ctx) -> (simple_ctx*simple_ctx) ->
  (simple_ctx*simple_ctx) or_bottom

val api_loc_prod_size_checked : (simple_loc*simple_loc) -> z_or_top or_bottom

val api_loc_prod_is_volatile : (simple_loc*simple_loc) -> bool

val api_loc_prod_assume_no_overlap :
  bool -> (simple_loc*simple_loc) -> (simple_loc*simple_loc) ->
  ((simple_loc*simple_loc)*(simple_loc*simple_loc)) eva_truth

val api_loc_prod_assume_valid_loc :
  bool -> bool -> (simple_loc*simple_loc) -> (simple_loc*simple_loc) eva_truth

val api_loc_prod_to_value : (simple_loc*simple_loc) -> itv or_bottom
