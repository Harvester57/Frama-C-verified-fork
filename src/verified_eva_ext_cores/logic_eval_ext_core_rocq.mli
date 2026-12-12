
val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val app : 'a1 list -> 'a1 list -> 'a1 list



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
 end

module Coq_Z :
 sig
  val to_nat : Zarith_shim.z -> int

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

val inject_Z : Zarith_shim.z -> q

val qeq_bool : q -> q -> bool

val qle_bool : q -> q -> bool

val qplus : q -> q -> q

val qmult : q -> q -> q

val qopp : q -> q

val qminus : q -> q -> q

val qinv : q -> q

val qdiv : q -> q -> q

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

val flt_pos_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_neg_inf : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_min_fin : Zarith_shim.z -> Zarith_shim.z -> flt

val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_eqb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool

val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt

val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt



type fval =
| FNaN
| FItv of flt * flt * bool

type 'a or_bottom =
| Bottom
| Value of 'a

type truth =
| True
| False
| Unknown

val top_finite : Zarith_shim.z -> Zarith_shim.z -> fval

val is_finite : Zarith_shim.z -> Zarith_shim.z -> fval -> truth

val is_infinite : Zarith_shim.z -> Zarith_shim.z -> fval -> truth

val is_not_nan : Zarith_shim.z -> Zarith_shim.z -> fval -> truth

type status =
| STrue
| SFalse
| SUnknown

val status_eqb : status -> status -> bool

val st_not : status -> status

val st_implies : status -> status -> status

val st_weaken : status -> status

val of_truth : truth -> status

type consolidated =
| CValid
| CInvalid
| CUnknown
| CNone

type emission = { em_status : status; em_hyps : bool list }

val consolidate : emission option -> consolidated

val narrow : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom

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

val backward_is_nan :
  Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval or_bottom

val backward_is_finite :
  Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval or_bottom

val pinf_itv : Zarith_shim.z -> Zarith_shim.z -> fval

val minf_itv : Zarith_shim.z -> Zarith_shim.z -> fval

val a_is_finite : Zarith_shim.z -> Zarith_shim.z -> fval -> status

val a_is_infinite : Zarith_shim.z -> Zarith_shim.z -> fval -> status

val a_is_nan : Zarith_shim.z -> Zarith_shim.z -> fval -> status

val a_is_plus_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> status

val a_is_minus_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> status

val reduce_is_finite :
  Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval or_bottom

val reduce_is_nan :
  Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval or_bottom

val qmin : q -> q -> q

val qmax : q -> q -> q

val qabs : q -> q

type ritv =
| RBot
| RItv of q option * q option

val r_top : ritv

val r_single : q -> ritv

val r_range : q -> q -> ritv

val omap2 : (q -> q -> q) -> q option -> q option -> q option

val r_add : ritv -> ritv -> ritv

val r_neg : ritv -> ritv

val r_sub : ritv -> ritv -> ritv

val r_scale_nonneg : q -> ritv -> ritv

val r_scale : q -> ritv -> ritv

val omin : q option -> q option -> q option

val omax : q option -> q option -> q option

val omin_hi : q option -> q option -> q option

val omax_lo : q option -> q option -> q option

val r_min : ritv -> ritv -> ritv

val r_max : ritv -> ritv -> ritv

val r_abs : ritv -> ritv

val r_divc : ritv -> q -> ritv

val q_div : q -> q -> q option

type rrel =
| QLt
| QLe
| QGt
| QGe
| QEq
| QNe

val qlt_b : q -> q -> bool

val r_lt : ritv -> ritv -> status

val r_le : ritv -> ritv -> status

val r_eq : ritv -> ritv -> status

val r_cmp : rrel -> ritv -> ritv -> status

type rexpr =
| EVar
| EConst of q
| EAdd of rexpr * rexpr
| ESub of rexpr * rexpr
| EScale of q * rexpr
| EDivC of rexpr * q

val ceval : rexpr -> Zarith_shim.z -> q option

type nval =
| NBot
| NReal of ritv
| NTop

val lift1 : bool -> (ritv -> ritv) -> nval -> nval

val lift2 : bool -> (ritv -> ritv -> ritv) -> nval -> nval -> nval

val aeval : bool -> Zarith_shim.z -> Zarith_shim.z -> rexpr -> nval

val backward_left : nval -> nval -> nval option

val extremum_upstream : Zarith_shim.z -> Zarith_shim.z -> rexpr -> nval option

val extremum_fixed : Zarith_shim.z -> Zarith_shim.z -> rexpr -> nval option

val cmax_from : rexpr -> Zarith_shim.z -> int -> q -> q option

val cmax : rexpr -> Zarith_shim.z -> Zarith_shim.z -> q option

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

val opt_map2 : ('a1 -> 'a2 -> 'a3) -> 'a1 option -> 'a2 option -> 'a3 option

val min_le_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val max_ge_elt : Zarith_shim.z option -> Zarith_shim.z -> bool

val top : itv

val inject_singleton : Zarith_shim.z -> itv

val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val mem : Zarith_shim.z -> itv -> bool

type bkind =
| KHeap
| KStack
| KGlobal

val bkind_eqb : bkind -> bkind -> bool

type alife = { may_alive : bool; may_dead : bool }

type astate = { a_kind : (Zarith_shim.z -> bkind);
                a_life : (Zarith_shim.z -> alife);
                a_alloc : Zarith_shim.z list }

type aptr = (Zarith_shim.z * itv) list

val itv_is_zero : itv -> bool

val itv_contains_zero : itv -> bool

val result_of : (bool * bool) -> status

val freeable_step_upstream :
  astate -> (Zarith_shim.z * itv) -> (bool * bool) -> bool * bool

val freeable_upstream : astate -> aptr -> status

val freeable_step :
  astate -> (Zarith_shim.z * itv) -> (bool * bool) -> bool * bool

val freeable_fixed : astate -> aptr -> status

val allocable_fixed : astate -> Zarith_shim.z list -> status

val fresh_fixed : astate -> astate -> Zarith_shim.z -> status

type abyte = { ab_val : bool; ab_uninit : bool; ab_esc : bool }

val a_initialized : abyte list -> status

val a_dangling : abyte list -> status

val reduce_byte_init : abyte -> abyte option

val reduce_byte_dangling : abyte -> abyte option

val map_opt : (abyte -> abyte option) -> abyte list -> abyte list option

val apply_frees : astate -> Zarith_shim.z list -> astate

type binding = { b_start : Zarith_shim.z; b_stop : Zarith_shim.z;
                 b_value : Zarith_shim.z; b_vsize : Zarith_shim.z;
                 b_voffset : Zarith_shim.z }

type offsetmap = binding list

val overlaps : Zarith_shim.z -> Zarith_shim.z -> binding -> bool

val under_upstream :
  offsetmap -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z list

val first_read :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val binding_ok :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binding
  -> bool

val under_fixed :
  offsetmap -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z list

val add : itv -> itv -> itv

type label =
| LHere
| LPre
| LOld
| LPost
| LLoopEntry
| LLoopCurrent
| LInit
| LC of int

type term =
| TConst of Zarith_shim.z
| TCell of Zarith_shim.z
| TAdd of term * term
| TAt of label * term

type cmem = Zarith_shim.z -> Zarith_shim.z

type cenv = label -> cmem option

val ceval0 : cenv -> label -> term -> Zarith_shim.z option

type amem = Zarith_shim.z -> itv

type aenv = label -> amem option

val aeval0 : aenv -> label -> term -> itv option

val a_le : itv option -> itv option -> status

val eval_le_at : aenv -> term -> term -> status

val havoc : amem -> Zarith_shim.z list -> amem

val active_behaviors : status list -> bool list

val behavior_clause_status : status -> status -> status

val refine_active : bool -> status -> bool option

val per_behavior_status_upstream : status -> status -> status

val for_behavior_annot_upstream : status -> status -> status

val for_behavior_annot : status -> status -> status

val use_spec_post_upstream : status -> bool -> emission option

val use_spec_post : status -> bool -> emission option

val incl_b : Zarith_shim.z list -> Zarith_shim.z list -> bool

val found_deps :
  (Zarith_shim.z -> Zarith_shim.z list) -> Zarith_shim.z list -> Zarith_shim.z
  list

val check_from_upstream :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list ->
  (Zarith_shim.z -> Zarith_shim.z list) -> status

val check_from :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list ->
  (Zarith_shim.z -> Zarith_shim.z list) -> status

type rtype =
| RInt
| RFloat
| RPtr
| RStructArith
| RStructPtr

type rval = { rv_int : bool; rv_bases : Zarith_shim.z list }

val returned_value : rtype -> rval

val result_after_from : rtype -> rval list -> rval

val dprec : Zarith_shim.z

val demax : Zarith_shim.z

type dfval = fval

val api_is_finite : dfval -> status

val api_is_infinite : dfval -> status

val api_is_nan : dfval -> status

val api_is_plus_infinity : dfval -> status

val api_is_minus_infinity : dfval -> status

val api_reduce_is_finite : bool -> dfval -> dfval or_bottom

val api_reduce_is_nan : bool -> dfval -> dfval or_bottom

val api_q : Zarith_shim.z -> Zarith_shim.z -> q

val api_r_range : q option -> q option -> ritv

val api_r_mem : ritv -> q -> bool

val api_r_add : ritv -> ritv -> ritv

val api_r_sub : ritv -> ritv -> ritv

val api_r_neg : ritv -> ritv

val api_r_scale : q -> ritv -> ritv

val api_r_divc : ritv -> q -> ritv

val api_r_min : ritv -> ritv -> ritv

val api_r_max : ritv -> ritv -> ritv

val api_r_abs : ritv -> ritv

val api_r_cmp : rrel -> ritv -> ritv -> status

val api_qmin : q -> q -> q

val api_qmax : q -> q -> q

val api_qabs : q -> q

val api_qle : q -> q -> bool

val api_qeq : q -> q -> bool

val api_ceval : rexpr -> Zarith_shim.z -> q option

val api_aeval : Zarith_shim.z -> Zarith_shim.z -> rexpr -> nval

val api_extremum : Zarith_shim.z -> Zarith_shim.z -> rexpr -> nval option

val api_extremum_upstream :
  Zarith_shim.z -> Zarith_shim.z -> rexpr -> nval option

val api_cmax : rexpr -> Zarith_shim.z -> Zarith_shim.z -> q option

val api_itv_single : Zarith_shim.z -> itv

val api_itv_range : Zarith_shim.z option -> Zarith_shim.z option -> itv

val api_itv_mem : Zarith_shim.z -> itv -> bool

val api_freeable : astate -> aptr -> status

val api_freeable_upstream : astate -> aptr -> status

val api_allocable : astate -> Zarith_shim.z list -> status

val api_fresh : astate -> astate -> Zarith_shim.z -> status

val api_initialized : abyte list -> status

val api_dangling : abyte list -> status

val api_reduce_initialized : abyte list -> abyte list option

val api_reduce_dangling : abyte list -> abyte list option

val api_apply_frees : astate -> Zarith_shim.z list -> astate

val api_under :
  offsetmap -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z list

val api_under_upstream :
  offsetmap -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z list

val api_aeval_at : aenv -> label -> term -> itv option

val api_ceval_at : cenv -> label -> term -> Zarith_shim.z option

val api_le_at : aenv -> term -> term -> status

val api_havoc : amem -> Zarith_shim.z list -> amem

val api_active_behaviors : status list -> bool list

val api_behavior_clause : status -> status -> status

val api_per_behavior_upstream : status -> status -> status

val api_for_behavior : status -> status -> status

val api_for_behavior_upstream : status -> status -> status

val api_use_spec_post : status -> bool -> consolidated

val api_use_spec_post_upstream : status -> bool -> consolidated

val api_check_from :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list ->
  (Zarith_shim.z -> Zarith_shim.z list) -> status

val api_check_from_upstream :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list ->
  (Zarith_shim.z -> Zarith_shim.z list) -> status

val api_result_after_from : rtype -> rval list -> rval

val api_st_implies : status -> status -> status

val api_st_not : status -> status
