
val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val app : 'a1 list -> 'a1 list -> 'a1 list



val bool_dec : bool -> bool -> bool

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

  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val combine : 'a1 list -> 'a2 list -> ('a1 * 'a2) list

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

val cast : Zarith_shim.z -> bool -> itv -> itv

val inv_truth : truth -> truth

val forward_le : itv -> itv -> truth

val forward_lt : itv -> itv -> truth

val forward_eq : itv -> itv -> truth

val forward_comp : relation -> itv -> itv -> truth

val diff_if_one : itv -> itv -> itv or_bottom

val backward_comp_left : relation -> itv -> itv -> itv or_bottom

type alarm_kind =
| AKDivisionByZero
| AKSignedOverflow
| AKShift
| AKIndexOutOfBound
| AKMemoryAccess
| AKInitialization
| AKDangling
| AKFloatToInt
| AKIsNanOrInfinite
| AKPointerComparison

val alarm_kind_index : alarm_kind -> Zarith_shim.z

type ikind = { ik_size : Zarith_shim.z; ik_signed : bool }

val ik_min : ikind -> Zarith_shim.z

val ik_max : ikind -> Zarith_shim.z

val wrap : ikind -> Zarith_shim.z -> Zarith_shim.z

val range_itv : ikind -> itv

val k_int : ikind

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
| BCmp of relation

type expr =
| EConst of Zarith_shim.z * ikind
| EVar of Zarith_shim.z * Zarith_shim.z * ikind
| EMem of expr * Zarith_shim.z * ikind
| EUnop of unop * expr * ikind
| EBinop of binop * expr * expr * ikind
| ECast of ikind * expr

val ekind : expr -> ikind

val relation_eq_dec : relation -> relation -> bool

val ikind_eq_dec : ikind -> ikind -> bool

val unop_eq_dec : unop -> unop -> bool

val binop_eq_dec : binop -> binop -> bool

val expr_eq_dec : expr -> expr -> bool

type vinfo = { vi_cells : Zarith_shim.z; vi_volatile : bool }

type venv = (Zarith_shim.z * vinfo) list

val vlookup : venv -> Zarith_shim.z -> vinfo option

val validb : venv -> Zarith_shim.z -> Zarith_shim.z -> bool

val is_volb : venv -> Zarith_shim.z -> bool

type alarm =
| AEva of alarm_kind
| AOverlap

val a_div0 : alarm

val a_ovf : alarm

val a_mem : alarm

val a_init : alarm

type acell = { ac_val : itv option; ac_uninit : bool }

type amem = Zarith_shim.z -> Zarith_shim.z -> acell

val astore : amem -> Zarith_shim.z -> Zarith_shim.z -> acell -> amem

val join_opt : itv option -> itv option -> itv option

val join_cell : acell -> acell -> acell

val join_amem : amem -> amem -> amem

type reductness =
| Unreduced
| Reduced
| Created
| Dull

type reduction_kind =
| Neither
| Forward
| Backward

val reductness_eqb : reductness -> reductness -> bool

val reduction_eqb : reduction_kind -> reduction_kind -> bool

type vrecord = { vr_value : itv; vr_reductness : reductness;
                 vr_volatile : bool; vr_alarms : alarm list;
                 vr_reduction : reduction_kind; vr_loc : Zarith_shim.z list }

type valuation = (expr * vrecord) list

val vfind : valuation -> expr -> vrecord option

val vadd : valuation -> expr -> vrecord -> valuation

val reduce_record : vrecord -> reduction_kind -> itv -> vrecord

val vreduce : valuation -> expr -> reduction_kind -> itv -> valuation

val singleton : Zarith_shim.z -> itv

val zero_one : itv

val handle_overflow : ikind -> itv -> itv or_bottom * alarm list

val lnot_itv : itv -> itv

val cmp_itv : relation -> itv -> itv -> itv

val unop_abs : unop -> ikind -> itv -> itv or_bottom * alarm list

val div_alarms : ikind -> itv -> itv -> alarm list

val binop_abs : binop -> ikind -> itv -> itv -> itv or_bottom * alarm list

val cast_abs : ikind -> itv -> itv

val zrange : Zarith_shim.z -> int -> Zarith_shim.z list

val enum_itv : itv -> Zarith_shim.z list option

val candidates : venv -> itv -> Zarith_shim.z -> Zarith_shim.z list * bool

val hull : Zarith_shim.z list -> itv

val read_bases :
  venv -> amem -> Zarith_shim.z list -> Zarith_shim.z -> ikind -> (itv
  option * bool) * bool

type fres = { fr_val : itv or_bottom; fr_alarms : alarm list; fr_vol : bool }

val finish :
  valuation -> expr -> itv or_bottom -> alarm list -> alarm list -> bool ->
  valuation * fres

val lval_result :
  valuation -> expr -> itv option -> bool -> bool -> alarm list ->
  Zarith_shim.z list -> valuation * fres

val fwd : venv -> amem -> valuation -> expr -> valuation * fres

val backward_reduction :
  itv -> reduction_kind -> itv option -> (itv * reduction_kind) option
  or_bottom

val swap_rel : relation -> relation

val neg_rel : relation -> relation

val both :
  itv or_bottom -> itv or_bottom -> (itv option * itv option) or_bottom

val cmp_back : relation -> itv -> itv -> (itv option * itv option) or_bottom

val binop_back :
  binop -> ikind -> itv -> itv -> itv -> (itv option * itv option) or_bottom

val unop_back : unop -> ikind -> itv option -> itv -> itv option or_bottom

val cell_compat : amem -> Zarith_shim.z -> Zarith_shim.z -> itv -> bool

val bwd :
  venv -> amem -> valuation -> expr -> itv option -> valuation or_bottom

val write_back : venv -> expr -> vrecord -> amem -> amem

val update : venv -> valuation -> amem -> amem

val cond_expr : expr -> bool -> expr

val reduce : venv -> amem -> expr -> bool -> amem or_bottom * alarm list

type lhost =
| HVar of Zarith_shim.z
| HMem of expr

type lval = { lv_host : lhost; lv_off : Zarith_shim.z; lv_kind : ikind;
              lv_bf : Zarith_shim.z option }

val lvaluate :
  venv -> amem -> valuation -> lval -> (valuation * Zarith_shim.z list
  option) * alarm list

val weak_store : amem -> Zarith_shim.z list -> Zarith_shim.z -> acell -> amem

val write_cell : amem -> Zarith_shim.z list -> Zarith_shim.z -> acell -> amem

val bf_abs : lval -> itv -> itv

val copy_source : bool -> lval -> expr -> lval option

val read_raw :
  venv -> amem -> Zarith_shim.z list -> Zarith_shim.z -> ikind -> acell

val assign :
  venv -> amem -> lval -> expr -> bool -> amem or_bottom * alarm list

val src_cell : venv -> amem -> Zarith_shim.z list -> Zarith_shim.z -> acell

val in_window : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val copy_cells :
  venv -> amem -> Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> amem

val overlap_alarm :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z
  -> Zarith_shim.z -> alarm list

val copy_struct :
  venv -> amem -> lhost -> lhost -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> amem or_bottom * alarm list

val case_conv : ikind -> Zarith_shim.z -> Zarith_shim.z

val case_guard : expr -> Zarith_shim.z -> relation -> expr

val switch_cases :
  venv -> amem -> expr -> Zarith_shim.z list -> amem or_bottom list

val switch_default :
  venv -> amem -> expr -> Zarith_shim.z list -> amem or_bottom

type callee = { cl_formals : Zarith_shim.z list; cl_ret : Zarith_shim.z;
                cl_written : Zarith_shim.z list;
                cl_body : (amem -> amem or_bottom) }

val eval_args : venv -> amem -> expr list -> itv list or_bottom * alarm list

val bind_formals : amem -> Zarith_shim.z list -> itv list -> amem

val reduce_one_arg :
  venv -> Zarith_shim.z list -> Zarith_shim.z list -> amem ->
  (Zarith_shim.z * expr) -> amem

val reduce_args : venv -> callee -> expr list -> amem -> amem

val call :
  venv -> amem -> callee -> expr list -> lval option -> amem or_bottom * alarm
  list

val et_top_cell : acell

val et_state : ((Zarith_shim.z * Zarith_shim.z) * acell) list -> amem

val et_cell_range : Zarith_shim.z -> Zarith_shim.z -> acell

val et_cell_const : Zarith_shim.z -> acell

val et_env : ((Zarith_shim.z * Zarith_shim.z) * bool) list -> venv

type cell_obs = { co_lo : Zarith_shim.z option; co_hi : Zarith_shim.z option;
                  co_has_value : bool; co_uninit : bool }

val et_obs_cell : acell -> cell_obs

val et_cell : amem -> Zarith_shim.z -> Zarith_shim.z -> cell_obs

val et_mem_member :
  amem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

type state_obs =
| SOBottom
| SOState of amem

val obs_state : amem or_bottom -> state_obs

val et_is_bottom : state_obs -> bool

val et_alarm_code : alarm -> Zarith_shim.z

type eval_obs = { eo_bottom : bool; eo_lo : Zarith_shim.z option;
                  eo_hi : Zarith_shim.z option;
                  eo_alarms : Zarith_shim.z list; eo_volatile : bool }

val et_eval : venv -> amem -> expr -> eval_obs

val et_eval_member : venv -> amem -> expr -> Zarith_shim.z -> bool

val et_valuation : venv -> amem -> expr -> valuation

val reductness_code : reductness -> Zarith_shim.z

val et_record :
  valuation -> expr -> (((Zarith_shim.z * bool) * Zarith_shim.z
  option) * Zarith_shim.z option) option

val et_reduce_valuation : venv -> amem -> expr -> bool -> valuation option

val et_assume : venv -> amem -> expr -> bool -> state_obs

val et_assume_alarms : venv -> amem -> expr -> bool -> Zarith_shim.z list

val et_assign : venv -> amem -> lval -> expr -> bool -> state_obs

val et_assign_alarms :
  venv -> amem -> lval -> expr -> bool -> Zarith_shim.z list

val et_copy_struct :
  venv -> amem -> lhost -> lhost -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> state_obs

val et_copy_struct_alarms :
  venv -> amem -> lhost -> lhost -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z list

val et_switch_cases :
  venv -> amem -> expr -> Zarith_shim.z list -> state_obs list

val et_switch_default :
  venv -> amem -> expr -> Zarith_shim.z list -> state_obs

val et_case_conv : ikind -> Zarith_shim.z -> Zarith_shim.z

val et_havoc_callee :
  Zarith_shim.z list -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list
  -> acell -> callee

val et_call : venv -> amem -> callee -> expr list -> lval option -> state_obs

type stmt =
| SSkip
| SAssign of lval * expr * bool
| SCopy of lhost * lhost * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| SAssume of expr * bool
| SSeq of stmt * stmt
| SIf of expr * stmt * stmt

val wfb : itv -> bool

val sanitize : amem -> amem

val join_obot : amem or_bottom -> amem or_bottom -> amem or_bottom

val exec : venv -> amem -> stmt -> amem or_bottom

val et_exec : venv -> amem -> stmt -> state_obs

val et_exported_ops : Zarith_shim.z
