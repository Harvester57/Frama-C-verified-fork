
val xorb : bool -> bool -> bool

val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val app : 'a1 list -> 'a1 list -> 'a1 list



module Nat :
 sig
  val eqb : int -> int -> bool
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

val seq : int -> int -> int list

val nth : int -> 'a1 list -> 'a1 -> 'a1

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type var = int

type mem = var -> Zarith_shim.z -> Zarith_shim.z

val upd : mem -> var -> Zarith_shim.z -> Zarith_shim.z -> mem

val mem0 : mem

type binop =
| OAdd
| OSub
| OMul
| ODiv
| OMod
| OLt
| OLe
| OEq
| ONe
| OLand
| OLor
| OBand
| OBor
| OBxor
| OShl
| OShr

val b2z : bool -> Zarith_shim.z

val binop_sem : binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type expr =
| EConst of Zarith_shim.z
| EVar of var
| EIdx of var * expr
| EBin of binop * expr * expr
| ENeg of expr
| ENot of expr

type label =
| LHere
| LPre
| LOld
| LPost
| LInit
| LLoopEntry
| LLoopCurrent
| LStmt of int
| LLoop of int
| LIter of int
| LCallSite

type aloc =
| ALoc of var * Zarith_shim.z
| ARange of var * Zarith_shim.z * Zarith_shim.z
| AAll of var

type rel =
| RLt
| RLe
| REq
| RNe

val rel_dec : rel -> Zarith_shim.z -> Zarith_shim.z -> bool

type term =
| TConst of Zarith_shim.z
| TVar of var
| TIdx of var * term
| TLog of int
| TResult
| TBin of binop * term * term
| TNeg of term
| TNot of term
| TAt of term * label

type pred =
| PTrue
| PFalse
| PRel of rel * term * term
| PNot of pred
| PAnd of pred * pred
| POr of pred * pred
| PImp of pred * pred
| PForall of int * pred
| PExists of int * pred
| PAt of pred * label
| PLet of var * term * term * pred
| PBind of var list * term list * pred
| PHavoc of aloc list * pred
| PSnap of label * pred
| PSetRes of term * pred
| PForallRes of pred

type stmt =
| SSkip
| SAssign of var * expr
| SStore of var * expr * expr
| SSeq of stmt * stmt
| SIf of expr * stmt * stmt
| SWhile of int * pred * aloc list * term option * expr * stmt
| SBreak
| SContinue
| SReturn of expr
| SAssert of pred
| SLabel of int * stmt
| SSwitch of expr * cases
| SCall of var * int * expr list
and cases =
| CNil
| CCase of Zarith_shim.z option * stmt * cases

val select_case : Zarith_shim.z -> cases -> cases option

val select_default : cases -> cases

val select : Zarith_shim.z -> cases -> cases

val norm_label_here : label -> label

type lterm =
| LVar of int
| LBnd of int
| LCst of Zarith_shim.z
| LOp of binop * lterm * lterm
| LNeg of lterm
| LWrap of Zarith_shim.z * Zarith_shim.z * lterm
| LIte of lterm * lterm * lterm

type lform =
| FTrue
| FFalse
| FCmp of rel * lterm * lterm
| FNot of lform
| FAnd of lform * lform
| FOr of lform * lform
| FImp of lform * lform
| FXor of lform * lform
| FSep of lterm * lterm * lterm * lterm
| FForall of lform
| FExists of lform

type genv = int -> Zarith_shim.z

val wrap : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val leval : genv -> Zarith_shim.z list -> lterm -> Zarith_shim.z

val sep_dec :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val fdec : genv -> Zarith_shim.z list -> lform -> bool

type step =
| Have of lform
| When of lform
| Core of lform
| Init of lform
| Typ of lform
| Branch of lform * seqn * seqn
| Either of alts
and seqn =
| SNil
| SCons of step * seqn
and alts =
| ANil
| ACons of seqn * alts

type sequent = { hyps : seqn; goal : lform }

val sapp : seqn -> seqn -> seqn

val tclosed : lterm -> bool

val tocc : int -> lterm -> bool

val simp_seqn : seqn -> seqn option

val simp : sequent -> sequent option

val fweak : (lform -> bool) -> bool -> lform -> lform

val filter_step : bool -> (lform -> bool) -> step -> step

val filter_seqn : bool -> (lform -> bool) -> seqn -> seqn

val filter_alts : bool -> (lform -> bool) -> alts -> alts

val filter_seq : (lform -> bool) -> sequent -> sequent

type tactic = sequent -> sequent list option

val with_hyp : sequent -> lform -> lform -> sequent

val lc : Zarith_shim.z -> lterm

val cmp : rel -> lterm -> lterm -> lform

val tac_split : tactic

val tac_nf_xor : tactic

val zrange : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val tac_range : lterm -> Zarith_shim.z -> Zarith_shim.z -> tactic

val focc : int -> lform -> bool

val binop_eqb : binop -> binop -> bool

val lterm_eqb : lterm -> lterm -> bool

val trepl : lterm -> lterm -> lterm -> lterm

val frepl : lterm -> lterm -> lform -> lform

val nonneg : lterm -> lform

val tac_congruence : sequent -> sequent list option

val tac_compute_ite : lterm -> lterm -> lterm -> tactic

val sep_cases : lterm -> lterm -> lterm -> lterm -> lform

val tac_separated : tactic

type bclause = { b_guard : (var * Zarith_shim.z) option; b_locs : aloc list }

val guard_holds : mem -> bclause -> bool

type frame = aloc list option

val frame_fixed : mem -> bclause list -> frame

type call_kind =
| Direct of int
| Indirect of int list option

val dead_exit_fixed : call_kind list -> bool

val to_int64 : Zarith_shim.z -> Zarith_shim.z option

val sig_fixed : int -> int list

val step_dec : genv -> step -> bool

val seqn_dec : genv -> seqn -> bool

val alts_dec : genv -> alts -> bool

val seq_holds : genv -> sequent -> bool

val api_genv_of_list : Zarith_shim.z list -> genv

val mem_of_list : ((var * Zarith_shim.z) * Zarith_shim.z) list -> mem

val api_mem_of_list : ((var * Zarith_shim.z) * Zarith_shim.z) list -> mem

val api_binop : binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_norm_label_here : label -> label

val api_select : Zarith_shim.z -> cases -> cases

val api_frame : mem -> bclause list -> frame

val api_dead_exit : call_kind list -> bool

val api_sig : int -> int list

val api_seq_holds : genv -> sequent -> bool

val api_simp : sequent -> sequent option

val api_filter_var : int -> sequent -> sequent

val api_tac_split : sequent -> sequent list option

val api_tac_nf_xor : sequent -> sequent list option

val api_tac_range :
  lterm -> Zarith_shim.z -> Zarith_shim.z -> sequent -> sequent list option

val api_tac_congruence : sequent -> sequent list option

val api_tac_compute_ite :
  lterm -> lterm -> lterm -> sequent -> sequent list option

val api_tac_separated : sequent -> sequent list option

val api_refuted_at : sequent list option -> genv -> sequent -> bool
