
val xorb : bool -> bool -> bool

val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



module Nat :
 sig
  val eqb : int -> int -> bool

  val leb : int -> int -> bool

  val ltb : int -> int -> bool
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

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type var = int

type mem = var -> Zarith_shim.z -> Zarith_shim.z

val upd : mem -> var -> Zarith_shim.z -> Zarith_shim.z -> mem

val bind : mem -> var list -> Zarith_shim.z list -> mem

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

val eval : mem -> expr -> Zarith_shim.z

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

val label_eqb : label -> label -> bool

type aloc =
| ALoc of var * Zarith_shim.z
| ARange of var * Zarith_shim.z * Zarith_shim.z
| AAll of var

val aloc_incl1 : aloc -> aloc -> bool

val alocs_incl : aloc list -> aloc list -> bool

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

type ctx = { c_mem : mem; c_lab : (label -> mem option);
             c_log : (int -> Zarith_shim.z); c_res : Zarith_shim.z }

val set_mem : ctx -> mem -> ctx

val set_lab : ctx -> label -> mem -> ctx

val set_res : ctx -> Zarith_shim.z -> ctx

val lab_mem : ctx -> label -> mem option

val teval : ctx -> term -> Zarith_shim.z

val term_of_expr : expr -> term

val log0 : int -> Zarith_shim.z

val ctx_of : (label -> mem option) -> mem -> ctx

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

type fdecl = { f_formals : var list; f_req : pred; f_ens : pred;
               f_asg : aloc list; f_body : stmt }

type fenv = int -> fdecl option

type post = { q_n : pred; q_b : pred; q_c : pred; q_r : pred }

type lenv = label -> mem option

val nolab : lenv

val lset : lenv -> label -> mem -> lenv

val select_case : Zarith_shim.z -> cases -> cases option

val select_default : cases -> cases

val select : Zarith_shim.z -> cases -> cases

val var_dec : int -> term option -> pred

val nolabels : stmt -> bool

val nolabels_cases : cases -> bool

val lab_ok : (label -> bool) -> label -> bool

val tok : (label -> bool) -> bool -> term -> bool

val pok : (label -> bool) -> bool -> pred -> bool

val trelabel : (label -> label) -> term -> term

val prelabel : (label -> label) -> pred -> pred

val norm_label : int option -> label -> label

val norm_label_here : label -> label

val tflat : term -> term

val tformals : var list -> term -> term

type asg =
| AsNothing
| AsLoc of var * term
| AsRange of var * term * term
| AsAll of var
| AsUnion of asg * asg

val tconst : term -> Zarith_shim.z option

val compile_asg : asg -> aloc list option

val formal_alocs : var list -> aloc list

val call_alocs : fdecl -> aloc list

val swrites : fenv -> stmt -> aloc list

val swrites_cases : fenv -> cases -> aloc list

val visible : int list -> label -> bool

val uok : int list -> pred -> bool

val var_ok : int list -> term option -> bool

val wf : int list -> stmt -> bool

val wf_cases : int list -> cases -> bool

val ens_labels : label -> bool

val wf_fd : fdecl -> bool

val tc : expr -> term

val ptrue_e : expr -> pred

val pfalse_e : expr -> pred

val pin1 : aloc -> var -> term -> pred

val pin_alocs : aloc list -> var -> term -> pred

val frames_pred : aloc list list -> var -> term -> pred

val frames_incl : aloc list list -> aloc list -> bool

val seq_post : post -> pred -> post

val switch_post : post -> post

val inv_at : int -> pred -> pred

val body_post : int -> pred -> term option -> post -> post

val pre_cs : label -> label

val build_switch : term -> (Zarith_shim.z * pred) list -> pred -> pred

val wp : fenv -> aloc list list -> stmt -> post -> pred

val wp_cases :
  fenv -> aloc list list -> cases -> post -> (pred * (Zarith_shim.z * pred)
  list) * pred

val fpost : fdecl -> post

val fvc : fenv -> fdecl -> pred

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

val qf : lform -> bool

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

val tsubst : int -> lterm -> lterm -> lterm

val fsubst : int -> lterm -> lform -> lform

val step_subst : int -> lterm -> step -> step

val seqn_subst : int -> lterm -> seqn -> seqn

val alts_subst : int -> lterm -> alts -> alts

val tocc : int -> lterm -> bool

val as_def : lform -> (int * lterm) option

val find_def : seqn -> ((int * lterm) * seqn) option

val letify : sequent -> sequent option

val simp_seqn : seqn -> seqn option

val simp : sequent -> sequent option

val clean : (lform -> bool) -> seqn -> seqn

val fweak : (lform -> bool) -> bool -> lform -> lform

val filter_step : bool -> (lform -> bool) -> step -> step

val filter_seqn : bool -> (lform -> bool) -> seqn -> seqn

val filter_alts : bool -> (lform -> bool) -> alts -> alts

val filter_seq : (lform -> bool) -> sequent -> sequent

val filter_seq_upstream : (lform -> bool) -> sequent -> sequent

val split_goal : sequent -> sequent list option

val split_branch : sequent -> sequent list option

type tactic = sequent -> sequent list option

val with_hyp : sequent -> lform -> lform -> sequent

val lv : int -> lterm

val lc : Zarith_shim.z -> lterm

val cmp : rel -> lterm -> lterm -> lform

val tac_cut : lform -> tactic

val drop_nth : int -> seqn -> seqn

val tac_clear : int -> tactic

val tac_split : tactic

val tac_split_upstream : tactic

val tac_nf_xor : tactic

val tac_nf_xor_upstream : tactic

val zrange : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val tac_range : lterm -> Zarith_shim.z -> Zarith_shim.z -> tactic

val focc : int -> lform -> bool

val step_occ : int -> step -> bool

val seqn_occ : int -> seqn -> bool

val alts_occ : int -> alts -> bool

val tac_induction : int -> int -> Zarith_shim.z -> tactic

val binop_eqb : binop -> binop -> bool

val lterm_eqb : lterm -> lterm -> bool

val trepl : lterm -> lterm -> lterm -> lterm

val frepl : lterm -> lterm -> lform -> lform

val tac_rewrite : tactic

val rewrite_under : sequent -> lform -> lterm -> lterm -> sequent list

val nonneg : lterm -> lform

val tac_shift_left : lterm -> Zarith_shim.z -> tactic

val tac_shift_right : lterm -> Zarith_shim.z -> tactic

val tac_modmask : lterm -> Zarith_shim.z -> tactic

val ov_value : Zarith_shim.z -> Zarith_shim.z -> lterm -> lterm

val tac_overflow : Zarith_shim.z -> Zarith_shim.z -> lterm -> tactic

val tac_overflow_upstream : Zarith_shim.z -> Zarith_shim.z -> lterm -> tactic

val tac_congruence : sequent -> sequent list option

val tac_congruence_upstream : sequent -> sequent list option

val tac_compute_ite : lterm -> lterm -> lterm -> tactic

val tac_compute_ite_upstream : lterm -> lterm -> lterm -> tactic

val sep_cases : lterm -> lterm -> lterm -> lterm -> lform

val tac_separated : tactic

val tac_separated_upstream : tactic

val tac_filter : (lform -> bool) -> tactic

val tac_filter_upstream : (lform -> bool) -> tactic

val tac_lemma : lform list -> int -> int -> tactic

val tac_lemma_upstream : lform list -> int -> int -> tactic

type bclause = { b_guard : (var * Zarith_shim.z) option; b_locs : aloc list }

val guard_holds : mem -> bclause -> bool

type frame = aloc list option

val frame_upstream : bclause list -> frame

val frame_fixed : mem -> bclause list -> frame

type call_kind =
| Direct of int
| Indirect of int list option

val calls_upstream : call_kind list -> int list

val dead_exit_upstream : call_kind list -> bool

val dead_exit_fixed : call_kind list -> bool

val to_int64 : Zarith_shim.z -> Zarith_shim.z option

val case_values_upstream : Zarith_shim.z list -> Zarith_shim.z list option

val case_values_fixed : Zarith_shim.z list -> Zarith_shim.z list option

val sig_upstream_pass1 : int list -> int list

val sig_upstream_final : (int -> int) -> int list -> int list

val sig_fixed : int -> int list

val swap01 : int -> int

val step_qf : step -> bool

val seqn_qf : seqn -> bool

val alts_qf : alts -> bool

val step_dec : genv -> step -> bool

val seqn_dec : genv -> seqn -> bool

val alts_dec : genv -> alts -> bool

val seq_qf : sequent -> bool

val seq_holds : genv -> sequent -> bool

val pqf : pred -> bool

val pdec : ctx -> pred -> bool

val entry_ctx : mem -> ctx

val vc_at : fenv -> fdecl -> mem -> bool option

val api_genv_of_list : Zarith_shim.z list -> genv

val mem_of_list : ((var * Zarith_shim.z) * Zarith_shim.z) list -> mem

val api_mem_of_list : ((var * Zarith_shim.z) * Zarith_shim.z) list -> mem

val api_mem_read : mem -> var -> Zarith_shim.z -> Zarith_shim.z

val fenv_of_list : (int * fdecl) list -> fenv

val api_fenv_of_list : (int * fdecl) list -> fenv

val api_eval : mem -> expr -> Zarith_shim.z

val api_binop : binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_norm_label : int option -> label -> label

val api_norm_label_here : label -> label

val api_prelabel_norm : int option -> pred -> pred

val api_compile_asg : asg -> aloc list option

val api_tflat : term -> term

val api_tformals : var list -> term -> term

val api_wp : fenv -> aloc list list -> stmt -> post -> pred

val api_fvc : fenv -> fdecl -> pred

val api_wf : int list -> stmt -> bool

val api_pqf : pred -> bool

val api_pdec : mem -> pred -> bool

val api_vc_at : fenv -> fdecl -> mem -> bool option

val api_wf_fd : fdecl -> bool

val api_swrites : fenv -> stmt -> aloc list

val api_call_alocs : fdecl -> aloc list

val api_select : Zarith_shim.z -> cases -> cases

val api_frame : mem -> bclause list -> frame

val api_frame_upstream : bclause list -> frame

val api_dead_exit : call_kind list -> bool

val api_dead_exit_upstream : call_kind list -> bool

val api_case_values : Zarith_shim.z list -> Zarith_shim.z list option

val api_case_values_upstream : Zarith_shim.z list -> Zarith_shim.z list option

val api_sig : int -> int list

val api_sig_upstream : int list -> int list

val api_fdec : genv -> lform -> bool

val api_seq_holds : genv -> sequent -> bool

val api_seq_qf : sequent -> bool

val api_letify : sequent -> sequent option

val api_simp : sequent -> sequent option

val api_clean_var : int -> sequent -> sequent

val api_filter_var : int -> sequent -> sequent

val api_filter_var_upstream : int -> sequent -> sequent

val api_split_goal : sequent -> sequent list option

val api_split_branch : sequent -> sequent list option

val api_tac_cut : lform -> sequent -> sequent list option

val api_tac_clear : int -> sequent -> sequent list option

val api_tac_split : sequent -> sequent list option

val api_tac_split_upstream : sequent -> sequent list option

val api_tac_nf_xor : sequent -> sequent list option

val api_tac_nf_xor_upstream : sequent -> sequent list option

val api_tac_range :
  lterm -> Zarith_shim.z -> Zarith_shim.z -> sequent -> sequent list option

val api_tac_induction :
  int -> int -> Zarith_shim.z -> sequent -> sequent list option

val api_tac_rewrite : sequent -> sequent list option

val api_tac_shift_left :
  lterm -> Zarith_shim.z -> sequent -> sequent list option

val api_tac_shift_right :
  lterm -> Zarith_shim.z -> sequent -> sequent list option

val api_tac_modmask : lterm -> Zarith_shim.z -> sequent -> sequent list option

val api_tac_overflow :
  Zarith_shim.z -> Zarith_shim.z -> lterm -> sequent -> sequent list option

val api_tac_overflow_upstream :
  Zarith_shim.z -> Zarith_shim.z -> lterm -> sequent -> sequent list option

val api_tac_congruence : sequent -> sequent list option

val api_tac_congruence_upstream : sequent -> sequent list option

val api_tac_compute_ite :
  lterm -> lterm -> lterm -> sequent -> sequent list option

val api_tac_compute_ite_upstream :
  lterm -> lterm -> lterm -> sequent -> sequent list option

val api_tac_separated : sequent -> sequent list option

val api_tac_separated_upstream : sequent -> sequent list option

val api_tac_filter_var : int -> sequent -> sequent list option

val api_tac_filter_var_upstream : int -> sequent -> sequent list option

val api_tac_lemma : lform list -> int -> int -> sequent -> sequent list option

val api_tac_lemma_upstream :
  lform list -> int -> int -> sequent -> sequent list option

val api_refuted_at : sequent list option -> genv -> sequent -> bool
