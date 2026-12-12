
val implb : bool -> bool -> bool

val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



type uint =
| Nil
| D0 of uint
| D1 of uint
| D2 of uint
| D3 of uint
| D4 of uint
| D5 of uint
| D6 of uint
| D7 of uint
| D8 of uint
| D9 of uint

val revapp : uint -> uint -> uint

val rev : uint -> uint

module Little :
 sig
  val succ : uint -> uint
 end

module Nat :
 sig
  val eqb : int -> int -> bool

  val leb : int -> int -> bool

  val ltb : int -> int -> bool

  val to_little_uint : int -> uint -> uint

  val to_uint : int -> uint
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
 end

module Coq_Pos :
 sig
  val pred_N : Zarith_shim.z -> Zarith_shim.z

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module N :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Coq_N :
 sig
  val add : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val mul : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool

  val to_nat : Zarith_shim.z -> int

  val of_nat : int -> Zarith_shim.z
 end

val zero : char

val one : char

val shift : bool -> char -> char

val ascii_of_pos : Zarith_shim.z -> char

val ascii_of_N : Zarith_shim.z -> char

val ascii_of_nat : int -> char

val n_of_digits : bool list -> Zarith_shim.z

val n_of_ascii : char -> Zarith_shim.z

val nat_of_ascii : char -> int

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val nth_error : 'a1 list -> int -> 'a1 option

val last : 'a1 list -> 'a1 -> 'a1

val rev0 : 'a1 list -> 'a1 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val find : ('a1 -> bool) -> 'a1 list -> 'a1 option

module Z :
 sig
  val to_nat : Zarith_shim.z -> int

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

type term =
| TVar of int
| TCst of Zarith_shim.z
| TAdd of term * term
| TSub of term * term
| TMul of term * term
| TQuot of term * term
| TRem of term * term
| TFun of int * term
| TLand of term * term
| TLsl of term * term
| TLsr of term * term
| TGet of aterm * term
and aterm =
| AVar of int
| ASet of aterm * term * term

type form =
| FTrue
| FFalse
| FEq of term * term
| FLe of term * term
| FLt of term * term
| FPred of int * term
| FBit of term * Zarith_shim.z
| FNot of form
| FAnd of form * form
| FOr of form * form
| FImp of form * form
| FIf of form * form * form
| FAll of int * form
| FEx of int * form

type step =
| SHave of form
| SBranch of form * seq * seq
| SEither of cases
and seq =
| SNil
| SCons of step * seq
and cases =
| CNil
| CCons of seq * cases

type sequent = seq * form

type model = { mv : (int -> Zarith_shim.z);
               mf : (int -> Zarith_shim.z -> Zarith_shim.z);
               mp : (int -> Zarith_shim.z -> bool);
               ma : (int -> Zarith_shim.z -> Zarith_shim.z) }

val upd : model -> int -> Zarith_shim.z -> model

val teval : model -> term -> Zarith_shim.z

val aeval : model -> aterm -> Zarith_shim.z -> Zarith_shim.z

val feval : Zarith_shim.z list -> model -> form -> bool

val step_eval : Zarith_shim.z list -> model -> step -> bool

val seq_eval : Zarith_shim.z list -> model -> seq -> bool

val cases_eval : Zarith_shim.z list -> model -> cases -> bool

val refutes : Zarith_shim.z list -> model -> sequent -> bool

type tactic = sequent -> sequent list option

val term_eqb : term -> term -> bool

val aterm_eqb : aterm -> aterm -> bool

val tfree : int -> term -> bool

val afree : int -> aterm -> bool

val ffree : int -> form -> bool

val tsubst : term -> term -> term -> term

val asubst : term -> term -> aterm -> aterm

val fsubst : term -> term -> form -> form

val ssubst_step : term -> term -> step -> step

val ssubst_seq : term -> term -> seq -> seq

val ssubst_cases : term -> term -> cases -> cases

val sequent_subst : term -> term -> sequent -> sequent

val ssize : step -> int

val qsize : seq -> int

val csize : cases -> int

val s_at : step -> int -> step option

val q_at : seq -> int -> step option

val c_at : cases -> int -> step option

val q_top : seq -> int -> step option

val s_rep : step -> int -> step -> step

val q_rep : seq -> int -> step -> seq

val c_rep : cases -> int -> step -> cases

val s_ins : step -> int -> step -> step

val q_ins : seq -> int -> step -> seq

val c_ins : cases -> int -> step -> cases

type lookup = seq -> int -> step option

val rewrite_core : lookup -> bool -> int -> tactic

val tac_rewrite_upstream : bool -> int -> tactic

val tac_rewrite : bool -> int -> tactic

val absurd_core : lookup -> int -> tactic

val tac_absurd_upstream : int -> tactic

val tac_absurd : int -> tactic

val contrapose_core : lookup -> int -> tactic

val tac_contrapose_upstream : int -> tactic

val tac_contrapose : int -> tactic

val tac_absurd_goal : tactic

val tac_choice : bool -> tactic

val tac_split_branch : int -> tactic

val tac_cut : form -> int -> tactic

val tac_clear : int -> tactic

val split_forall_if_core : bool -> int -> tactic

val tac_split_forall_if_upstream : int -> tactic

val tac_split_forall_if : int -> tactic

val bittest_inf : term -> Zarith_shim.z -> form

val bittest_sup : term -> Zarith_shim.z -> form

val tac_bittest : term -> Zarith_shim.z -> int -> tactic

val wrap63 : Zarith_shim.z -> Zarith_shim.z

val mask_upstream : int -> Zarith_shim.z

val mask_exact : int -> Zarith_shim.z

val bits_conj : (int -> Zarith_shim.z) -> term -> term -> int -> form

val range_form : term -> int -> form

val bitwised_core : (int -> Zarith_shim.z) -> Zarith_shim.z -> tactic

val tac_bitwised_upstream : Zarith_shim.z -> tactic

val tac_bitwised : Zarith_shim.z -> tactic

val guarded_rewrite : form -> term -> term -> tactic

val tac_shift : term -> tactic

val is_pow2 : Zarith_shim.z -> bool

val tac_modmask : term -> tactic

val case_rewrite : int -> term -> (form * term) list -> tactic

val tac_array : int -> term -> tactic

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

val inject_Z : Zarith_shim.z -> q

val qmult : q -> q -> q

module NilEmpty :
 sig
  val string_of_uint : uint -> string
 end

type lsym = { lname : string; luid : int }

val lsym_eqb : lsym -> lsym -> bool

val nat2str : int -> string

val index_of : lsym -> lsym list -> int option

val group : lsym list -> lsym -> lsym list

type wid =
| WId of string
| WOver of string * int

val logic_wid : lsym list -> lsym -> wid

val print_upstream : wid -> string

val print_fixed : wid -> string

val export_index :
  (wid -> string) -> lsym list -> (lsym -> Zarith_shim.z -> Zarith_shim.z) ->
  (string * (Zarith_shim.z -> Zarith_shim.z)) list

val assoc_str : string -> (string * 'a1) list -> 'a1 option

val export_call :
  (wid -> string) -> lsym list -> (lsym -> Zarith_shim.z -> Zarith_shim.z) ->
  lsym -> Zarith_shim.z -> Zarith_shim.z option

type theory = { th_name : string; th_props : string list }

val suffix_after_dot_aux : char list -> char list -> char list

val th_basename : string -> string

val use_unqualified_scope :
  (string * string) list -> theory -> (string * string) list option

val import_upstream :
  (string * string) list -> theory list -> (string * string) list option

val use_qualified :
  (string * string) list -> theory -> (string * string) list option

val import_fixed :
  (string * string) list -> theory list -> (string * string) list option

type trigger =
| TgAny
| TgVar of int
| TgGet of trigger * trigger
| TgSet of trigger * trigger * trigger
| TgFun of string * trigger

type wterm =
| WVar of int
| WApp1 of string * wterm
| WApp2 of string * wterm * wterm
| WApp3 of string * wterm * wterm * wterm

val set_symbol_upstream : string

val set_symbol_fixed : string

val get_symbol : string

val in_lib : string list -> string -> bool

val cc_trigger : string -> string list -> int list -> trigger -> wterm option

val tg_vars : trigger -> int list

val tg_any : trigger -> bool

val scoped : int list -> trigger -> bool

val export_triggers_upstream :
  string list -> int list -> trigger list -> wterm list option

val export_triggers_fixed :
  string list -> int list -> trigger list -> wterm list option

val std_lib : string list -> string list

val is_dec : char -> bool

val hex_val : char -> Zarith_shim.z option

val is_hex : char -> bool

val dec_val : char -> Zarith_shim.z option

val span : (char -> bool) -> char list -> char list * char list

val digits_val :
  Zarith_shim.z -> (char -> Zarith_shim.z option) -> Zarith_shim.z -> char
  list -> Zarith_shim.z option

val max_hex_exp : Zarith_shim.z

val max_dec_exp : Zarith_shim.z

val qpow2 : Zarith_shim.z -> q

val qpow10 : Zarith_shim.z -> q

val is_suffix : char -> bool

val suffix_ok : char list -> bool

val float_suffix_ok : char list -> bool

val sign_of : char list -> Zarith_shim.z * char list

val parse_upstream : char list -> q option

val split_frac_hex : char list -> char list * char list

val split_frac_dec : char list -> char list * char list

val parse_hex : Zarith_shim.z -> char list -> q option

val parse_dec_fixed : Zarith_shim.z -> char list -> q option

val parse_fixed : char list -> q option

type goal = { g_pid : int; g_bhv : int; g_valid : bool }

val status_upstream : int -> goal list -> bool

val covered : int -> int -> goal list -> bool

val status_fixed : int -> int list -> goal list -> bool

type json =
| JNull
| JBool of bool
| JNum of char list
| JStr of char list
| JArr of json list
| JObj of (char list * json) list

val is_ws : char -> bool

val is_digit : char -> bool

val is_nonzero_digit : char -> bool

val skip_ws : char list -> char list

val span_digits : char list -> char list * char list

val unescape_char : char -> char option

val pstr : char list -> char list -> (char list * char list) option

val pnum_exp : char list -> (char list * char list) option

val pnum_frac : char list -> (char list * char list) option

val pnum_int : char list -> (char list * char list) option

val pnum : char list -> (char list * char list) option

val pv : int -> char list -> (json * char list) option

val pmembers :
  int -> char list -> (char list * json) list -> (json * char list) option

val pelems : int -> char list -> json list -> (json * char list) option

val parse_json : char list -> json option

val decode : json -> json list option

type outcome =
| OCrash
| OScript of json list
| OFallback

val script_of : json -> outcome

val load_upstream : char list option -> outcome

val load_fixed : char list option -> outcome

type nkind =
| KPlain
| KLoop
| KAsmGoto of int list
| KReturn

type node = { nk : nkind; nsucc : int list }

type cfg = node list

val succ_fixed : cfg -> int -> int list

val succ_upstream : cfg -> int -> int list

val mem : int -> int list -> bool

val add_new : int list -> int list -> int list

val cfg_step : (int -> int list) -> int list -> int list

val closure : (int -> int list) -> int -> int list -> int list option

val reachable : (int -> int list) -> int -> int -> int -> bool

val dead_fixed : cfg -> int -> int -> bool

val dead_upstream : cfg -> int -> int -> bool

val terminates_upstream : cfg -> bool

val frontier : (int -> int list) -> int -> int list -> int list

val terminates_fixed : cfg -> int -> bool

type store = int -> Zarith_shim.z

val write : store -> int -> Zarith_shim.z -> store

type ctor = (int * Zarith_shim.z) list

val run_ctor : store -> ctor -> store

val run_ctors : store -> ctor list -> store

val written : ctor list -> int -> bool

val init_hyp_upstream : int list -> ctor list -> int list

val init_hyp_fixed : int list -> ctor list -> int list

type verdict =
| VValid
| VInvalid
| VUnknown
| VTimeout
| VStepout
| VFailed
| VNoResult

type centry = { c_verdict : verdict; c_time : Zarith_shim.z;
                c_steps : Zarith_shim.z }

type ckey = int * int

val key_eqb : ckey -> ckey -> bool

val lookup0 : (ckey * centry) list -> ckey -> centry option

val promote : centry -> Zarith_shim.z -> Zarith_shim.z -> verdict

type cmode =
| MNoCache
| MUpdate
| MReplay
| MRebuild
| MOffline
| MCleanup

val get_result :
  cmode -> (ckey * centry) list -> ckey -> Zarith_shim.z -> Zarith_shim.z ->
  verdict -> verdict

type heap = int -> Zarith_shim.z

val hwrite : heap -> int -> Zarith_shim.z -> heap

val exec_writes : heap -> (int * Zarith_shim.z) list -> heap

val assigns_ok : int list -> (int * Zarith_shim.z) list -> bool

type amodel = { am_vars : (int * Zarith_shim.z) list;
                am_funs : ((int * Zarith_shim.z) * Zarith_shim.z) list;
                am_preds : (int * Zarith_shim.z) list;
                am_arrays : ((int * Zarith_shim.z) * Zarith_shim.z) list }

val lookup_z : (int * Zarith_shim.z) list -> int -> Zarith_shim.z

val lookup_z2 :
  ((int * Zarith_shim.z) * Zarith_shim.z) list -> int -> Zarith_shim.z ->
  Zarith_shim.z

val model_of : amodel -> model

val api_refutes : Zarith_shim.z list -> amodel -> sequent -> bool

val api_local_check :
  Zarith_shim.z list -> amodel -> sequent -> sequent list option -> bool

val api_tac_rewrite : bool -> int -> sequent -> sequent list option

val api_tac_rewrite_upstream : bool -> int -> sequent -> sequent list option

val api_tac_absurd : int -> sequent -> sequent list option

val api_tac_absurd_upstream : int -> sequent -> sequent list option

val api_tac_contrapose : int -> sequent -> sequent list option

val api_tac_contrapose_upstream : int -> sequent -> sequent list option

val api_tac_split_forall_if : int -> sequent -> sequent list option

val api_tac_split_forall_if_upstream : int -> sequent -> sequent list option

val api_tac_bitwised : Zarith_shim.z -> sequent -> sequent list option

val api_tac_bitwised_upstream :
  Zarith_shim.z -> sequent -> sequent list option

val api_tac_shift : term -> sequent -> sequent list option

val api_tac_modmask : term -> sequent -> sequent list option

val api_tac_bittest :
  term -> Zarith_shim.z -> int -> sequent -> sequent list option

val api_tac_array : int -> term -> sequent -> sequent list option

val api_tac_cut : form -> int -> sequent -> sequent list option

val api_tac_clear : int -> sequent -> sequent list option

val api_tac_choice : bool -> sequent -> sequent list option

val api_tac_split_branch : int -> sequent -> sequent list option

val api_tac_absurd_goal : sequent -> sequent list option

val db_of : (string * int) list -> lsym list

val api_defs : lsym -> Zarith_shim.z -> Zarith_shim.z

val api_why3_name : (string * int) list -> string -> int -> string

val api_why3_name_upstream : (string * int) list -> string -> int -> string

val api_export_call :
  (string * int) list -> string -> int -> Zarith_shim.z -> Zarith_shim.z
  option

val api_export_call_upstream :
  (string * int) list -> string -> int -> Zarith_shim.z -> Zarith_shim.z
  option

val ths_of : (string * string list) list -> theory list

val api_import : (string * string list) list -> bool

val api_import_upstream : (string * string list) list -> bool

val api_export_triggers :
  string list -> int list -> trigger list -> wterm list option

val api_export_triggers_upstream :
  string list -> int list -> trigger list -> wterm list option

val qpair : q -> Zarith_shim.z * Zarith_shim.z

val api_parse_literal : string -> (Zarith_shim.z * Zarith_shim.z) option

val api_parse_literal_upstream :
  string -> (Zarith_shim.z * Zarith_shim.z) option

val goals_of : ((int * int) * bool) list -> goal list

val api_status : int -> int list -> ((int * int) * bool) list -> bool

val api_status_upstream : int -> int list -> ((int * int) * bool) list -> bool

val outcome_code : outcome -> int

val api_load_script : string option -> int

val api_load_script_upstream : string option -> int

val api_parse_json : string -> bool

val cfg_of : (nkind * int list) list -> cfg

val api_dead : (nkind * int list) list -> int -> int -> bool

val api_dead_upstream : (nkind * int list) list -> int -> int -> bool

val api_terminates : (nkind * int list) list -> int -> bool

val api_terminates_upstream : (nkind * int list) list -> int -> bool

val api_init_hyp : int list -> (int * Zarith_shim.z) list list -> int list

val api_init_hyp_upstream :
  int list -> (int * Zarith_shim.z) list list -> int list

val api_run_ctors :
  (int * Zarith_shim.z) list -> (int * Zarith_shim.z) list list -> int ->
  Zarith_shim.z

val cmode_of : int -> cmode

val api_cache_get :
  int -> (ckey * centry) list -> int -> int -> Zarith_shim.z -> Zarith_shim.z
  -> verdict -> verdict

val api_assigns_ok : int list -> (int * Zarith_shim.z) list -> bool

val api_exec_writes :
  (int * Zarith_shim.z) list -> (int * Zarith_shim.z) list -> int ->
  Zarith_shim.z
