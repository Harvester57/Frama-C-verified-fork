
val xorb : bool -> bool -> bool

val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1 * 'a2) -> 'a1

val app : 'a1 list -> 'a1 list -> 'a1 list

val compOpp : int -> int

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)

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
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Coq_N :
 sig
  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

module Coq_Z :
 sig
  val to_nat : Zarith_shim.z -> int

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val nth : int -> 'a1 list -> 'a1 -> 'a1

val nth_error : 'a1 list -> int -> 'a1 option

val last : 'a1 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val find : ('a1 -> bool) -> 'a1 list -> 'a1 option

type cty =
| CInt of Zarith_shim.z * bool
| Gmpz
| CFloat of bool
| RealQ
| NanTy

val cint_min : Zarith_shim.z -> bool -> Zarith_shim.z

val cint_max : Zarith_shim.z -> bool -> Zarith_shim.z

val in_cint : Zarith_shim.z -> bool -> Zarith_shim.z -> bool

val wrap : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z

val c_int : cty

val c_long : cty

type binop =
| OAdd
| OSub
| OMul
| ODiv
| OMod
| OShl
| OShr
| OAnd
| OOr
| OXor

type rel =
| RLt
| RLe
| RGt
| RGe
| REq
| RNe

type term =
| TInt of Zarith_shim.z
| TVar of int
| TBound of int
| TNeg of term
| TBin of binop * term * term
| TDeref of int * Zarith_shim.z
| TIf of pred * term * term
| TLet of term * term
and pred =
| PTrue
| PFalse
| PRel of rel * term * term
| PNot of pred
| PAnd of pred * pred
| POr of pred * pred
| PImpl of pred * pred
| PForall of term * term * pred
| PExists of term * term * pred
| PValid of int * Zarith_shim.z * term * term
| PValidRead of int * Zarith_shim.z * term * term
| PInitialized of int * Zarith_shim.z * term * term
| PSeparated of int * Zarith_shim.z * int * Zarith_shim.z

type block = { b_base : Zarith_shim.z; b_size : Zarith_shim.z; b_alive : 
               bool; b_readonly : bool; b_heap : bool;
               b_init : (Zarith_shim.z -> bool) }

type mem = block list

val in_block : block -> Zarith_shim.z -> bool

val find_block : mem -> Zarith_shim.z -> block option

val range_in_block : mem -> Zarith_shim.z -> Zarith_shim.z -> block option

val all_init_from : (Zarith_shim.z -> bool) -> Zarith_shim.z -> int -> bool

val sem_valid : mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val sem_valid_read : mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val sem_initialized : mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val sem_separated :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

type state = { st_var : (int -> Zarith_shim.z);
               st_ptr : (int -> Zarith_shim.z);
               st_load : (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z);
               st_mem : mem }

val eval_binop :
  binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val eval_rel : rel -> Zarith_shim.z -> Zarith_shim.z -> bool

val bind_opt : 'a1 option -> ('a1 -> 'a2 option) -> 'a2 option

val q_count : Zarith_shim.z -> Zarith_shim.z -> int

val eval_term : state -> Zarith_shim.z list -> term -> Zarith_shim.z option

val eval_pred : state -> Zarith_shim.z list -> pred -> bool option

type itv = { ilo : Zarith_shim.z; ihi : Zarith_shim.z }

val itv_join : itv -> itv -> itv

val itv_of_cint : Zarith_shim.z -> bool -> itv

val itv_subset : itv -> itv -> bool

val fits : itv -> Zarith_shim.z -> bool -> bool

val itv_add : itv -> itv -> itv

val itv_sub : itv -> itv -> itv

val itv_neg : itv -> itv

val min4 :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val max4 :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val itv_mul : itv -> itv -> itv

val maxabs : itv -> Zarith_shim.z

val itv_quot : itv -> itv

val itv_shl : itv -> itv -> itv

val itv_shr : itv -> itv

val itv_land_nonneg : itv -> itv -> itv

type tenv = { te_var : (int -> itv); te_deref : (int -> itv) }

val opt_itv2 :
  (itv -> itv -> itv option) -> itv option -> itv option -> itv option

val interval_of_term : tenv -> itv list -> term -> itv option

val fits_all : tenv -> itv list -> Zarith_shim.z -> bool -> term -> bool

val type_of_term : tenv -> itv list -> term -> cty

val type_of_itv : itv option -> cty

val is_divmod : binop -> bool

val c_div_overflow :
  Zarith_shim.z -> bool -> binop -> Zarith_shim.z -> Zarith_shim.z -> bool

val machine_eval :
  Zarith_shim.z -> bool -> state -> Zarith_shim.z list -> term ->
  Zarith_shim.z option

val operand_ub : cty -> cty -> bool

val operand_ok : cty -> cty -> bool

val cty_rank : cty -> Zarith_shim.z

val cty_join : cty -> cty -> cty

val binder_kind : (Zarith_shim.z * bool) option -> cty

val counter_itv : itv -> itv -> itv

val counter_type : (Zarith_shim.z * bool) option -> itv -> itv -> cty

val quantif_guard_types_upstream :
  (Zarith_shim.z * bool) option -> itv -> itv -> cty * cty

val quantif_guard_types :
  (Zarith_shim.z * bool) option -> itv -> itv -> cty * cty

val range_size_itv : Zarith_shim.z -> itv -> itv -> itv

val range_size_types_upstream :
  Zarith_shim.z -> itv -> itv -> (cty * cty) * cty

val range_size_types : Zarith_shim.z -> itv -> itv -> (cty * cty) * cty

type ltype =
| LInteger
| LReal

val real_binop_type_upstream : itv option -> ltype -> bool -> cty

val real_binop_type : itv option -> ltype -> bool -> cty

val translate_arith_dispatch : cty -> ltype -> cty option

val itv_rem_upstream : itv -> itv

val rem_type_upstream : itv -> itv -> cty

val rem_type : itv -> itv -> cty

val clamp_size : Zarith_shim.z -> Zarith_shim.z

val rt_valid : mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val rt_valid_read : mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val rt_initialized : mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val rt_initialized_upstream : mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val rac_valid : mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val rac_valid_read : mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val rac_initialized : mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val rac_initialized_upstream : mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val rt_base_addr : mem -> Zarith_shim.z -> Zarith_shim.z option

val rt_block_length : mem -> Zarith_shim.z -> Zarith_shim.z option

val rt_offset : mem -> Zarith_shim.z -> Zarith_shim.z option

val rt_freeable : mem -> Zarith_shim.z -> bool

val slice : (Zarith_shim.z -> bool) -> mem -> mem

type tblock = { t_base : Zarith_shim.z; t_size : Zarith_shim.z;
                t_alive : bool; t_ts : Zarith_shim.z }

type tmem = { t_blocks : tblock list; t_clock : Zarith_shim.z }

type tptr = { p_addr : Zarith_shim.z; p_referent : Zarith_shim.z }

val t_find : tblock list -> Zarith_shim.z -> tblock option

val t_alloc : tmem -> Zarith_shim.z -> Zarith_shim.z -> tmem * tptr

val t_free : tmem -> Zarith_shim.z -> tmem

val t_valid : tmem -> tptr -> bool

val t_dangling : tmem -> tptr -> bool

val aligned : Zarith_shim.z -> Zarith_shim.z -> bool

val shadow_of : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val shadow_word_access_ok_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val shadow_word_access_ok : Zarith_shim.z -> Zarith_shim.z -> bool

type memkind =
| MValid
| MValidRead
| MInit
| MInitUpstream

type arith_mode =
| AMMachine of Zarith_shim.z * bool
| AMGmpz

type cexp =
| EConst of Zarith_shim.z
| EVar of int
| EBound of int
| EPtr of int
| ELoad of cexp * Zarith_shim.z
| EMCast of Zarith_shim.z * bool * cexp
| ENeg of arith_mode * cexp
| EBin of arith_mode * binop * cexp * cexp
| ECmp of rel * cexp * cexp
| ENot of cexp
| EAndThen of cexp * cexp
| EOrElse of cexp * cexp
| ECond of cexp * cexp * cexp
| ELet of cexp * cexp
| EGuard of cexp * cexp
| EForall of cexp * cexp * cexp
| EExists of cexp * cexp * cexp
| EMem of memkind * int * Zarith_shim.z * cexp * cexp
| ESep of int * Zarith_shim.z * int * Zarith_shim.z
| EMix of cexp

type res =
| RVal of Zarith_shim.z
| RAbort
| RUB

val b2z : bool -> Zarith_shim.z

val truthy : Zarith_shim.z -> Zarith_shim.z

val eval_machine_val : Zarith_shim.z -> bool -> Zarith_shim.z -> res

val mem_query : memkind -> mem -> Zarith_shim.z -> Zarith_shim.z -> bool

val eval_cexp : state -> Zarith_shim.z list -> cexp -> res

val binop_guard : arith_mode -> binop -> cexp -> cexp -> cexp

val deref_guard : int -> Zarith_shim.z -> cexp

val tr_term : term -> cexp

val tr_pred : pred -> cexp

type outcome =
| ONormal
| OAbort
| OUB

val run_regs : state -> cexp list -> bool

val run_check : state -> cexp list -> cexp -> outcome

val reg_deref : int -> Zarith_shim.z -> cexp

val regs_term : term -> cexp list

val regs_pred : pred -> cexp list

val rac : pred -> cexp list * cexp

val rac_exec : state -> pred -> outcome

val arith_mode_of : cty -> arith_mode

val tr_term_mode : tenv -> itv list -> arith_mode -> term -> cexp

val tr_pred_typed : tenv -> itv list -> pred -> cexp

val rac_typed : tenv -> pred -> cexp list * cexp

val rac_exec_typed : tenv -> state -> pred -> outcome

val regs_term_upstream : bool -> term -> cexp list

val regs_pred_upstream : pred -> cexp list

val rac_exec_regs_upstream : state -> pred -> outcome

val tr_forall_upstream :
  (Zarith_shim.z * bool) option -> itv -> itv -> term -> term -> pred -> cexp

val tr_forall_typed :
  (Zarith_shim.z * bool) option -> itv -> itv -> term -> term -> pred -> cexp

val tr_mem_upstream :
  memkind -> int -> Zarith_shim.z -> itv -> itv -> term -> term -> cexp

val tr_mem_typed :
  memkind -> int -> Zarith_shim.z -> itv -> itv -> term -> term -> cexp

val tr_pred_init_upstream : pred -> cexp

val rac_exec_init_upstream : state -> pred -> outcome

type lval_kind =
| LvVar
| LvField
| LvBitfield

type gmp_init_code =
| InitSetSi
| InitSetUi
| ImportFromAddress
| ImportFromTemp

val gmp_init_strategy : cty -> gmp_init_code

val gmp_init_upstream : lval_kind -> cty -> gmp_init_code option

val gmp_init_verified : lval_kind -> cty -> gmp_init_code option

val term_no_bound : term -> bool

val pred_no_bound : pred -> bool

val conjoin_opt : pred option -> pred option -> pred option

val as_lo_bound : pred -> term option

val as_hi_bound : pred -> term option

val extract_exists_leaf :
  bool -> term option -> term option -> pred option -> pred -> (term
  option * term option) * pred option

val extract_exists_go :
  bool -> term option -> term option -> pred option -> pred -> (term
  option * term option) * pred option

val extract_exists_ast : pred -> ((term * term) * pred) option

val extract_exists_ast_upstream : pred -> ((term * term) * pred) option

val tr_exists_ast : pred -> cexp option

val tr_exists_ast_upstream : pred -> cexp option

val conj_left : pred -> pred list -> pred

val exists_body : pred list -> pred

val exists_ast_of : term -> term -> pred list -> pred

val exists_goal : pred list -> pred

val exists_goal_upstream : pred list -> pred

val tr_exists_conj : term -> term -> pred list -> cexp

val tr_exists_conj_upstream : term -> term -> pred list -> cexp

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

val qeq_bool : q -> q -> bool

val qle_bool : q -> q -> bool

type spec_float =
| S754_zero of bool
| S754_infinity of bool
| S754_nan
| S754_finite of bool * Zarith_shim.z * Zarith_shim.z

val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val fexp : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val digits2_pos : Zarith_shim.z -> Zarith_shim.z

val zdigits2 : Zarith_shim.z -> Zarith_shim.z

val iter_pos : ('a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

type location =
| Loc_Exact
| Loc_Inexact of int

type shr_record = { shr_m : Zarith_shim.z; shr_r : bool; shr_s : bool }

val shr_1 : shr_record -> shr_record

val loc_of_shr_record : shr_record -> location

val shr_record_of_loc : Zarith_shim.z -> location -> shr_record

val shr :
  shr_record -> Zarith_shim.z -> Zarith_shim.z -> shr_record * Zarith_shim.z

val shr_fexp :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> location
  -> shr_record * Zarith_shim.z

val shl_align :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val sFcompare : spec_float -> spec_float -> int option

val cond_Zopp : bool -> Zarith_shim.z -> Zarith_shim.z

val new_location_even : Zarith_shim.z -> Zarith_shim.z -> location

val new_location_odd : Zarith_shim.z -> Zarith_shim.z -> location

val new_location : Zarith_shim.z -> Zarith_shim.z -> location

val sFdiv_core_binary :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) * location

type radix =
  Zarith_shim.z
  (* singleton inductive, whose constructor was Build_radix *)

val radix2 : radix

val cond_incr : bool -> Zarith_shim.z -> Zarith_shim.z

val round_sign_DN : bool -> location -> bool

val round_sign_UP : bool -> location -> bool

val round_N : bool -> location -> bool

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

val sF2B : Zarith_shim.z -> Zarith_shim.z -> spec_float -> binary_float

val b2SF : Zarith_shim.z -> Zarith_shim.z -> binary_float -> spec_float

val is_nan : Zarith_shim.z -> Zarith_shim.z -> binary_float -> bool

val bcompare :
  Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float -> int option

type mode =
| Mode_NE
| Mode_ZR
| Mode_DN
| Mode_UP
| Mode_NA

val choice_mode : mode -> bool -> Zarith_shim.z -> location -> Zarith_shim.z

val overflow_to_inf : mode -> bool -> bool

val binary_overflow :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> spec_float

val binary_fit_aux :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> spec_float

val binary_round_aux :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> location -> spec_float

val shl_align_fexp :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val binary_round :
  Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
  Zarith_shim.z -> spec_float

val binary_normalize :
  Zarith_shim.z -> Zarith_shim.z -> mode -> Zarith_shim.z -> Zarith_shim.z ->
  bool -> binary_float

val bdiv :
  Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
  binary_float

type full_float =
| F754_zero of bool
| F754_infinity of bool
| F754_nan of bool * Zarith_shim.z
| F754_finite of bool * Zarith_shim.z * Zarith_shim.z

type binary_float0 =
| B754_zero0 of bool
| B754_infinity0 of bool
| B754_nan0 of bool * Zarith_shim.z
| B754_finite0 of bool * Zarith_shim.z * Zarith_shim.z

val b2BSN : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float

val fF2B : Zarith_shim.z -> Zarith_shim.z -> full_float -> binary_float0

val bsign : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> bool

val get_nan_pl :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z

val build_nan :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float0

val bSN2B :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float ->
  binary_float0

val join_bits :
  Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val split_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  (bool * Zarith_shim.z) * Zarith_shim.z

val bits_of_binary_float :
  Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z

val binary_float_of_bits_aux :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> full_float

val binary_float_of_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float0

type binary32 = binary_float0

val b32_of_bits : Zarith_shim.z -> binary32

val bits_of_b32 : binary32 -> Zarith_shim.z

type binary64 = binary_float0

val b64_of_bits : Zarith_shim.z -> binary64

val bits_of_b64 : binary64 -> Zarith_shim.z

type f32 = binary_float

type f64 = binary_float

val f64_canonical_nan : binary_float0

val f32_canonical_nan : binary_float0

val f64_of_bits : Zarith_shim.z -> f64

val bits_of_f64 : f64 -> Zarith_shim.z

val f32_of_bits : Zarith_shim.z -> f32

val bits_of_f32 : f32 -> Zarith_shim.z

val b64_div : mode -> f64 -> f64 -> f64

val b64_of_Z : Zarith_shim.z -> f64

val bf_to_Q : Zarith_shim.z -> Zarith_shim.z -> binary_float -> q option

val is_finite_q : Zarith_shim.z -> Zarith_shim.z -> binary_float -> bool

val q_eq :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  binary_float -> binary_float -> bool option

val q_lt :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  binary_float -> binary_float -> bool option

val q_trunc : q -> Zarith_shim.z

val scaled_nd :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val scaled : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val scale_up :
  int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val scale_down :
  int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val div_rne : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val sig_round : Zarith_shim.z -> q -> q

val print_g12 : q -> q

val c_read_decimal : q -> f64

val emit_literal_upstream : f64 -> f64

val emit_literal : f64 -> f64

val c_feq : f64 -> f64 -> bool

val is_dec_digit : Zarith_shim.z -> bool

val dec_digit_val : Zarith_shim.z -> Zarith_shim.z

val is_hex_digit : Zarith_shim.z -> bool

val hex_digit_val : Zarith_shim.z -> Zarith_shim.z

val take_dec_digits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
  (Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z list

val take_hex_digits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
  (Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z list

val parse_opt_sign : Zarith_shim.z list -> bool * Zarith_shim.z list

val parse_exp_part :
  Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z list) option

val is_float_suffix : Zarith_shim.z list -> bool

val q_reduce : Zarith_shim.z -> Zarith_shim.z -> q

val eval_scaled_q :
  Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z -> q

type real_const_status =
| RCOk of q
| RCSuffixed
| RCInvalid

val parse_real_constant : Zarith_shim.z list -> real_const_status

val is_upstream_float_suffix_byte : Zarith_shim.z -> bool

val decimal_to_fractional_upstream :
  Zarith_shim.z list -> Zarith_shim.z list option

val q_to_bf : Zarith_shim.z -> Zarith_shim.z -> q -> binary_float

val q_to_f64 : q -> f64

val q_to_f32 : q -> f32

val q_to_f32_double_round_upstream : q -> f32

val q_cast_decision : bool -> Zarith_shim.z -> Zarith_shim.z

val cty_code : cty -> Zarith_shim.z

val flag : Zarith_shim.z -> Zarith_shim.z -> bool

val block_of :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list) ->
  block

val mem_of :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> mem

val nth_z : Zarith_shim.z list -> int -> Zarith_shim.z

val load_of :
  (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val state_of :
  Zarith_shim.z list -> Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z)
  list -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z
  list) list -> state

val outcome_code : outcome -> Zarith_shim.z

val tri_code : bool option -> Zarith_shim.z

val itv_pair : itv -> Zarith_shim.z * Zarith_shim.z

val binder_of : Zarith_shim.z -> bool -> bool -> (Zarith_shim.z * bool) option

val api_cint_min : Zarith_shim.z -> bool -> Zarith_shim.z

val api_cint_max : Zarith_shim.z -> bool -> Zarith_shim.z

val api_in_cint : Zarith_shim.z -> bool -> Zarith_shim.z -> bool

val api_wrap : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z

val api_eval_binop :
  binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val api_c_div_overflow :
  Zarith_shim.z -> bool -> binop -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_itv_add :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val api_itv_sub :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val api_itv_mul :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val api_itv_quot :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val api_itv_shl :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z * Zarith_shim.z

val api_itv_shr :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val api_type_of_itv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val tenv_of :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> tenv

val api_interval_of_term :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> term -> (Zarith_shim.z * Zarith_shim.z) option

val api_type_of_term :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> term -> Zarith_shim.z

val api_machine_eval :
  Zarith_shim.z -> bool -> Zarith_shim.z list -> Zarith_shim.z list ->
  (Zarith_shim.z * Zarith_shim.z) list ->
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> term -> Zarith_shim.z option

val api_rem_type :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val api_rem_type_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z

val api_quantif_guard_ok :
  Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_quantif_guard_ok_upstream :
  Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_range_size_ok :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val api_range_size_ok_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val lt_of : bool -> ltype

val api_arith_translates :
  Zarith_shim.z -> Zarith_shim.z -> bool -> bool -> bool

val api_arith_translates_upstream :
  Zarith_shim.z -> Zarith_shim.z -> bool -> bool -> bool

val lk_of : Zarith_shim.z -> lval_kind

val api_gmp_init_ok : Zarith_shim.z -> Zarith_shim.z -> bool -> bool

val api_gmp_init_ok_upstream : Zarith_shim.z -> Zarith_shim.z -> bool -> bool

val api_eval_term :
  Zarith_shim.z list -> Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z)
  list -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z
  list) list -> term -> Zarith_shim.z option

val api_eval_pred :
  Zarith_shim.z list -> Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z)
  list -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z
  list) list -> pred -> Zarith_shim.z

val api_rac_exec :
  Zarith_shim.z list -> Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z)
  list -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z
  list) list -> pred -> Zarith_shim.z

val api_rac_exec_typed :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> Zarith_shim.z list -> Zarith_shim.z list ->
  (Zarith_shim.z * Zarith_shim.z) list ->
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> pred -> Zarith_shim.z

val api_rac_exec_regs_upstream :
  Zarith_shim.z list -> Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z)
  list -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z
  list) list -> pred -> Zarith_shim.z

val api_rac_exec_init_upstream :
  Zarith_shim.z list -> Zarith_shim.z list -> (Zarith_shim.z * Zarith_shim.z)
  list -> (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z
  list) list -> pred -> Zarith_shim.z

val res_code : res -> Zarith_shim.z * Zarith_shim.z

val api_rac_forall :
  Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> term -> term -> pred
  -> Zarith_shim.z * Zarith_shim.z

val api_rac_forall_upstream :
  Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> term -> term -> pred
  -> Zarith_shim.z * Zarith_shim.z

val api_rac_valid_range :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list ->
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> int -> term -> term -> Zarith_shim.z * Zarith_shim.z

val api_rac_valid_range_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list ->
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> int -> term -> term -> Zarith_shim.z * Zarith_shim.z

val api_rac_exists_conj :
  Zarith_shim.z list -> term -> term -> pred list ->
  Zarith_shim.z * Zarith_shim.z

val api_rac_exists_conj_upstream :
  Zarith_shim.z list -> term -> term -> pred list ->
  Zarith_shim.z * Zarith_shim.z

val api_rac_exists_ast :
  Zarith_shim.z list -> pred -> (Zarith_shim.z * Zarith_shim.z) option

val api_rac_exists_ast_upstream :
  Zarith_shim.z list -> pred -> (Zarith_shim.z * Zarith_shim.z) option

val api_sem_valid :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_sem_valid_read :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_sem_initialized :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_rac_valid :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_rac_valid_read :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_rac_initialized :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_rac_initialized_upstream :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_base_addr :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> Zarith_shim.z -> Zarith_shim.z option

val api_offset :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> Zarith_shim.z -> Zarith_shim.z option

val api_block_length :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> Zarith_shim.z -> Zarith_shim.z option

val api_freeable :
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> Zarith_shim.z -> bool

val api_separated :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_clamp_size : Zarith_shim.z -> Zarith_shim.z

val api_slice_valid :
  Zarith_shim.z list ->
  (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
  list -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_temporal_reuse :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool * bool

val api_shadow_access_ok : Zarith_shim.z -> Zarith_shim.z -> bool

val api_shadow_access_ok_upstream : Zarith_shim.z -> Zarith_shim.z -> bool

val q_pair : q -> Zarith_shim.z * Zarith_shim.z

val api_f64_to_q : Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val api_f32_to_q : Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option

val api_f64_eq_real : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_f64_lt_real : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_f64_is_finite : Zarith_shim.z -> bool

val api_f64_is_nan : Zarith_shim.z -> bool

val api_q_trunc : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_print_g12 :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

val api_emit_literal : Zarith_shim.z -> Zarith_shim.z

val api_emit_literal_upstream : Zarith_shim.z -> Zarith_shim.z

val api_c_feq : Zarith_shim.z -> Zarith_shim.z -> bool

val api_parse_real_constant :
  Zarith_shim.z list -> Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z)

val api_parse_real_constant_upstream :
  Zarith_shim.z list -> Zarith_shim.z list option

val api_q_to_f64 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_q_to_f32 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_q_to_f32_double_round_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_q_cast_decision : bool -> Zarith_shim.z -> Zarith_shim.z
