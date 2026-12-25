
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Nat :
 sig
  val eqb : int -> int -> bool
 end

module Pos :
 sig
  val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1

  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Coq_Pos :
 sig
  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module Z :
 sig
 end

module Coq_Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z

  val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val shift_nat : int -> Zarith_shim.z -> Zarith_shim.z

val two_power_nat : int -> Zarith_shim.z

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

val inject_Z : Zarith_shim.z -> q

type emitted =
| ETrue
| EFalseIfReach
| EFalseAndReach
| EDontKnow

type emission = { em_emitter : Zarith_shim.z; em_status : emitted;
                  em_hyps : Zarith_shim.z list }

type pkind =
| KNormal
| KAdmitted
| KCheck
| KUnverifiable

type cstatus =
| CNeverTried
| CConsideredValid
| CValid
| CValidUnderHyp
| CUnknown
| CInvalid
| CInvalidUnderHyp
| CInvalidButDead
| CValidButDead
| CUnknownButDead
| CInconsistent

type lstatus =
| LNeverTried
| LBest of emitted * emission list
| LInconsistent of emission list * emission list

type hstat =
| HValid
| HUnknown
| HInvalid
| HDead

type hyps_status =
| HSValid of Zarith_shim.z list
| HSUnknown
| HSInvalid
| HSInconsistent

type pentry = { pe_id : Zarith_shim.z; pe_kind : pkind; pe_ems : emission list }

type pdb = pentry list

val db_find : pdb -> Zarith_shim.z -> pentry option

type rcat =
| RProved
| RPending
| RSkip
| RReview
| RInvalid

val rsev : rcat -> Zarith_shim.z

type callsite = { cs_direct : bool; cs_status : cstatus }

type ginfo = { gi_ghost : (Zarith_shim.z -> bool);
               gi_ptr : (Zarith_shim.z -> bool);
               gi_pghost : (Zarith_shim.z -> bool) }

type gexpr =
| GConst of Zarith_shim.z
| GVar of Zarith_shim.z
| GDeref of Zarith_shim.z
| GAdd of gexpr * gexpr

type glval =
| LVar of Zarith_shim.z
| LDeref of Zarith_shim.z

type ginstr =
| ISet of glval * gexpr
| IAddr of Zarith_shim.z * Zarith_shim.z
| IBuiltin of glval * gexpr
| IAsm of glval * gexpr
| ICall of Zarith_shim.z

type gstmt =
| SSkip
| SInstr of ginstr
| SGhost of gstmt
| SSeq of gstmt * gstmt
| SIf of gexpr * gstmt * gstmt
| SWhile of gexpr * gstmt
| SWhileVar of Zarith_shim.z * gexpr * gstmt

type gfenv = (Zarith_shim.z * gstmt) list

val gf_find : gfenv -> Zarith_shim.z -> gstmt option

type gfun_term = { gft_id : Zarith_shim.z; gft_body : gstmt;
                   gft_has_decreases : bool; gft_terminates_ok : bool }

type gtfenv = gfun_term list

val gtf_find : gtfenv -> Zarith_shim.z -> gfun_term option

type ival =
| ISmall of Zarith_shim.z list
| IItv of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| IFloat of Zarith_shim.z * Zarith_shim.z * bool
| IItvOpt of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z
| IFloatEmpty of bool
| IEmpty

type apred =
| PTrue
| PFalse
| PAnd of apred * apred
| POr of apred * apred
| PEqZ of Zarith_shim.z
| PGeZ of Zarith_shim.z
| PLeZ of Zarith_shim.z
| PTruncModEq of Zarith_shim.z * Zarith_shim.z
| PFloorModEq of Zarith_shim.z * Zarith_shim.z
| PGeQ of q
| PLeQ of q
| PIsNaN

val zeq : Zarith_shim.z -> Zarith_shim.z -> bool

module PTree :
 sig
  type 'a tree' =
  | Node001 of 'a tree'
  | Node010 of 'a
  | Node011 of 'a * 'a tree'
  | Node100 of 'a tree'
  | Node101 of 'a tree' * 'a tree'
  | Node110 of 'a tree' * 'a
  | Node111 of 'a tree' * 'a * 'a tree'

  type 'a tree =
  | Empty
  | Nodes of 'a tree'

  type 'a t = 'a tree

  val empty : 'a1 t

  val get' : Zarith_shim.z -> 'a1 tree' -> 'a1 option

  val get : Zarith_shim.z -> 'a1 tree -> 'a1 option

  val set0 : Zarith_shim.z -> 'a1 -> 'a1 tree'

  val set' : Zarith_shim.z -> 'a1 -> 'a1 tree' -> 'a1 tree'

  val set : Zarith_shim.z -> 'a1 -> 'a1 tree -> 'a1 tree
 end

val is_true_em : emission -> bool

val is_false_em : emission -> bool

val is_far_em : emission -> bool

val local_status : emission list -> lstatus

val em_list : lstatus -> emission list

val reduce : cstatus -> hstat

val hconj_up : hstat -> hstat -> hstat

val hconj_v : hstat -> hstat -> hstat

val hvalidb : hstat -> bool

val choose : hyps_status -> Zarith_shim.z -> hstat -> hyps_status

val hyps_of : (emission * hstat) list -> hyps_status

val merge : bool -> (emission * hstat) list -> lstatus -> cstatus

val hyp_fold_v : hstat list -> hstat

val pos_of_Z : Zarith_shim.z -> Zarith_shim.z

val dedup_db_aux : unit PTree.t -> pdb -> pdb

val dedup_db : pdb -> pdb

val cstatus_eqb : cstatus -> cstatus -> bool

val env_get : cstatus PTree.t -> Zarith_shim.z -> cstatus

val step_entry : cstatus PTree.t -> pentry -> cstatus

val step_all :
  pdb -> cstatus PTree.t -> cstatus PTree.t -> bool -> cstatus PTree.t * bool

val iter_fix : int -> pdb -> cstatus PTree.t -> cstatus PTree.t

val consolidate_iter : pdb -> Zarith_shim.z -> cstatus

val consolidate : pdb -> Zarith_shim.z -> cstatus

val max_cat : rcat list -> rcat

val classify_base : cstatus -> rcat

val classify_up : cstatus -> rcat list -> rcat

val classify_v : cstatus -> rcat list -> rcat

val proxy : bool -> callsite list -> cstatus

val proxy_v : callsite list -> cstatus

val reads_ghost : ginfo -> gexpr -> bool

val lv_ok_ng : ginfo -> glval -> bool

val lv_ok_g : ginfo -> glval -> bool

val addr_ok : ginfo -> Zarith_shim.z -> Zarith_shim.z -> bool

val instr_ok_ng : ginfo -> ginstr -> bool

val ghost_leaf : ginfo -> gstmt -> bool

val ghost_body_up : ginfo -> gstmt -> bool

val const_true : gexpr -> bool

val chk_g : ginfo -> gfenv -> bool -> gstmt -> bool

val chk : ginfo -> gfenv -> bool -> gstmt -> bool

val ghost_check : ginfo -> gfenv -> gstmt -> bool

val stmt_calls : gstmt -> Zarith_shim.z list

val ghost_root_calls : gstmt -> Zarith_shim.z list

val z_mem : Zarith_shim.z -> Zarith_shim.z list -> bool

val direct_callees : gtfenv -> Zarith_shim.z -> Zarith_shim.z list

val add_unique :
  Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val reach_iter : gtfenv -> int -> Zarith_shim.z list -> Zarith_shim.z list

val closed_under_calls : gtfenv -> Zarith_shim.z list -> bool

val reachable_funs : gtfenv -> Zarith_shim.z list -> Zarith_shim.z list

val reach_pos : gtfenv -> Zarith_shim.z -> Zarith_shim.z list

val chk_g_body : ginfo -> gtfenv -> gstmt -> bool

val chk_mixed_term : ginfo -> gtfenv -> gstmt -> bool

val gfun_ok : ginfo -> gtfenv -> Zarith_shim.z -> bool

val ghost_check_term : ginfo -> gtfenv -> gstmt -> bool

val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type full_float =
| F754_zero of bool
| F754_infinity of bool
| F754_nan of bool * Zarith_shim.z
| F754_finite of bool * Zarith_shim.z * Zarith_shim.z

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan of bool * Zarith_shim.z
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

val fF2B : Zarith_shim.z -> Zarith_shim.z -> full_float -> binary_float

val p_mod_two_p : Zarith_shim.z -> int -> Zarith_shim.z

val split_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  (bool * Zarith_shim.z) * Zarith_shim.z

val binary_float_of_bits_aux :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> full_float

val binary_float_of_bits :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float

type binary64 = binary_float

val b64_of_bits : Zarith_shim.z -> binary64

module Wordsize_64 :
 sig
  val wordsize : int
 end

module Int64 :
 sig
  val wordsize : int

  val modulus : Zarith_shim.z

  type int =
    Zarith_shim.z
    (* singleton inductive, whose constructor was mkint *)

  val intval : int -> Zarith_shim.z

  val coq_Z_mod_modulus : Zarith_shim.z -> Zarith_shim.z

  val unsigned : int -> Zarith_shim.z

  val repr : Zarith_shim.z -> int
 end

type float = binary64

module Float :
 sig
  val of_bits : Int64.int -> float
 end

val b64 : Zarith_shim.z -> float

val qme : Zarith_shim.z -> Zarith_shim.z -> q

type ext =
| XNaN
| XNegInf
| XPosInf
| XFin of q

val ext_of : float -> ext

val ext_bits : Zarith_shim.z -> ext

val small_pred : Zarith_shim.z list -> apred

val lo_pred : (q -> q) -> Zarith_shim.z -> apred

val hi_pred : (q -> q) -> Zarith_shim.z -> apred

val opt_lo_pred : Zarith_shim.z option -> apred

val opt_hi_pred : Zarith_shim.z option -> apred

val value2acsl_v : ival -> apred

val api_reduce : cstatus -> hstat

val api_merge : (emission * hstat) list -> lstatus -> cstatus

val api_consolidate : pdb -> Zarith_shim.z -> cstatus

val api_classify : cstatus -> rcat list -> rcat

val api_proxy : callsite list -> cstatus

val api_ghost_check : ginfo -> gfenv -> gstmt -> bool

val api_ghost_check_term : ginfo -> gtfenv -> gstmt -> bool

val api_value2acsl : ival -> apred

val api_ext_bits : Zarith_shim.z -> ext
