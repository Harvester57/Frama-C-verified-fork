
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Pos :
 sig
  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val seq : int -> int -> int list

val repeat : 'a1 -> int -> 'a1 list

val nth : int -> 'a1 list -> 'a1 -> 'a1

val nth_error : 'a1 list -> int -> 'a1 option

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val find : ('a1 -> bool) -> 'a1 list -> 'a1 option

type ident = Zarith_shim.z

type ikind =
| KBool
| KChar
| KUChar
| KShort
| KUShort
| KInt
| KUInt
| KLong
| KULong
| KBits of bool * Zarith_shim.z

val ik_signed : ikind -> bool

val ik_bits : ikind -> Zarith_shim.z

val promote : ikind -> ikind

val uac : ikind -> ikind -> ikind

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
| OLt
| OLe
| OGt
| OGe
| OEq
| ONe

val is_cmp : binop -> bool

val res_kind : binop -> ikind -> ikind -> ikind

type label = Zarith_shim.z

type pexpr =
| PConst of Zarith_shim.z * ikind
| PLv of ident * pexpr
| PBin of binop * pexpr * pexpr
| PNot of pexpr
| PCast of ikind * pexpr

val pVar : ident -> pexpr

type stmt =
| SSkip
| SSet of ident * pexpr * pexpr
| SCall of ident option * ident * pexpr list
| SIf of pexpr * stmt * stmt
| SLoop of (label list * stmt) list
| SBlock of (label list * stmt) list
| SBreak
| SContinue
| SGoto of label
| SReturn of pexpr option

type cop =
| CCv of ikind
| CNe0

val app_op : cop -> pexpr -> pexpr

val app_ops : cop list -> pexpr -> pexpr

val ptype : (ident -> ikind) -> pexpr -> ikind

val ik_size : ikind -> Zarith_shim.z

val is_bool : ikind -> bool

val collapse_up : ikind -> ikind -> bool

val collapse_ok : ikind -> ikind -> bool

type rhs =
| RPure of pexpr
| RCond of pexpr * rhs * rhs
| RCall of ident * pexpr list * ikind
| RAnd of pexpr * rhs
| ROr of pexpr * rhs

val rkind : (ident -> ikind) -> rhs -> ikind

val zero_off : pexpr

val low :
  (ident -> ikind) -> (ikind -> ident) -> ident -> cop list -> rhs -> stmt

type ann = Zarith_shim.z -> Zarith_shim.z -> bool

type ulab =
| ULoopEntry
| UHere
| ULab of Zarith_shim.z

type loop_annot = { la_lab : ulab; la_pred : ann }

type unrolled_loop = { ul_copies : (loop_annot list * (Zarith_shim.z -> bool)
                                   list) list;
                       ul_res_annots : loop_annot list;
                       ul_res_invs : (Zarith_shim.z -> bool) list }

val rebind_ulab : Zarith_shim.z -> ulab -> ulab

val rebind_la : Zarith_shim.z -> loop_annot -> loop_annot

val unroll_annot_fixed :
  Zarith_shim.z -> int -> loop_annot list -> (Zarith_shim.z -> bool) list ->
  unrolled_loop

val eval_ulab :
  Zarith_shim.z -> (int -> Zarith_shim.z) -> int -> int -> ulab ->
  Zarith_shim.z

val entry_of_ul :
  Zarith_shim.z -> unrolled_loop -> (int -> Zarith_shim.z) -> int ->
  Zarith_shim.z

val dummy_la : loop_annot

val entry_fixed : (int -> Zarith_shim.z) -> int -> int -> Zarith_shim.z

type name = Zarith_shim.z * Zarith_shim.z option

val max_suffix : name list -> Zarith_shim.z -> Zarith_shim.z

val copy_name_fixed : name list -> Zarith_shim.z -> Zarith_shim.z -> name

type lab_state = { ls_labels : (Zarith_shim.z * Zarith_shim.z list) list;
                   ls_gotos : Zarith_shim.z list }

val labels_of_id : lab_state -> Zarith_shim.z -> Zarith_shim.z list

val move_labels :
  lab_state -> Zarith_shim.z -> Zarith_shim.z ->
  (Zarith_shim.z * Zarith_shim.z list) list

val retarget_fixed :
  lab_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
  lab_state

type slabel =
| LCase of Zarith_shim.z
| LDefault
| LUser of Zarith_shim.z

val is_default : slabel -> bool

val is_case : Zarith_shim.z -> slabel -> bool

val has_default : slabel list -> bool

val has_case : Zarith_shim.z -> slabel list -> bool

val fires : Zarith_shim.z -> slabel list -> bool

val lab : slabel list list -> int -> slabel list

val first_match : int list -> (int -> bool) -> int option

val order_by : (slabel list -> bool) -> slabel list list -> int list

val verified_order : slabel list list -> int list

val dispatch : int list -> slabel list list -> Zarith_shim.z -> int option

val dispatch_fixed : slabel list list -> Zarith_shim.z -> int option

type alabel =
| APre
| AHere
| ALab of Zarith_shim.z

type aterm =
| TConst of Zarith_shim.z
| TAt of ident * alabel
| TAdd of aterm * aterm

type apred =
| ATrue
| AEq of aterm * aterm
| ALe of aterm * aterm
| AAnd of apred * apred
| ANot of apred

val rebind : Zarith_shim.z -> alabel -> alabel

val rebind_t : Zarith_shim.z -> aterm -> aterm

val inline_fixed : Zarith_shim.z -> apred -> apred

type inlined_annot =
| IA_Assert of apred
| IA_StmtContract of apred

val checked_annots : inlined_annot list -> apred list

val inline_req_annot_fixed : Zarith_shim.z -> apred list -> inlined_annot list

val inline_req_fixed : Zarith_shim.z -> apred list -> apred list

type bhv = { b_assumes : (Zarith_shim.z -> bool);
             b_requires : (Zarith_shim.z -> bool) list; b_special : bool;
             b_assigns : ident list option }

type ctr = { c_requires : (Zarith_shim.z -> bool) list;
             c_assigns : ident list option; c_bhvs : bhv list; c_cd : 
             bool }

val holds_all : (Zarith_shim.z -> bool) list -> Zarith_shim.z -> bool

val intersect_assigns :
  ident list option -> ident list option -> ident list option

val pre : ctr -> Zarith_shim.z -> bool

val kept : ctr -> bhv list

val removed : ctr -> bhv list

val sf_fixed : ctr -> ctr

val kind_code : ikind -> Zarith_shim.z

val decode_kind_code : Zarith_shim.z -> ikind option

val api_tmp : ikind -> ident

val decode_tmp : ident -> ikind option

val tenv_of : (ident * ikind) list -> ident -> ikind

val api_lower : (ident * ikind) list -> ident -> rhs -> stmt

val api_collapse : ikind -> ikind -> bool

val api_entry : (int -> Zarith_shim.z) -> int -> int -> Zarith_shim.z

val api_copy_name : name list -> Zarith_shim.z -> Zarith_shim.z -> name

val api_retarget :
  lab_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
  lab_state

val api_dispatch : slabel list list -> Zarith_shim.z -> int option

val api_inline_requires : Zarith_shim.z -> apred list -> apred list

val api_sf : ctr -> ctr

val api_sf_pre : ctr -> Zarith_shim.z -> bool
