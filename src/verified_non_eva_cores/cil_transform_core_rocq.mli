
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Nat :
 sig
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

val seq : int -> int -> int list

val repeat : 'a1 -> int -> 'a1 list

val nth : int -> 'a1 list -> 'a1 -> 'a1

val nth_error : 'a1 list -> int -> 'a1 option

val concat : 'a1 list list -> 'a1 list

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

val wrap_u : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val wrap_s : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val conv : ikind -> Zarith_shim.z -> Zarith_shim.z

val min_of : ikind -> Zarith_shim.z

val max_of : ikind -> Zarith_shim.z

val in_range : ikind -> Zarith_shim.z -> bool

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

val op_kind : binop -> ikind -> ikind -> ikind

val b2z : bool -> Zarith_shim.z

val arith :
  binop -> ikind -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option

val binop_eval :
  binop -> ikind -> Zarith_shim.z -> ikind -> Zarith_shim.z ->
  (Zarith_shim.z * ikind) option

type label = Zarith_shim.z

type pexpr =
| PConst of Zarith_shim.z * ikind
| PLv of ident * pexpr
| PBin of binop * pexpr * pexpr
| PNot of pexpr
| PCast of ikind * pexpr

val pVar : ident -> pexpr

type state = { st_mem : (ident -> Zarith_shim.z -> Zarith_shim.z);
               st_trace : (ident * Zarith_shim.z list) list }

val peval :
  (ident -> ikind) -> (ident -> Zarith_shim.z -> Zarith_shim.z) -> pexpr ->
  (Zarith_shim.z * ikind) option

val upd :
  (ident -> Zarith_shim.z -> Zarith_shim.z) -> ident -> Zarith_shim.z ->
  Zarith_shim.z -> ident -> Zarith_shim.z -> Zarith_shim.z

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

type item = label list * stmt

type outcome =
| ONormal
| OBreak
| OContinue
| OGoto of label
| OReturn of Zarith_shim.z option

val peval_list :
  (ident -> ikind) -> (ident -> Zarith_shim.z -> Zarith_shim.z) -> pexpr list
  -> Zarith_shim.z list option

val find_label : label -> item list -> item list option

val exec :
  (ident -> ikind) -> (ident -> int -> Zarith_shim.z list -> Zarith_shim.z) ->
  int -> stmt -> state -> (outcome * state) option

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

val reval :
  (ident -> ikind) -> (ident -> int -> Zarith_shim.z list -> Zarith_shim.z) ->
  rhs -> state -> (Zarith_shim.z * state) option

val asg_src :
  (ident -> ikind) -> (ident -> int -> Zarith_shim.z list -> Zarith_shim.z) ->
  ident -> rhs -> state -> state option

val zero_off : pexpr

val low :
  (ident -> ikind) -> (ikind -> ident) -> ident -> cop list -> rhs -> stmt

val low_up :
  (ident -> ikind) -> (ikind -> ident) -> ident -> cop list -> rhs -> stmt

val asgop_src :
  (ident -> ikind) -> binop -> ident -> pexpr -> state -> state option

val low_asgop : binop -> ident -> pexpr -> stmt

val postinc_src :
  (ident -> ikind) -> ident -> ident -> Zarith_shim.z -> state -> state option

val low_postinc :
  (ident -> ikind) -> (ikind -> ident) -> ident -> ident -> Zarith_shim.z ->
  stmt

val rw_bc : label -> label -> stmt -> stmt

val rw_items : label -> label -> item list -> item list

val unroll : int -> label -> label -> item list -> stmt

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

val unroll_annot_upstream :
  Zarith_shim.z -> int -> loop_annot list -> (Zarith_shim.z -> bool) list ->
  unrolled_loop

val eval_ulab :
  Zarith_shim.z -> (int -> Zarith_shim.z) -> int -> int -> ulab ->
  Zarith_shim.z

val eval_ul_invs : unrolled_loop -> (int -> Zarith_shim.z) -> int -> bool

val entry_of_ul :
  Zarith_shim.z -> unrolled_loop -> (int -> Zarith_shim.z) -> int ->
  Zarith_shim.z

val dummy_la : loop_annot

val entry_fixed : (int -> Zarith_shim.z) -> int -> int -> Zarith_shim.z

val entry_upstream : (int -> Zarith_shim.z) -> int -> int -> Zarith_shim.z

val inv_obligations_fixed :
  (Zarith_shim.z -> bool) -> (int -> Zarith_shim.z) -> int -> int -> bool

val inv_obligations_upstream :
  (Zarith_shim.z -> bool) -> (int -> Zarith_shim.z) -> int -> int -> bool

type name = Zarith_shim.z * Zarith_shim.z option

val copy_name_upstream : name list -> Zarith_shim.z -> Zarith_shim.z -> name

val max_suffix : name list -> Zarith_shim.z -> Zarith_shim.z

val copy_name_fixed : name list -> Zarith_shim.z -> Zarith_shim.z -> name

type lab_state = { ls_labels : (Zarith_shim.z * Zarith_shim.z list) list;
                   ls_gotos : Zarith_shim.z list }

val labels_of_id : lab_state -> Zarith_shim.z -> Zarith_shim.z list

val move_labels :
  lab_state -> Zarith_shim.z -> Zarith_shim.z ->
  (Zarith_shim.z * Zarith_shim.z list) list

val retarget_upstream :
  lab_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
  lab_state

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

val head_default : slabel list -> bool

val fires : Zarith_shim.z -> slabel list -> bool

val lab : slabel list list -> int -> slabel list

val first_match : int list -> (int -> bool) -> int option

val order_by : (slabel list -> bool) -> slabel list list -> int list

val verified_order : slabel list list -> int list

val upstream_order : slabel list list -> int list

val dispatch : int list -> slabel list list -> Zarith_shim.z -> int option

val dispatch_fixed : slabel list list -> Zarith_shim.z -> int option

val dispatch_upstream : slabel list list -> Zarith_shim.z -> int option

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

type lenv = alabel -> ident -> Zarith_shim.z

val eval_t : lenv -> aterm -> Zarith_shim.z

val eval_p : lenv -> apred -> bool

val rebind : Zarith_shim.z -> alabel -> alabel

val rebind_t : Zarith_shim.z -> aterm -> aterm

val inline_fixed : Zarith_shim.z -> apred -> apred

val inline_upstream : Zarith_shim.z -> apred -> apred

type inlined_annot =
| IA_Assert of apred
| IA_StmtContract of apred

val checked_annots : inlined_annot list -> apred list

val inline_req_annot_fixed : Zarith_shim.z -> apred list -> inlined_annot list

val inline_req_annot_upstream :
  Zarith_shim.z -> apred list -> inlined_annot list

val inline_req_fixed : Zarith_shim.z -> apred list -> apred list

val inline_req_upstream : Zarith_shim.z -> apred list -> apred list

type bhv = { b_assumes : (Zarith_shim.z -> bool);
             b_requires : (Zarith_shim.z -> bool) list; b_special : bool;
             b_assigns : ident list option }

type ctr = { c_requires : (Zarith_shim.z -> bool) list;
             c_assigns : ident list option; c_bhvs : bhv list; c_cd : 
             bool }

val holds_all : (Zarith_shim.z -> bool) list -> Zarith_shim.z -> bool

val allows : ident list option -> ident -> bool

val intersect_assigns :
  ident list option -> ident list option -> ident list option

val pre : ctr -> Zarith_shim.z -> bool

val allowed : ctr -> Zarith_shim.z -> ident -> bool

val no_special : ctr -> Zarith_shim.z -> bool

val kept : ctr -> bhv list

val removed : ctr -> bhv list

val sf_fixed : ctr -> ctr

val sf_upstream : ctr -> ctr

val ret_rw : Zarith_shim.z -> Zarith_shim.z -> stmt -> stmt

val oneret_body : Zarith_shim.z -> Zarith_shim.z -> stmt -> stmt

type gdef =
| GInit of Zarith_shim.z
| GTentative
| GExtern

type gdecl = { g_name : Zarith_shim.z; g_static : bool; g_def : gdef }

type tu = gdecl list

val is_static_named : Zarith_shim.z -> gdecl -> bool

val is_ext_named : Zarith_shim.z -> gdecl -> bool

val resolve_decls : gdecl list -> Zarith_shim.z option

val has_static : tu -> Zarith_shim.z -> bool

val static_value : tu -> Zarith_shim.z -> Zarith_shim.z option

val ext_decls : tu list -> Zarith_shim.z -> gdecl list

val ext_value : tu list -> Zarith_shim.z -> Zarith_shim.z option

val resolve_sep : tu list -> int -> Zarith_shim.z -> Zarith_shim.z option

type mname =
| MExt of Zarith_shim.z
| MStat of int * Zarith_shim.z

val mname_eqb : mname -> mname -> bool

val rename_ref : tu list -> int -> Zarith_shim.z -> mname

type merge_acc =
| MNone
| MTent
| MInit of Zarith_shim.z
| MConflict

val combine_def : merge_acc -> gdef -> merge_acc

val acc_val : merge_acc -> Zarith_shim.z option

val insert_decl :
  mname -> gdef -> (mname * merge_acc) list -> (mname * merge_acc) list

val decl_mname : int -> gdecl -> mname

val merge_tu :
  int -> tu -> (mname * merge_acc) list -> (mname * merge_acc) list

val merge_tus :
  int -> tu list -> (mname * merge_acc) list -> (mname * merge_acc) list

val merge : tu list -> (mname * Zarith_shim.z option) list

val lookup :
  (mname * Zarith_shim.z option) list -> mname -> Zarith_shim.z option

type graph = (Zarith_shim.z * Zarith_shim.z list) list

val refs_of : graph -> Zarith_shim.z -> Zarith_shim.z list

val mem : Zarith_shim.z -> Zarith_shim.z list -> bool

val step : graph -> Zarith_shim.z list -> Zarith_shim.z list

val closed : graph -> Zarith_shim.z list -> bool

val keep_closure :
  int -> graph -> Zarith_shim.z list -> Zarith_shim.z list option

val kind_code : ikind -> Zarith_shim.z

val decode_kind_code : Zarith_shim.z -> ikind option

val api_tmp : ikind -> ident

val decode_tmp : ident -> ikind option

val tenv_of : (ident * ikind) list -> ident -> ikind

val mem_of :
  (ident * Zarith_shim.z) list -> ident -> Zarith_shim.z -> Zarith_shim.z

val oracle_of :
  Zarith_shim.z list -> ident -> int -> Zarith_shim.z list -> Zarith_shim.z

val observe : state -> ident list -> Zarith_shim.z list

val api_conv : ikind -> Zarith_shim.z -> Zarith_shim.z

val api_uac : ikind -> ikind -> ikind

val api_binop_eval :
  binop -> ikind -> Zarith_shim.z -> ikind -> Zarith_shim.z ->
  (Zarith_shim.z * ikind) option

val api_run :
  (ident * ikind) list -> Zarith_shim.z list -> int -> stmt ->
  (ident * Zarith_shim.z) list -> ident list -> ((outcome * Zarith_shim.z
  list) * (ident * Zarith_shim.z list) list) option

val api_asg_src :
  (ident * ikind) list -> Zarith_shim.z list -> ident -> rhs ->
  (ident * Zarith_shim.z) list -> ident list -> (Zarith_shim.z
  list * (ident * Zarith_shim.z list) list) option

val api_lower : (ident * ikind) list -> ident -> rhs -> stmt

val api_lower_upstream : (ident * ikind) list -> ident -> rhs -> stmt

val api_collapse : ikind -> ikind -> bool

val api_collapse_upstream : ikind -> ikind -> bool

val api_asgop_src :
  (ident * ikind) list -> binop -> ident -> pexpr -> (ident * Zarith_shim.z)
  list -> ident list -> Zarith_shim.z list option

val api_lower_asgop : binop -> ident -> pexpr -> stmt

val api_postinc_src :
  (ident * ikind) list -> ident -> ident -> Zarith_shim.z ->
  (ident * Zarith_shim.z) list -> ident list -> Zarith_shim.z list option

val api_lower_postinc :
  (ident * ikind) list -> ident -> ident -> Zarith_shim.z -> stmt

val api_unroll : int -> label -> label -> item list -> stmt

val api_entry : (int -> Zarith_shim.z) -> int -> int -> Zarith_shim.z

val api_entry_upstream : (int -> Zarith_shim.z) -> int -> int -> Zarith_shim.z

val api_inv_obligations :
  (Zarith_shim.z -> bool) -> (int -> Zarith_shim.z) -> int -> int -> bool

val api_inv_obligations_upstream :
  (Zarith_shim.z -> bool) -> (int -> Zarith_shim.z) -> int -> int -> bool

val api_copy_name : name list -> Zarith_shim.z -> Zarith_shim.z -> name

val api_copy_name_upstream :
  name list -> Zarith_shim.z -> Zarith_shim.z -> name

val api_retarget :
  lab_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
  lab_state

val api_retarget_upstream :
  lab_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list ->
  lab_state

val api_labelled : lab_state -> bool

val api_dispatch : slabel list list -> Zarith_shim.z -> int option

val api_dispatch_upstream : slabel list list -> Zarith_shim.z -> int option

val api_eval_pred : lenv -> apred -> bool

val api_inline_pred : Zarith_shim.z -> apred -> apred

val api_inline_pred_upstream : Zarith_shim.z -> apred -> apred

val api_inline_requires : Zarith_shim.z -> apred list -> apred list

val api_inline_requires_upstream : Zarith_shim.z -> apred list -> apred list

val api_sf : ctr -> ctr

val api_sf_upstream : ctr -> ctr

val api_sf_pre : ctr -> Zarith_shim.z -> bool

val api_sf_allowed : ctr -> Zarith_shim.z -> ident -> bool

val api_sf_no_special : ctr -> Zarith_shim.z -> bool

val api_oneret : Zarith_shim.z -> Zarith_shim.z -> stmt -> stmt

val api_resolve_sep : tu list -> int -> Zarith_shim.z -> Zarith_shim.z option

val api_merge : tu list -> (mname * Zarith_shim.z option) list

val api_rename_ref : tu list -> int -> Zarith_shim.z -> mname

val api_lookup :
  (mname * Zarith_shim.z option) list -> mname -> Zarith_shim.z option

val api_keep_closure :
  int -> graph -> Zarith_shim.z list -> Zarith_shim.z list option
