
val negb : bool -> bool

val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option

val fst : ('a1*'a2) -> 'a1

val snd : ('a1*'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val eqb : bool -> bool -> bool

module Nat :
 sig
  val leb : int -> int -> bool

  val max : int -> int -> int
 end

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
 end

module Coq_N :
 sig
  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z*Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val rev : 'a1 list -> 'a1 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val find : ('a1 -> bool) -> 'a1 list -> 'a1 option

type itv = { min : Zarith_shim.z option; max0 : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

val min_is_lower : Zarith_shim.z option -> Zarith_shim.z option -> bool

val max_is_greater : Zarith_shim.z option -> Zarith_shim.z option -> bool

val min_min :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val max_max :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val bound_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val itv_eqb : itv -> itv -> bool

val round_up_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val round_down_to_r :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val top : itv

val inject_singleton : Zarith_shim.z -> itv

val make_or_bottom :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> itv or_bottom

val rem_is_included :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val is_included : itv -> itv -> bool

val euclid_ext_aux :
  Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z*(Zarith_shim.z*Zarith_shim.z)

val euclid_ext :
  Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z*(Zarith_shim.z*Zarith_shim.z)

val join : itv -> itv -> itv

val compute_first_common :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val compute_last_common :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z option

val narrow : itv -> itv -> itv or_bottom

val nearest_le_acc :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> Zarith_shim.z
  option

val nearest_le : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option

val nearest_ge_acc :
  Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> Zarith_shim.z
  option

val nearest_ge : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option

val widen : Zarith_shim.z list -> itv -> itv -> itv

type base_id = Zarith_shim.z

type var_id = Zarith_shim.z

type field_id = Zarith_shim.z

type comp_id = Zarith_shim.z

type base_id0 = base_id

type init =
| SurelyInit
| MaybeUninit

val init_is_included : init -> init -> bool

val init_join : init -> init -> init

val init_meet : init -> init -> init

type bases =
| BasesTop
| BasesSet of base_id0 list

val zmem : Zarith_shim.z -> Zarith_shim.z list -> bool

val bases_empty : bases

val bases_is_empty : bases -> bool

val bases_is_included : bases -> bases -> bool

val bases_join : bases -> bases -> bases

type bit =
| BUninit
| BZero of init
| BAny of bases * init

val bit_uninit : bit

val bit_top : bit

val bit_is_any : bit -> bool

val bit_init : bit -> init

val bit_is_included : bit -> bit -> bool

val bit_join : bit -> bit -> bit

type sval =
| SBot
| SInt of itv
| SAny of bases

type mval = { mv_v : sval; mv_init : init }

val opt_mod_ok :
  Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z -> bool

val itv_wfb : itv -> bool

val itv_is_zero : itv -> bool

val itv_singleton : itv -> Zarith_shim.z option

val sv_join : sval -> sval -> sval

val sv_widen : Zarith_shim.z list -> sval -> sval -> sval

val sv_is_included : sval -> sval -> bool

val sv_narrow : sval -> sval -> sval option

val mv_join : mval -> mval -> mval

val mv_widen : Zarith_shim.z list -> mval -> mval -> mval

val mv_is_included : mval -> mval -> bool

val mv_narrow : mval -> mval -> mval option

val mv_top : mval

val mv_uninit : mval

val mv_of_itv : itv -> mval

val mv_of_int : Zarith_shim.z -> mval

val mv_of_bit : bit -> mval

val mv_to_bit : mval -> bit

val mv_to_integer : mval -> Zarith_shim.z option

val mv_is_initialized : mval -> bool

type mbound =
| BConst of Zarith_shim.z
| BVar of var_id * Zarith_shim.z

type env = var_id -> Zarith_shim.z

type abound = mbound*Zarith_shim.z

type oracle = var_id -> itv

type side =
| SLeft
| SRight

type bioracle = side -> oracle

type mtyp =
| TVoid
| TInt of Zarith_shim.z * bool
| TFloat of Zarith_shim.z
| TPtr
| TArr of mtyp * Zarith_shim.z option
| TComp of comp_id * bool * Zarith_shim.z option

val opt_z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool

val typ_eqb : mtyp -> mtyp -> bool

val typ_size : mtyp -> Zarith_shim.z option

val are_typ_compatible : mtyp -> mtyp -> bool

type valuation = (field_id*Zarith_shim.z) list

type mem =
| MRaw of bit
| MScalar of mval * mtyp
| MStruct of comp_id * bit * (field_id*mem) list
| MDisj of comp_id * (valuation*mem) list
| MUnion of field_id * bit * mem
| MArray of mtyp * abound * (mem*abound) list * bit

val fld_find : field_id -> (field_id*'a1) list -> 'a1 option

val fld_remove : field_id -> (field_id*'a1) list -> (field_id*'a1) list

val fld_add : field_id -> 'a1 -> (field_id*'a1) list -> (field_id*'a1) list

val raw_cases_step : bit -> bit option -> bit option

val raw_gen : bool -> mem -> bit

val raw : mem -> bit

type aoffset =
| ANoOffset of mtyp
| AIndex of mbound * mbound * mtyp * aoffset
| AField of comp_id * bool * field_id * aoffset

val mb_eqb : mbound -> mbound -> bool

val ao_append : aoffset -> aoffset -> aoffset

val mb_add : mbound -> mbound -> mbound option

val mb_value : oracle -> mbound -> Zarith_shim.z option

val mb_is_zero : oracle -> mbound -> bool

val mb_same_value : oracle -> mbound -> mbound -> bool

val ao_add_index : oracle -> aoffset -> mbound -> aoffset option

val ao_is_singleton : oracle -> aoffset -> bool

val mb_vars : mbound -> var_id list

val ao_references : aoffset -> var_id list

val ao_of_var_address : mtyp -> aoffset

type field_info = { fd_id : field_id; fd_typ : mtyp; fd_off : Zarith_shim.z;
                    fd_width : Zarith_shim.z; fd_volatile : bool }

type comp_info = { cmp_id : comp_id; cmp_struct : bool;
                   cmp_fields : field_info list }

type comp_env = comp_info list

val comp_find : comp_env -> comp_id -> comp_info option

val field_find : field_info list -> field_id -> field_info option

val comp_fields : comp_env -> comp_id -> bool -> field_info list option

type rsplit = { rs_qlo : Zarith_shim.z; rs_qhi : Zarith_shim.z;
                rs_lo : Zarith_shim.z; rs_hi : Zarith_shim.z;
                rs_rem : Zarith_shim.z; rs_mod : Zarith_shim.z }

val rng_split :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> rsplit

val array_index_valid :
  Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z -> bool

val field_matches : Zarith_shim.z -> Zarith_shim.z -> field_info -> bool

val field_search :
  Zarith_shim.z -> Zarith_shim.z -> field_info list -> field_info option

val ao_of_rng :
  int -> comp_env -> mtyp -> mtyp -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> aoffset option

val typ_depth : mtyp -> int

val fields_depth : field_info list -> int

val ce_fuel : comp_env -> int

val ao_of_ival_fuel : comp_env -> mtyp -> int

val ao_of_ival : comp_env -> mtyp -> mtyp -> itv -> aoffset option

type bcmp =
| CEqual
| CLower
| CGreater
| CLowerOrEqual
| CGreaterOrEqual
| CUncomparable

val cmp_int : Zarith_shim.z -> Zarith_shim.z -> bcmp

val opt_add : Zarith_shim.z option -> Zarith_shim.z -> Zarith_shim.z option

val b_lo : oracle -> mbound -> Zarith_shim.z option

val b_hi : oracle -> mbound -> Zarith_shim.z option

val opt_sub :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val cmp_sign_lo : Zarith_shim.z -> bcmp

val cmp_sign_hi : Zarith_shim.z -> bcmp

val cmp_itv :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option ->
  Zarith_shim.z option -> bcmp

val b_cmp : oracle -> mbound -> mbound -> bcmp

val b_le : oracle -> mbound -> mbound -> bool

val b_gt : oracle -> mbound -> mbound -> bool

val b_ge : oracle -> mbound -> mbound -> bool

val b_eq : oracle -> mbound -> mbound -> bool

val o_top : oracle

val mb_succ : mbound -> mbound

val b_to_integer : oracle -> mbound -> Zarith_shim.z option

val b_lower_bound : bioracle -> mbound -> mbound -> mbound option

val b_upper_bound : bioracle -> mbound -> mbound -> mbound option

val b_equivalent_bounds : oracle -> mbound -> mbound list

val mb_incr : var_id -> Zarith_shim.z option -> mbound -> mbound option

val mb_incr_or_const :
  oracle -> var_id -> Zarith_shim.z option -> mbound -> mbound option

val ab_birth : mbound -> abound

val ab_everlasting : mbound -> abound

val ab_is_everlasting : abound -> bool

val ab_aging : abound -> abound

val ab_age : abound -> Zarith_shim.z

val ab_unify_age : abound -> abound -> abound

val ab_lower_bound : bioracle -> abound -> abound -> abound option

val ab_upper_bound : bioracle -> abound -> abound -> abound option

val ab_incr_or_const :
  oracle -> var_id -> Zarith_shim.z option -> abound -> abound option

type 'm sgm = { sg_start : abound; sg_segs : ('m*abound) list; sg_pad : bit }

type 'a tb =
| TBTop
| TBBot
| TBVal of 'a

val ocons : 'a1 option -> 'a1 list -> 'a1 list

val seg_single : bit -> mbound -> mbound -> 'a1 -> 'a1 sgm

val seg_map : ('a1 -> 'a2) -> 'a1 sgm -> 'a2 sgm

val segs_included :
  ('a1 -> 'a1 -> bool) -> ('a1*abound) list -> ('a1*abound) list -> bool

val seg_is_included : ('a1 -> 'a1 -> bool) -> 'a1 sgm -> 'a1 sgm -> bool

val opt_red : ('a1 -> 'a1 -> 'a1) -> 'a1 option -> 'a1 -> 'a1 option

val seg_read_segs :
  oracle -> ('a1 -> 'a2) -> ('a2 -> 'a2 -> 'a2) -> mbound -> mbound -> mbound
  -> 'a2 option -> ('a1*abound) list -> mbound*'a2 option

val seg_read :
  oracle -> (bit -> 'a1) -> ('a1 -> 'a2) -> ('a2 -> 'a2 -> 'a2) -> 'a1 sgm ->
  mbound -> mbound -> 'a2 option

val seg_read_any :
  (bit -> 'a1) -> ('a1 -> 'a2) -> ('a2 -> 'a2 -> 'a2) -> 'a1 sgm -> 'a2

val absorb_age : oracle -> abound -> ('a1*abound) list -> abound

val res_aux : oracle -> abound -> ('a1*abound) list -> ('a1*abound) list

val seg_remove_empty : oracle -> 'a1 sgm -> 'a1 sgm

val smash2 :
  oracle -> ('a1 -> 'a1 -> 'a1) -> abound -> ('a1*abound) -> ('a1*abound) ->
  ('a1*abound) option

val smash_head :
  oracle -> ('a1 -> 'a1 -> 'a1) -> abound -> ('a1*abound) list -> ('a1*abound)
  list option

val smash_all_aux :
  oracle -> ('a1 -> 'a1 -> 'a1) -> abound -> ('a1*abound) option ->
  ('a1*abound) list -> 'a1 option*abound

val smash_all :
  oracle -> ('a1 -> 'a1 -> 'a1) -> abound -> ('a1*abound) list -> 'a1
  option*abound

val bjoin : ('a1 -> 'a1 -> 'a1) -> 'a1 option -> 'a1 option -> 'a1 option

val find_emerge : oracle -> oracle -> abound -> abound -> abound option

val emerge_one :
  oracle -> oracle -> abound -> ('a1*abound) list ->
  (('a1*abound)*('a1*abound) list) option

type 'm emerge =
| ELeft of 'm * abound * ('m*abound) list
| ERight of 'm * abound * ('m*abound) list
| ENone

val emerging :
  bioracle -> abound -> ('a1*abound) list -> ('a1*abound) list -> 'a1 emerge

type uchoice =
| UUse1
| UUse2
| UMergeR
| UMergeL
| UMergeLR

val unify_choice : bcmp -> bcmp -> bool -> bool -> uchoice

val uend_w :
  oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> bit -> abound -> ('a1
  option*abound) -> 'a1 option

val unify_end :
  bioracle -> (side -> 'a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 -> 'a1 ->
  'a1) -> bit -> bit -> abound -> ('a1*abound) list -> ('a1*abound) list ->
  ('a1*abound) list -> ('a1*abound) list option

val unify_aux :
  int -> bioracle -> (side -> 'a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 ->
  'a1 -> 'a1) -> bit -> bit -> abound -> ('a1*abound) list -> ('a1*abound)
  list -> ('a1*abound) list -> ('a1*abound) list option

val seg_unify :
  bioracle -> (side -> 'a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 -> 'a1 ->
  'a1) -> 'a1 sgm -> 'a1 sgm -> 'a1 sgm option

val upd_end :
  oracle -> ('a1 -> 'a1 option) -> bool -> abound -> abound -> abound -> 'a1
  -> abound -> ('a1*abound) list -> (abound*('a1*abound) list) tb

val upd_over :
  oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 -> 'a1 option) -> bool
  -> bit -> abound -> abound -> abound -> 'a1 -> abound -> ('a1*abound) list
  -> (abound*('a1*abound) list) tb

val upd_below :
  oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 -> 'a1 option) -> bool
  -> bit -> abound -> abound -> abound -> ('a1*abound) list ->
  (abound*('a1*abound) list) tb

val seg_update_core :
  oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 -> 'a1 option) -> bool
  -> abound -> abound -> 'a1 sgm -> 'a1 sgm tb

val segs_aging : ('a1*abound) list -> ('a1*abound) list

val seg_aging : 'a1 sgm -> 'a1 sgm

val seg_age_aux : Zarith_shim.z -> ('a1*abound) list -> Zarith_shim.z option

val seg_age : ('a1*abound) list -> Zarith_shim.z option

val rem_eld :
  int -> oracle -> ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> abound ->
  ('a1*abound) list -> ('a1*abound) list

val limit_aux :
  int -> oracle -> ('a1 -> 'a1 -> 'a1) -> int -> abound -> ('a1*abound) list
  -> ('a1*abound) list

val seg_limit_size :
  oracle -> ('a1 -> 'a1 -> 'a1) -> int -> 'a1 sgm -> 'a1 sgm

val seg_update :
  oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> int -> ('a1 -> 'a1 option)
  -> bool -> 'a1 sgm -> mbound -> mbound -> 'a1 sgm tb

val seg_add_bounds :
  oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> int -> mbound list -> 'a1
  sgm -> 'a1 sgm

val segs_last_bound : abound -> ('a1*abound) list -> abound

val seg_hull : oracle -> 'a1 sgm -> (Zarith_shim.z*Zarith_shim.z) option

val ib_inner :
  (abound -> abound option) -> ('a1 -> 'a1 -> 'a1) -> bit -> abound ->
  ('a1*abound) list -> ('a1*abound) -> ('a1*abound) list -> 'a1 sgm

val ib_end :
  oracle -> (abound -> abound option) -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1)
  -> ('a1 -> bit) -> bit -> abound -> ('a1*abound) list -> 'a1 sgm option

val ib_start :
  oracle -> (abound -> abound option) -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1)
  -> ('a1 -> bit) -> bit -> abound -> ('a1*abound) list -> 'a1 sgm option

val seg_incr_bound :
  oracle -> ('a1 -> 'a1 -> 'a1) -> (bit -> 'a1) -> ('a1 -> bit) -> var_id ->
  Zarith_shim.z option -> 'a1 sgm -> 'a1 sgm option

type 'm strc = { st_pad : bit; st_flds : (field_id*'m) list }

val st_of_raw : bit -> 'a1 strc

val st_read : (bit -> 'a1) -> 'a1 strc -> field_id -> 'a1

val st_update :
  (bit -> 'a1) -> ('a1 -> 'a1 option) -> 'a1 strc -> field_id -> 'a1 strc
  option

val st_is_included :
  ('a1 -> 'a1 -> bool) -> (bit -> 'a1) -> 'a1 strc -> 'a1 strc -> bool

val st_unify :
  (bit -> 'a1) -> ('a1 -> 'a1 -> 'a1) -> 'a1 strc -> 'a1 strc -> 'a1 strc

type 'm disj = (valuation*'m strc) list

val val_eqb : valuation -> valuation -> bool

val dj_find : valuation -> 'a1 disj -> 'a1 strc option

val eval_key :
  ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> field_id -> 'a1 strc ->
  Zarith_shim.z option

val is_some : 'a1 option -> bool

val keys_candidates :
  ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> field_id list -> 'a1 strc
  -> field_id list

val evaluate :
  ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> field_id list -> 'a1 strc
  -> valuation

val dj_keys : 'a1 disj -> field_id list

val key_add : field_id -> field_id list -> field_id list

val key_remove : field_id -> field_id list -> field_id list

val key_inter : field_id list -> field_id list -> field_id list

val dj_insert :
  ('a1 strc -> 'a1 strc -> 'a1 strc) -> valuation -> 'a1 strc -> 'a1 disj ->
  'a1 disj

val dj_reevaluate :
  ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> ('a1 strc -> 'a1 strc ->
  'a1 strc) -> field_id list -> 'a1 disj -> 'a1 disj

val dj_smash : ('a1 strc -> 'a1 strc -> 'a1 strc) -> 'a1 disj -> 'a1 strc

val dj_of_struct :
  ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> field_id list -> 'a1 strc
  -> 'a1 disj

val dj_of_raw :
  ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> field_id list -> bit -> 'a1
  disj

val dj_is_included :
  ('a1 -> 'a1 -> bool) -> (bit -> 'a1) -> 'a1 disj -> 'a1 disj -> bool

val dj_unify :
  ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> ('a1 strc -> 'a1 strc ->
  'a1 strc) -> ('a1 strc -> 'a1 strc -> 'a1 strc) -> ('a1 -> 'a1 -> 'a1) ->
  'a1 disj -> 'a1 disj -> 'a1 disj

val dj_read :
  (bit -> 'a1) -> ('a1 -> 'a2) -> ('a2 -> 'a2 -> 'a2) -> 'a1 disj -> field_id
  -> 'a2 option

val dj_update :
  ('a1 -> Zarith_shim.z option) -> (bit -> 'a1) -> ('a1 strc -> 'a1 strc ->
  'a1 strc) -> ('a1 -> 'a1 option) -> 'a1 disj -> field_id -> 'a1 disj option

type cfg = { cfg_disj : bool; cfg_limit : int;
             cfg_keys : (comp_id -> field_id list) }

val of_strc : comp_id -> mem strc -> mem

val of_sgm : mtyp -> mem sgm -> mem

val to_strc0 : mem -> mem strc

val to_d : (valuation*mem) list -> mem disj

val of_d : comp_id -> mem disj -> (valuation*mem) list

val collapse : mem -> mem -> mem

val tm_top : mem

val tm_is_top : mem -> bool

val of_value : mtyp -> mval -> mem

val to_value : mtyp -> mem -> mval

val tm_toint : mem -> Zarith_shim.z option

val mem_size : mem -> int

val tm_weak_erase : bit -> mem -> mem

val raw_to_array : oracle -> mem sgm -> bit -> mem sgm option

val u_arr :
  bioracle -> (side -> mem -> mem -> mem) -> (mem -> mem -> mem) -> mtyp ->
  mem sgm -> mem sgm -> mem -> mem

val u_struct : (mem -> mem -> mem) -> comp_id -> mem strc -> mem strc -> mem

val u_disj :
  (side -> mem -> mem -> mem) -> (mem -> mem -> mem) -> comp_id -> mem disj ->
  mem disj -> mem

val unify_step :
  cfg -> bioracle -> (mval -> mval -> mval) -> (mem -> mem -> mem) -> (side ->
  mem -> mem -> mem) -> mem -> mem -> mem

val tm_unify :
  int -> cfg -> bioracle -> (mval -> mval -> mval) -> mem -> mem -> mem

val tm_join : cfg -> bioracle -> mem -> mem -> mem

val tm_widen : cfg -> bioracle -> Zarith_shim.z list -> mem -> mem -> mem

val tm_smash : cfg -> oracle -> mem -> mem -> mem

val tm_read :
  oracle -> (mtyp -> mem -> 'a1) -> ('a1 -> 'a1 -> 'a1) -> aoffset -> mem ->
  'a1

val tm_get : oracle -> mem -> aoffset -> mval

val tm_extract : cfg -> oracle -> mem -> aoffset -> mem

val fb : bit -> mem -> mem

val mg_strc : cfg -> oracle -> mem strc -> mem strc -> mem strc

val to_strc : cfg -> oracle -> comp_id -> mem -> mem strc

val to_disj : cfg -> comp_id -> mem -> mem disj

val un_old : field_id -> mem -> bit*mem

val upd_fresh :
  (mem -> mem option) -> mbound -> mbound -> mtyp -> mem -> mem option

val upd_arr :
  cfg -> oracle -> bit -> (mem -> mem option) -> mbound -> mbound -> mtyp ->
  mem sgm -> mem -> mem option

val tm_update :
  cfg -> oracle -> (bool -> mtyp -> mem -> mem option) -> bit -> bool ->
  aoffset -> mem -> mem option

val tm_set : cfg -> oracle -> bool -> mem -> aoffset -> mval -> mem option

val tm_erase : cfg -> oracle -> bool -> mem -> aoffset -> bit -> mem option

val tm_overwrite :
  cfg -> oracle -> bool -> mem -> aoffset -> mem -> mem option

val tm_reinforce :
  cfg -> oracle -> (mval -> mval option) -> mem -> aoffset -> mem option

val add_bounds : cfg -> oracle -> mtyp -> mbound list -> mem -> mem

val tm_segmentation_hint :
  cfg -> oracle -> mem -> aoffset -> mbound list -> mem option

val is_mstruct : mem -> bool

val tm_incl : int -> mem -> mem -> bool

val tm_is_included : mem -> mem -> bool

val tm_incr :
  int -> cfg -> oracle -> var_id -> Zarith_shim.z option -> mem -> mem

val tm_incr_bound :
  cfg -> oracle -> var_id -> Zarith_shim.z option -> mem -> mem

val api_mv_top : mval

val api_mv_of_int : Zarith_shim.z -> mval

val api_mv_of_itv : itv -> mval

val api_mv_of_bit : bit -> mval

val api_mv_to_bit : mval -> bit

val api_mv_to_integer : mval -> Zarith_shim.z option

val api_mv_is_initialized : mval -> bool

val api_mv_join : mval -> mval -> mval

val api_mv_narrow : mval -> mval -> mval option

val api_mk_cfg : bool -> int -> (comp_id -> field_id list) -> cfg

val encode_key : Zarith_shim.z -> Zarith_shim.z

val mask_prefix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val match_prefix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool

val branch_bit : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type 'v ptree =
| Empty
| Leaf of Zarith_shim.z * 'v
| Branch of Zarith_shim.z * Zarith_shim.z * 'v ptree * 'v ptree

val pt_find_aux : Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree -> 'a1 option

val pt_find : Zarith_shim.z -> 'a1 ptree -> 'a1 option

val pt_mem : Zarith_shim.z -> 'a1 ptree -> bool

val pt_empty : 'a1 ptree

val pt_is_empty : 'a1 ptree -> bool

val mk_branch_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree ->
  'a1 ptree -> 'a1 ptree

val join_ne_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> Zarith_shim.z ->
  'a1 ptree -> 'a1 ptree

val join_opt_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> Zarith_shim.z ->
  'a1 ptree -> 'a1 ptree

val pt_add_aux :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1
  ptree -> 'a1 ptree

val pt_add_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 -> 'a1 ptree -> 'a1 ptree

val pt_remove_aux :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree ->
  'a1 ptree

val pt_remove_hc :
  ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> 'a1 ptree

val pt_filter_map_hc :
  ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2 option) -> 'a1
  ptree -> 'a2 ptree

val pt_fold : (Zarith_shim.z -> 'a1 -> 'a2 -> 'a2) -> 'a1 ptree -> 'a2 -> 'a2

val pt_cardinal : 'a1 ptree -> int

val pt_to_list_acc :
  'a1 ptree -> (Zarith_shim.z*'a1) list -> (Zarith_shim.z*'a1) list

val pt_to_list : 'a1 ptree -> (Zarith_shim.z*'a1) list

val pt_generic_merge_hc :
  ('a3 ptree -> 'a3 ptree) -> ('a1 ptree -> 'a2 ptree -> 'a3 ptree option) ->
  ('a1 ptree -> 'a3 ptree) -> ('a2 ptree -> 'a3 ptree) -> (Zarith_shim.z ->
  'a1 -> 'a2 -> 'a3 option) -> 'a1 ptree -> 'a2 ptree -> 'a3 ptree

val pt_join_hc :
  ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1
  -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1 ptree
  -> 'a1 ptree

type pred_mode =
| Pred_Universal
| Pred_Existential

type fast_decision =
| FD_True
| FD_False
| FD_Unknown

val combine_mode : pred_mode -> bool -> bool -> bool

val pt_binary_predicate :
  pred_mode -> ('a1 ptree -> 'a2 ptree -> fast_decision) -> (Zarith_shim.z ->
  'a1 -> 'a2 -> bool) -> ('a1 ptree -> bool) -> ('a2 ptree -> bool) -> 'a1
  ptree -> 'a2 ptree -> bool

type pset = unit ptree

val ps_empty : pset

val ps_is_empty : pset -> bool

val ps_mem : Zarith_shim.z -> pset -> bool

val ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset

val ps_union_hc :
  (pset -> pset) -> (pset -> pset -> bool) -> pset -> pset -> pset

val ps_fold : (Zarith_shim.z -> 'a1 -> 'a1) -> pset -> 'a1 -> 'a1

val ps_elements : pset -> Zarith_shim.z list

val ps_of_list_hc : (pset -> pset) -> Zarith_shim.z list -> pset

type ityp =
| IUnbounded
| ISigned of Zarith_shim.z
| IUnsigned of Zarith_shim.z

val c_unsigned : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val ityp_eval : ityp -> Zarith_shim.z -> Zarith_shim.z

type bexp =
| BEConst of Zarith_shim.z
| BEVar of var_id
| BENeg of ityp * bexp
| BEAdd of ityp * bexp * bexp
| BESub of ityp * bexp * bexp
| BEAddrOf of base_id0 * bexp list
| BEStartOf of base_id0 * bexp list
| BEAddrDiff of base_id0 * bexp list * bexp list
| BECast of ityp * bexp
| BEOther of var_id list

val list_sum : Zarith_shim.z list -> Zarith_shim.z

val be_eval : env -> bexp -> Zarith_shim.z

val be_vars : bexp -> var_id list

val be_linearity : var_id -> bexp -> Zarith_shim.z option

val itv_singleton0 : Zarith_shim.z -> itv

val itv_project_singleton : itv -> Zarith_shim.z option

val co_eval_exp : oracle -> bexp -> itv

val guard_no_wrap : Zarith_shim.z -> oracle -> var_id -> Zarith_shim.z -> bool

val co_eval_const : oracle -> bexp -> mbound option

val bound_of_exp_guarded : oracle -> bexp -> mbound option

val incr_of_exp_guarded : oracle -> var_id -> bexp -> Zarith_shim.z option

val ao_in_bounds : oracle -> mtyp -> aoffset -> bool

val add_index_checked : oracle -> mtyp -> aoffset -> mbound -> aoffset option

type cloc = (base_id0*aoffset option) list

val cloc_empty : cloc

val cloc_singleton : base_id0 -> aoffset option -> cloc

val cloc_of_var : base_id0 -> mtyp -> cloc

val cloc_bases : cloc -> base_id0 list

val cloc_to_singleton : cloc -> (base_id0*aoffset option) option

val cloc_is_singleton : (base_id0 -> bool) -> oracle -> cloc -> bool

val cloc_to_singleton_var :
  (base_id0 -> mtyp option) -> cloc -> base_id0 option

val cloc_references : cloc -> var_id list

val cloc_add_opt_index :
  oracle -> mtyp -> mbound option -> aoffset -> aoffset option

val cloc_append_offset_checked :
  comp_env -> oracle -> mtyp -> mtyp -> itv -> mbound option -> aoffset option
  -> aoffset option

val cloc_of_lval_var : base_id0 -> aoffset option -> cloc

val cloc_of_lval_mem :
  comp_env -> (base_id0 -> mtyp option) -> oracle -> mtyp -> mbound option ->
  aoffset option -> (base_id0*itv) list -> cloc

val mb_vars_of : mbound -> var_id list

val mem_vars : mem -> var_id list

type cm_entry = mem*pset

type cm_hc = { hc_intern_map : (cm_entry ptree -> cm_entry ptree);
               hc_fast_eq_map : (cm_entry ptree -> cm_entry ptree -> bool);
               hc_intern_ps : (pset -> pset);
               hc_fast_eq_ps : (pset -> pset -> bool);
               hc_intern_mem : (mem -> mem);
               hc_fast_eq_mem : (mem -> mem -> bool);
               hc_intern_entry : (cm_entry -> cm_entry);
               hc_fast_eq_entry : (cm_entry -> cm_entry -> bool) }

val cm_hc_id : cm_hc

type cm_state = { cm_map : cm_entry ptree; cm_tracked : pset option }

val cm_top : cm_state

val cm_is_empty : cm_state -> bool

val cm_cardinal : cm_state -> int

val cm_find_entry : cm_state -> base_id0 -> cm_entry

val cm_find_mem : cm_state -> base_id0 -> mem

val cm_find_refs_set : cm_state -> var_id -> pset

val cm_find_refs : cm_state -> var_id -> base_id0 list

val cm_covers_base : pset option -> base_id0 -> bool

val cm_put_entry_hc :
  cm_hc -> base_id0 -> mem -> pset -> cm_entry ptree -> cm_entry ptree

val cm_add_ref_one_hc : cm_hc -> cm_state -> base_id0 -> base_id0 -> cm_state

val cm_add_references_ps_hc :
  cm_hc -> cm_state -> base_id0 -> pset -> cm_state

val cm_add_references_hc :
  cm_hc -> cm_state -> base_id0 -> base_id0 list -> cm_state

val cm_add_references : cm_state -> base_id0 -> base_id0 list -> cm_state

val cm_write_base_hc : cm_hc -> cm_state -> base_id0 -> mem -> cm_state

val cm_write_base : cm_state -> base_id0 -> mem -> cm_state

val cm_update_var_references_hc :
  cm_hc -> cfg -> oracle -> var_id -> Zarith_shim.z option -> cm_state ->
  cm_state

val cm_update_var_references_nodup :
  cfg -> oracle -> var_id -> Zarith_shim.z option -> cm_state -> cm_state

val cm_update_references_hc :
  cm_hc -> cfg -> oracle -> (base_id0 -> mtyp option) -> cloc -> bexp option
  -> cm_state -> cm_state

val cm_update_references :
  cfg -> oracle -> (base_id0 -> mtyp option) -> cloc -> bexp option ->
  cm_state -> cm_state

val bm_get : oracle -> mem -> aoffset option -> mval

val bm_extract : cfg -> oracle -> mem -> aoffset option -> mem

val cm_get : oracle -> cm_state -> cloc -> mval option

val cm_extract : cfg -> oracle -> cm_state -> cloc -> mem option

val bm_set : cfg -> oracle -> bool -> mval -> mem -> aoffset option -> mem

val bm_replace : cfg -> oracle -> bool -> mem -> mem -> aoffset option -> mem

val bm_erase : cfg -> oracle -> bool -> bit -> mem -> aoffset option -> mem

val bm_reinforce :
  cfg -> oracle -> (mval -> mval option) -> mem -> aoffset option -> mem
  option

val bm_segmentation_hint :
  cfg -> oracle -> mbound list -> mem -> aoffset option -> mem

val cm_write_hc :
  cm_hc -> (mem -> aoffset option -> mem) -> cm_state -> cloc -> cm_state

val cm_write_opt_hc :
  cm_hc -> (mem -> aoffset option -> mem option) -> cm_state -> cloc ->
  cm_state option

val cm_set_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> mval ->
  cm_state

val cm_set :
  cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> mval -> cm_state

val cm_replace_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> cloc ->
  cm_state

val cm_replace :
  cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> cloc -> cm_state

val cm_erase_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> bool option -> cm_state ->
  cloc -> bit -> cm_state

val cm_erase :
  cfg -> (base_id0 -> bool) -> oracle -> bool option -> cm_state -> cloc ->
  bit -> cm_state

val cm_reinforce_hc :
  cm_hc -> cfg -> oracle -> (mval -> mval option) -> cm_state -> cloc ->
  cm_state option

val cm_reinforce :
  cfg -> oracle -> (mval -> mval option) -> cm_state -> cloc -> cm_state
  option

val cm_segmentation_hint_hc :
  cm_hc -> cfg -> oracle -> cm_state -> cloc -> mbound list -> cm_state

val cm_segmentation_hint :
  cfg -> oracle -> cm_state -> cloc -> mbound list -> cm_state

val cm_remove_hc : cm_hc -> cfg -> oracle -> base_id0 -> cm_state -> cm_state

val cm_remove : cfg -> oracle -> base_id0 -> cm_state -> cm_state

val cm_topify_entry_hc : cm_hc -> cm_entry -> cm_entry option

val cm_topify_only_hc : cm_hc -> cm_entry ptree -> cm_entry ptree

val cm_set_tracking_ps_hc : cm_hc -> cm_state -> pset -> cm_state

val cm_set_tracking_hc : cm_hc -> cm_state -> base_id0 list -> cm_state

val cm_set_tracking : cm_state -> base_id0 list -> cm_state

val cm_filter_ps_hc : cm_hc -> pset -> cm_state -> cm_state

val pt_all_mem_top : cm_entry ptree -> bool

val cm_is_included_hc : cm_hc -> cm_state -> cm_state -> bool

val cm_is_included : cm_state -> cm_state -> bool

val merge_tracked_hc : cm_hc -> pset option -> pset option -> pset option

val cm_combine_both_hc :
  cm_hc -> (base_id0 -> mem -> mem -> mem) -> base_id0 -> cm_entry -> cm_entry
  -> cm_entry option

val cm_join_hc : cm_hc -> cfg -> bioracle -> cm_state -> cm_state -> cm_state

val cm_join : cfg -> bioracle -> cm_state -> cm_state -> cm_state

val cm_widen_hc :
  cm_hc -> cfg -> bioracle -> (base_id0 -> Zarith_shim.z list) -> cm_state ->
  cm_state -> cm_state

val cm_widen :
  cfg -> bioracle -> (base_id0 -> Zarith_shim.z list) -> cm_state -> cm_state
  -> cm_state

val cm_narrow_hc : cm_hc -> cm_state -> cm_state -> cm_state

val cm_narrow : cm_state -> cm_state -> cm_state

val cm_overwrite_ps_hc :
  cm_hc -> cfg -> pset -> cm_state -> cm_state -> cm_state

val cm_overwrite_sound_op_hc :
  cm_hc -> cfg -> base_id0 list -> cm_state -> cm_state -> cm_state

val cm_overwrite_sound_op :
  cfg -> base_id0 list -> cm_state -> cm_state -> cm_state

type dom_assigned_val =
| DAssign of mval
| DCopy of cloc
| DErase of bit

val dom_assign_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  cloc option -> bexp option -> dom_assigned_val -> cm_state -> cm_state

val dom_assign :
  cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle -> cloc
  option -> bexp option -> dom_assigned_val -> cm_state -> cm_state

val dom_assume_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cloc option -> (mval -> mval
  option) -> cm_state -> cm_state option

val dom_assume :
  cfg -> (base_id0 -> bool) -> oracle -> cloc option -> (mval -> mval option)
  -> cm_state -> cm_state option

type dom_arg = ((base_id0*mtyp)*bexp option)*dom_assigned_val

val dom_start_call_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  dom_arg list -> cm_state -> cm_state

val dom_start_call :
  cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle -> dom_arg
  list -> cm_state -> cm_state

val dom_finalize_call_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  ((base_id0*mtyp)*mval) option -> cm_state -> cm_state

val dom_finalize_call :
  cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  ((base_id0*mtyp)*mval) option -> cm_state -> cm_state

val dom_enter_scope_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> (base_id0*mtyp) list ->
  cm_state -> cm_state

val dom_enter_scope :
  cfg -> (base_id0 -> bool) -> oracle -> (base_id0*mtyp) list -> cm_state ->
  cm_state

val dom_leave_scope_hc :
  cm_hc -> cfg -> oracle -> base_id0 list -> cm_state -> cm_state

val dom_leave_scope : cfg -> oracle -> base_id0 list -> cm_state -> cm_state

val map_some : ('a1 -> 'a2 option) -> 'a1 list -> 'a2 list

val dom_array_partition_hc :
  cm_hc -> cfg -> oracle -> cloc option -> bexp list -> cm_state -> cm_state

val dom_array_partition :
  cfg -> oracle -> cloc option -> bexp list -> cm_state -> cm_state

val dom_eva_domain_scope_hc : cm_hc -> base_id0 list -> cm_state -> cm_state

val dom_eva_domain_scope : base_id0 list -> cm_state -> cm_state

val dom_memexec_reuse_hc :
  cm_hc -> cfg -> base_id0 list -> cm_state -> cm_state -> cm_state

val dom_memexec_reuse :
  cfg -> base_id0 list -> cm_state -> cm_state -> cm_state

val md_cexp_bound_bounds :
  oracle -> bexp -> itv option -> (mbound*mbound) option

type md_raw_offset =
| MRONoOffset of mtyp
| MROField of Zarith_shim.z * bool * Zarith_shim.z * bool * md_raw_offset
| MROIndex of mtyp * mtyp * bool * bexp * itv option * md_raw_offset

val md_cexp_aoffset_of_raw : oracle -> md_raw_offset -> aoffset option

val md_itv_scale8 : itv -> itv

val md_cexp_bits_pts_go :
  (base_id0*itv option) list -> (base_id0*itv) list -> (base_id0*itv) list
  option

val md_cexp_bits_pts :
  (base_id0*itv option) list -> (base_id0*itv) list option

val md_cexp_cloc_of_var_raw : oracle -> base_id0 -> md_raw_offset -> cloc

val md_cexp_cloc_of_mem_raw :
  comp_env -> (base_id0 -> mtyp option) -> oracle -> mtyp -> mbound option ->
  md_raw_offset -> (base_id0*itv option) list -> cloc option

val md_cexp_cloc_of_bases_go : base_id0 list -> cloc -> cloc option

val md_cexp_cloc_of_bases : base_id0 list -> cloc option

type md_extract_res =
| MDExtTop
| MDExtBottom
| MDExtVal of mval * bool

val md_cexp_extract_lval :
  bool -> bool -> oracle -> cm_state -> cloc option -> md_extract_res

val md_cexp_assume_reduce : mval -> bool -> mval -> mval option

val md_cexp_assume_step_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cloc option -> mval -> bool
  -> cm_state -> cm_state option

val md_cexp_assign_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  bool -> cloc option -> bexp option -> dom_assigned_val -> cm_state ->
  cm_state

val md_cexp_start_call_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  bool -> dom_arg list -> cm_state -> cm_state

val md_cexp_finalize_call_hc : bool -> cm_state -> cm_state

val md_cexp_logic_assign_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  cloc option -> bool -> cm_state -> cm_state

val md_cexp_init_var_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  cloc option -> bool -> cm_state -> cm_state

val md_cexp_init_var_type_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  base_id0 -> mtyp -> cm_state -> cm_state

val api_glue_ityp_eval : ityp -> Zarith_shim.z -> Zarith_shim.z

val api_glue_be_eval : env -> bexp -> Zarith_shim.z

val api_glue_be_vars : bexp -> var_id list

val api_glue_be_linearity : var_id -> bexp -> Zarith_shim.z option

val api_glue_co_eval_exp : oracle -> bexp -> itv

val api_glue_guard_no_wrap :
  Zarith_shim.z -> oracle -> var_id -> Zarith_shim.z -> bool

val api_glue_bound_of_exp_guarded : oracle -> bexp -> mbound option

val api_glue_incr_of_exp_guarded :
  oracle -> var_id -> bexp -> Zarith_shim.z option

val api_glue_ao_in_bounds : oracle -> mtyp -> aoffset -> bool

val api_glue_add_index_checked :
  oracle -> mtyp -> aoffset -> mbound -> aoffset option

val api_glue_cloc_empty : cloc

val api_glue_cloc_singleton : base_id0 -> aoffset option -> cloc

val api_glue_cloc_of_var : base_id0 -> mtyp -> cloc

val api_glue_cloc_bases : cloc -> base_id0 list

val api_glue_cloc_to_singleton : cloc -> (base_id0*aoffset option) option

val api_glue_cloc_is_singleton : (base_id0 -> bool) -> oracle -> cloc -> bool

val api_glue_cloc_to_singleton_var :
  (base_id0 -> mtyp option) -> cloc -> base_id0 option

val api_glue_cloc_references : cloc -> var_id list

val api_glue_cloc_append_offset_checked :
  comp_env -> oracle -> mtyp -> mtyp -> itv -> mbound option -> aoffset option
  -> aoffset option

val api_glue_cloc_of_lval_var : base_id0 -> aoffset option -> cloc

val api_glue_cloc_of_lval_mem :
  comp_env -> (base_id0 -> mtyp option) -> oracle -> mtyp -> mbound option ->
  aoffset option -> (base_id0*itv) list -> cloc

val api_glue_mk_cm_hc :
  (cm_entry ptree -> cm_entry ptree) -> (cm_entry ptree -> cm_entry ptree ->
  bool) -> (pset -> pset) -> (pset -> pset -> bool) -> (mem -> mem) -> (mem ->
  mem -> bool) -> (cm_entry -> cm_entry) -> (cm_entry -> cm_entry -> bool) ->
  cm_hc

val api_glue_ps_empty : pset

val api_glue_ps_add_hc : (pset -> pset) -> Zarith_shim.z -> pset -> pset

val api_glue_mem_vars : mem -> var_id list

val api_glue_cm_top : cm_state

val api_glue_cm_is_empty : cm_state -> bool

val api_glue_cm_cardinal : cm_state -> int

val api_glue_cm_find_mem : cm_state -> base_id0 -> mem

val api_glue_cm_find_refs : cm_state -> var_id -> base_id0 list

val api_glue_cm_add_references :
  cm_state -> base_id0 -> base_id0 list -> cm_state

val api_glue_cm_add_references_hc :
  cm_hc -> cm_state -> base_id0 -> base_id0 list -> cm_state

val api_glue_cm_write_base : cm_state -> base_id0 -> mem -> cm_state

val api_glue_cm_write_base_hc :
  cm_hc -> cm_state -> base_id0 -> mem -> cm_state

val api_glue_cm_update_var_references :
  cfg -> oracle -> var_id -> Zarith_shim.z option -> cm_state -> cm_state

val api_glue_cm_update_var_references_hc :
  cm_hc -> cfg -> oracle -> var_id -> Zarith_shim.z option -> cm_state ->
  cm_state

val api_glue_cm_update_references :
  cfg -> oracle -> (base_id0 -> mtyp option) -> cloc -> bexp option ->
  cm_state -> cm_state

val api_glue_cm_update_references_hc :
  cm_hc -> cfg -> oracle -> (base_id0 -> mtyp option) -> cloc -> bexp option
  -> cm_state -> cm_state

val api_glue_cm_get : oracle -> cm_state -> cloc -> mval option

val api_glue_cm_extract : cfg -> oracle -> cm_state -> cloc -> mem option

val api_glue_cm_set :
  cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> mval -> cm_state

val api_glue_cm_set_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> mval ->
  cm_state

val api_glue_cm_replace :
  cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> cloc -> cm_state

val api_glue_cm_replace_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cm_state -> cloc -> cloc ->
  cm_state

val api_glue_cm_erase :
  cfg -> (base_id0 -> bool) -> oracle -> bool option -> cm_state -> cloc ->
  bit -> cm_state

val api_glue_cm_erase_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> bool option -> cm_state ->
  cloc -> bit -> cm_state

val api_glue_cm_reinforce :
  cfg -> oracle -> (mval -> mval option) -> cm_state -> cloc -> cm_state
  option

val api_glue_cm_reinforce_hc :
  cm_hc -> cfg -> oracle -> (mval -> mval option) -> cm_state -> cloc ->
  cm_state option

val api_glue_cm_segmentation_hint :
  cfg -> oracle -> cm_state -> cloc -> mbound list -> cm_state

val api_glue_cm_segmentation_hint_hc :
  cm_hc -> cfg -> oracle -> cm_state -> cloc -> mbound list -> cm_state

val api_glue_cm_remove : cfg -> oracle -> base_id0 -> cm_state -> cm_state

val api_glue_cm_remove_hc :
  cm_hc -> cfg -> oracle -> base_id0 -> cm_state -> cm_state

val api_glue_cm_set_tracking : cm_state -> base_id0 list -> cm_state

val api_glue_cm_set_tracking_hc :
  cm_hc -> cm_state -> base_id0 list -> cm_state

val api_glue_cm_filter_ps_hc : cm_hc -> pset -> cm_state -> cm_state

val api_glue_cm_is_included : cm_state -> cm_state -> bool

val api_glue_cm_is_included_hc : cm_hc -> cm_state -> cm_state -> bool

val api_glue_cm_join : cfg -> bioracle -> cm_state -> cm_state -> cm_state

val api_glue_cm_join_hc :
  cm_hc -> cfg -> bioracle -> cm_state -> cm_state -> cm_state

val api_glue_cm_widen :
  cfg -> bioracle -> (base_id0 -> Zarith_shim.z list) -> cm_state -> cm_state
  -> cm_state

val api_glue_cm_widen_hc :
  cm_hc -> cfg -> bioracle -> (base_id0 -> Zarith_shim.z list) -> cm_state ->
  cm_state -> cm_state

val api_glue_cm_narrow : cm_state -> cm_state -> cm_state

val api_glue_cm_narrow_hc : cm_hc -> cm_state -> cm_state -> cm_state

val api_glue_cm_overwrite :
  cfg -> base_id0 list -> cm_state -> cm_state -> cm_state

val api_glue_cm_overwrite_hc :
  cm_hc -> cfg -> base_id0 list -> cm_state -> cm_state -> cm_state

val api_glue_cm_overwrite_ps_hc :
  cm_hc -> cfg -> pset -> cm_state -> cm_state -> cm_state

val api_glue_dom_assign :
  cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle -> cloc
  option -> bexp option -> dom_assigned_val -> cm_state -> cm_state

val api_glue_dom_assign_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  cloc option -> bexp option -> dom_assigned_val -> cm_state -> cm_state

val api_glue_dom_assume :
  cfg -> (base_id0 -> bool) -> oracle -> cloc option -> (mval -> mval option)
  -> cm_state -> cm_state option

val api_glue_dom_assume_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cloc option -> (mval -> mval
  option) -> cm_state -> cm_state option

val api_glue_dom_start_call :
  cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle -> dom_arg
  list -> cm_state -> cm_state

val api_glue_dom_start_call_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  dom_arg list -> cm_state -> cm_state

val api_glue_dom_finalize_call :
  cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  ((base_id0*mtyp)*mval) option -> cm_state -> cm_state

val api_glue_dom_finalize_call_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  ((base_id0*mtyp)*mval) option -> cm_state -> cm_state

val api_glue_dom_enter_scope :
  cfg -> (base_id0 -> bool) -> oracle -> (base_id0*mtyp) list -> cm_state ->
  cm_state

val api_glue_dom_enter_scope_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> (base_id0*mtyp) list ->
  cm_state -> cm_state

val api_glue_dom_leave_scope :
  cfg -> oracle -> base_id0 list -> cm_state -> cm_state

val api_glue_dom_leave_scope_hc :
  cm_hc -> cfg -> oracle -> base_id0 list -> cm_state -> cm_state

val api_glue_dom_array_partition :
  cfg -> oracle -> cloc option -> bexp list -> cm_state -> cm_state

val api_glue_dom_array_partition_hc :
  cm_hc -> cfg -> oracle -> cloc option -> bexp list -> cm_state -> cm_state

val api_glue_dom_eva_domain_scope : base_id0 list -> cm_state -> cm_state

val api_glue_dom_eva_domain_scope_hc :
  cm_hc -> base_id0 list -> cm_state -> cm_state

val api_glue_dom_memexec_reuse :
  cfg -> base_id0 list -> cm_state -> cm_state -> cm_state

val api_glue_dom_memexec_reuse_hc :
  cm_hc -> cfg -> base_id0 list -> cm_state -> cm_state -> cm_state

val api_glue_cexp_bound_bounds :
  oracle -> bexp -> itv option -> (mbound*mbound) option

val api_glue_cexp_aoffset_of_raw : oracle -> md_raw_offset -> aoffset option

val api_glue_cexp_bits_pts :
  (base_id0*itv option) list -> (base_id0*itv) list option

val api_glue_cexp_cloc_of_var_raw :
  oracle -> base_id0 -> md_raw_offset -> cloc

val api_glue_cexp_cloc_of_mem_raw :
  comp_env -> (base_id0 -> mtyp option) -> oracle -> mtyp -> mbound option ->
  md_raw_offset -> (base_id0*itv option) list -> cloc option

val api_glue_cexp_cloc_of_bases : base_id0 list -> cloc option

val api_glue_cexp_extract_lval :
  bool -> bool -> oracle -> cm_state -> cloc option -> md_extract_res

val api_glue_cexp_assume_step_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> oracle -> cloc option -> mval -> bool
  -> cm_state -> cm_state option

val api_glue_cexp_assign_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  bool -> cloc option -> bexp option -> dom_assigned_val -> cm_state ->
  cm_state

val api_glue_cexp_start_call_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  bool -> dom_arg list -> cm_state -> cm_state

val api_glue_cexp_finalize_call_hc : bool -> cm_state -> cm_state

val api_glue_cexp_logic_assign_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  cloc option -> bool -> cm_state -> cm_state

val api_glue_cexp_init_var_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  cloc option -> bool -> cm_state -> cm_state

val api_glue_cexp_init_var_type_hc :
  cm_hc -> cfg -> (base_id0 -> bool) -> (base_id0 -> mtyp option) -> oracle ->
  base_id0 -> mtyp -> cm_state -> cm_state
