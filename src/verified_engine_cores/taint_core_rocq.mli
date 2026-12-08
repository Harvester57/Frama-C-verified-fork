
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val app : 'a1 list -> 'a1 list -> 'a1 list



module Pos :
 sig
  val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

  val to_nat : Zarith_shim.z -> int
 end

module Z :
 sig
  val to_nat : Zarith_shim.z -> int
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type 'a or_bottom =
| Bottom
| Value of 'a

type ival_in =
| IBot
| IRange of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z

val ival_in_project_singleton : ival_in -> Zarith_shim.z option

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

val itv_is_bottom : int_intervals -> bool

val insert_itv :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_of_list : (Zarith_shim.z * Zarith_shim.z) list -> int_intervals

val itv_contained_in_list :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  bool

val itv_list_included :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_is_included : int_intervals -> int_intervals -> bool

val itv_list_intersects :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> bool

val itv_intersects : int_intervals -> int_intervals -> bool

val itv_list_union :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_join : int_intervals -> int_intervals -> int_intervals

val intersect_one :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_list_inter :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_narrow : int_intervals -> int_intervals -> int_intervals

val diff_one :
  Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_list_diff :
  (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z) list
  -> (Zarith_shim.z * Zarith_shim.z) list

val itv_diff : int_intervals -> int_intervals -> int_intervals

val itv_enum_limit : Zarith_shim.z

val enum_strided :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> int ->
  (Zarith_shim.z * Zarith_shim.z) list

val itv_from_ival_size : ival_in -> Zarith_shim.z -> int_intervals

type base_validity =
| VInvalid
| VEmpty
| VKnown of Zarith_shim.z * Zarith_shim.z
| VUnknown of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| VVariable of bool * Zarith_shim.z * Zarith_shim.z

val is_weak_validity : base_validity -> bool

val size_from_validity : base_validity -> Zarith_shim.z or_bottom

type base_id = Zarith_shim.z

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

val bs_memb : base_id0 -> base_set0 -> bool

val am_find : Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option

val am_add :
  Zarith_shim.z -> 'a1 -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1)
  list

val am_remove :
  Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list

val am_filter_map :
  (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list

val am_filter :
  (Zarith_shim.z -> 'a1 -> bool) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a1) list

val am_map :
  (Zarith_shim.z -> 'a1 -> 'a2) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list

val opt_cons :
  Zarith_shim.z -> 'a1 option -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a1) list

val am_merge :
  (Zarith_shim.z -> 'a1 -> 'a2 -> 'a3 option) -> (Zarith_shim.z -> 'a1 -> 'a3
  option) -> (Zarith_shim.z -> 'a2 -> 'a3 option) -> (Zarith_shim.z * 'a1)
  list -> (Zarith_shim.z * 'a2) list -> (Zarith_shim.z * 'a3) list

val am_forall2 :
  (Zarith_shim.z -> 'a1 -> 'a2 -> bool) -> (Zarith_shim.z -> 'a1 -> bool) ->
  (Zarith_shim.z -> 'a2 -> bool) -> (Zarith_shim.z * 'a1) list ->
  (Zarith_shim.z * 'a2) list -> bool

type base_kind =
| BKNull
| BKGlobal
| BKLocal
| BKFormal
| BKLogic
| BKAllocated
| BKAbsolute

type base_info = { bi_kind : base_kind; bi_validity : base_validity;
                   bi_read_only : bool }

type model_env = base_id0 -> base_info

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

type addr_bits =
| ABTop of base_set0 * origin0
| ABMap of (base_id0 * ival_in) list

type size_or_top =
| SValue of Zarith_shim.z
| STop

type location = { loc_addr : addr_bits; loc_size : size_or_top }

type 'v lat_ops = { lo_join : ('v -> 'v -> 'v);
                    lo_is_included : ('v -> 'v -> bool);
                    lo_eqb : ('v -> 'v -> bool); lo_top : 'v; lo_bottom : 
                    'v; lo_default : 'v; lo_default_is_bottom : bool }

type 'v bit_offsetmap = ((Zarith_shim.z * Zarith_shim.z) * 'v) list

type 'v lmap_bitwise =
| LMBBottom
| LMBTop
| LMBMap of (base_id0 * 'v bit_offsetmap) list

val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list

val ls_union : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val ls_inter : Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list

val ls_add : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val ls_remove : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list

val ls_filter :
  (Zarith_shim.z -> bool) -> Zarith_shim.z list -> Zarith_shim.z list

val bs_union : base_set0 -> base_set0 -> base_set0

val bs_inter : base_set0 -> base_set0 -> base_set0

val bs_included : base_set0 -> base_set0 -> bool

val bs_intersects : base_set0 -> base_set0 -> bool

val itv_nonbot : int_intervals -> int_intervals option

val z_bottom : zone

val z_top : zone

val z_is_bottom : zone -> bool

val z_inject : base_id0 -> int_intervals -> zone

val z_add : base_id0 -> int_intervals -> zone -> zone

val z_find : base_id0 -> zone -> int_intervals

val base_bits : model_env -> base_id0 -> int_intervals option

val zob : model_env -> base_id0 list -> (base_id0 * int_intervals) list

val z_of_bases : model_env -> base_id0 list -> zone

val z_is_included : zone -> zone -> bool

val z_join_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_join : zone -> zone -> zone

val z_narrow_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_narrow : zone -> zone -> zone

val z_diff_map :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
  (base_id0 * int_intervals) list

val z_diff : zone -> zone -> zone

val zmap_intersects :
  (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list -> bool

val z_intersects : zone -> zone -> bool

val z_filter_base : (base_id0 -> bool) -> zone -> zone

val bo_create : Zarith_shim.z -> 'a1 -> 'a1 bit_offsetmap

val bo_map : ('a1 -> 'a1) -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap

val bo_newval : 'a1 lat_ops -> bool -> 'a1 -> 'a1 -> 'a1

val seg_add :
  'a1 lat_ops -> bool -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ->
  Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1 bit_offsetmap

val bo_add :
  'a1 lat_ops -> bool -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1
  bit_offsetmap -> 'a1 bit_offsetmap

val opt_join : 'a1 lat_ops -> 'a1 option -> 'a1 option -> 'a1 option

val bo_find_itv :
  'a1 lat_ops -> Zarith_shim.z -> Zarith_shim.z -> 'a1 bit_offsetmap -> 'a1
  option

val bo_join_all : 'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 option

val bo_find_list :
  'a1 lat_ops -> (Zarith_shim.z * Zarith_shim.z) list -> 'a1 bit_offsetmap ->
  'a1 option

val bo_find_iset :
  'a1 lat_ops -> int_intervals -> 'a1 bit_offsetmap -> 'a1 option

val itvl_memb : (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> bool

val itvs_memb : int_intervals -> Zarith_shim.z -> bool

val bo_add_list :
  'a1 lat_ops -> bool -> (Zarith_shim.z * Zarith_shim.z) list -> 'a1 -> 'a1
  bit_offsetmap -> 'a1 bit_offsetmap

val bo_add_iset :
  'a1 lat_ops -> bool -> int_intervals -> 'a1 -> 'a1 bit_offsetmap -> 'a1
  bit_offsetmap

val bo_join_aux :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap

val bo_join :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap

val seg_overlap :
  ((Zarith_shim.z * Zarith_shim.z) * 'a1) ->
  ((Zarith_shim.z * Zarith_shim.z) * 'a1) -> bool

val bo_is_included :
  'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap -> bool

val bo_is_default : 'a1 lat_ops -> 'a1 bit_offsetmap -> bool

val lmb_default_bo :
  'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap option

val lmb_find_bo :
  'a1 lat_ops -> model_env -> base_id0 -> (base_id0 * 'a1 bit_offsetmap) list
  -> 'a1 bit_offsetmap option

val bo_canon : 'a1 lat_ops -> 'a1 bit_offsetmap -> 'a1 bit_offsetmap option

val lmb_bottom : 'a1 lmap_bitwise

val lmb_top : 'a1 lmap_bitwise

val lmb_empty : 'a1 lmap_bitwise

val zm_memb :
  (base_id0 * int_intervals) list -> base_id0 -> Zarith_shim.z -> bool

val zone_memb : zone -> base_id0 -> Zarith_shim.z -> bool

val zone_zm : zone -> (base_id0 * int_intervals) list option

val lmb_add_zm :
  'a1 lat_ops -> model_env -> bool -> (base_id0 * int_intervals) list -> 'a1
  -> (base_id0 * 'a1 bit_offsetmap) list -> (base_id0 * 'a1 bit_offsetmap)
  list

val lmb_add_binding :
  'a1 lat_ops -> model_env -> bool -> 'a1 lmap_bitwise -> zone -> 'a1 -> 'a1
  lmap_bitwise

val lmb_find_zm :
  'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list ->
  (base_id0 * int_intervals) list -> 'a1 option

val lmb_find :
  'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> zone -> 'a1 option

val lmb_join_one :
  'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap -> 'a1
  bit_offsetmap

val lmb_join_map :
  'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list ->
  (base_id0 * 'a1 bit_offsetmap) list -> (base_id0 * 'a1 bit_offsetmap) list

val lmb_join :
  'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise -> 'a1
  lmap_bitwise

val lmb_incl_left :
  'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap -> bool

val lmb_incl_right :
  'a1 lat_ops -> model_env -> base_id0 -> 'a1 bit_offsetmap -> bool

val lmb_is_included_map :
  'a1 lat_ops -> model_env -> (base_id0 * 'a1 bit_offsetmap) list ->
  (base_id0 * 'a1 bit_offsetmap) list -> bool

val am_is_nil : (Zarith_shim.z * 'a1) list -> bool

val lmb_is_included :
  'a1 lat_ops -> model_env -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise -> bool

val lmb_remove_base : base_id0 -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise

val lmb_filter_base :
  (base_id0 -> bool) -> 'a1 lmap_bitwise -> 'a1 lmap_bitwise

val loc_itvs : size_or_top -> ival_in -> int_intervals

val loc_zone : location -> zone

val loc_is_single : location -> bool

val lmb_loc_exact : model_env -> location -> bool

val lmb_add_binding_loc :
  'a1 lat_ops -> model_env -> bool -> 'a1 lmap_bitwise -> location -> 'a1 ->
  'a1 lmap_bitwise

type taint_kind =
| Untainted
| Indirect
| Direct

val taint_rank : taint_kind -> Zarith_shim.z

val taint_leb : taint_kind -> taint_kind -> bool

val taint_eqb : taint_kind -> taint_kind -> bool

val taint_join : taint_kind -> taint_kind -> taint_kind

val taint_meet : taint_kind -> taint_kind -> taint_kind

val taint_lat_ops : taint_kind lat_ops

type taint_lmb = taint_kind lmap_bitwise

val tlmb_empty : taint_lmb

val tlmb_top : taint_lmb

val tlmb_bottom : taint_lmb

val tlmb_find : model_env -> taint_lmb -> zone -> taint_kind

val tlmb_add_binding :
  model_env -> bool -> taint_lmb -> zone -> taint_kind -> taint_lmb

val tlmb_add_binding_loc :
  model_env -> bool -> taint_lmb -> location -> taint_kind -> taint_lmb

val tlmb_join : model_env -> taint_lmb -> taint_lmb -> taint_lmb

val tlmb_is_included : model_env -> taint_lmb -> taint_lmb -> bool

val tlmb_remove_base : base_id0 -> taint_lmb -> taint_lmb

val tlmb_filter_base : (base_id0 -> bool) -> taint_lmb -> taint_lmb

type stmt_id = Zarith_shim.z

type taint_ns = Zarith_shim.z

val ns_private : taint_ns

type stmt_set = stmt_id list

val ss_empty : stmt_set

val ss_is_empty : stmt_set -> bool

val ss_mem : stmt_id -> stmt_set -> bool

val ss_add : stmt_id -> stmt_set -> stmt_set

val ss_union : stmt_set -> stmt_set -> stmt_set

val ss_inter : stmt_set -> stmt_set -> stmt_set

val ss_filter : (stmt_id -> bool) -> stmt_set -> stmt_set

val ss_included : stmt_set -> stmt_set -> bool

type single_taint_state = { ts_data : zone; ts_control : zone;
                            ts_assumes : stmt_set; ts_tainted_call : 
                            bool }

val ts_is_in_tainted_scope : single_taint_state -> bool

val ts_bit_taint :
  single_taint_state -> base_id0 -> Zarith_shim.z -> taint_kind

type multi_taint_state =
| MTTop
| MTMap of (taint_ns * single_taint_state) list

type 'a or_top =
| OTTop
| OTValue of 'a

type taint_names_by_kind = { direct_taint_names : taint_ns list;
                             indirect_taint_names : taint_ns list }

val ts_empty : single_taint_state

val mt_find_or_empty :
  taint_ns -> (taint_ns * single_taint_state) list -> single_taint_state

val ts_to_lmb : model_env -> single_taint_state -> taint_lmb

val ts_top : single_taint_state

val ts_join : single_taint_state -> single_taint_state -> single_taint_state

val ts_widen : single_taint_state -> single_taint_state -> single_taint_state

val ts_narrow : single_taint_state -> single_taint_state -> single_taint_state

val ts_is_included : single_taint_state -> single_taint_state -> bool

val ts_intersects : single_taint_state -> zone -> bool

val ts_is_empty : single_taint_state -> bool

val ts_update_zone : bool -> bool -> zone -> zone -> zone

val ts_write :
  bool -> bool -> bool -> zone -> single_taint_state -> single_taint_state

val base_in_list : base_id0 list -> base_id0 -> bool

val ts_remove_bases :
  base_id0 list -> single_taint_state -> single_taint_state

val ts_filter_memexec :
  base_id0 list -> single_taint_state -> single_taint_state

val ts_reuse_memexec :
  base_id0 list -> single_taint_state -> single_taint_state ->
  single_taint_state

val mt_empty : multi_taint_state

val mt_top : multi_taint_state

val mt_join_map :
  (taint_ns * single_taint_state) list -> (taint_ns * single_taint_state) list
  -> (taint_ns * single_taint_state) list

val mt_join : multi_taint_state -> multi_taint_state -> multi_taint_state

val mt_widen : multi_taint_state -> multi_taint_state -> multi_taint_state

val mt_narrow_map :
  (taint_ns * single_taint_state) list -> (taint_ns * single_taint_state) list
  -> (taint_ns * single_taint_state) list

val mt_narrow : multi_taint_state -> multi_taint_state -> multi_taint_state

val mt_is_included : multi_taint_state -> multi_taint_state -> bool

val mt_fold_single :
  taint_ns list -> (taint_ns * single_taint_state) list -> single_taint_state

val mt_is_tainted : taint_ns list -> multi_taint_state -> zone -> taint_kind

val mt_names_by_kind_aux :
  zone -> (taint_ns * single_taint_state) list -> taint_ns list * taint_ns
  list

val mt_taint_names_by_kind :
  multi_taint_state -> zone -> taint_names_by_kind or_top

val mt_relate : base_id0 list -> multi_taint_state -> base_set0

val mt_remove_bases : base_id0 list -> multi_taint_state -> multi_taint_state

val mt_filter : base_id0 list -> multi_taint_state -> multi_taint_state

val mt_reuse :
  base_id0 list -> multi_taint_state -> multi_taint_state -> multi_taint_state

type deps = { deps_data : zone; deps_indirect : zone }

type eval_taint = { et_data : bool; et_ctrl : bool }

val ts_eval_deps : single_taint_state -> deps -> eval_taint

val et_kind : eval_taint -> taint_kind

val ts_filter_assumes :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> single_taint_state ->
  single_taint_state

val ts_assume :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> single_taint_state ->
  single_taint_state

type lval_info = { lv_data : zone; lv_indirect : zone; lv_is_singleton : bool }

val ts_assign_aux :
  lval_info -> deps -> single_taint_state -> single_taint_state

val ts_assign :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
  single_taint_state -> single_taint_state

val ts_assign_loc :
  model_env -> (stmt_id -> stmt_id -> bool) -> stmt_id -> location -> zone ->
  deps -> single_taint_state -> single_taint_state

val ts_start_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (zone * deps) list ->
  single_taint_state -> single_taint_state

val ts_finalize_call :
  single_taint_state -> single_taint_state -> single_taint_state

val z_rename_bases : (base_id0 * base_id0) list -> zone -> zone

val ts_rename_bases :
  (base_id0 * base_id0) list -> single_taint_state -> single_taint_state

val ts_bind_evaled_args :
  bool -> (zone * eval_taint) list -> single_taint_state -> single_taint_state

val ts_start_recursive_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (base_id0 * base_id0)
  list -> (zone * deps) list -> single_taint_state -> single_taint_state

val ts_finalize_recursive_call :
  (base_id0 * base_id0) list -> base_id0 list -> single_taint_state ->
  single_taint_state -> single_taint_state

val mt_start_recursive_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (base_id0 * base_id0)
  list -> (zone * deps) list -> multi_taint_state -> multi_taint_state

val mt_finalize_recursive_call :
  (base_id0 * base_id0) list -> base_id0 list -> multi_taint_state ->
  multi_taint_state -> multi_taint_state

val mt_assign :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
  multi_taint_state -> multi_taint_state

val mt_assume :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> multi_taint_state ->
  multi_taint_state

val mt_start_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (zone * deps) list ->
  multi_taint_state -> multi_taint_state

val mt_finalize_call :
  multi_taint_state -> multi_taint_state -> multi_taint_state

val mt_enter_scope :
  bool -> zone list -> multi_taint_state -> multi_taint_state

val mt_leave_scope :
  bool -> base_id0 list -> multi_taint_state -> multi_taint_state

type acsl_taint_kind =
| ATBoth
| ATDirect
| ATIndirect

val ts_acsl_taint :
  acsl_taint_kind -> zone -> single_taint_state -> single_taint_state

val ts_acsl_untaint :
  acsl_taint_kind -> zone -> single_taint_state -> single_taint_state

val mt_acsl_taint :
  taint_ns list -> acsl_taint_kind -> zone -> multi_taint_state ->
  multi_taint_state

val mt_acsl_untaint :
  taint_ns list -> acsl_taint_kind -> zone -> multi_taint_state ->
  multi_taint_state

val ts_logic_assign :
  zone list -> zone -> zone -> single_taint_state -> single_taint_state ->
  single_taint_state

val mt_logic_assign :
  zone list -> zone -> zone -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val ts_auto_taint_buf :
  model_env -> base_id0 -> single_taint_state -> single_taint_state

val mt_auto_taint_buf :
  model_env -> taint_ns -> base_id0 list -> multi_taint_state ->
  multi_taint_state

val mt_leave_scope_upstream :
  base_id0 list -> multi_taint_state -> multi_taint_state

val ts_filter_upstream :
  base_id0 list -> single_taint_state -> single_taint_state

val ts_is_included_upstream : single_taint_state -> single_taint_state -> bool

val ts_start_call_upstream :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> (zone * deps) list ->
  single_taint_state -> single_taint_state

val ts_logic_assign_upstream :
  zone list -> zone -> single_taint_state -> single_taint_state ->
  single_taint_state

val ts_auto_taint_buf_upstream :
  base_id0 -> single_taint_state -> single_taint_state

val ts_slevel_postdom_fixed :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> lval_info -> deps ->
  single_taint_state -> single_taint_state -> single_taint_state

val memexec_extend_bases : base_id0 list -> base_id0 list -> base_id0 list

val ss_scope_closes_at :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_set -> bool

val ts_scope_closes_at :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> single_taint_state -> bool

val mt_scope_closes_at :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> multi_taint_state -> bool

val partitions_must_merge :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_set list -> bool

val ts_merge_partitions : single_taint_state list -> single_taint_state

val ts_partition_merge_assign :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
  single_taint_state list -> single_taint_state

val api_taint_leb : taint_kind -> taint_kind -> bool

val api_taint_eqb : taint_kind -> taint_kind -> bool

val api_taint_join : taint_kind -> taint_kind -> taint_kind

val api_taint_meet : taint_kind -> taint_kind -> taint_kind

val api_taint_lat_ops : taint_kind lat_ops

val api_tlmb_empty : taint_lmb

val api_tlmb_top : taint_lmb

val api_tlmb_bottom : taint_lmb

val api_tlmb_find : model_env -> taint_lmb -> zone -> taint_kind

val api_tlmb_add_binding :
  model_env -> bool -> taint_lmb -> zone -> taint_kind -> taint_lmb

val api_tlmb_add_binding_loc :
  model_env -> bool -> taint_lmb -> location -> taint_kind -> taint_lmb

val api_tlmb_join : model_env -> taint_lmb -> taint_lmb -> taint_lmb

val api_tlmb_is_included : model_env -> taint_lmb -> taint_lmb -> bool

val api_tlmb_remove_base : base_id0 -> taint_lmb -> taint_lmb

val api_tlmb_filter_base : (base_id0 -> bool) -> taint_lmb -> taint_lmb

val api_ts_to_lmb : model_env -> single_taint_state -> taint_lmb

val api_z_bottom : zone

val api_z_top : zone

val api_z_inject : base_id0 -> int_intervals -> zone

val api_z_add : base_id0 -> int_intervals -> zone -> zone

val api_z_join : zone -> zone -> zone

val api_z_diff : zone -> zone -> zone

val api_z_narrow : zone -> zone -> zone

val api_z_is_included : zone -> zone -> bool

val api_z_intersects : zone -> zone -> bool

val api_z_of_bases : model_env -> base_id0 list -> zone

val api_zone_memb : zone -> base_id0 -> Zarith_shim.z -> bool

val api_ss_empty : stmt_set

val api_ss_add : stmt_id -> stmt_set -> stmt_set

val api_ss_union : stmt_set -> stmt_set -> stmt_set

val api_ss_inter : stmt_set -> stmt_set -> stmt_set

val api_ss_included : stmt_set -> stmt_set -> bool

val api_ss_mem : stmt_id -> stmt_set -> bool

val api_ts_empty : single_taint_state

val api_ts_top : single_taint_state

val api_ts_join :
  single_taint_state -> single_taint_state -> single_taint_state

val api_ts_widen :
  single_taint_state -> single_taint_state -> single_taint_state

val api_ts_narrow :
  single_taint_state -> single_taint_state -> single_taint_state

val api_ts_is_included : single_taint_state -> single_taint_state -> bool

val api_ts_intersects : single_taint_state -> zone -> bool

val api_ts_is_in_tainted_scope : single_taint_state -> bool

val api_ts_bit_taint :
  single_taint_state -> base_id0 -> Zarith_shim.z -> taint_kind

val api_ts_write :
  bool -> bool -> bool -> zone -> single_taint_state -> single_taint_state

val api_ts_remove_bases :
  base_id0 list -> single_taint_state -> single_taint_state

val api_ts_filter_memexec :
  base_id0 list -> single_taint_state -> single_taint_state

val api_ts_reuse_memexec :
  base_id0 list -> single_taint_state -> single_taint_state ->
  single_taint_state

val api_mt_empty : multi_taint_state

val api_mt_top : multi_taint_state

val api_mt_join : multi_taint_state -> multi_taint_state -> multi_taint_state

val api_mt_widen : multi_taint_state -> multi_taint_state -> multi_taint_state

val api_mt_narrow :
  multi_taint_state -> multi_taint_state -> multi_taint_state

val api_mt_is_included : multi_taint_state -> multi_taint_state -> bool

val api_mt_is_tainted :
  taint_ns list -> multi_taint_state -> zone -> taint_kind

val api_mt_taint_names_by_kind :
  multi_taint_state -> zone -> taint_names_by_kind or_top

val api_mt_remove_bases :
  base_id0 list -> multi_taint_state -> multi_taint_state

val api_mt_relate : base_id0 list -> multi_taint_state -> base_set0

val api_mt_filter : base_id0 list -> multi_taint_state -> multi_taint_state

val api_mt_reuse :
  base_id0 list -> multi_taint_state -> multi_taint_state -> multi_taint_state

val api_ts_eval_deps : single_taint_state -> deps -> eval_taint

val api_et_kind : eval_taint -> taint_kind

val api_ts_filter_assumes :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> single_taint_state ->
  single_taint_state

val api_ts_assume :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> single_taint_state ->
  single_taint_state

val api_ts_assign_aux :
  lval_info -> deps -> single_taint_state -> single_taint_state

val api_ts_assign :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
  single_taint_state -> single_taint_state

val api_ts_assign_loc :
  model_env -> (stmt_id -> stmt_id -> bool) -> stmt_id -> location -> zone ->
  deps -> single_taint_state -> single_taint_state

val api_ts_start_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (zone * deps) list ->
  single_taint_state -> single_taint_state

val api_ts_finalize_call :
  single_taint_state -> single_taint_state -> single_taint_state

val api_ts_rename_bases :
  (base_id0 * base_id0) list -> single_taint_state -> single_taint_state

val api_ts_start_recursive_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (base_id0 * base_id0)
  list -> (zone * deps) list -> single_taint_state -> single_taint_state

val api_ts_finalize_recursive_call :
  (base_id0 * base_id0) list -> base_id0 list -> single_taint_state ->
  single_taint_state -> single_taint_state

val api_mt_assign :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
  multi_taint_state -> multi_taint_state

val api_mt_assume :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> multi_taint_state ->
  multi_taint_state

val api_mt_start_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (zone * deps) list ->
  multi_taint_state -> multi_taint_state

val api_mt_finalize_call :
  multi_taint_state -> multi_taint_state -> multi_taint_state

val api_mt_start_recursive_call :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> zone -> (base_id0 * base_id0)
  list -> (zone * deps) list -> multi_taint_state -> multi_taint_state

val api_mt_finalize_recursive_call :
  (base_id0 * base_id0) list -> base_id0 list -> multi_taint_state ->
  multi_taint_state -> multi_taint_state

val api_mt_enter_scope :
  bool -> zone list -> multi_taint_state -> multi_taint_state

val api_mt_leave_scope :
  bool -> base_id0 list -> multi_taint_state -> multi_taint_state

val api_ts_acsl_taint :
  acsl_taint_kind -> zone -> single_taint_state -> single_taint_state

val api_ts_acsl_untaint :
  acsl_taint_kind -> zone -> single_taint_state -> single_taint_state

val api_mt_acsl_taint :
  taint_ns list -> acsl_taint_kind -> zone -> multi_taint_state ->
  multi_taint_state

val api_mt_acsl_untaint :
  taint_ns list -> acsl_taint_kind -> zone -> multi_taint_state ->
  multi_taint_state

val api_ts_logic_assign :
  zone list -> zone -> zone -> single_taint_state -> single_taint_state ->
  single_taint_state

val api_mt_logic_assign :
  zone list -> zone -> zone -> multi_taint_state -> multi_taint_state ->
  multi_taint_state

val api_ts_auto_taint_buf :
  model_env -> base_id0 -> single_taint_state -> single_taint_state

val api_mt_auto_taint_buf :
  model_env -> taint_ns -> base_id0 list -> multi_taint_state ->
  multi_taint_state

val api_mt_leave_scope_upstream :
  base_id0 list -> multi_taint_state -> multi_taint_state

val api_ts_filter_upstream :
  base_id0 list -> single_taint_state -> single_taint_state

val api_ts_is_included_upstream :
  single_taint_state -> single_taint_state -> bool

val api_ts_start_call_upstream :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> (zone * deps) list ->
  single_taint_state -> single_taint_state

val api_ts_logic_assign_upstream :
  zone list -> zone -> single_taint_state -> single_taint_state ->
  single_taint_state

val api_ts_auto_taint_buf_upstream :
  base_id0 -> single_taint_state -> single_taint_state

val api_memexec_extend_bases : base_id0 list -> base_id0 list -> base_id0 list

val api_ss_scope_closes_at :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_set -> bool

val api_ts_scope_closes_at :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> single_taint_state -> bool

val api_mt_scope_closes_at :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> multi_taint_state -> bool

val api_partitions_must_merge :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> stmt_set list -> bool

val api_ts_merge_partitions : single_taint_state list -> single_taint_state

val api_ts_partition_merge_assign :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> deps ->
  single_taint_state list -> single_taint_state

val api_ts_slevel_postdom_fixed :
  (stmt_id -> stmt_id -> bool) -> stmt_id -> lval_info -> lval_info -> deps ->
  single_taint_state -> single_taint_state -> single_taint_state

val api_exported_ops : Zarith_shim.z
