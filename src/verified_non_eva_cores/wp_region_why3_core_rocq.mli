
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



val mul : int -> int -> int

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
  val testbit : Zarith_shim.z -> Zarith_shim.z -> bool
 end

module Z :
 sig
  val to_nat : Zarith_shim.z -> int

  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val nth : int -> 'a1 list -> 'a1 -> 'a1

val rev : 'a1 list -> 'a1 list

val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1

val existsb : ('a1 -> bool) -> 'a1 list -> bool

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

val find : ('a1 -> bool) -> 'a1 list -> 'a1 option

val combine : 'a1 list -> 'a2 list -> ('a1 * 'a2) list

val max_uint : Zarith_shim.z -> Zarith_shim.z

val max_sint : Zarith_shim.z -> Zarith_shim.z

val to_uintw : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val to_sintw : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val cdiv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val cmod : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val land0 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val lor0 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val lxor0 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val lnot : Zarith_shim.z -> Zarith_shim.z

val lsl0 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val lsr0 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

type addr = { base : Zarith_shim.z; offset : Zarith_shim.z }

type malloc = Zarith_shim.z -> Zarith_shim.z

val separatedb : addr -> Zarith_shim.z -> addr -> Zarith_shim.z -> bool

val includedb : addr -> Zarith_shim.z -> addr -> Zarith_shim.z -> bool

val valid_rwb : malloc -> addr -> Zarith_shim.z -> bool

val zz : Zarith_shim.z -> int

val decode_le : Zarith_shim.z list -> Zarith_shim.z

val encode_le : int -> Zarith_shim.z -> Zarith_shim.z list

type block = Zarith_shim.z -> Zarith_shim.z

val bset : block -> Zarith_shim.z -> Zarith_shim.z -> block

val to_seq_n : block -> Zarith_shim.z -> int -> Zarith_shim.z list

val to_seq : block -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list

val bwrite_seq : block -> Zarith_shim.z -> Zarith_shim.z list -> block

type memory = Zarith_shim.z -> block

val mset : memory -> Zarith_shim.z -> block -> memory

val memcpy_upstream :
  memory -> addr -> memory -> addr -> Zarith_shim.z -> memory

val memcpy_fixed : memory -> addr -> memory -> addr -> Zarith_shim.z -> memory

val repeat_n : 'a1 list -> int -> 'a1 list

val vrepeat : 'a1 list -> Zarith_shim.z -> 'a1 list

val vnth : 'a1 -> 'a1 list -> Zarith_shim.z -> 'a1

type vset =
| VEmpty
| VSingle of Zarith_shim.z
| VRange of Zarith_shim.z * Zarith_shim.z
| VRangeSup of Zarith_shim.z
| VRangeInf of Zarith_shim.z
| VAll
| VUnion of vset * vset
| VInter of vset * vset

type cell = int

type value =
| VPtr of cell
| VInt of Zarith_shim.z

type pexp =
| EAddr of cell
| ERead of cell
| EDeref of cell
| ERoundTrip of pexp
| EInt of Zarith_shim.z

type stmt =
| SAssign of cell * pexp
| SStore of cell * pexp
| SCopy of cell list * cell list
| SByteCopy of cell * cell

type state = cell -> value

val upd : state -> cell -> value -> state

val eval : state -> pexp -> value

val copy : state -> state -> cell list -> cell list -> state

val exec_stmt : state -> stmt -> state

val exec : state -> stmt list -> state

type node = int

type sol = { rg : (cell -> node); pt : (node -> node) }

val enode : sol -> pexp -> node option

val oeqb : node -> node option -> bool

val sat_copyb : sol -> cell list -> cell list -> bool

val sat_stmtb : sol -> stmt -> bool

val checkb : sol -> stmt list -> bool

val max_cell_exp : pexp -> int

val max_cell_stmt : stmt -> int

val max_cell_prog : stmt list -> int

type ufs = { uf_rep : (node -> node); uf_pt : (node -> node option);
             uf_next : node }

val uf_merge : ufs -> node -> node -> ufs

val uf_union : int -> ufs -> node -> node -> ufs

val uf_pointee : ufs -> node -> ufs * node

val uf_enode : ufs -> pexp -> ufs * node option

val uf_stmt : int -> ufs -> stmt -> ufs

val uf_sol : ufs -> sol

val solve_raw : int -> int -> int -> stmt list -> ufs

val solve : int -> stmt list -> sol option

type rgraph = { parents : (int -> int list); depth : (int -> int) }

val incl_search : (int -> int -> bool) -> rgraph -> int -> int -> int -> bool

val prune_upstream : int -> int -> bool

val prune_fixed : int -> int -> bool

val included_upstream : rgraph -> int -> int -> bool

val included_fixed : rgraph -> int -> int -> bool

val separated_r :
  (rgraph -> int -> int -> bool) -> rgraph -> int -> int -> bool

val drop_region_upstream : stmt list -> stmt list

val init_stmts : (cell * pexp) list -> stmt list

val abs_upstream : cell -> cell list -> stmt list

val abs_fixed : cell -> cell list -> stmt list

val sep_memval_upstream :
  addr -> Zarith_shim.z -> addr -> Zarith_shim.z -> bool

val sep_memval_range_upstream :
  addr -> Zarith_shim.z -> addr -> Zarith_shim.z -> bool

val memval_init_upstream :
  (Zarith_shim.z * Zarith_shim.z) list -> addr -> bool

val memval_init_fixed : (Zarith_shim.z * Zarith_shim.z) list -> addr -> bool

type base_validity =
| BEmpty
| BInvalid
| BKnown of Zarith_shim.z * Zarith_shim.z

val vset_of_validity_upstream : base_validity -> vset

val vset_of_validity_fixed : base_validity -> vset

val valid_base_offset :
  (base_validity -> vset) -> base_validity -> Zarith_shim.z -> Zarith_shim.z
  -> bool

type rinput =
| RIntToPtr
| RField of Zarith_shim.z * Zarith_shim.z
| RIncompleteArray
| RPlain of Zarith_shim.z * Zarith_shim.z

type rlayout =
| RLRange of Zarith_shim.z * Zarith_shim.z
| RLUnbounded
| RLUnknownPtr

val region_node_upstream : rinput -> rlayout option

val region_node_fixed : rinput -> rlayout option

type rstep =
| RS
| RI

type robj =
| OInt
| OArray of robj
| OPtr of robj

val obj_of_path_upstream : robj -> rstep list -> robj option

val obj_of_path_fixed : robj -> rstep list -> robj option

val may_alias : sol -> cell -> cell -> bool

val st_zero : state

type ctype =
| TPrim of Zarith_shim.z
| TStruct of ((int * Zarith_shim.z) * ctype) list
| TUnion of (int * ctype) list

type lval = { lbase : int; lview : ctype option; lfields : int list }

val find_struct_field :
  int -> ((int * Zarith_shim.z) * ctype) list -> (Zarith_shim.z * ctype)
  option

val find_union_field : int -> (int * ctype) list -> ctype option

val eval_fields : ctype -> int list -> Zarith_shim.z option

val lval_cell : (int -> ctype) -> lval -> (int * Zarith_shim.z) option

val vertex_of_cell : (int * Zarith_shim.z) -> int * int

val vertex_of_lval_fixed : (int -> ctype) -> lval -> (int * int) option

val vertex_of_lval_upstream :
  (int -> ctype) -> lval -> (int * int list) option

val inst_upstream : (int -> int) -> (int -> int) -> int -> int

val inst_fixed_on : int list -> (int -> int) -> (int -> int) -> int -> int

type astate = int -> int -> int

val depth_ok : int list -> astate -> astate -> int -> bool

val incl_upstream : int list -> int -> astate -> astate -> bool

val astate_of_list : ((int * int) * int) list -> astate

val bind_targets_upstream : int -> int list -> int list option

val bind_targets_fixed : int -> int list -> int list option

type edge_label =
| ELPtr
| ELField of int

val is_field_edge : (edge_label * int) -> bool

val find_field_dst : int -> (edge_label * int) list -> int option

val fsucc_opt_upstream : (edge_label * int) list -> int -> int option option

val fsucc_opt_fixed : (edge_label * int) list -> int -> int option option

type mem_exp =
| MLval of int
| MRef of int
| MConstAddr of Zarith_shim.z

val lhost_mem_upstream : int -> mem_exp -> int option

val lhost_mem_fixed : int -> mem_exp -> int option

val edge_label_eqb : edge_label -> edge_label -> bool

type alias_graph = { ag_varmap : (int * int) list;
                     ag_vmap : (int * int list) list;
                     ag_edges : (int * (edge_label * int) list) list }

val assoc_nat : int -> (int * 'a1) list -> 'a1 option

val assoc_edge : edge_label -> (edge_label * int) list -> int option

val ag_vmap_of : alias_graph -> int -> int list

val ag_succs_of : alias_graph -> int -> (edge_label * int) list

val nat_mem : int -> int list -> bool

val nat_subset : int list -> int list -> bool

val build_roots :
  (int * int) list -> (int * int) list -> (int * int) list option

val match_edges :
  (edge_label * int) list -> (edge_label * int) list -> (int * int) list ->
  (int * int) list option

val graph_incl_wl :
  int -> alias_graph -> alias_graph -> (int * int) list -> (int * int) list ->
  (int * int) list option

val total_edges : (int * (edge_label * int) list) list -> int

val graph_incl_phi : alias_graph -> alias_graph -> (int * int) list option

val graph_incl : alias_graph -> alias_graph -> bool

val api_to_uint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_to_sint : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_cdiv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_cmod : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_lor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_lxor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_lnot : Zarith_shim.z -> Zarith_shim.z

val api_lsl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_lsr : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_bit_test : Zarith_shim.z -> Zarith_shim.z -> bool

val api_separated :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_included :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_sep_memval_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_sep_memval_range_upstream :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> bool

val api_memval_init :
  (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val api_memval_init_upstream :
  (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val api_memval_valid_base :
  base_validity -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_memval_valid_base_upstream :
  base_validity -> Zarith_shim.z -> Zarith_shim.z -> bool

val api_valid_rw :
  (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> bool

val api_decode : Zarith_shim.z list -> Zarith_shim.z

val api_encode : int -> Zarith_shim.z -> Zarith_shim.z list

val api_decode_be : Zarith_shim.z list -> Zarith_shim.z

val mem_of_list :
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> memory

val api_memcpy_read :
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_memcpy_read_upstream :
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list ->
  ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) list -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z

val api_vrepeat : Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z list

val api_vnth : Zarith_shim.z list -> Zarith_shim.z -> Zarith_shim.z

val graph_of_list : (int * (int list * int)) list -> rgraph

val api_region_included : (int * (int list * int)) list -> int -> int -> bool

val api_region_included_upstream :
  (int * (int list * int)) list -> int -> int -> bool

val api_region_separated : (int * (int list * int)) list -> int -> int -> bool

val api_region_separated_upstream :
  (int * (int list * int)) list -> int -> int -> bool

val api_exec_target : stmt list -> cell -> cell option

val api_may_alias : int -> stmt list -> cell -> cell -> bool option

val drop_upstream : stmt list -> stmt list

val api_may_alias_upstream : int -> stmt list -> cell -> cell -> bool option

val api_region_may_alias :
  int -> (cell * pexp) list -> stmt list -> cell -> cell -> bool option

val api_region_may_alias_upstream :
  int -> (cell * pexp) list -> stmt list -> cell -> cell -> bool option

val api_contract_may_alias :
  int -> cell -> cell list -> stmt list -> cell -> cell -> bool option

val api_contract_may_alias_upstream :
  int -> cell -> cell list -> stmt list -> cell -> cell -> bool option

val api_check : int -> stmt list -> bool

val env_of_list : (int * ctype) list -> int -> ctype

val api_alias_lval_vertex : (int * ctype) list -> lval -> (int * int) option

val api_alias_lval_vertex_upstream :
  (int * ctype) list -> lval -> (int * int list) option

val map_of_list : (int * int) list -> int -> int

val api_alias_inst_summary :
  int list -> (int * int) list -> (int * int) list -> int -> int

val api_alias_inst_summary_upstream :
  int list -> (int * int) list -> (int * int) list -> int -> int

val api_alias_incl : alias_graph -> alias_graph -> bool

val api_alias_incl_upstream :
  int list -> int -> ((int * int) * int) list -> ((int * int) * int) list ->
  bool

val api_region_node : rinput -> rlayout option

val api_region_node_upstream : rinput -> rlayout option

val api_obj_path : robj -> rstep list -> robj option

val api_obj_path_upstream : robj -> rstep list -> robj option

val api_bind_targets : int -> int list -> int list option

val api_bind_targets_upstream : int -> int list -> int list option

val api_alias_fsucc : (edge_label * int) list -> int -> int option option

val api_alias_fsucc_upstream :
  (edge_label * int) list -> int -> int option option

val api_alias_lhost_mem : int -> mem_exp -> int option

val api_alias_lhost_mem_upstream : int -> mem_exp -> int option
