
val negb : bool -> bool

val fst : ('a1 * 'a2) -> 'a1

val snd : ('a1 * 'a2) -> 'a2

val length : 'a1 list -> int

val app : 'a1 list -> 'a1 list -> 'a1 list



module Pos :
 sig
  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int
 end

module Z :
 sig
 end

val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list

val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list

val forallb : ('a1 -> bool) -> 'a1 list -> bool

val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'v ptree =
| Empty
| Leaf of Zarith_shim.z * 'v
| Branch of Zarith_shim.z * Zarith_shim.z * 'v ptree * 'v ptree

type base_id = Zarith_shim.z

type loop_id = Zarith_shim.z

type base_id0 = base_id

type 'a amap = 'a ptree

type gbounds = { gb_lo : Zarith_shim.z option; gb_hi : Zarith_shim.z option }

type gval = { gv_base : base_id0; gv_itv : itv }

type iter_info =
| PreciseIteration of Zarith_shim.z
| MultipleIterations of gbounds * gbounds amap

type gstate = { gs_mv : gval amap; gs_loops : (loop_id * iter_info) list }

type gstate_ext =
| GSTop
| GSVal of gstate

val mem_Z : Zarith_shim.z -> Zarith_shim.z list -> bool

val no_dup_Z : Zarith_shim.z list -> bool

val dedup_Z : Zarith_shim.z list -> Zarith_shim.z list

type unknown_reason =
| UR_NonAffine
| UR_PointerSentinel
| UR_DataDependent
| UR_UnreducedGuard
| UR_Recursive
| UR_OverflowTainted
| UR_PartialAnalysis

type term_verdict =
| TV_Terminates of Zarith_shim.z
| TV_Unknown of unknown_reason
| TV_NonTerm

val tv_is_terminates : term_verdict -> bool

val tv_bound_opt : term_verdict -> Zarith_shim.z option

val tv_join : term_verdict -> term_verdict -> term_verdict

type wto_elem =
| WtoNode of Zarith_shim.z
| WtoComp of loop_id * wto_elem list

type wto_partition = wto_elem list

val wto_elem_heads : wto_elem -> loop_id list

val wto_heads : wto_partition -> loop_id list

val wto_elem_sids : wto_elem -> Zarith_shim.z list

val wto_all_sids : wto_partition -> Zarith_shim.z list

val extract_iter_upper_bound : iter_info -> Zarith_shim.z option

val find_loop_iter : loop_id -> (loop_id * iter_info) list -> iter_info option

val extract_loop_bound : loop_id -> gstate_ext -> Zarith_shim.z option

val merge_observed_bound :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val classify_loop_verdict :
  bool -> bool -> bool -> bool -> Zarith_shim.z option -> unknown_reason ->
  term_verdict

type fn_id = Zarith_shim.z

type cg_graph = (fn_id * fn_id list) list

val cg_succs : cg_graph -> fn_id -> fn_id list

val cg_raw_nodes : cg_graph -> fn_id list

val cg_nodes : cg_graph -> fn_id list

val rank_lookup :
  (fn_id * Zarith_shim.z) list -> fn_id -> Zarith_shim.z option

val cg_check_edge_rank :
  (fn_id * Zarith_shim.z) list -> fn_id -> fn_id -> bool

val cg_verify_ranks : cg_graph -> (fn_id * Zarith_shim.z) list -> bool

val cg_all_succs_ranked :
  cg_graph -> (fn_id * Zarith_shim.z) list -> fn_id -> bool

val cg_peel_step :
  cg_graph -> fn_id list -> Zarith_shim.z -> (fn_id * Zarith_shim.z) list ->
  (fn_id * Zarith_shim.z) list

val cg_peel_loop :
  cg_graph -> fn_id list -> int -> Zarith_shim.z -> (fn_id * Zarith_shim.z)
  list -> (fn_id * Zarith_shim.z) list

val cg_leaf_peel : cg_graph -> (fn_id * Zarith_shim.z) list

val cg_compute_ranks : cg_graph -> (fn_id * Zarith_shim.z) list option

val cg_is_acyclic : cg_graph -> bool

val cg_recursive_nodes : cg_graph -> fn_id list

val wto_max_steps_Z : Zarith_shim.z list -> Zarith_shim.z

val wto_is_well_formed : wto_partition -> bool

val sum_terminates_opt : term_verdict list -> Zarith_shim.z option

val has_unknown_recursive : term_verdict list -> bool

val has_nonterm : term_verdict list -> bool

val first_unknown_reason : term_verdict list -> unknown_reason

val combine_verdicts_all : term_verdict list -> term_verdict

val eval_function_verdict :
  bool -> term_verdict list -> term_verdict list -> term_verdict

type variant_expr =
| VE_SubBoundCounter of Zarith_shim.z * loop_id

val emit_loop_variant : loop_id -> term_verdict -> variant_expr option

val api_term_extract_iter_bound : iter_info -> Zarith_shim.z option

val api_term_extract_loop_bound :
  loop_id -> gstate_ext -> Zarith_shim.z option

val api_term_merge_bound :
  Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option

val api_term_classify_loop :
  bool -> bool -> bool -> bool -> Zarith_shim.z option -> unknown_reason ->
  term_verdict

val api_term_join_verdict : term_verdict -> term_verdict -> term_verdict

val api_term_verdict_is_terminates : term_verdict -> bool

val api_term_verdict_bound : term_verdict -> Zarith_shim.z option

val api_term_wto_heads : wto_partition -> loop_id list

val api_term_wto_is_well_formed : wto_partition -> bool

val api_term_cg_is_acyclic : cg_graph -> bool

val api_term_cg_recursive_nodes : cg_graph -> fn_id list

val api_term_eval_function :
  bool -> term_verdict list -> term_verdict list -> term_verdict

val api_term_emit_loop_variant :
  loop_id -> term_verdict -> variant_expr option

val api_term_wto_max_steps : Zarith_shim.z list -> Zarith_shim.z
