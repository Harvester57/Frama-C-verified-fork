
val negb : bool -> bool

val snd : ('a1 * 'a2) -> 'a2



module Nat :
 sig
  val divmod : int -> int -> int -> int -> int * int

  val modulo : int -> int -> int
 end

module Pos :
 sig
  val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int

  val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1

  val to_nat : Zarith_shim.z -> int
 end

module Z :
 sig
  val pos_div_eucl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z
 end

type loop_marker = { lm_loop : Zarith_shim.z; lm_current : Zarith_shim.z;
                     lm_limit : Zarith_shim.z }

val take_n : int -> 'a1 list -> 'a1 list

val cmp_lex : int -> int -> int

val loop_marker_compare : loop_marker -> loop_marker -> int

type widen_config = { wc_delay : int; wc_period : int;
                      wc_hints : Zarith_shim.z list; wc_wfuel : int;
                      wc_nfuel : int }

type cmp_dir =
| CmpLt
| CmpLe
| CmpGt
| CmpGe
| CmpNe

type counter_kind =
| CKTemp of Zarith_shim.z
| CKVar of Zarith_shim.z

type loop_bound_spec = { lbs_counter : counter_kind; lbs_init : Zarith_shim.z;
                         lbs_bound : Zarith_shim.z; lbs_step : Zarith_shim.z;
                         lbs_cmp : cmp_dir; lbs_bits : Zarith_shim.z;
                         lbs_signed : bool; lbs_is_volatile : bool;
                         lbs_may_alias : bool; lbs_inner_modified : bool }

type unroll_decision =
| UDNoUnroll
| UDUnroll of int

val effective_period : widen_config -> int

val should_widen : widen_config -> int -> bool

val int_min_val : Zarith_shim.z -> bool -> Zarith_shim.z

val int_max_val : Zarith_shim.z -> bool -> Zarith_shim.z

val in_int_range : Zarith_shim.z -> bool -> Zarith_shim.z -> bool

val counter_at : Zarith_shim.z -> Zarith_shim.z -> int -> Zarith_shim.z

val no_wraparound_b :
  Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z -> int -> bool

val safe_unroll_precond_b : loop_bound_spec -> bool

val compute_trip_count : loop_bound_spec -> int option

val auto_loop_unroll : loop_bound_spec -> int -> unroll_decision

val api_p_auto_loop_unroll :
  loop_bound_spec -> Zarith_shim.z -> unroll_decision

val api_p_compute_trip_count : loop_bound_spec -> Zarith_shim.z option

val api_p_no_wraparound :
  Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
  bool

val api_p_should_widen :
  Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool
