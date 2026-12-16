(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module PC = Frama_c_verified_eva_ext_cores.Partitioning_core_rocq

type cmp_dir = [ `Lt | `Le | `Gt | `Ge | `Ne ]

type loop_bound_spec = PC.loop_bound_spec

let pc_cmp_of = function
  | `Lt -> PC.CmpLt
  | `Le -> PC.CmpLe
  | `Gt -> PC.CmpGt
  | `Ge -> PC.CmpGe
  | `Ne -> PC.CmpNe

let mk_loop_bound_spec
    ~counter_id ~is_temp ~init ~bound ~step ~cmp ~bits ~signed
    ~is_volatile ~may_alias ~inner_modified =
  let lbs_counter =
    if is_temp then PC.CKTemp (Z.of_int counter_id)
    else PC.CKVar (Z.of_int counter_id)
  in
  { PC.lbs_counter;
    lbs_init = init;
    lbs_bound = bound;
    lbs_step = step;
    lbs_cmp = pc_cmp_of cmp;
    lbs_bits = Z.of_int bits;
    lbs_signed = signed;
    lbs_is_volatile = is_volatile;
    lbs_may_alias = may_alias;
    lbs_inner_modified = inner_modified }

let should_widen ~delay ~period ~step =
  PC.api_p_should_widen (Z.of_int delay) (Z.of_int period) (Z.of_int step)

let of_unroll_decision = function
  | PC.UDNoUnroll -> None
  | PC.UDUnroll k -> Some k

let auto_loop_unroll ~spec ~limit =
  of_unroll_decision (PC.api_p_auto_loop_unroll spec (Z.of_int limit))

let compute_trip_count ~spec =
  PC.api_p_compute_trip_count spec

let no_wraparound ~bits ~signed ~init ~step ~steps =
  PC.api_p_no_wraparound (Z.of_int bits) signed init step steps

let compare_loop_unrolling ~loop1 ~cur1 ~lim1 ~loop2 ~cur2 ~lim2 =
  let m1 =
    { PC.lm_loop = Z.of_int loop1;
      lm_current = Z.of_int cur1;
      lm_limit = Z.of_int lim1 }
  in
  let m2 =
    { PC.lm_loop = Z.of_int loop2;
      lm_current = Z.of_int cur2;
      lm_limit = Z.of_int lim2 }
  in
  PC.loop_marker_compare m1 m2

let take_n n xs =
  PC.take_n (max 0 n) xs
