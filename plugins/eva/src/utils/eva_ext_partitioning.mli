(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Audited hooks delegating Eva partitioning decisions (WTO widening schedule,
    affine automatic loop unrolling, loop marker ordering, and branch-history
    truncation) to Rocq-verified Partitioning_core. *)

type cmp_dir = [ `Lt | `Le | `Gt | `Ge | `Ne ]

type loop_bound_spec =
  Frama_c_verified_eva_ext_cores.Partitioning_core_rocq.loop_bound_spec

val mk_loop_bound_spec :
  counter_id:int ->
  is_temp:bool ->
  init:Z.t ->
  bound:Z.t ->
  step:Z.t ->
  cmp:cmp_dir ->
  bits:int ->
  signed:bool ->
  is_volatile:bool ->
  may_alias:bool ->
  inner_modified:bool ->
  loop_bound_spec

(** Partitioning_core: verified widening schedule predicate
    [api_p_should_widen delay period step]. *)
val should_widen : delay:int -> period:int -> step:int -> bool

(** Partitioning_core: verified affine automatic loop unroll decision
    [api_p_auto_loop_unroll spec limit]. *)
val auto_loop_unroll : spec:loop_bound_spec -> limit:int -> int option

(** Partitioning_core: verified exact affine trip-count inference
    [api_p_compute_trip_count spec]. *)
val compute_trip_count : spec:loop_bound_spec -> Z.t option

(** Partitioning_core: verified wraparound-free iteration check
    [api_p_no_wraparound bits signed init step steps]. *)
val no_wraparound :
  bits:int -> signed:bool -> init:Z.t -> step:Z.t -> steps:Z.t -> bool

(** Partitioning_core: verified lexicographic loop-unrolling marker order
    [loop_marker_compare m1 m2]. *)
val compare_loop_unrolling :
  loop1:int -> cur1:int -> lim1:int ->
  loop2:int -> cur2:int -> lim2:int -> int

(** Partitioning_core: verified prefix truncation [take_n n xs]. *)
val take_n : int -> 'a list -> 'a list
