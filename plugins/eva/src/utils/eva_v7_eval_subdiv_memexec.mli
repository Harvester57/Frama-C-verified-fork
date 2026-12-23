(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Live-data bridge to [Subdivided_eval_rocq], [Eval_transfer_core_rocq],
    and [Memexec_core_rocq]. *)

val non_finite_float_bound :
  Cil_types.fkind -> Alarms.bound_kind -> Z.t -> float -> float

(* Subdivided_eval_rocq bridges *)

val subdiv_can_subdivide : Cvalue.V.t -> bool

val subdiv_is_enumerable : Cvalue.V.t -> bool

val subdiv_scale_budget : int -> int -> int

val subdiv_split_one : Z.t -> Cvalue.V.t -> (Cvalue.V.t * Cvalue.V.t) option

val subdiv_split_env_list :
  (Z.t * Cvalue.V.t) list -> Cvalue.V.t list list option

val subdiv_enumerate_ival : int -> Ival.t -> Ival.t list

val subdiv_enumerate_cval : int -> Cvalue.V.t -> Cvalue.V.t list

val subdiv_cv_contains_non_zero : Cvalue.V.t -> bool

val subdiv_cond_may_hold : bool -> Cvalue.V.t -> bool

val filter_subdividable_lvals :
  (int * bool * bool * Cvalue.V.t) list -> int list

val filter_influential_lvals :
  (int * bool * bool * Cvalue.V.t) list -> int list

val subdiv_flatten_disjuncts :
  (bool * bool) list ->
  (Cvalue.V.t list * Cvalue.V.t * bool) list ->
  Cvalue.V.t list * bool

(* Eval_transfer_core_rocq helpers *)

val can_reduce_formal :
  formal_id:int -> written_ids:int list -> bool

(* Memexec_core_rocq bridges *)

val revert_recursive_modified_zone :
  Eval.recursion option -> Memory_zone.t -> Memory_zone.t

val memexec_filter_uncertain_bases :
  Base.Hptset.t -> Memory_zone.t -> Base.Hptset.t

val memexec_extend_output_bases :
  Base.Hptset.t -> Base.Hptset.t -> Base.Hptset.t
