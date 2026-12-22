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

val subdiv_int_bounds : Cvalue.V.t -> Z.t option * Z.t option

val subdiv_split_one : Z.t -> Cvalue.V.t -> (Cvalue.V.t * Cvalue.V.t) option

val subdiv_split_env_list :
  (Z.t * Cvalue.V.t) list -> Cvalue.V.t list list option

val subdiv_enumerate_ival : int -> Ival.t -> Ival.t list

val subdiv_enumerate_cval : int -> Cvalue.V.t -> Cvalue.V.t list

val subdiv_cv_contains_zero : Cvalue.V.t -> bool

val subdiv_cv_contains_non_zero : Cvalue.V.t -> bool

val subdiv_cond_may_hold : bool -> Cvalue.V.t -> bool

val subdiv_reduce_by_enumeration :
  int -> (Cvalue.V.t -> bool) -> Cvalue.V.t -> Cvalue.V.t option

val filter_subdividable_lvals :
  (int * bool * bool * Cvalue.V.t) list -> int list

val filter_influential_lvals :
  (int * bool * bool * Cvalue.V.t) list -> int list

val subdiv_flatten_disjuncts :
  (bool * bool) list ->
  (Cvalue.V.t list * Cvalue.V.t * bool) list ->
  Cvalue.V.t list * Cvalue.V.t * bool

val subdiv_eval_mini_exp :
  subdivnb:int ->
  Eva_ast.exp ->
  (int -> (bool * Cvalue.V.t) option) ->
  Cvalue.V.t option

val subdiv_reduce_enum_mini_exp :
  upto:int ->
  positive:bool ->
  Eva_ast.exp ->
  (int -> (bool * Cvalue.V.t) option) ->
  (int * Cvalue.V.t) list option

(* Eval_transfer_core_rocq bridges *)

val can_reduce_formal :
  formal_id:int -> written_ids:int list -> bool

val et_is_reductness_reduced : Eval.reductness -> bool

val et_reduce_condition :
  Eva_ast.exp ->
  bool ->
  (int -> (Z.t * Z.t) option) ->
  [ `Bottom | `Keep | `Reduced of (int * Ival.t) list ]

val et_verify_scalar_assign :
  Eva_ast.lval ->
  Eva_ast.exp ->
  do_copy:bool ->
  (int -> (Z.t * Z.t) option) ->
  [ `Bottom | `Keep | `Value of Ival.t ]

val et_check_struct_copy_overlap :
  overlap_alarm:Alarms.t ->
  dst_id:int ->
  src_id:int ->
  doff:Z.t ->
  soff:Z.t ->
  n_bytes:Z.t ->
  max_cells:int ->
  [ `NoOverlap | `Overlap | `Unknown ]

val et_check_switch :
  Eva_ast.exp ->
  Z.t list ->
  (int -> (Z.t * Z.t) option) ->
  (bool list * bool) option

(* Memexec_core_rocq bridges *)

val revert_recursive_modified_zone :
  Eval.recursion option -> Memory_zone.t -> Memory_zone.t

val memexec_filter_uncertain_bases :
  Base.Hptset.t -> Memory_zone.t -> Base.Hptset.t

val memexec_extend_output_bases :
  Base.Hptset.t -> Base.Hptset.t -> Base.Hptset.t
