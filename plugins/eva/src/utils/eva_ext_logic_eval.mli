(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Audited hooks delegating Eva ACSL logic evaluation and contract checking
    decisions to Rocq-verified LogicEval_core and LogicEvalExt_core. *)

(** LogicEval_core (#82): evaluate mathematical integer bitwise NOT via core. *)
val eval_bnot_integer : Cvalue.V.t -> Cvalue.V.t

(** LogicEval_core (#84): verified reduction for [! \valid_aligned] / [! \aligned]. *)
val reduce_aligned_value : positive:bool -> int -> Cvalue.V.t -> Cvalue.V.t

(** LogicEval_core (#85): verified [\subset] evaluation over real integer intervals. *)
val eval_subset :
  l_over:Cvalue.V.t -> l_under:Cvalue.V.t -> l_empty:bool ->
  r_over:Cvalue.V.t -> r_under:Cvalue.V.t -> r_empty:bool ->
  Alarmset.status

(** LogicEval_core (#86): verified [! \initialized] reduction over aggregate slices. *)
val reduce_not_initialized_slices : Cvalue.V_Or_Uninitialized.t list -> bool

(** LogicEval_core (#89): verified float-to-int cast range check in logic terms. *)
val check_float_to_int_range :
  signed:bool -> bits:int -> Cvalue.V.t -> on_alarm:(unit -> unit) -> unit

(** LogicEval_core (#91): verified [\valid] check on const-typed pointers over real bases. *)
val eval_valid_const :
  is_write:bool -> is_const:bool -> size:Z_or_top.t -> over:Cvalue.V.t ->
  empty:bool -> base_status:Alarmset.status -> Alarmset.status

(** LogicEval_core (#92): verified [\valid] at a non-Here label over real bases. *)
val eval_valid_at_label :
  base_alive_at_label:(Base.t -> bool) ->
  kind:Locations.access ->
  size:Z_or_top.t ->
  over:Cvalue.V.t ->
  under:Cvalue.V.t ->
  Alarmset.status

(** LogicEval_core (#93) + LogicEvalExt_core (#125): behavior clause status under Unknown assumes. *)
val behavior_clause_status :
  assumes:Alarmset.status -> clause:Alarmset.status -> Alarmset.status

(** LogicEvalExt_core (#123): verified [\from] dependency check over real base sets. *)
val check_from_verified :
  found_direct:Memory_zone.t ->
  found_indirect:Memory_zone.t ->
  stated_direct:Memory_zone.t ->
  stated_indirect:Memory_zone.t ->
  Alarmset.status * bool * bool

(** LogicEvalExt_core (#126): status of [for b:] annotation under Unknown behavior. *)
val for_behavior_status :
  in_behavior:[ `True | `Unknown ] -> Alarmset.status -> Alarmset.status

(** LogicEvalExt_core (#127): verified [\freeable] over weak/freed heap bases. *)
val eval_freeable :
  state:Cvalue.Model.t ->
  base_status:(Base.t -> Alarmset.status) ->
  Cvalue.V.t ->
  Alarmset.status

(** LogicEvalExt_core (#128): verified [\min]/[\max] range non-emptiness guard. *)
val extremum_range_nonempty : Z.t option -> Z.t option -> bool

(** LogicEvalExt_core (#129): verified under-approximation binding check for offsetmaps. *)
val offsm_under_binding_ok :
  b_start:Z.t -> b_stop:Z.t -> b_vsize:Z.t -> b_voffset:Z.t ->
  min:Z.t -> max:Z.t -> modu:Z.t -> size:Z.t -> bool
