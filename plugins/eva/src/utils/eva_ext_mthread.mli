(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Audited hooks delegating Eva Mthread interference, shared-base, and
    pre-state CFG lockset decisions to Rocq-verified Mthread_core. *)

(** Reset per-analysis replicated thread tracking table. *)
val reset_replicated_threads : unit -> unit

(** Record that a thread id has been spawned more than once (#97). *)
val mark_thread_replicated : int -> unit

(** Mthread_core (#97): verified thread interference eligibility (handles self-replication). *)
val can_thread_interfere : src_tid:int -> dst_tid:int -> bool

(** Mthread_core (#98): verified interference access inclusion over real Memory_zone.t. *)
val interference_accesses_included :
  l_read:Memory_zone.t -> l_write:Memory_zone.t ->
  r_read:Memory_zone.t -> r_write:Memory_zone.t -> bool

(** Mthread_core (#99): verified shared-base detection on real concurrent writer threads. *)
val is_shared_write_write : zone:Memory_zone.t -> writer_tids:int list -> bool

(** Mthread_core (#100): audited base filter retaining globals and escaped address-taken locals. *)
val keep_shared_base : Base.t -> bool

(** Mthread_core (#102): verified pre-state lockset projection via api_cfg_locks_pre. *)
val cfg_context_pre_locks : pre_ids:int list -> post_ids:int list -> int list
