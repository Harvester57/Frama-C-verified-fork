(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Audited hooks delegating Eva Traces_domain graph reachability, bounded
    unify-loop widening, and post-analysis emission decisions to Rocq-verified
    Traces_core. *)

(** Traces_core (#81): cycle-safe epsilon path without forward-only Node.compare filter. *)
val epsilon_path :
  current:int -> stop:int ->
  eps_edges:(int * int) list -> bool

(** Traces_core (#76): bounded loop widening check for -eva-traces-unify-loop. *)
val unify_loop_exceeds_bound : depth:int -> bool

(** Traces_core (#80): verified post_analysis emission decision for Bottom/Top/open-loop states. *)
val post_analysis_should_emit :
  want:bool -> is_bottom:bool -> is_top:bool -> has_open_loop:bool -> bool
