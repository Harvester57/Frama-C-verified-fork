(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types

val dkey : Options.category

val needs_rte_guards : unit -> bool
(** return [true] if the RTE analysis must be done. *)

val preprocess : file -> unit
(** compute the RTE table for a given file. *)

val preprocess_predicate : kf:kernel_function -> predicate -> unit
(** compute the RTE table for a given predicate. *)

val iter_on_guards : Analyses_types.pred_or_term -> (predicate -> unit) -> unit
(** retrieve the list of guards for a given predicate or term and, if it exists,
    iterate over all elements applying a given function to them. *)

val fold_guards :
  default:'a -> Analyses_types.pred_or_term -> (predicate -> 'a -> 'a) -> 'a
(** retrieve the list of guards for a given predicate or term, if it exists, and
    apply folding operation to it using a given function. *)

val transfer_guards :
  Analyses_types.pred_or_term -> Analyses_types.pred_or_term -> unit
(** transfer a set of guards from an entry to a new one and remove the source. *)

val remove : Analyses_types.pred_or_term -> unit
(** remove an entry from the table. *)

val clear : unit -> unit
(** clear the table. *)
