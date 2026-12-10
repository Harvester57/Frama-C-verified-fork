(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Audited hooks delegating Eva Bourdoncle WTO widening schedule decisions
    to Rocq-verified Partitioning_core. *)

(** Partitioning_core: verified widening schedule predicate
    [api_p_should_widen delay period step]. *)
val should_widen : delay:int -> period:int -> step:int -> bool
