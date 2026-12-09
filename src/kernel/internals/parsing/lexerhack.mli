(***************************************************************************)
(*                                                                         *)
(*  SPDX-License-Identifier BSD-3-Clause                                   *)
(*  Copyright (C) 2001-2003                                                *)
(*  George C. Necula    <necula@cs.berkeley.edu>                           *)
(*  Scott McPeak        <smcpeak@cs.berkeley.edu>                          *)
(*  Wes Weimer          <weimer@cs.berkeley.edu>                           *)
(*  Ben Liblit          <liblit@cs.berkeley.edu>                           *)
(*  All rights reserved.                                                   *)
(*  File modified by                                                       *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)   *)
(*  INRIA (Institut National de Recherche en Informatique et Automatique)  *)
(*                                                                         *)
(***************************************************************************)

val add_identifier: (string -> unit) ref
val add_type: (string -> unit) ref
val push_context: (unit -> unit) ref
val pop_context: (unit -> unit) ref

val is_typedef: (unit -> bool) ref
val reset_typedef: (unit -> unit) ref
val set_typedef: (unit -> unit) ref
val parse_param_paren:
  (string -> Frama_c_verified_v4_cores.Parser_core_rocq.c_param_decl) ref
