(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Live-data bridge to [Domain_product_core_rocq] (#104, #105,
    [fmode_print_fixed]) and [Memexec_core_rocq] (#33 recursive taint). *)

val taint_havoc_should_taint : Base.t list -> bool

val validate_domain_function_config :
  main_id:int ->
  (string * int * bool * bool * bool) list ->
  string option

val format_function_mode :
  string ->
  mode_str:string ->
  read:bool -> write:bool -> call_read:bool -> call_write:bool ->
  string

val rec_start_taint_zone :
  depth:int ->
  subst:(Cil_types.varinfo * Cil_types.varinfo) list ->
  withdrawal:Cil_types.varinfo list ->
  base_withdrawal:Base.Hptset.t ->
  Memory_zone.t -> Memory_zone.t

val rec_finalize_taint_zone :
  depth:int ->
  subst:(Cil_types.varinfo * Cil_types.varinfo) list ->
  withdrawal:Cil_types.varinfo list ->
  base_withdrawal:Base.Hptset.t ->
  pre:Memory_zone.t -> post:Memory_zone.t -> Memory_zone.t
