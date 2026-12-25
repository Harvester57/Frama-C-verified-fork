(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Live-data bridge to [Domain_product_core_rocq] (#104, #105,
    [Domain_mode], [Domain_product]) and [Memexec_core_rocq] (#33). *)

val taint_havoc_should_taint : Base.t list -> bool

val configure_domains :
  main_id:int ->
  (string * int * bool * (int * (bool * bool * bool * bool)) list option * bool) list ->
  (int * (int * (bool * bool * bool * bool)) list option) list

val format_function_mode :
  string ->
  mode_str:string ->
  read:bool -> write:bool -> call_read:bool -> call_write:bool ->
  string

val mode_to_string :
  read:bool -> write:bool -> call_read:bool -> call_write:bool -> string

val mode_of_string_opt : string -> (bool * bool * bool * bool) option

val fmode_parse_suffix :
  [ `Bare | `Minus | `Plus of string ] -> (bool * bool * bool * bool) option

val mode_join :
  bool * bool * bool * bool ->
  bool * bool * bool * bool ->
  bool * bool * bool * bool

val mode_narrow :
  bool * bool * bool * bool ->
  bool * bool * bool * bool ->
  bool * bool * bool * bool

val mode_lookup :
  (int * (bool * bool * bool * bool)) list ->
  int ->
  (bool * bool * bool * bool) option

val eval_pred_status :
  Abstract_interp.truth -> Abstract_interp.truth -> Abstract_interp.truth

val dp_status_inter :
  Abstract_interp.truth -> Abstract_interp.truth ->
  Abstract_interp.truth option

val sign_of_int : Z.t -> bool * bool * bool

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
