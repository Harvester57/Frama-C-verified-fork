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

val validate_domain_function_config :
  main_id:int ->
  (string * int * bool * bool * bool) list ->
  string option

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
  [ `Value of Abstract_interp.truth | `Inconsistent ]

val merge_int_intervals :
  (Z.t option * Z.t option) option ->
  Abstract_interp.truth ->
  (Z.t option * Z.t option) option ->
  Abstract_interp.truth ->
  [ `Bottom
  | `Value of
      Ival.t * [ `Unreduced | `Reduced | `Created ] *
      [ `Unreduced | `Reduced | `Created ] ] *
  Abstract_interp.truth

val sign_of_int : Z.t -> bool * bool * bool

val reduce_cval_sign :
  lo:Z.t option -> hi:Z.t option ->
  neg:bool -> zero:bool -> pos:bool ->
  (Z.t option * Z.t option) * (bool * bool * bool)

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
