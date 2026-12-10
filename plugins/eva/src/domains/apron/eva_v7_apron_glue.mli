(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Live-data bridge from [Apron_domain] to the Rocq-verified
    [Apron_glue_core_rocq] core (#118..#122). *)

val cast_needs_operand_coerce :
  warn_signed:bool -> warn_unsigned:bool ->
  src_bits:int -> src_signed:bool -> bool

val start_call_needs_coerce :
  warn_signed:bool -> warn_unsigned:bool ->
  formal_bits:int -> formal_signed:bool -> bool

val overflow_forbidden :
  warn_signed:bool -> warn_unsigned:bool ->
  bits:int -> signed:bool -> bool

val ival_is_bottom_for_apron : bool -> bool

val reduce_apron_itv_is_bottom :
  (Z.t option * Z.t option * Z.t * Z.t) ->
  (Z.t option * Z.t option * Z.t * Z.t) ->
  bool

val env_filter_new_vars :
  existing:int list -> candidates:int list -> int list

val compare_box_bounds :
  (int * (Z.t option * Z.t option)) list ->
  (int * (Z.t option * Z.t option)) list ->
  int
