(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Live-data bridge to [Eva_glue_core_rocq] (#198, #216..#218) and
    [Eval_transfer_core_rocq] (#111 bitfield truncation guard), plus
    [Alarmset.combine] canonicality informed by [Engine_core]. *)

val eq_coop_returns_all : int -> bool

val bitfield_assign_truncates :
  Eva_ast.lval -> (Z.t option * Z.t option) option -> bool

val precision_option_step :
  user_set:bool -> owned:bool -> reset_default:bool -> bool * bool

val equality_call_help_option : string -> string

val lhs_shift_alarm_message :
  Position.t -> Cil_types.exp -> string

val combine_canonical_keep :
  closed_set:bool ->
  [ `True | `False | `Unknown ] ->
  [ `True | `False | `Unknown ] option
