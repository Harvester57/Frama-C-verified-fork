(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Live-data bridge to [Eva_glue_core_rocq] (#198, #216..#218, alarmset &
    indeterminate-copy operations) and [Eval_transfer_core_rocq] (#111). *)

val status_join :
  Abstract_interp.truth -> Abstract_interp.truth -> Abstract_interp.truth

val status_inter :
  Abstract_interp.truth -> Abstract_interp.truth ->
  [ `Value of Abstract_interp.truth | `Inconsistent ]

val close_deref_alarms :
  lv_id:int ->
  init_status:Abstract_interp.truth ->
  escap_status:Abstract_interp.truth ->
  bool * Abstract_interp.truth * Abstract_interp.truth

val indeterminate_copy_flags :
  lv_id:int ->
  init_status:Abstract_interp.truth ->
  escap_status:Abstract_interp.truth ->
  bool * bool * Abstract_interp.truth * Abstract_interp.truth

val eq_coop_returns_all : int -> bool

val bitfield_assign_truncates :
  Eva_ast.lval -> (Z.t option * Z.t option) option -> bool

val precision_domains : int -> string list

val slevel_of_precision : int -> int

val precision_option_step :
  user_set:bool -> owned:bool -> reset_default:bool -> bool * bool

val equality_call_help_option : string -> string

val lhs_shift_alarm_message :
  Position.t -> Cil_types.exp -> string

val byte_interval : Z.t -> Z.t -> Z.t * Z.t

val hull_of_ints : Z.t list -> (Z.t * Z.t) option
