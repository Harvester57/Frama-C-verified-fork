(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Live-data bridge to [Eval_transfer_core_rocq] (#113) and
    [Memexec_core_rocq] (Mem_exec cache-key and output-base guards), plus
    helpers informed by verified models (#112, #42, #32). *)

val non_finite_float_bound :
  Cil_types.fkind -> Alarms.bound_kind -> Z.t -> float -> float

val can_reduce_formal :
  formal_id:int -> written_ids:int list -> bool

val filter_subdividable_lvals :
  (int * bool * bool * (Z.t * Z.t) option) list -> int list

val revert_recursive_modified_zone :
  Eval.recursion option -> Memory_zone.t -> Memory_zone.t

val memexec_filter_uncertain_bases :
  Base.Hptset.t -> Memory_zone.t -> Base.Hptset.t

val memexec_extend_output_bases :
  Base.Hptset.t -> Base.Hptset.t -> Base.Hptset.t
