(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Audited hooks delegating Eva Cvalue builtins and initialization/scoping
    decisions to Rocq-verified BuiltinsMem_core and InitScoping_core. *)

(** BuiltinsMem_core (#50): verified [Frama_C_is_base_aligned] builtin. *)
val is_base_aligned : Cvalue.V.t -> Cvalue.V.t -> Cvalue.V.t

(** BuiltinsMem_core (#51): verified [read_exact_char] offset/length narrowing. *)
val read_exact_char : offset:Ival.t -> from:Ival.t -> Ival.t * Ival.t

(** BuiltinsMem_core (#52): verified [return_pointer] Base.null join. *)
val return_pointer_join_null :
  zero:bool -> has_null:bool -> Cvalue.V.t -> Cvalue.V.t

(** BuiltinsMem_core (#53): verified [return_top] without Top crash. *)
val return_top : length:bool -> Cvalue.V.t -> Cvalue.V.t

(** BuiltinsMem_core (#54): verified [resolve_bases_to_free] strength check for VLA free. *)
val vla_free_is_strong :
  is_dyn:(Base.t -> bool) -> Cvalue.V.t -> int * bool

(** BuiltinsMem_core (#56): verified [zero_to_max_bytes] and [alloc_size_ok]. *)
val zero_to_max_bytes : Z.t -> Ival.t
val alloc_size_ok : Z.t -> Cvalue.V.t -> Alarmset.status

(** InitScoping_core (#62): detects unions containing non-first volatile members. *)
val type_has_volatile_union : Cil_types.typ -> bool

(** InitScoping_core (#63): checks whether a union may receive a const initializer under -lib-entry. *)
val union_const_init_allowed : Cil_types.typ -> bool

(** InitScoping_core (#64): checks whether a StrInit global with fc_mutable stays mutable under -lib-entry. *)
val lib_entry_strinit_is_mutable : typ:Cil_types.typ -> fc_mutable:bool -> bool

(** InitScoping_core (#65): verified float domain under -lib-entry / main formals. *)
val lib_entry_float : Fval.kind -> string -> Fval.t

(** InitScoping_core (#66): reverts recursive copy bases in a clobbered base set. *)
val revert_clob_bases :
  (Cil_types.varinfo * Cil_types.varinfo) list ->
  Base.SetLattice.t ->
  Base.SetLattice.t

(** InitScoping_core (#67): computes clobbered destination bases for memset. *)
val memset_clobbered : Addresses.Bits.t -> Cvalue.V.t -> Base.SetLattice.t
