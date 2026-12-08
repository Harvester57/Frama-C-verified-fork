(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Engine hooks of the taint analysis, whose decisions are delegated to the
    Rocq-verified [Taint_core] (Frama-C-Verification, taint-verified/). *)

(** {2 Mem_exec and logic-written bases} *)

(** [record_logic_written bases] records that an ACSL taint annotation wrote
    the taint of [bases] during the analysis of every function of the current
    Eva callstack (no-op outside the analysis of a function). *)
val record_logic_written : Base.SetLattice.t -> unit

(** Bases whose taint was written by ACSL annotations during an analysis of
    the function, including its callees; [Top] when unknown. *)
val logic_written : Kernel_function.t -> Base.SetLattice.t

(** [extend_bases c_bases logic_written] is the union of the Mem_exec bases
    computed from C Inout and of the logic-written bases, as decided by
    [Taint_core.api_memexec_extend_bases]. *)
val extend_bases : Base.Hptset.t -> Base.Hptset.t -> Base.Hptset.t

(** {2 Trace partitioning} *)

(** [must_merge stmt assumes] holds when [stmt] post-dominates one of the
    tainted assume statements (given by sid) of one of the sets [assumes],
    i.e. when the transfer of [stmt] closes a tainted control scope of a
    partition: [Taint_core.api_partitions_must_merge]. *)
val must_merge : Cil_types.stmt -> int list list -> bool

(** A taint domain's accessor to the sids of its active tainted assume
    statements, one list per taint namespace. *)
type assume_probe =
  | Probe : 'a Structure.Key_Domain.key * ('a -> int list list) -> assume_probe

(** Registers the probe of a taint domain (native [taint] at load time, and
    any domain plugin such as [verified-taint]). The trace partitioning
    queries every registered domain that is part of the analysis. *)
val register_assume_probe :
  'a Structure.Key_Domain.key -> ('a -> int list list) -> unit

val assume_probes : unit -> assume_probe list
