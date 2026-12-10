(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module PC = Frama_c_verified_eva_ext_cores.Partitioning_core_rocq

let should_widen ~delay ~period ~step =
  PC.api_p_should_widen (Z.of_int delay) (Z.of_int period) (Z.of_int step)
