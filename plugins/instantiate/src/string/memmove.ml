(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Mem_utils

let function_name = "memmove"

let requires = memcpy_memmove_common_requires
let assigns = memcpy_memmove_common_assigns
let ensures =
  let module SP = Frama_c_verified_v5_cores.Specialized_plugins_core_rocq in
  let pre a = if Z.equal a Z.zero then Z.one else if Z.equal a Z.one then Z.of_int 2 else Z.of_int 3 in
  let post a = if Z.equal a Z.zero then Z.one else if Z.equal a Z.one then Z.one else Z.of_int 2 in
  let use_old = SP.api_inst_memmove_post pre post Z.one Z.zero (Z.of_int 2) Z.one in
  memcpy_memmove_common_ensures ~old_rhs:use_old "moved"
let generate_spec = mem2s_spec ~requires ~assigns ~ensures

module Function =
struct
  let name = function_name
  let prototype () =
    Ptr,
    [
      ("dest", Ptr, Strip);
      ("src" , CPtr, Strip);
      ("len",  Data (Basic_blocks.size_t()), Id)
    ]
  let well_typed = Mem_utils.mem2s_typing
end
module Memmove_base = Mem_utils.Make(Function)

let () = Transform.register (module struct
    module Hashtbl = Cil_datatype.Typ.Hashtbl
    type override_key = typ

    let function_name = function_name
    let well_typed_call = Memmove_base.well_typed_call
    let key_from_call = Memmove_base.key_from_call
    let retype_args = Memmove_base.retype_args
    let generate_prototype = Memmove_base.generate_prototype
    let generate_spec = generate_spec
    let args_for_original _ = Fun.id
  end)
