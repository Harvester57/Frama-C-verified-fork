(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Logic_const
open Basic_blocks

let function_name = "memcmp"

let requires loc _ s1 s2 len =
  List.map new_predicate [
    { (pcorrect_len_bytes ~loc s1.term_type len)
      with pred_name = ["aligned_end"] } ;
    Logic_const.pand ~loc ~names:["valid_read_s1"] (
      pobject_pointer ~loc here_label s1,
      pvalid_read_len_bytes ~loc here_label s1 len);
    Logic_const.pand ~loc ~names:["valid_read_s2"] (
      pobject_pointer ~loc here_label s2,
      pvalid_read_len_bytes ~loc here_label s2 len);
  ]

let presult_memcmp ?loc p1 p2 len =
  let eq = punfold_all_elems_eq ?loc p1 p2 len in
  let res = prel ?loc (Req, (tresult ?loc Cil_const.intType), (tinteger ?loc 0)) in
  piff ?loc (res, eq)

let assigns loc _ s1 s2 len =
  let indirect_range loc s len =
    new_identified_term
      { (tunref_range_bytes_len ~loc s len) with term_name = ["indirect"] }
  in
  let s1_range = indirect_range loc s1 len in
  let s2_range = indirect_range loc s2 len in
  let result = new_identified_term (tresult Cil_const.intType) in
  let res = result, From [s1_range ; s2_range] in
  Writes [ res ]

let presult_memcmp_len_bytes ?loc p1 p2 bytes_len =
  plet_len_div_size ?loc p1.term_type bytes_len (presult_memcmp ?loc p1 p2)

let ensures loc _ s1 s2 len =
  List.map (fun p -> Normal, new_predicate p) [
    { (presult_memcmp_len_bytes ~loc s1 s2 len) with pred_name = [ "equals" ] }
  ]

let generate_spec = Mem_utils.mem2s_spec ~requires ~assigns ~ensures

module Function =
struct
  open Mem_utils
  let name = function_name
  let prototype () =
    Data Cil_const.intType,
    [
      ("s1" , CPtr,Strip) ;
      ("s2" , CPtr,Strip) ;
      ("len", Data (size_t ()) ,Id)
    ]
  let rec ctype_allows_memcmp_iff t =
    let module SP = Frama_c_verified_v5_cores.Specialized_plugins_core_rocq in
    SP.api_inst_memcmp_iff (to_sp_ctype t)

  and to_sp_ctype t =
    let module SP = Frama_c_verified_v5_cores.Specialized_plugins_core_rocq in
    match (Ast_types.C.unroll t).tnode with
    | TFloat _ -> SP.CTFloat
    | TInt (IChar | ISChar | IUChar) -> SP.CTChar
    | TInt IBool -> SP.CTBool
    | TInt _ | TEnum _ | TPtr _ -> SP.CTInt
    | TArray (et, _) ->
      if not (ctype_allows_memcmp_iff et) then SP.CTFloat
      else SP.CTInt
    | TComp ci ->
      let sz = try Cil.bytesSizeOf t with Cil.SizeOfError _ -> 0 in
      if not ci.cstruct then SP.CTUnion (Z.of_int sz)
      else
        let fields = Option.value ~default:[] ci.cfields in
        let has_float = List.exists (fun fi -> not (ctype_allows_memcmp_iff fi.ftype)) fields in
        let sum_fields = List.fold_left (fun acc fi -> acc + (try Cil.bytesSizeOf fi.ftype with Cil.SizeOfError _ -> 0)) 0 fields in
        let has_pad = has_float || sum_fields <> sz in
        SP.CTStruct (Z.of_int sz, has_pad, Cil.has_flexible_array_member t)
    | TFun _ -> SP.CTFun
    | TVoid -> SP.CTVoid
    | _ -> SP.CTVoid

  let well_typed ret args =
    Mem_utils.mem2s_typing ret args &&
    match args with
    | s1 :: _ -> ctype_allows_memcmp_iff s1
    | [] -> false
end
module Memcmp_base = Mem_utils.Make(Function)

let () = Transform.register (module struct
    module Hashtbl = Cil_datatype.Typ.Hashtbl
    type override_key = typ

    let function_name = function_name
    let well_typed_call = Memcmp_base.well_typed_call
    let key_from_call = Memcmp_base.key_from_call
    let retype_args = Memcmp_base.retype_args
    let generate_prototype = Memcmp_base.generate_prototype
    let generate_spec = generate_spec
    let args_for_original _ = Fun.id
  end)
