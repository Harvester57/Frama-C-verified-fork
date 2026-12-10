(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Ranges
open Cil_types
module Domain = Cil_datatype.Compinfo.Set

let bytesSizeOf ty =
  (* Verified drop-in (WpRegionWhy3_core, issue #290c): handle incomplete arrays
     and unsized types via api_region_node RIncompleteArray instead of crashing
     with SizeOfError. *)
  let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
  try Cil.bytesSizeOf ty with
  | Cil.SizeOfError (_, { tnode = TFun _ }) -> 1
  | Cil.SizeOfError (_, { tnode = TVoid  }) -> 1
  | Cil.SizeOfError (_, { tnode = TArray (te, None) }) as exn ->
    begin match WR.api_region_node WR.RIncompleteArray with
    | Some WR.RLUnbounded ->
      (try max 1 (Cil.bytesSizeOf te) with Cil.SizeOfError _ -> 1)
    | Some _ -> 1
    | None -> raise exn
    end
  | Cil.SizeOfError _ as exn ->
    begin match WR.api_region_node WR.RIncompleteArray with
    | Some _ -> 1
    | None -> raise exn
    end

let bitsSizeOf ty =
  let module WR = Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq in
  try Cil.bitsSizeOf ty with
  | Cil.SizeOfError (_, { tnode = TFun _ }) -> 8
  | Cil.SizeOfError (_, { tnode = TVoid  }) -> 8
  | Cil.SizeOfError (_, { tnode = TArray (te, None) }) as exn ->
    begin match WR.api_region_node WR.RIncompleteArray with
    | Some WR.RLUnbounded ->
      (try max 8 (Cil.bitsSizeOf te) with Cil.SizeOfError _ -> 8)
    | Some _ -> 8
    | None -> raise exn
    end
  | Cil.SizeOfError _ as exn ->
    begin match WR.api_region_node WR.RIncompleteArray with
    | Some _ -> 8
    | None -> raise exn
    end

type field = fieldinfo range

type domain = Domain.t (* support for associating offsets to field name *)
let iter = Domain.iter
let union = Domain.union
let empty = Domain.empty
let singleton (fd : fieldinfo) = Domain.singleton fd.fcomp

(* minimal offset first, then minimal length, then largest struct *)
let compare (a : field) (b : field) =
  let cmp = a.offset - b.offset in
  if cmp <> 0 then cmp else
    let cmp = a.length - b.length in
    if cmp <> 0 then cmp else
      let sa = Cil.bitsSizeOf (Cil_const.mk_tcomp a.data.fcomp) in
      let sb = Cil.bitsSizeOf (Cil_const.mk_tcomp b.data.fcomp) in
      sb - sa

let find_all (fields: domain) (rg : _ range) =
  List.sort compare @@
  Domain.fold
    (fun c fds ->
       List.fold_left
         (fun fds fd ->
            let ofs,len = Cil.fieldBitsOffset fd in
            if rg.offset <= ofs && ofs + len <= rg.offset + rg.length then
              { offset = ofs ; length = len ; data = fd } :: fds
            else
              fds
         ) fds @@
       Option.value ~default:[] c.cfields
    ) fields []

let find fields rg =
  match find_all fields rg with
  | [] -> None
  | fr::_ -> Some fr

type slice = Bits of int | Field of fieldinfo

let pp_bits fmt n =
  if n <> 0 then Format.fprintf fmt "#%db" n

let pp_slice fmt = function
  | Bits n -> pp_bits fmt n
  | Field fd -> Format.fprintf fmt ".%s" fd.fname

let pad p q s =
  let n = q - p in
  if n > 0 then Bits n :: s else s

let last (rg : _ range) = rg.offset + rg.length

let span fields rg =
  match find_all fields rg with
  | [] -> [Bits rg.length]
  | fr :: frs ->
    pad rg.offset fr.offset @@
    Field fr.data ::
    let p = last fr in
    let q = last rg in
    match List.rev @@ List.filter (fun r -> p <= r.offset) frs with
    | [] -> pad p q []
    | lr :: _ ->
      pad p lr.offset @@ Field lr.data :: pad (last lr) q []

let pp_slices fmt = function
  | [Field f] -> Format.fprintf fmt ".%s" f.fname
  | [Field f;Field g] | [Field f;_ ;Field g] ->
    Format.fprintf fmt "(%s-%s)" f.fname g.fname
  | slices -> List.iter (pp_slice fmt) slices

let pretty fields fmt rg =
  pp_slices fmt @@ span fields rg

let pslice fmt ~fields ~offset ~length =
  pp_slices fmt @@ span fields { offset ; length ; data = () }
