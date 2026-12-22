(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(* -------------------------------------------------------------------------- *)
(* --- Proxy to Region Analysis for Region Model                          --- *)
(* -------------------------------------------------------------------------- *)

type region = Region.node

let get_map () =
  match WpContext.get_scope () with
  | Kf kf -> Region.get_map kf
  | Global -> Wp_parameters.not_yet_implemented "[region] logic context"

let id = Region.id
let of_id k =
  try Some (Region.of_id (get_map ()) k) with Invalid_argument _ -> None
let pretty = Region.pretty
let compare = Region.compare

module R =
struct
  type t = region
  let compare = compare
  let pretty = pretty
end

(* Keeping track of the decision to apply which memory model to each region *)
module Kind = WpContext.Generator(R)
    (struct
      open MemRegion
      let name = "Wp.RegionAnalysis.Kind"
      type key = region
      type data = kind
      let kind r p = if Region.singleton r then Single p else Many p
      let compile r =
        match Region.typed r with
        | Some ty ->
          begin
            match Ctypes.object_of ty with
            | C_int i -> kind r (Int i)
            | C_float f -> kind r (Float f)
            | C_pointer _ -> kind r Ptr
            | _ -> Garbled
          end
        | None -> Garbled
    end)

module Name = WpContext.Generator(R)
    (struct
      let name = "Wp.RegionAnalysis.Name"
      type key = region
      type data = string option
      let compile r =
        match Region.labels r with
        | label::_ -> Some label
        | [] ->
          match Region.cvars r with
          | v::_ -> Some v.vorig_name
          | _ -> None
    end)

let kind = Kind.get
let name = Name.get
let points_to region = Region.points_to region
(* Verified drop-in (WpRegionWhy3_core): compute region graph inclusion and
   separation via Wp_region_why3_core_rocq.{api_region_included,
   api_region_separated}. *)
let region_graph_of_map () =
  let map = get_map () in
  let parents_tbl : (int, int list) Hashtbl.t = Hashtbl.create 32 in
  Region.iter (fun n ->
    Hashtbl.replace parents_tbl (Region.id n) (List.map Region.id (Region.parents n))
  ) map ;
  let depth_tbl : (int, int) Hashtbl.t = Hashtbl.create 32 in
  let rec depth_of visited id =
    match Hashtbl.find_opt depth_tbl id with
    | Some d -> d
    | None ->
      if List.mem id visited then 0
      else
        let ps = match Hashtbl.find_opt parents_tbl id with Some l -> l | None -> [] in
        let d =
          match ps with
          | [] -> 0
          | _ -> 1 + List.fold_left (fun acc p -> max acc (depth_of (id :: visited) p)) 0 ps
        in
        Hashtbl.replace depth_tbl id d ;
        d
  in
  Hashtbl.fold (fun id ps acc -> (id, (ps, depth_of [] id)) :: acc) parents_tbl []

let check_region_included r1 r2 =
  let g = region_graph_of_map () in
  Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq.api_region_included
    g (Region.id r1) (Region.id r2)

let check_region_separated r1 r2 =
  let g = region_graph_of_map () in
  Frama_c_verified_non_eva_cores.Wp_region_why3_core_rocq.api_region_separated
    g (Region.id r1) (Region.id r2)

let separated r1 r2 = check_region_separated r1 r2
let included r1 r2 = check_region_included r1 r2

let cvar var =
  try Some (Region.cvar (get_map ()) var)
  with Not_found -> None

let field r fd =
  try Some (Region.field r fd)
  with Not_found -> None

let shift r obj =
  try Some (Region.index r (Ctypes.object_to obj))
  with Not_found -> None

let literal ~eid _ = ignore eid ; None

let footprint r = Region.footprint r

let is_entry_ptr r =
  let cvars = Region.cvars r in
  cvars = [] || List.for_all (fun (v : Cil_types.varinfo) -> v.vglob || v.vformal) cvars
