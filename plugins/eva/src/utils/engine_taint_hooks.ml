(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module Core = Frama_c_verified_engine_cores.Taint_core_rocq

(* Bases whose taint was written by ACSL annotations, per function. *)
module Written =
  Kernel_function.Make_Table
    (Base.SetLattice)
    (struct
      let name = "Eva.Engine_taint_hooks.Written"
      let size = 17
      let dependencies = [ Self.state ]
    end)

let logic_written kf =
  try Written.find kf with Not_found -> Base.SetLattice.empty

let record_logic_written bases =
  let is_empty =
    match bases with
    | Base.SetLattice.Top -> false
    | Base.SetLattice.Set s -> Base.Hptset.is_empty s
  in
  if not is_empty then
    match Current_callstack.get () with
    | None -> ()
    | Some callstack ->
      let add kf =
        Written.replace kf (Base.SetLattice.join (logic_written kf) bases)
      in
      List.iter add (Callstack.to_kf_list callstack)

let z_of_base b = Z.of_int (Base.id b)

let ids bases =
  Base.Hptset.fold (fun b acc -> z_of_base b :: acc) bases []

let filter_bases_by_ids kept_ids bases =
  let kept =
    List.fold_left
      (fun acc z -> Datatype.Int.Set.add (Z.to_int z) acc)
      Datatype.Int.Set.empty kept_ids
  in
  Base.Hptset.filter (fun b -> Datatype.Int.Set.mem (Base.id b) kept) bases

let extend_bases c_bases written =
  filter_bases_by_ids
    (Core.api_memexec_extend_bases (ids c_bases) (ids written))
    (Base.Hptset.union c_bases written)

(* [postdom cur assume]: [cur] is [stmt] and post-dominates the statement of
   sid [assume]. An unknown statement defaults to merging (true), which is
   always sound (over-approximating join) instead of silently skipping a merge. *)
let must_merge stmt assumes =
  let cur_sid = Z.of_int stmt.Cil_types.sid in
  let postdom cur assume =
    Z.equal cur cur_sid
    &&
    match Kernel_function.find_from_sid (Z.to_int assume) with
    | assume_stmt, _ -> Dominators.postdominates stmt assume_stmt
    | exception Not_found -> true
  in
  Core.api_partitions_must_merge postdom cur_sid
    (List.map (List.map Z.of_int) assumes)

type assume_probe =
  | Probe : 'a Structure.Key_Domain.key * ('a -> int list list) -> assume_probe

(* Registry filled at load time by the taint domains (native and plugins),
   read when an analysis instantiates the trace partitioning. *)
let probes : assume_probe list ref = ref []

let register_assume_probe key assumes = probes := Probe (key, assumes) :: !probes

let assume_probes () = !probes
