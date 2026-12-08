(* Shared, unverified glue between Frama-C's Eva and the extracted verified
   cores. Everything in this file is part of the trusted adapter boundary and
   is audited in ../../TCB_AUDIT.md (section "Shared glue").

   It only converts identifiers: Frama-C bases become their [Base.id] as a
   mathematical integer, C types are interned to integers, and precise
   locations are flattened to (base id, offset list) maps. It holds no
   abstract value and performs no lattice operation. *)

open Frama_c_kernel

(* ------------------------------------------------------------------------ *)
(* Bases                                                                    *)
(* ------------------------------------------------------------------------ *)

(* Reverse table from base identifiers to bases, used only for printing and
   for the few queries (relate) that must give bases back to Eva. Base ids are
   unique within a project, so the table never maps one id to two bases. *)
let base_table : (int, Base.t) Hashtbl.t = Hashtbl.create 257

let zid (b : Base.t) : Z.t =
  let i = Base.id b in
  if not (Hashtbl.mem base_table i) then Hashtbl.replace base_table i b;
  Z.of_int i

let base_of_zid (z : Z.t) : Base.t option =
  Hashtbl.find_opt base_table (Z.to_int z)

let zid_of_varinfo (vi : Cil_types.varinfo) : Z.t = zid (Base.of_varinfo vi)

let zids_of_varinfos (l : Cil_types.varinfo list) : Z.t list =
  List.map zid_of_varinfo l

let zids_of_hptset (s : Base.Hptset.t) : Z.t list =
  Base.Hptset.fold (fun b acc -> zid b :: acc) s []

let pretty_zid fmt (z : Z.t) =
  match base_of_zid z with
  | Some b -> Base.pretty fmt b
  | None -> Format.fprintf fmt "#%s" (Z.to_string z)

(* ------------------------------------------------------------------------ *)
(* Types                                                                    *)
(* ------------------------------------------------------------------------ *)

(* C types are interned: two types get the same integer iff
   [Cil_datatype.Typ.equal] holds, which is the test the native
   Simple_memory performs. *)
let typ_table : int Cil_datatype.Typ.Hashtbl.t = Cil_datatype.Typ.Hashtbl.create 97
let typ_counter = ref 0

let typ_id (t : Cil_types.typ) : Z.t =
  match Cil_datatype.Typ.Hashtbl.find_opt typ_table t with
  | Some i -> Z.of_int i
  | None ->
    incr typ_counter;
    Cil_datatype.Typ.Hashtbl.replace typ_table t !typ_counter;
    Z.of_int !typ_counter

(* ------------------------------------------------------------------------ *)
(* Locations                                                                *)
(* ------------------------------------------------------------------------ *)

type addr_view =
  | View_top_all
  | View_top_bases of Z.t list
  | View_map of (Z.t * Z.t list option) list
(* offsets: [Some l] when the offsets form a small finite set [l],
   [None] when they do not (intervals, congruences, top). *)

let offsets_of_ival (i : Ival.t) : Z.t list option = Ival.project_small_set i

let view_of_bits (a : Addresses.Bits.t) : addr_view =
  match a with
  | Addresses.Bits.Top (Base.SetLattice.Top, _) -> View_top_all
  | Addresses.Bits.Top (Base.SetLattice.Set s, _) ->
    View_top_bases (zids_of_hptset s)
  | Addresses.Bits.Map _ ->
    View_map
      (Addresses.Bits.fold_topset_ok
         (fun b o acc -> (zid b, offsets_of_ival o) :: acc) a [])

let size_of_int_base (s : Z_or_top.t) : Z.t option =
  match s with
  | `Value z -> Some z
  | `Top -> None

(* Bases of a location, as Frama-C bases (used to build per-call
   environments describing variables). *)
let bases_of_bits (a : Addresses.Bits.t) : Base.t list =
  match a with
  | Addresses.Bits.Top _ -> []
  | Addresses.Bits.Map _ ->
    Addresses.Bits.fold_topset_ok (fun b _ acc -> b :: acc) a []
