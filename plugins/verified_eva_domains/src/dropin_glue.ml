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

(* Copyable, serializable Datatype wrapper for Base.t values stored in
   project-scoped reverse-interning tables (Base.copy is Datatype.undefined). *)
module Base_entry = Datatype.Make (struct
  include Datatype.Serializable_undefined
  type t = Base.t
  let name = "Dropin_glue.Base_entry"
  let reprs = [ Base.null ]
  let equal = Base.equal
  let compare = Base.compare
  let hash = Base.hash
  let copy = Datatype.identity
  let pretty = Base.pretty
end)

(* Project-scoped reverse table from base identifiers to bases, used only for
   printing and for queries (relate) that must give bases back to Eva. Base
   ids are unique within a project; scoping via State_builder prevents cross-
   project leakage and preserves bindings across Project.copy/save/load. *)
module Base_table = State_builder.Int_hashtbl (Base_entry) (struct
  let name = "Dropin_glue.Base_table"
  let dependencies = [ Ast.self ]
  let size = 257
end)

let () = Ast.add_monotonic_state Base_table.self

let zid (b : Base.t) : Z.t =
  let i = Base.id b in
  if not (Base_table.mem i) then Base_table.replace i b;
  Z.of_int i

let base_of_zid (z : Z.t) : Base.t option =
  if Z.fits_int z then Base_table.find_opt (Z.to_int z) else None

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

(* Project-scoped C type interning: two types get the same integer iff
   [Cil_datatype.Typ.equal] holds, which is the test the native
   Simple_memory performs. *)
module Typ_table = State_builder.Hashtbl (Cil_datatype.Typ.Hashtbl) (Datatype.Int) (struct
  let name = "Dropin_glue.Typ_table"
  let dependencies = [ Ast.self ]
  let size = 97
end)

module Typ_counter = State_builder.Zero_ref (struct
  let name = "Dropin_glue.Typ_counter"
  let dependencies = [ Ast.self ]
end)

let () =
  Ast.add_monotonic_state Typ_table.self;
  Ast.add_monotonic_state Typ_counter.self

let typ_id (t : Cil_types.typ) : Z.t =
  match Typ_table.find_opt t with
  | Some i -> Z.of_int i
  | None ->
    let i = Typ_counter.get () + 1 in
    Typ_counter.set i;
    Typ_table.replace t i;
    Z.of_int i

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
