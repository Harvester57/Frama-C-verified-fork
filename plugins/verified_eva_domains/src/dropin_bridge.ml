(* Shared, audited marshaling bridge between Frama-C Eva's abstract values
   (Ival, Fval, Cvalue.V, Memory_zone / Locations.Zone) and the extracted
   verified Rocq cores.

   This module is compiled into dropin_common.cmxs and shared by all verified
   Eva domain adapters. It enforces three boundary invariants:
     1. [is_pure_float_ival] separates true floating-point Ivals from
        [Ival.zero] (for which Frama-C's [Ival.is_float] returns [true]).
     2. [ival_to_bounds] normalizes Frama-C's singleton [modu = 0] to
        [rem = 0, modu = 1] to satisfy [IvalSpec.wf] ([modu > 0]).
     3. [ival_to_bounds], [fval_to_bits], [zone_to_core], and
        [cval_to_core_checked] enforce a defensive round-trip containment
        guard: if [is_included orig (of_core res)] ever fails or raises, they
        soundly over-approximate to Top. *)

open Frama_c_kernel
open Eva

(* ------------------------------------------------------------------------ *)
(* Shared project-scoped bijective base interning (Base.null -> 0, else >=1)*)
(* ------------------------------------------------------------------------ *)

let null_bid : Z.t = Z.zero

module Bij_tbl = State_builder.Hashtbl (Base.Hashtbl) (Datatype.Int) (struct
  let name = "Dropin_bridge.Bij_tbl"
  let dependencies = [ Ast.self ]
  let size = 257
end)

module Bij_rev = State_builder.Int_hashtbl (Dropin_glue.Base_entry) (struct
  let name = "Dropin_bridge.Bij_rev"
  let dependencies = [ Ast.self ]
  let size = 257
end)

module Bij_counter = State_builder.Zero_ref (struct
  let name = "Dropin_bridge.Bij_counter"
  let dependencies = [ Ast.self ]
end)

let () =
  Ast.add_monotonic_state Bij_tbl.self;
  Ast.add_monotonic_state Bij_rev.self;
  Ast.add_monotonic_state Bij_counter.self

let bijective_bid (b : Base.t) : Z.t =
  if Base.is_null b then null_bid
  else
    match Bij_tbl.find_opt b with
    | Some i -> Z.of_int i
    | None ->
      let i = Bij_counter.get () + 1 in
      Bij_counter.set i;
      Bij_tbl.replace b i;
      Bij_rev.replace i b;
      Z.of_int i

let base_of_bijective_bid (z : Z.t) : Base.t option =
  if Z.equal z null_bid then Some Base.null
  else if Z.fits_int z then Bij_rev.find_opt (Z.to_int z)
  else None

let pretty_bijective_bid fmt (z : Z.t) =
  match base_of_bijective_bid z with
  | Some b -> Base.pretty fmt b
  | None -> Format.fprintf fmt "#%s" (Z.to_string z)

let bijective_bid_vi (vi : Cil_types.varinfo) : Z.t =
  bijective_bid (Base.of_varinfo vi)

let bijective_bids_of_vis (l : Cil_types.varinfo list) : Z.t list =
  List.map bijective_bid_vi l

let bijective_bids_of_hptset (s : Base.Hptset.t) : Z.t list =
  Base.Hptset.fold (fun b acc -> bijective_bid b :: acc) s []

let varinfo_of_bijective_bid (z : Z.t) : Cil_types.varinfo option =
  match base_of_bijective_bid z with
  | Some (Base.Var (vi, _)) -> Some vi
  | _ -> None

let opt_to_bottom = function None -> `Bottom | Some v -> `Value v
let bottom_to_opt = function `Bottom -> None | `Value v -> Some v
(* Representation conversion of an extracted result into Eva's [`Value] case:
   it decides nothing, the result is the extracted value itself. *)
let to_value v = `Value v
let sort_dedup_z (l : Z.t list) : Z.t list = List.sort_uniq Z.compare l
let sort_assoc_z (l : (Z.t * 'a) list) : (Z.t * 'a) list =
  List.sort (fun (k1, _) (k2, _) -> Z.compare k1 k2) l

(* ------------------------------------------------------------------------ *)
(* Unsigned IEEE-754 bit patterns (f32 / f64) and binary32 exactness        *)
(* ------------------------------------------------------------------------ *)

let f32_bits_of_float (f : float) : Z.t =
  Z.of_int32_unsigned (Int32.bits_of_float f)

let f64_bits_of_float_u (f : float) : Z.t =
  Z.of_int64_unsigned (Int64.bits_of_float f)

let float_of_f32_bits (z : Z.t) : float =
  let u = Z.logand z (Z.pred (Z.shift_left Z.one 32)) in
  let s =
    if Z.geq u (Z.shift_left Z.one 31) then Z.sub u (Z.shift_left Z.one 32) else u
  in
  Int32.float_of_bits (Z.to_int32 s)

let float_of_f64_bits_u (z : Z.t) : float =
  let u = Z.logand z (Z.pred (Z.shift_left Z.one 64)) in
  let s =
    if Z.geq u (Z.shift_left Z.one 63) then Z.sub u (Z.shift_left Z.one 64) else u
  in
  Int64.float_of_bits (Z.to_int64 s)

let single_exact (f : float) : bool =
  Int64.equal
    (Int64.bits_of_float (Int32.float_of_bits (Int32.bits_of_float f)))
    (Int64.bits_of_float f)

(* ------------------------------------------------------------------------ *)
(* Pure-float guard & Ival <-> integer bounds                               *)
(* ------------------------------------------------------------------------ *)

(* In Frama-C, [Ival.is_float Ival.zero] is [true] because 0 is both an
   integer and +0.0. Checking [not (Ival.is_int i)] prevents misclassifying
   integer zero (or bottom) as a pure floating-point interval. *)
let is_pure_float_ival (i : Ival.t) : bool =
  Ival.is_float i && not (Ival.is_int i)

type int_bounds = {
  ib_min : Z.t option;
  ib_max : Z.t option;
  ib_rem : Z.t;
  ib_modu : Z.t;
}

let top_int_bounds : int_bounds =
  { ib_min = None; ib_max = None; ib_rem = Z.zero; ib_modu = Z.one }

let bounds_to_ival (b : int_bounds) : Ival.t =
  try
    Ival.inject_interval
      ~min:b.ib_min ~max:b.ib_max ~rem:b.ib_rem ~modu:b.ib_modu
  with _ ->
    Ival.inject_range b.ib_min b.ib_max

let ival_to_bounds (i : Ival.t) : int_bounds option =
  if Ival.is_bottom i || is_pure_float_ival i then None
  else
    try
      let mn, mx, r, m = Ival.min_max_r_mod i in
      match mn, mx with
      | Some a, Some b when Z.equal a b ->
        Some { ib_min = mn; ib_max = mx; ib_rem = Z.zero; ib_modu = Z.one }
      | _ ->
        let b =
          if Z.sign m <= 0 || Z.sign r < 0 || Z.compare r m >= 0 then
            { ib_min = mn; ib_max = mx; ib_rem = Z.zero; ib_modu = Z.one }
          else
            { ib_min = mn; ib_max = mx; ib_rem = r; ib_modu = m }
        in
        if Z.equal b.ib_modu Z.one && Z.is_zero b.ib_rem then Some b
        else if Ival.is_included i (bounds_to_ival b) then Some b
        else Some top_int_bounds
    with _ -> Some top_int_bounds

(* ------------------------------------------------------------------------ *)
(* Fval <-> IEEE-754 bit patterns                                           *)
(* ------------------------------------------------------------------------ *)

type float_bits =
  | FBNaN
  | FBItv of Z.t * Z.t * bool

let float_to_bits (f : float) : Z.t =
  Z.of_int64 (Int64.bits_of_float f)

let bits_to_float (z : Z.t) : float =
  Int64.float_of_bits (Z.to_int64 z)

let top_float_bits : float_bits =
  FBItv (float_to_bits neg_infinity, float_to_bits infinity, true)

let bits_to_fval (fb : float_bits) : Fval.t =
  match fb with
  | FBNaN -> Fval.nan
  | FBItv (lo_b, hi_b, nan) ->
    try
      let lo = Fval.F.of_float (bits_to_float lo_b) in
      let hi = Fval.F.of_float (bits_to_float hi_b) in
      Fval.inject ~nan Fval.Double lo hi
    with _ -> Fval.top

let fval_to_bits (fv : Fval.t) : float_bits =
  try
    let res =
      match Fval.min_and_max fv with
      | None, _ -> FBNaN
      | Some (lo, hi), nan ->
        FBItv (float_to_bits (Fval.F.to_float lo),
               float_to_bits (Fval.F.to_float hi),
               nan)
    in
    if Fval.is_included fv (bits_to_fval res) then res
    else top_float_bits
  with _ -> top_float_bits

let ival_to_fval_bits (i : Ival.t) : float_bits option =
  if Ival.is_bottom i then None
  else
    try Some (fval_to_bits (Ival.project_float i))
    with _ -> Some top_float_bits

(* ------------------------------------------------------------------------ *)
(* Locations.Zone (Memory_zone) <-> canonical core_zone                     *)
(* ------------------------------------------------------------------------ *)

type core_base_set =
  | CBSTop
  | CBSFin of Z.t list

type core_bit_ranges =
  | CBRTop
  | CBRList of (Z.t * Z.t) list

type core_zone =
  | CZTop of core_base_set
  | CZMap of (Z.t * core_bit_ranges) list

let zone_of_core ?(base_of_id = Dropin_glue.base_of_zid) (cz : core_zone)
  : Memory_zone.t =
  match cz with
  | CZTop CBSTop -> Memory_zone.top
  | CZTop (CBSFin ids) ->
    let rec collect acc = function
      | [] -> Some acc
      | id :: tl ->
        (match base_of_id id with
         | None -> None
         | Some b -> collect (Base.Hptset.add b acc) tl)
    in
    (match collect Base.Hptset.empty ids with
     | None -> Memory_zone.top
     | Some s -> Memory_zone.of_bases s)
  | CZMap entries ->
    List.fold_left
      (fun acc (bid, br) ->
         if Memory_zone.equal acc Memory_zone.top then Memory_zone.top
         else
           match base_of_id bid with
           | None -> Memory_zone.top
           | Some b ->
             let itvs =
               match br with
               | CBRTop -> Int_Intervals.top
               | CBRList rs ->
                 List.fold_left
                   (fun ia (lo, hi) ->
                      Int_Intervals.join ia (Int_Intervals.inject_bounds lo hi))
                   Int_Intervals.bottom rs
             in
             Memory_zone.join acc (Memory_zone.inject b itvs))
      Memory_zone.bottom entries

let zone_to_core_uncached
    ?(base_id = Dropin_glue.zid)
    ?(base_of_id = Dropin_glue.base_of_zid)
    (z : Memory_zone.t) : core_zone =
  let res =
    try
      match z with
      | Memory_zone.Top (Base.SetLattice.Top, _) -> CZTop CBSTop
      | Memory_zone.Top (Base.SetLattice.Set s, _) ->
        let ids =
          List.sort_uniq Z.compare
            (Base.Hptset.fold (fun b acc -> base_id b :: acc) s [])
        in
        CZTop (CBSFin ids)
      | Memory_zone.Map _ ->
        let entries =
          Memory_zone.fold_i
            (fun b i acc ->
               if Int_Intervals.is_top i then (base_id b, CBRTop) :: acc
               else
                 let rs =
                   Int_Intervals.fold (fun (lo, hi) l -> (lo, hi) :: l) i []
                 in
                 if rs = [] then acc
                 else
                   let sorted =
                     List.sort
                       (fun (a1, b1) (a2, b2) ->
                          let c = Z.compare a1 a2 in
                          if c <> 0 then c else Z.compare b1 b2)
                       rs
                   in
                   (base_id b, CBRList sorted) :: acc)
            z []
        in
        CZMap (List.sort (fun (k1, _) (k2, _) -> Z.compare k1 k2) entries)
    with _ -> CZTop CBSTop
  in
  match res with
  | CZTop CBSTop -> res
  | CZMap [] when Memory_zone.equal z Memory_zone.bottom -> res
  | _ ->
    try
      if Memory_zone.is_included z (zone_of_core ~base_of_id res) then res
      else CZTop CBSTop
    with _ -> CZTop CBSTop

let zone_to_core_default_ref : (Memory_zone.t -> core_zone) ref =
  ref (fun z -> zone_to_core_uncached z)

let zone_to_core
    ?(base_id = Dropin_glue.zid)
    ?(base_of_id = Dropin_glue.base_of_zid)
    (z : Memory_zone.t) : core_zone =
  if base_id == Dropin_glue.zid && base_of_id == Dropin_glue.base_of_zid then
    !zone_to_core_default_ref z
  else
    zone_to_core_uncached ~base_id ~base_of_id z

(* ------------------------------------------------------------------------ *)
(* Cvalue.V <-> canonical core_cval with defensive containment guard        *)
(* ------------------------------------------------------------------------ *)

type core_ival =
  | CIBot
  | CIInt of int_bounds
  | CIFloat of float_bits

type core_cval =
  | CVTop
  | CVTopBases of core_base_set
  | CVMap of (Z.t * core_ival) list

let ival_of_core (ci : core_ival) : Ival.t =
  match ci with
  | CIBot -> Ival.bottom
  | CIInt b -> bounds_to_ival b
  | CIFloat fb -> Ival.inject_float (bits_to_fval fb)

let ival_to_core (i : Ival.t) : core_ival =
  if Ival.is_bottom i then CIBot
  else if is_pure_float_ival i then
    match ival_to_fval_bits i with
    | Some fb -> CIFloat fb
    | None -> CIBot
  else
    match ival_to_bounds i with
    | Some b -> CIInt b
    | None -> CIBot

let cval_of_core ?(base_of_id = Dropin_glue.base_of_zid) (cv : core_cval)
  : Cvalue.V.t =
  match cv with
  | CVTop | CVTopBases CBSTop -> Cvalue.V.top
  | CVTopBases (CBSFin ids) ->
    let rec collect acc = function
      | [] -> Some acc
      | id :: tl ->
        (match base_of_id id with
         | None -> None
         | Some b -> collect (Base.Hptset.add b acc) tl)
    in
    (match collect Base.Hptset.empty ids with
     | None -> Cvalue.V.top
     | Some s -> Cvalue.V.inject_top_origin Origin.unknown s)
  | CVMap entries ->
    List.fold_left
      (fun acc (bid, ci) ->
         if Cvalue.V.equal acc Cvalue.V.top then Cvalue.V.top
         else
           match base_of_id bid with
           | None -> Cvalue.V.top
           | Some b -> Cvalue.V.join acc (Cvalue.V.inject b (ival_of_core ci)))
      Cvalue.V.bottom entries

let cval_to_core_checked
    ?(base_id = Dropin_glue.zid)
    ?(base_of_id = Dropin_glue.base_of_zid)
    (v : Cvalue.V.t) : core_cval =
  let res =
    try
      match v with
      | Cvalue.V.Top (Base.SetLattice.Top, _) -> CVTop
      | Cvalue.V.Top (Base.SetLattice.Set s, _) ->
        let ids =
          List.sort_uniq Z.compare
            (Base.Hptset.fold (fun b acc -> base_id b :: acc) s [])
        in
        CVTopBases (CBSFin ids)
      | Cvalue.V.Map _ ->
        let entries =
          Cvalue.V.fold_topset_ok
            (fun b iv acc ->
               match ival_to_core iv with
               | CIBot -> acc
               | ci -> (base_id b, ci) :: acc)
            v []
        in
        CVMap (List.sort (fun (k1, _) (k2, _) -> Z.compare k1 k2) entries)
    with _ -> CVTop
  in
  try
    if Cvalue.V.is_included v (cval_of_core ~base_of_id res) then res
    else CVTop
  with _ -> CVTop

(* ------------------------------------------------------------------------ *)
(* Shared structural comparison & hashing combinators (no Stdlib.compare)   *)
(* ------------------------------------------------------------------------ *)

let cmp_bool (a : bool) (b : bool) : int = Bool.compare a b

let cmp_opt cmp a b =
  match a, b with
  | None, None -> 0
  | None, Some _ -> -1
  | Some _, None -> 1
  | Some x, Some y -> cmp x y

let cmp_z_opt = cmp_opt Z.compare

let rec cmp_list cmp a b =
  match a, b with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | x :: xs, y :: ys ->
    let c = cmp x y in
    if c <> 0 then c else cmp_list cmp xs ys

let cmp_kv cmp_v (k1, v1) (k2, v2) =
  let c = Z.compare k1 k2 in
  if c <> 0 then c else cmp_v v1 v2

let cmp2 c1 f2 = if c1 <> 0 then c1 else f2 ()
let cmp3 c1 f2 f3 = if c1 <> 0 then c1 else cmp2 (f2 ()) f3
let cmp4 c1 f2 f3 f4 = if c1 <> 0 then c1 else cmp3 (f2 ()) f3 f4

let cmp_bounds (mn1, mx1, r1, m1) (mn2, mx2, r2, m2) =
  cmp4 (cmp_z_opt mn1 mn2) (fun () -> cmp_z_opt mx1 mx2)
    (fun () -> Z.compare r1 r2) (fun () -> Z.compare m1 m2)

let cmp_float64 (a : float) (b : float) =
  Int64.compare (Int64.bits_of_float a) (Int64.bits_of_float b)

let mix acc h = (acc * 31) + h
let mix2 a b = mix a b
let mix3 a b c = mix (mix a b) c
let mix4 a b c d = mix (mix3 a b c) d
let hash_bool b = if b then 1 else 0
let hash_opt h = function None -> 0 | Some x -> 31 + h x
let hash_z_opt = hash_opt Z.hash
let hash_list h init l = List.fold_left (fun acc x -> mix acc (h x)) init l
let hash_bounds (mn, mx, r, m) = mix4 (hash_z_opt mn) (hash_z_opt mx) (Z.hash r) (Z.hash m)

(* ------------------------------------------------------------------------ *)
(* Shared Eva AST / location / cvalue boundary helpers                      *)
(* ------------------------------------------------------------------------ *)

let ptr_elem_bytes (typ : Cil_types.typ) : Z.t option =
  try Some (Z.of_int (Cil.bytesSizeOf (Ast_types.C.direct_pointed typ)))
  with Cil.SizeOfError _ -> None

let write_zone_of_ploc (ploc : Precise_locs.precise_location) : Memory_zone.t =
  Locations.enumerate_valid_bits Locations.Write (Precise_locs.imprecise_location ploc)

let zone_of_varinfos (vis : Cil_types.varinfo list) : Memory_zone.t =
  List.fold_left (fun acc vi -> Memory_zone.join acc (Locations.zone_of_varinfo vi))
    Memory_zone.bottom vis

let base_set_of_zids (ids : Z.t list) : Base.SetLattice.t =
  let rec go acc = function
    | [] -> Base.SetLattice.inject acc
    | k :: tl ->
      match Dropin_glue.base_of_zid k with
      | None -> Base.SetLattice.top
      | Some b -> go (Base.Hptset.add b acc) tl
  in
  go Base.Hptset.empty ids

let non_null_bijective_bids (loc : Locations.t) : Z.t list =
  Addresses.Bits.fold_topset_ok
    (fun b _ acc -> if Base.is_null b then acc else bijective_bid b :: acc)
    loc.Locations.addr []

let minus_zero_cv = Cvalue.V.inject_float Fval.minus_zero
let plus_zero_cv = Cvalue.V.inject_float Fval.plus_zero

let incompatible_signed_zeros (c1 : Cvalue.V.t) (c2 : Cvalue.V.t) : bool =
  (Cvalue.V.is_included minus_zero_cv c1 && Cvalue.V.is_included plus_zero_cv c2)
  || (Cvalue.V.is_included minus_zero_cv c2 && Cvalue.V.is_included plus_zero_cv c1)

let overflow_alarms (typ : Cil_types.typ) (expr : Eva_ast.exp) (ival : Ival.t)
  : Eva__Alarmset.t =
  match Eva__Eval_typ.classify_as_scalar typ with
  | Some (Eva__Eval_typ.TSInt r) ->
    let ov = if r.Eva__Eval_typ.i_signed then Alarms.Signed else Alarms.Unsigned in
    let lo = Eva__Eval_typ.range_lower_bound r
    and hi = Eva__Eval_typ.range_upper_bound r in
    let rng = Ival.inject_range (Some lo) (Some hi) in
    let add cmp bnd kind a =
      if Ival.is_bottom ival || cmp ival rng >= 0 then
        Eva__Alarmset.set (Alarms.Overflow (ov, Eva_ast.to_cil_exp expr, bnd, kind))
          Eva__Alarmset.True a
      else a
    in
    add Ival.has_smaller_max_bound hi Alarms.Upper_bound
      (add Ival.has_greater_min_bound lo Alarms.Lower_bound Eva__Alarmset.all)
  | _ -> Eva__Alarmset.all

(* ------------------------------------------------------------------------ *)
(* Shared Base validity & kind classification (for model_env builders)      *)
(* ------------------------------------------------------------------------ *)

type base_validity_info =
  | BVInvalid
  | BVEmpty
  | BVKnown of Z.t * Z.t
  | BVUnknown of Z.t * Z.t option * Z.t
  | BVVariable of bool * Z.t * Z.t

type base_kind_info =
  | BKNull
  | BKGlobal
  | BKFormal
  | BKLocal
  | BKLogic
  | BKAllocated
  | BKAbsolute

let classify_base_validity : Base.validity -> base_validity_info = function
  | Base.Invalid -> BVInvalid
  | Base.Empty -> BVEmpty
  | Base.Known (a, b) -> BVKnown (a, b)
  | Base.Unknown (a, k, b) -> BVUnknown (a, k, b)
  | Base.Variable v ->
    BVVariable (v.Base.weak, v.Base.min_alloc, v.Base.max_alloc)

let classify_base_kind : Base.t -> base_kind_info = function
  | Base.Null -> BKNull
  | Base.Var (vi, _) ->
    if vi.Cil_types.vglob then BKGlobal
    else if vi.Cil_types.vformal then BKFormal
    else BKLocal
  | Base.CLogic_Var _ -> BKLogic
  | Base.Allocated _ -> BKAllocated
  | Base.Absolute _ -> BKAbsolute

(* ------------------------------------------------------------------------ *)
(* Project-scoped State_builder helpers & pure value-structural hash-consing*)
(* ------------------------------------------------------------------------ *)

(* Copyable, serializable value datatype for State_builder tables/refs holding
   immutable OCaml/Zarith/CIL values whose keys do not require rehash. *)
module Make_serializable_data (T : sig
  type t
  val name : string
  val repr : t
end) = Datatype.Make (struct
  include Datatype.Serializable_undefined
  type t = T.t
  let name = T.name
  let reprs = [ T.repr ]
  let copy = Datatype.identity
  let pretty fmt _ = Format.pp_print_string fmt T.name
end)

(* Project-scoped monotonic key -> positive int interner (Ast.self-dependent). *)
module Make_project_interner (H : Datatype.Hashtbl) (Info : sig
  val name : string
  val size : int
end) = struct
  module Tbl = State_builder.Hashtbl (H) (Datatype.Int) (struct
    let name = Info.name ^ ".Tbl"
    let dependencies = [ Ast.self ]
    let size = Info.size
  end)
  module Counter = State_builder.Zero_ref (struct
    let name = Info.name ^ ".Counter"
    let dependencies = [ Ast.self ]
  end)
  let () =
    Ast.add_monotonic_state Tbl.self;
    Ast.add_monotonic_state Counter.self
  let intern_int (k : H.key) : int =
    match Tbl.find_opt k with
    | Some i -> i
    | None ->
      let i = Counter.get () + 1 in
      Counter.set i;
      Tbl.replace k i;
      i
  let intern_z (k : H.key) : Z.t = Z.of_int (intern_int k)
end

(* Project-scoped monotonic int -> immutable value table (Ast.self-dependent). *)
module Make_project_int_tbl (T : sig
  type t
  val name : string
  val repr : t
  val size : int
end) = struct
  module Data = Make_serializable_data (T)
  include State_builder.Int_hashtbl (Data) (struct
    let name = T.name ^ ".Tbl"
    let dependencies = [ Ast.self ]
    let size = T.size
  end)
  let () = Ast.add_monotonic_state self
end

(* Project-scoped Ephemeron.K1 cache for derived mappings from project-bound
   Frama-C keys (Base.Hptset.t, Memory_zone.t) to pure Rocq structures.
   Swaps automatically on Project.set_current / -then-on, clears on
   Project.clear / Ast.mark_as_changed, stays warm across Ast.mark_as_grown,
   and allocates a fresh empty cache on Project.copy and Project.save/load
   without marshaling ephemerons to disk. *)
module Make_project_ephemeron_cache (C : sig
  type key
  type value
  val name : string
  val equal : key -> key -> bool
  val hash : key -> int
  val initial_size : int
end) = struct
  module Cache = Ephemeron.K1.Make (struct
    type t = C.key
    let equal = C.equal
    let hash = C.hash
  end)

  let tbl : C.value Cache.t ref = ref (Cache.create C.initial_size)

  module D = Datatype.Make (struct
    include Datatype.Undefined
    type t = C.value Cache.t
    let name = C.name ^ ".Cache"
    let reprs = [ Cache.create 1 ]
    let copy _ = Cache.create C.initial_size
    let pretty fmt _ = Format.pp_print_string fmt "<ephemeron_cache>"
    let mem_project = Datatype.never_any_project
  end)

  module State = State_builder.Register (D) (struct
    type t = C.value Cache.t
    let create () = Cache.create C.initial_size
    let clear = Cache.clear
    let get () = !tbl
    let set x = tbl := x
    let clear_some_projects _ _ = false
  end) (struct
    let name = C.name
    let unique_name = C.name
    let dependencies = [ Ast.self ]
  end)

  let () = Ast.add_monotonic_state State.self

  let find_opt (k : C.key) : C.value option = Cache.find_opt !tbl k
  let replace (k : C.key) (v : C.value) : unit = Cache.replace !tbl k v
  let clear () : unit = Cache.clear !tbl
  let memo (f : C.key -> C.value) (k : C.key) : C.value =
    match find_opt k with Some v -> v | None -> let v = f k in replace k v; v
end

module Zone_to_core_cache = Make_project_ephemeron_cache (struct
  type key = Memory_zone.t
  type value = core_zone
  let name = "Dropin_bridge.Zone_to_core_cache"
  let equal = Memory_zone.equal
  let hash = Memory_zone.hash
  let initial_size = 2048
end)

let () =
  zone_to_core_default_ref :=
    Zone_to_core_cache.memo (fun z -> zone_to_core_uncached z)

(* Project-scoped bounded direct-mapped binary-operation cache keyed by
   (hash, equal) on canonical states. Cache misses always execute [f a b]. *)
module Make_binary_cache (C : sig
  type key
  type res
  val name : string
  val equal : key -> key -> bool
  val hash : key -> int
  val symmetric : bool
  val size : int
end) = struct
  type slot = Empty | Entry of C.key * C.key * C.res

  let mask = C.size - 1
  let make_arr () = Array.make C.size Empty
  let tbl : slot array ref = ref (make_arr ())

  module D = Datatype.Make (struct
    include Datatype.Undefined
    type t = slot array
    let name = C.name ^ ".Arr"
    let reprs = [ Array.make 1 Empty ]
    let copy _ = make_arr ()
    let pretty fmt _ = Format.pp_print_string fmt "<binary_cache>"
    let mem_project = Datatype.never_any_project
  end)

  module State = State_builder.Register (D) (struct
    type t = slot array
    let create = make_arr
    let clear a = Array.fill a 0 (Array.length a) Empty
    let get () = !tbl
    let set x = tbl := x
    let clear_some_projects _ _ = false
  end) (struct
    let name = C.name
    let unique_name = C.name
    let dependencies = [ Ast.self ]
  end)

  let () = Ast.add_monotonic_state State.self

  let slot_idx ha hb =
    let h =
      if C.symmetric then
        let lo, hi = if ha <= hb then ha, hb else hb, ha in
        (lo * 65599) lxor (hi * 17) lxor (hi lsr 12)
      else
        (ha * 65599) lxor (hb * 17) lxor (hb lsr 12)
    in
    h land mask

  let merge (f : C.key -> C.key -> C.res) (a : C.key) (b : C.key) : C.res =
    let arr = !tbl in
    let idx = slot_idx (C.hash a) (C.hash b) in
    match Array.unsafe_get arr idx with
    | Entry (a', b', r)
      when (C.equal a a' && C.equal b b')
        || (C.symmetric && C.equal a b' && C.equal b a') -> r
    | _ ->
      let r = f a b in
      Array.unsafe_set arr idx (Entry (a, b, r));
      r

  let merge_idempotent_with (on_eq : C.key -> C.res) (f : C.key -> C.key -> C.res)
      (a : C.key) (b : C.key) : C.res =
    if C.equal a b then on_eq a else merge f a b

  let merge_reflexive (on_true : C.res) (f : C.key -> C.key -> C.res)
      (a : C.key) (b : C.key) : C.res =
    if C.equal a b then on_true else merge f a b

  let merge_reflexive_or (pred : C.key -> C.key -> bool) (on_true : C.res)
      (f : C.key -> C.key -> C.res) (a : C.key) (b : C.key) : C.res =
    if C.equal a b || pred a b then on_true else merge f a b

  let clear () : unit =
    let arr = !tbl in
    Array.fill arr 0 (Array.length arr) Empty
end

(* Convenience bundle of project-scoped bounded direct-mapped caches for a
   verified Eva domain's [is_included], [join], [widen], and [narrow]. *)
module Make_domain_caches (S : sig
  type t
  val name : string
  val equal : t -> t -> bool
  val hash : t -> int
end) = struct
  module Inc = Make_binary_cache (struct
    type key = S.t type res = bool
    let name = S.name ^ ".Inc" let equal = S.equal let hash = S.hash
    let symmetric = false let size = 4096
  end)
  module Join = Make_binary_cache (struct
    type key = S.t type res = S.t
    let name = S.name ^ ".Join" let equal = S.equal let hash = S.hash
    let symmetric = true let size = 4096
  end)
  module Widen = Make_binary_cache (struct
    type key = S.t type res = S.t
    let name = S.name ^ ".Widen" let equal = S.equal let hash = S.hash
    let symmetric = false let size = 2048
  end)
  module Narrow = Make_binary_cache (struct
    type key = S.t type res = S.t
    let name = S.name ^ ".Narrow" let equal = S.equal let hash = S.hash
    let symmetric = true let size = 2048
  end)
  let clear_join_widen () = Join.clear (); Widen.clear ()
end

(* Pure value-structural weak hash-consing over Zarith-only Rocq terms.
   These caches hold no Frama-C AST/Base/project values and reclaim entries
   via OCaml GC weak pointers; [intern_rec] supports Datatype.rehash on
   Project.load so unmarshaled Patricia trees regain canonical (==) sharing. *)
let mix_pt h x = (h * 65599) lxor x

module Make_weak_val (V : sig
  type t
  val equal : t -> t -> bool
  val hash : t -> int
  val initial_size : int
end) = struct
  module W = Weak.Make (V)
  let tbl = W.create V.initial_size
  let intern (v : V.t) : V.t = W.merge tbl v
end

module Make_ptree_hc (P : sig
  type node
  type value
  val empty : node
  val destr :
    node ->
    [ `Empty | `Leaf of Z.t * value | `Branch of Z.t * Z.t * node * node ]
  val mk_leaf : Z.t -> value -> node
  val mk_branch : Z.t -> Z.t -> node -> node -> node
  val intern_val : value -> value
  val hash_val : value -> int
  val val_phys_eq : value -> value -> bool
  val initial_size : int
end) = struct
  let rec sample_hash budget acc n =
    match P.destr n with
    | `Empty -> acc
    | `Leaf (k, v) -> mix_pt (mix_pt acc (Z.hash k)) (P.hash_val v)
    | `Branch (p, b, l, r) ->
      if budget <= 1 then mix_pt (mix_pt acc (Z.hash p)) (Z.hash b)
      else
        let h = budget lsr 1 in
        sample_hash (budget - h) (sample_hash h acc l) r

  let node_hash n =
    match P.destr n with
    | `Empty -> 0x13579bdf
    | `Leaf (k, v) -> mix_pt (mix_pt 1 (Z.hash k)) (P.hash_val v)
    | `Branch (p, b, l, r) ->
      mix_pt (mix_pt (mix_pt 2 (Z.hash p)) (Z.hash b))
        (sample_hash 4 (sample_hash 4 17 l) r)

  let root_hash = node_hash

  module Weak_node = Weak.Make (struct
    type t = P.node
    let equal a b =
      a == b
      ||
      match P.destr a, P.destr b with
      | `Empty, `Empty -> true
      | `Leaf (k1, v1), `Leaf (k2, v2) -> P.val_phys_eq v1 v2 && Z.equal k1 k2
      | `Branch (p1, b1, l1, r1), `Branch (p2, b2, l2, r2) ->
        l1 == l2 && r1 == r2 && Z.equal b1 b2 && Z.equal p1 p2
      | _ -> false
    let hash = node_hash
  end)

  module Tag_map = Ephemeron.K1.Make (struct
    type t = P.node
    let equal a b = a == b
    let hash = node_hash
  end)

  let table = Weak_node.create P.initial_size
  let tags : int Tag_map.t = Tag_map.create P.initial_size
  let next_tag = ref 1

  let intern (node : P.node) : P.node =
    match P.destr node with
    | `Empty -> P.empty
    | `Leaf (k, v) ->
      let v' = P.intern_val v in
      let probe = if v' == v then node else P.mk_leaf k v' in
      Weak_node.merge table probe
    | `Branch _ -> Weak_node.merge table node

  let rec intern_rec ?(rehash_val = P.intern_val) (node : P.node) : P.node =
    match P.destr node with
    | `Empty -> P.empty
    | `Leaf (k, v) ->
      let v' = rehash_val v in
      let probe = if v' == v then node else P.mk_leaf k v' in
      Weak_node.merge table probe
    | `Branch (p, b, l, r) ->
      let l' = intern_rec ~rehash_val l in
      let r' = intern_rec ~rehash_val r in
      let probe = if l' == l && r' == r then node else P.mk_branch p b l' r' in
      Weak_node.merge table probe

  let tag_of (node : P.node) : int =
    match P.destr node with
    | `Empty -> 0
    | _ ->
      match Tag_map.find_opt tags node with
      | Some id -> id
      | None ->
        let c = intern node in
        match Tag_map.find_opt tags c with
        | Some id -> id
        | None ->
          let id = !next_tag in
          incr next_tag;
          Tag_map.replace tags c id;
          id

  let phys_eq (a : P.node) (b : P.node) : bool = a == b
end

(* Zero-allocation weak hash-consing for HptmapVerified Patricia trees:
   callers pass direct constructor matchers (no `Empty/`Leaf/`Branch variant
   allocation) and O(1) bounded leaf-sampling [hash_node]. *)
module Make_ptree_hc_fast (P : sig
  type node
  type value
  val empty : node
  val is_empty : node -> bool
  val equal_node : node -> node -> bool
  val hash_node : node -> int
  val intern_leaf_val : node -> node
  val intern_rec_with : (value -> value) -> (node -> node) -> node -> node
  val initial_size : int
end) = struct
  let node_hash = P.hash_node

  module Weak_node = Weak.Make (struct
    type t = P.node
    let equal = P.equal_node
    let hash = P.hash_node
  end)

  module Tag_map = Ephemeron.K1.Make (struct
    type t = P.node
    let equal a b = a == b
    let hash = P.hash_node
  end)

  let table = Weak_node.create P.initial_size
  let tags : int Tag_map.t = Tag_map.create P.initial_size
  let next_tag = ref 1

  let intern (node : P.node) : P.node =
    if P.is_empty node then P.empty
    else Weak_node.merge table (P.intern_leaf_val node)

  let intern_rec ?(rehash_val = fun v -> v) (node : P.node) : P.node =
    P.intern_rec_with rehash_val (fun n -> Weak_node.merge table n) node

  let tag_of (node : P.node) : int =
    if P.is_empty node then 0
    else
      match Tag_map.find_opt tags node with
      | Some id -> id
      | None ->
        let c = intern node in
        match Tag_map.find_opt tags c with
        | Some id -> id
        | None ->
          let id = !next_tag in
          incr next_tag;
          Tag_map.replace tags c id;
          id

  let phys_eq (a : P.node) (b : P.node) : bool = a == b
end

module Make_pset_cache (S : sig
  type pset
  val name : string
  val empty : pset
  val add : Z.t -> pset -> pset
  val base_id : Base.t -> Z.t
  val initial_size : int
end) = struct
  module Cache = Make_project_ephemeron_cache (struct
    type key = Base.Hptset.t
    type value = S.pset
    let name = S.name
    let equal = Base.Hptset.equal
    let hash = Base.Hptset.hash
    let initial_size = S.initial_size
  end)

  let of_hptset (bases : Base.Hptset.t) : S.pset =
    if Base.Hptset.is_empty bases then S.empty
    else
      match Cache.find_opt bases with
      | Some ps -> ps
      | None ->
        let ps =
          Base.Hptset.fold (fun b acc -> S.add (S.base_id b) acc) bases S.empty
        in
        Cache.replace bases ps;
        ps
end
