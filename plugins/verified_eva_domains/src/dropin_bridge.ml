(* Shared, audited marshaling bridge and adapter layer between Frama-C Eva's
   abstract values (Ival, Fval, Cvalue.V, Memory_zone / Locations.Zone) and
   the extracted verified Rocq cores.

   Boundary soundness invariants enforced here:
     1. [is_pure_float_ival] separates true floating-point Ivals from
        [Ival.zero] (for which Frama-C's [Ival.is_float] returns [true]).
     2. [ival_to_bounds] normalizes Frama-C's singleton [modu = 0] to
        [rem = 0, modu = 1] to satisfy [IvalSpec.wf] ([modu > 0]).
     3. [ival_to_bounds], [fval_to_bits], [zone_to_core], and
        [cval_to_core_checked] enforce a defensive round-trip containment
        guard: if [is_included orig (of_core res)] fails or raises, they
        fail closed by widening to Top.
     4. All reverse-marshaling helpers ([bounds_to_ival], [bits_to_fval],
        [fval_of_floats_checked], [zone_of_core], [cval_of_core],
        [cval_top_of_bijective_bids], [base_set_of_zids]) fail closed to Top
        on any unknown base id, malformed range, NaN bound, or exception. *)

open Frama_c_kernel
open Eva

(* Project-scoped bijective base interning (Base.null -> 0, else >= 1) *)

let null_bid : Z.t = Z.zero

module Bij_tbl = State_builder.Hashtbl (Base.Hashtbl) (Datatype.Int) (struct
  let name = "Dropin_bridge.Bij_tbl" and dependencies = [ Ast.self ] and size = 257
end)
module Bij_rev = State_builder.Int_hashtbl (Dropin_glue.Base_entry) (struct
  let name = "Dropin_bridge.Bij_rev" and dependencies = [ Ast.self ] and size = 257
end)
module Bij_counter = State_builder.Zero_ref (struct
  let name = "Dropin_bridge.Bij_counter" and dependencies = [ Ast.self ]
end)

let () =
  Ast.add_monotonic_state Bij_tbl.self;
  Ast.add_monotonic_state Bij_rev.self;
  Ast.add_monotonic_state Bij_counter.self

let bijective_bid (b : Base.t) : Z.t =
  if Base.is_null b then null_bid
  else match Bij_tbl.find_opt b with
    | Some i -> Z.of_int i
    | None ->
      let i = Bij_counter.get () + 1 in
      Bij_counter.set i; Bij_tbl.replace b i; Bij_rev.replace i b; Z.of_int i

let base_of_bijective_bid (z : Z.t) : Base.t option =
  if Z.equal z null_bid then Some Base.null
  else if Z.fits_int z then Bij_rev.find_opt (Z.to_int z) else None

let pretty_bijective_bid fmt (z : Z.t) =
  match base_of_bijective_bid z with
  | Some b -> Base.pretty fmt b | None -> Format.fprintf fmt "#%s" (Z.to_string z)

let bijective_bid_vi (vi : Cil_types.varinfo) : Z.t = bijective_bid (Base.of_varinfo vi)
let bijective_bids_of_vis (l : Cil_types.varinfo list) : Z.t list = List.map bijective_bid_vi l
let bijective_bids_of_hptset (s : Base.Hptset.t) : Z.t list = Base.Hptset.fold (fun b acc -> bijective_bid b :: acc) s []
let varinfo_of_bijective_bid (z : Z.t) : Cil_types.varinfo option =
  match base_of_bijective_bid z with Some (Base.Var (vi, _)) -> Some vi | _ -> None

let opt_to_bottom = function None -> `Bottom | Some v -> `Value v
let bottom_to_opt = function `Bottom -> None | `Value v -> Some v
(* Representation conversion of an extracted result into Eva's [`Value] case. *)
let to_value v = `Value v
let sort_dedup_z (l : Z.t list) : Z.t list = List.sort_uniq Z.compare l
let sort_assoc_z (l : (Z.t * 'a) list) : (Z.t * 'a) list = List.sort (fun (k1, _) (k2, _) -> Z.compare k1 k2) l

let rec list_equal eq l1 l2 =
  l1 == l2 || match l1, l2 with [], [] -> true | x1 :: t1, x2 :: t2 -> eq x1 x2 && list_equal eq t1 t2 | _ -> false

let recursion_subst_zids (r : Eval.recursion) : (Z.t * Z.t) list =
  List.map (fun (a, b) -> (Dropin_glue.zid_of_varinfo a, Dropin_glue.zid_of_varinfo b)) r.Eval.substitution

let collect_hptset (base_of_id : Z.t -> Base.t option) (ids : Z.t list) : Base.Hptset.t option =
  let rec go acc = function
    | [] -> Some acc
    | id :: tl -> match base_of_id id with None -> None | Some b -> go (Base.Hptset.add b acc) tl
  in go Base.Hptset.empty ids

(* Unsigned IEEE-754 bit patterns (f32 / f64) and binary32 exactness *)

let f32_bits_of_float (f : float) : Z.t = Z.of_int32_unsigned (Int32.bits_of_float f)
let f64_bits_of_float_u (f : float) : Z.t = Z.of_int64_unsigned (Int64.bits_of_float f)

let float_of_f32_bits (z : Z.t) : float =
  let u = Z.logand z (Z.pred (Z.shift_left Z.one 32)) in
  let s = if Z.geq u (Z.shift_left Z.one 31) then Z.sub u (Z.shift_left Z.one 32) else u in
  Int32.float_of_bits (Z.to_int32 s)

let float_of_f64_bits_u (z : Z.t) : float =
  let u = Z.logand z (Z.pred (Z.shift_left Z.one 64)) in
  let s = if Z.geq u (Z.shift_left Z.one 63) then Z.sub u (Z.shift_left Z.one 64) else u in
  Int64.float_of_bits (Z.to_int64 s)

let single_exact (f : float) : bool =
  Int64.equal (Int64.bits_of_float (Int32.float_of_bits (Int32.bits_of_float f))) (Int64.bits_of_float f)

(* Pure-float guard & Ival <-> integer bounds *)

(* In Frama-C, [Ival.is_float Ival.zero] is [true] because 0 is both an integer and +0.0. *)
let is_pure_float_ival (i : Ival.t) : bool = Ival.is_float i && not (Ival.is_int i)

type int_bounds = { ib_min : Z.t option; ib_max : Z.t option; ib_rem : Z.t; ib_modu : Z.t }
let top_int_bounds : int_bounds = { ib_min = None; ib_max = None; ib_rem = Z.zero; ib_modu = Z.one }

(* Fail closed on invalid congruence/bounds: widen to range, or Ival.top if range fails. *)
let bounds_to_ival (b : int_bounds) : Ival.t =
  match b.ib_min, b.ib_max with
  | Some lo, Some hi when Z.gt lo hi -> Ival.top
  | _ ->
    try Ival.inject_interval ~min:b.ib_min ~max:b.ib_max ~rem:b.ib_rem ~modu:b.ib_modu
    with _ -> try Ival.inject_range b.ib_min b.ib_max with _ -> Ival.top

let ival_of_bounds_norm ~min ~max ~rem ~modu : Ival.t =
  let m = if Z.sign modu <= 0 then Z.one else modu in
  bounds_to_ival { ib_min = min; ib_max = max; ib_rem = Z.erem rem m; ib_modu = m }

let ival_to_bounds (i : Ival.t) : int_bounds option =
  if Ival.is_bottom i || is_pure_float_ival i then None
  else try
    let mn, mx, r, m = Ival.min_max_r_mod i in
    let b = match mn, mx with
      | Some a, Some c when Z.equal a c -> { ib_min = mn; ib_max = mx; ib_rem = Z.zero; ib_modu = Z.one }
      | _ ->
        if Z.sign m <= 0 || Z.sign r < 0 || Z.compare r m >= 0 then
          { ib_min = mn; ib_max = mx; ib_rem = Z.zero; ib_modu = Z.one }
        else { ib_min = mn; ib_max = mx; ib_rem = r; ib_modu = m }
    in
    (* Unconditional round-trip containment guard: fail closed to top_int_bounds. *)
    if Ival.is_included i (bounds_to_ival b) then Some b else Some top_int_bounds
  with _ -> Some top_int_bounds

(* Fval <-> IEEE-754 bit patterns *)

type float_bits = FBNaN | FBItv of Z.t * Z.t * bool
let float_to_bits (f : float) : Z.t = Z.of_int64 (Int64.bits_of_float f)
let bits_to_float (z : Z.t) : float = Int64.float_of_bits (Z.to_int64 z)
let top_float_bits : float_bits = FBItv (float_to_bits neg_infinity, float_to_bits infinity, true)

(* Fail-closed Fval constructor: rejects NaN endpoints, inverted bounds, and exceptions -> Fval.top. *)
let fval_of_floats_checked ~is_f32 ~nan (lo_f : float) (hi_f : float) : Fval.t =
  if Float.is_nan lo_f || Float.is_nan hi_f then Fval.top
  else try
    let lo = Fval.F.of_float lo_f and hi = Fval.F.of_float hi_f in
    if Fval.F.compare lo hi > 0 then Fval.top
    else Fval.inject ~nan (if is_f32 then Fval.Single else Fval.Double) lo hi
  with _ -> Fval.top

let bits_to_fval : float_bits -> Fval.t = function
  | FBNaN -> Fval.nan
  | FBItv (lo_b, hi_b, nan) ->
    try fval_of_floats_checked ~is_f32:false ~nan (bits_to_float lo_b) (bits_to_float hi_b)
    with _ -> Fval.top

let fval_to_bits (fv : Fval.t) : float_bits =
  try
    let res = match Fval.min_and_max fv with
      | None, _ -> FBNaN
      | Some (lo, hi), nan -> FBItv (float_to_bits (Fval.F.to_float lo), float_to_bits (Fval.F.to_float hi), nan)
    in
    if Fval.is_included fv (bits_to_fval res) then res else top_float_bits
  with _ -> top_float_bits

let ival_to_fval_bits (i : Ival.t) : float_bits option =
  if Ival.is_bottom i then None
  else try Some (fval_to_bits (Ival.project_float i)) with _ -> Some top_float_bits

let singleton_float_bits (v : Cvalue.V.t) : bool * Z.t option * Z.t option =
  try
    let iv = Cvalue.V.project_ival v in
    if not (is_pure_float_ival iv) then (false, None, None)
    else match Fval.min_and_max (Ival.project_float iv) with
      | Some (b, e), false when Fval.F.equal b e ->
        let f = Fval.F.to_float b in (true, Some (f32_bits_of_float f), Some (f64_bits_of_float_u f))
      | _ -> (true, None, None)
  with _ -> (false, None, None)

(* Locations.Zone (Memory_zone) <-> canonical core_zone *)

type core_base_set = CBSTop | CBSFin of Z.t list
type core_bit_ranges = CBRTop | CBRList of (Z.t * Z.t) list
type core_zone = CZTop of core_base_set | CZMap of (Z.t * core_bit_ranges) list

let coalesce_sorted_itvs = function
  | [] -> []
  | (lo, hi) :: tl ->
    let rec loop acc lo hi = function
      | [] -> List.rev ((lo, hi) :: acc)
      | (a, b) :: rest ->
        if Z.leq a (Z.succ hi) then loop acc lo (Z.max hi b) rest else loop ((lo, hi) :: acc) a b rest
    in loop [] lo hi tl

let zone_of_core ?(base_of_id = Dropin_glue.base_of_zid) (cz : core_zone) : Memory_zone.t =
  match cz with
  | CZTop CBSTop -> Memory_zone.top
  | CZTop (CBSFin ids) ->
    (* Fail closed: unknown base id widens to Memory_zone.top. *)
    Stdlib.Option.fold ~none:Memory_zone.top ~some:Memory_zone.of_bases (collect_hptset base_of_id ids)
  | CZMap entries ->
    List.fold_left (fun acc (bid, br) ->
      if Memory_zone.equal acc Memory_zone.top then Memory_zone.top
      else match base_of_id bid with
        | None -> Memory_zone.top
        | Some b ->
          let itvs = match br with
            | CBRTop -> Int_Intervals.top
            | CBRList rs ->
              List.fold_left (fun ia (lo, hi) ->
                if Z.gt lo hi then Int_Intervals.top else Int_Intervals.join ia (Int_Intervals.inject_bounds lo hi))
                Int_Intervals.bottom rs
          in Memory_zone.join acc (Memory_zone.inject b itvs)) Memory_zone.bottom entries

let zone_to_core_uncached ?(base_id = Dropin_glue.zid) ?(base_of_id = Dropin_glue.base_of_zid) (z : Memory_zone.t) : core_zone =
  let res = try match z with
    | Memory_zone.Top (Base.SetLattice.Top, _) -> CZTop CBSTop
    | Memory_zone.Top (Base.SetLattice.Set s, _) ->
      CZTop (CBSFin (sort_dedup_z (Base.Hptset.fold (fun b acc -> base_id b :: acc) s [])))
    | Memory_zone.Map _ ->
      let entries = Memory_zone.fold_i (fun b i acc ->
        if Int_Intervals.is_top i then (base_id b, CBRTop) :: acc
        else
          let rs = Int_Intervals.fold (fun (lo, hi) l -> (lo, hi) :: l) i [] in
          if rs = [] then acc
          else
            let sorted = List.sort (fun (a1, b1) (a2, b2) ->
              let c = Z.compare a1 a2 in if c <> 0 then c else Z.compare b1 b2) rs in
            (base_id b, CBRList sorted) :: acc) z [] in
      CZMap (sort_assoc_z entries)
  with _ -> CZTop CBSTop in
  match res with
  | CZTop CBSTop -> res
  | CZMap [] when Memory_zone.equal z Memory_zone.bottom -> res
  | _ -> try if Memory_zone.is_included z (zone_of_core ~base_of_id res) then res else CZTop CBSTop with _ -> CZTop CBSTop

let zone_to_core_default_ref : (Memory_zone.t -> core_zone) ref = ref (fun z -> zone_to_core_uncached z)
let zone_to_core ?(base_id = Dropin_glue.zid) ?(base_of_id = Dropin_glue.base_of_zid) (z : Memory_zone.t) : core_zone =
  if base_id == Dropin_glue.zid && base_of_id == Dropin_glue.base_of_zid then !zone_to_core_default_ref z
  else zone_to_core_uncached ~base_id ~base_of_id z

(* Cvalue.V <-> canonical core_cval with defensive containment guard *)

type core_ival = CIBot | CIInt of int_bounds | CIFloat of float_bits
type core_cval = CVTop | CVTopBases of core_base_set | CVMap of (Z.t * core_ival) list

let ival_of_core : core_ival -> Ival.t = function
  | CIBot -> Ival.bottom | CIInt b -> bounds_to_ival b | CIFloat fb -> Ival.inject_float (bits_to_fval fb)

let ival_to_core (i : Ival.t) : core_ival =
  if Ival.is_bottom i then CIBot
  else if is_pure_float_ival i then Stdlib.Option.fold ~none:CIBot ~some:(fun fb -> CIFloat fb) (ival_to_fval_bits i)
  else Stdlib.Option.fold ~none:CIBot ~some:(fun b -> CIInt b) (ival_to_bounds i)

(* Fail-closed garbled-mix constructor: empty list or any unknown bid widens to Cvalue.V.top. *)
let cval_top_of_bijective_bids (ids : Z.t list) : Cvalue.V.t =
  match ids with
  | [] -> Cvalue.V.top
  | _ -> match collect_hptset base_of_bijective_bid ids with
    | None -> Cvalue.V.top
    | Some s -> if Base.Hptset.is_empty s then Cvalue.V.top else Cvalue.V.inject_top_origin Origin.unknown s

let cval_of_core ?(base_of_id = Dropin_glue.base_of_zid) (cv : core_cval) : Cvalue.V.t =
  match cv with
  | CVTop | CVTopBases CBSTop -> Cvalue.V.top
  | CVTopBases (CBSFin ids) ->
    Stdlib.Option.fold ~none:Cvalue.V.top ~some:(Cvalue.V.inject_top_origin Origin.unknown) (collect_hptset base_of_id ids)
  | CVMap entries ->
    List.fold_left (fun acc (bid, ci) ->
      if Cvalue.V.equal acc Cvalue.V.top then Cvalue.V.top
      else match base_of_id bid with
        | None -> Cvalue.V.top | Some b -> Cvalue.V.join acc (Cvalue.V.inject b (ival_of_core ci)))
      Cvalue.V.bottom entries

let cval_to_core_checked ?(base_id = Dropin_glue.zid) ?(base_of_id = Dropin_glue.base_of_zid) (v : Cvalue.V.t) : core_cval =
  let res = try match v with
    | Cvalue.V.Top (Base.SetLattice.Top, _) -> CVTop
    | Cvalue.V.Top (Base.SetLattice.Set s, _) ->
      CVTopBases (CBSFin (sort_dedup_z (Base.Hptset.fold (fun b acc -> base_id b :: acc) s [])))
    | Cvalue.V.Map _ ->
      let entries = Cvalue.V.fold_topset_ok (fun b iv acc ->
        match ival_to_core iv with CIBot -> acc | ci -> (base_id b, ci) :: acc) v [] in
      CVMap (sort_assoc_z entries)
  with _ -> CVTop in
  try if Cvalue.V.is_included v (cval_of_core ~base_of_id res) then res else CVTop with _ -> CVTop

(* Structural comparison & hashing combinators (no Stdlib.compare) *)

let cmp_bool (a : bool) (b : bool) : int = Bool.compare a b
let cmp_opt cmp a b = match a, b with None, None -> 0 | None, Some _ -> -1 | Some _, None -> 1 | Some x, Some y -> cmp x y
let cmp_z_opt = cmp_opt Z.compare
let rec cmp_list cmp a b = match a, b with
  | [], [] -> 0 | [], _ -> -1 | _, [] -> 1
  | x :: xs, y :: ys -> let c = cmp x y in if c <> 0 then c else cmp_list cmp xs ys
let cmp_kv cmp_v (k1, v1) (k2, v2) = let c = Z.compare k1 k2 in if c <> 0 then c else cmp_v v1 v2
let cmp2 c1 f2 = if c1 <> 0 then c1 else f2 ()
let cmp3 c1 f2 f3 = if c1 <> 0 then c1 else cmp2 (f2 ()) f3
let cmp4 c1 f2 f3 f4 = if c1 <> 0 then c1 else cmp3 (f2 ()) f3 f4
let cmp_bounds (mn1, mx1, r1, m1) (mn2, mx2, r2, m2) =
  cmp4 (cmp_z_opt mn1 mn2) (fun () -> cmp_z_opt mx1 mx2) (fun () -> Z.compare r1 r2) (fun () -> Z.compare m1 m2)
let cmp_float64 (a : float) (b : float) = Int64.compare (Int64.bits_of_float a) (Int64.bits_of_float b)

let mix acc h = (acc * 31) + h
let mix2 a b = mix a b
let mix3 a b c = mix (mix a b) c
let mix4 a b c d = mix (mix3 a b c) d
let hash_bool b = if b then 1 else 0
let hash_opt h = function None -> 0 | Some x -> 31 + h x
let hash_z_opt = hash_opt Z.hash
let hash_list h init l = List.fold_left (fun acc x -> mix acc (h x)) init l
let hash_z_pairs init l = hash_list (fun (a, b) -> mix (Z.hash a) (Z.hash b)) init l
let hash_bounds (mn, mx, r, m) = mix4 (hash_z_opt mn) (hash_z_opt mx) (Z.hash r) (Z.hash m)
let hash_fval_floats (lo : float) (hi : float) (nan : bool) =
  mix3 (Int64.hash (Int64.bits_of_float lo)) (Int64.hash (Int64.bits_of_float hi)) (hash_bool nan)

(* Shared Eva AST / type / location / valuation boundary helpers *)

let pointee_typ_opt (t : Cil_types.typ) = match Ast_types.C.unroll_node t with Cil_types.TPtr t' -> Some t' | _ -> None
let array_elem_typ_opt (t : Cil_types.typ) = match Ast_types.C.unroll_node t with Cil_types.TArray (e, _) -> Some e | _ -> None
let typ_bytes_size_opt (t : Cil_types.typ) = try Some (Z.of_int (Cil.bytesSizeOf t)) with Cil.SizeOfError _ -> None
let typ_bits_size_opt (t : Cil_types.typ) =
  try let n = Cil.bitsSizeOf t in if n > 0 then Some (Z.of_int n) else None with Cil.SizeOfError _ -> None
let ptr_elem_bytes (typ : Cil_types.typ) = Stdlib.Option.bind (pointee_typ_opt typ) typ_bytes_size_opt
let field_bits_offset_opt (fi : Cil_types.fieldinfo) =
  try let o, w = Cil.fieldBitsOffset fi in Some (Z.of_int o, Z.of_int w) with Cil.SizeOfError _ -> None

(* Fail-closed byte offset: rejects bitfields and non-byte-aligned fields. *)
let field_byte_offset_opt (fi : Cil_types.fieldinfo) : Z.t option =
  if fi.Cil_types.fbitfield <> None then None
  else try let o, _ = Cil.fieldBitsOffset fi in if o mod 8 = 0 then Some (Z.of_int (o / 8)) else None
  with Cil.SizeOfError _ -> None

let classify_int_typ (t : Cil_types.typ) : (Z.t * bool * bool) option =
  match Ast_types.C.unroll_node t with
  | Cil_types.TInt Cil_types.IBool -> Some (Z.one, false, true)
  | Cil_types.TInt ik | Cil_types.TEnum { Cil_types.ekind = ik; _ } ->
    Some (Z.of_int (Cil.bitsSizeOfInt ik), Cil.isSigned ik, false)
  | _ -> None

let fkind_is_double_opt (t : Cil_types.typ) : bool option =
  match Ast_types.C.unroll_node t with
  | Cil_types.TFloat (Cil_types.FFloat | Cil_types.FFloat32) -> Some false
  | Cil_types.TFloat (Cil_types.FDouble | Cil_types.FFloat64) -> Some true
  | _ -> None

let write_zone_of_ploc (ploc : Precise_locs.precise_location) =
  Locations.enumerate_valid_bits Locations.Write (Precise_locs.imprecise_location ploc)
let zone_of_varinfos (vis : Cil_types.varinfo list) =
  List.fold_left (fun acc vi -> Memory_zone.join acc (Locations.zone_of_varinfo vi)) Memory_zone.bottom vis
let base_set_of_zids (ids : Z.t list) =
  Stdlib.Option.fold ~none:Base.SetLattice.top ~some:Base.SetLattice.inject (collect_hptset Dropin_glue.base_of_zid ids)
let non_null_bijective_bids (loc : Locations.t) =
  Addresses.Bits.fold_topset_ok (fun b _ acc -> if Base.is_null b then acc else bijective_bid b :: acc) loc.Locations.addr []

(* Fail-closed non-raising variant: returns None on Addresses.Bits.Top (Top, _). *)
let non_null_bijective_bids_opt (loc : Locations.t) : Z.t list option =
  match loc.Locations.addr with
  | Addresses.Bits.Top (Base.SetLattice.Top, _) -> None
  | Addresses.Bits.Top (Base.SetLattice.Set s, _) ->
    Some (Base.Hptset.fold (fun b acc -> if Base.is_null b then acc else bijective_bid b :: acc) s [])
  | Addresses.Bits.Map _ -> Some (non_null_bijective_bids loc)

let minus_zero_cv = Cvalue.V.inject_float Fval.minus_zero
let plus_zero_cv = Cvalue.V.inject_float Fval.plus_zero
let incompatible_signed_zeros c1 c2 =
  (Cvalue.V.is_included minus_zero_cv c1 && Cvalue.V.is_included plus_zero_cv c2)
  || (Cvalue.V.is_included minus_zero_cv c2 && Cvalue.V.is_included plus_zero_cv c1)

let overflow_alarms (typ : Cil_types.typ) (expr : Eva_ast.exp) (ival : Ival.t) : Eva__Alarmset.t =
  match Eva__Eval_typ.classify_as_scalar typ with
  | Some (Eva__Eval_typ.TSInt r) ->
    let ov = if r.Eva__Eval_typ.i_signed then Alarms.Signed else Alarms.Unsigned in
    let lo = Eva__Eval_typ.range_lower_bound r and hi = Eva__Eval_typ.range_upper_bound r in
    let rng = Ival.inject_range (Some lo) (Some hi) in
    let add cmp bnd kind a =
      if Ival.is_bottom ival || cmp ival rng >= 0 then
        Eva__Alarmset.set (Alarms.Overflow (ov, Eva_ast.to_cil_exp expr, bnd, kind)) Eva__Alarmset.True a
      else a
    in add Ival.has_smaller_max_bound hi Alarms.Upper_bound (add Ival.has_greater_min_bound lo Alarms.Lower_bound Eva__Alarmset.all)
  | _ -> Eva__Alarmset.all

let top_cval_query : (Cvalue.V.t * 'o option) Lattice_bounds.or_bottom * Eva__Alarmset.t =
  `Value (Cvalue.V.top, None), Eva__Alarmset.all

let assigned_clean_cvalue : ('loc, Cvalue.V.t) Eval.assigned -> Cvalue.V.t option = function
  | Eval.Assign cv
  | Eval.Copy (_, { Eval.v = `Value cv; initialized = true; escaping = false }) -> Some cv
  | Eval.Copy _ -> None

let default_init_var _ _ ~initialized:_ _ state = state
let default_init_var_type _ _ state = state

(* Base validity & kind classification (for model_env builders) *)

type base_validity_info =
  | BVInvalid | BVEmpty | BVKnown of Z.t * Z.t | BVUnknown of Z.t * Z.t option * Z.t | BVVariable of bool * Z.t * Z.t
type base_kind_info = BKNull | BKGlobal | BKFormal | BKLocal | BKLogic | BKAllocated | BKAbsolute

let classify_base_validity : Base.validity -> base_validity_info = function
  | Base.Invalid -> BVInvalid | Base.Empty -> BVEmpty | Base.Known (a, b) -> BVKnown (a, b)
  | Base.Unknown (a, k, b) -> BVUnknown (a, k, b) | Base.Variable v -> BVVariable (v.Base.weak, v.Base.min_alloc, v.Base.max_alloc)

let classify_base_kind : Base.t -> base_kind_info = function
  | Base.Null -> BKNull
  | Base.Var (vi, _) -> if vi.Cil_types.vglob then BKGlobal else if vi.Cil_types.vformal then BKFormal else BKLocal
  | Base.CLogic_Var _ -> BKLogic | Base.Allocated _ -> BKAllocated | Base.Absolute _ -> BKAbsolute

let make_model_env ~base_of_id ~default ~build : Z.t -> 'env = fun id ->
  match base_of_id id with None -> default | Some b -> build (classify_base_kind b) (classify_base_validity (Base.validity b)) b

(* Project-scoped State_builder helpers & Eva Domain State Datatype *)

module Make_serializable_data (T : sig type t val name : string val repr : t end) = Datatype.Make (struct
  include Datatype.Serializable_undefined
  type t = T.t
  let name = T.name and reprs = [ T.repr ] and copy = Datatype.identity
  let pretty fmt _ = Format.pp_print_string fmt T.name
end)

module Make_project_interner (H : Datatype.Hashtbl) (Info : sig val name : string val size : int end) = struct
  module Tbl = State_builder.Hashtbl (H) (Datatype.Int) (struct
    let name = Info.name ^ ".Tbl" and dependencies = [ Ast.self ] and size = Info.size
  end)
  module Counter = State_builder.Zero_ref (struct
    let name = Info.name ^ ".Counter" and dependencies = [ Ast.self ]
  end)
  let () = Ast.add_monotonic_state Tbl.self; Ast.add_monotonic_state Counter.self
  let intern_int (k : H.key) : int =
    match Tbl.find_opt k with
    | Some i -> i
    | None -> let i = Counter.get () + 1 in Counter.set i; Tbl.replace k i; i
  let intern_z (k : H.key) : Z.t = Z.of_int (intern_int k)
end

module Make_project_int_tbl (T : sig type t val name : string val repr : t val size : int end) = struct
  module Data = Make_serializable_data (T)
  include State_builder.Int_hashtbl (Data) (struct
    let name = T.name ^ ".Tbl" and dependencies = [ Ast.self ] and size = T.size
  end)
  let () = Ast.add_monotonic_state self
end

module Make_domain_state (S : sig
  type t val datatype_name : string val domain_name : string val top : t val reprs : t list
  val equal : t -> t -> bool val compare : t -> t -> int val hash : t -> int
  val copy : t -> t val pretty : Format.formatter -> t -> unit val rehash : t -> t
end) = struct
  include Datatype.Make_with_collections (struct
    include Datatype.Serializable_undefined
    type t = S.t
    let name = S.datatype_name and reprs = S.reprs and equal = S.equal and compare = S.compare
    let hash = S.hash and copy = S.copy and rehash = S.rehash and pretty = S.pretty
    let mem_project = Datatype.never_any_project
  end)
  let name = S.domain_name and top = S.top
end

(* Shared non-marshaled project-scoped mutable cache state (swaps on Project.set_current,
   clears on Project.clear / Ast.mark_as_changed / deps, fresh empty copy on Project.copy/load). *)
module Make_ephemeral_project_ref_deps (R : sig
  type t val name : string val label : string val dependencies : State.t list
  val create : unit -> t val clear : t -> unit
end) = struct
  let cell : R.t ref = ref (R.create ())
  module D = Datatype.Make (struct
    include Datatype.Undefined
    type t = R.t
    let name = R.name ^ "." ^ R.label and reprs = [ R.create () ]
    let copy _ = R.create () and pretty fmt _ = Format.pp_print_string fmt ("<" ^ R.label ^ ">")
    let mem_project = Datatype.never_any_project
  end)
  module State = State_builder.Register (D) (struct
    type t = R.t
    let create = R.create and clear = R.clear and get () = !cell and set x = cell := x
    let clear_some_projects _ _ = false
  end) (struct let name = R.name and unique_name = R.name and dependencies = R.dependencies end)
  let () = Ast.add_monotonic_state State.self
end

module Make_ephemeral_project_ref (R : sig
  type t val name : string val label : string val create : unit -> t val clear : t -> unit
end) = Make_ephemeral_project_ref_deps (struct include R let dependencies = [ Ast.self ] end)

let fresh_hook_id =
  let c = Atomic.make 0 in
  fun () -> Atomic.fetch_and_add c 1 + 1

module Make_project_ephemeron_cache (C : sig
  type key type value val name : string val equal : key -> key -> bool val hash : key -> int val initial_size : int
end) = struct
  module Cache = Ephemeron.K1.Make (struct type t = C.key let equal = C.equal and hash = C.hash end)
  module Ref = Make_ephemeral_project_ref (struct
    type t = C.value Cache.t let name = C.name and label = "Cache"
    let create () = Cache.create C.initial_size and clear = Cache.clear
  end)
  module State = Ref.State
  let find_opt k = Cache.find_opt !Ref.cell k
  let replace k v = Cache.replace !Ref.cell k v
  let clear () = Cache.clear !Ref.cell
  let memo f k = match find_opt k with Some v -> v | None -> let v = f k in replace k v; v
end

module Make_zone_cache (C : sig type value val name : string val initial_size : int end) =
  Make_project_ephemeron_cache (struct
    type key = Memory_zone.t type value = C.value
    let name = C.name and equal = Memory_zone.equal and hash = Memory_zone.hash and initial_size = C.initial_size
  end)

module Make_hptset_cache (C : sig type value val name : string val initial_size : int end) =
  Make_project_ephemeron_cache (struct
    type key = Base.Hptset.t type value = C.value
    let name = C.name and equal = Base.Hptset.equal and hash = Base.Hptset.hash and initial_size = C.initial_size
  end)

module Zone_to_core_cache = Make_zone_cache (struct
  type value = core_zone let name = "Dropin_bridge.Zone_to_core_cache" and initial_size = 2048
end)
let () = zone_to_core_default_ref := Zone_to_core_cache.memo (fun z -> zone_to_core_uncached z)

module Make_binary_cache_deps (C : sig
  type key type res val name : string val dependencies : State.t list
  val equal : key -> key -> bool val hash : key -> int val symmetric : bool val size : int
end) = struct
  type slot = Empty | Entry of C.key * C.key * C.res
  let () = assert (C.size > 0 && C.size land (C.size - 1) = 0)
  let mask = C.size - 1
  module Ref = Make_ephemeral_project_ref_deps (struct
    type t = slot array let name = C.name and label = "Arr" and dependencies = C.dependencies
    let create () = Array.make C.size Empty and clear a = Array.fill a 0 (Array.length a) Empty
  end)
  module State = Ref.State
  let slot_idx ha hb =
    let h =
      if C.symmetric then let lo, hi = if ha <= hb then ha, hb else hb, ha in (lo * 65599) lxor (hi * 17) lxor (hi lsr 12)
      else (ha * 65599) lxor (hb * 17) lxor (hb lsr 12)
    in h land mask
  let merge f a b =
    let arr = !Ref.cell and idx = slot_idx (C.hash a) (C.hash b) in
    match Array.unsafe_get arr idx with
    | Entry (a', b', r) when (C.equal a a' && C.equal b b') || (C.symmetric && C.equal a b' && C.equal b a') -> r
    | _ -> let r = f a b in Array.unsafe_set arr idx (Entry (a, b, r)); r
  let merge_idempotent_with on_eq f a b = if C.equal a b then on_eq a else merge f a b
  let merge_idempotent_ctx on_eq mk_ctx f a b = if C.equal a b then on_eq a else merge (fun x y -> f (mk_ctx x y) x y) a b
  let merge_reflexive on_true f a b = if C.equal a b then on_true else merge f a b
  let merge_reflexive_or pred on_true f a b = if C.equal a b || pred a b then on_true else merge f a b
  let clear () = let arr = !Ref.cell in Array.fill arr 0 (Array.length arr) Empty
end

module Make_binary_cache (C : sig
  type key type res val name : string val equal : key -> key -> bool val hash : key -> int val symmetric : bool val size : int
end) = Make_binary_cache_deps (struct include C let dependencies = [ Ast.self ] end)

module Make_domain_caches_narrow (S : sig
  type t type narrow_res val name : string val equal : t -> t -> bool val hash : t -> int
end) = struct
  module Inc = Make_binary_cache (struct
    type key = S.t type res = bool let name = S.name ^ ".Inc" and equal = S.equal and hash = S.hash and symmetric = false and size = 4096
  end)
  module Join = Make_binary_cache (struct
    type key = S.t type res = S.t let name = S.name ^ ".Join" and equal = S.equal and hash = S.hash and symmetric = true and size = 4096
  end)
  module Widen = Make_binary_cache (struct
    type key = S.t type res = S.t let name = S.name ^ ".Widen" and equal = S.equal and hash = S.hash and symmetric = false and size = 2048
  end)
  module Narrow = Make_binary_cache (struct
    type key = S.t type res = S.narrow_res let name = S.name ^ ".Narrow" and equal = S.equal and hash = S.hash and symmetric = true and size = 2048
  end)
  let clear_join_widen () = Join.clear (); Widen.clear ()
end

module Make_domain_caches (S : sig type t val name : string val equal : t -> t -> bool val hash : t -> int end) =
  Make_domain_caches_narrow (struct include S type narrow_res = S.t end)

(* Pure value-structural weak hash-consing over Zarith-only Rocq terms *)

let mix_pt h x = (h * 65599) lxor x

let fmix h =
  let h = h lxor (h lsr 16) in
  let h = h * 0x45d9f3b in
  h lxor (h lsr 16)

module Make_weak_val (V : sig type t val equal : t -> t -> bool val hash : t -> int val initial_size : int end) = struct
  module W = Weak.Make (V)
  let tbl = W.create V.initial_size
  let intern (v : V.t) : V.t = W.merge tbl v
end

module Make_tagged_weak (K : sig type t val equal : t -> t -> bool val hash : t -> int val initial_size : int end) = struct
  module Tbl = Weak.Make (K)
  module Tags = Ephemeron.K1.Make (struct type t = K.t let equal a b = a == b and hash = K.hash end)
  let table = Tbl.create K.initial_size and tags : int Tags.t = Tags.create K.initial_size and next_tag = ref 1
  let merge x = Tbl.merge table x
  let find_opt x = Tbl.find_opt table x
  let intern = merge
  let tag_of_nonempty canon x =
    match Tags.find_opt tags x with
    | Some id -> id
    | None ->
      let c = canon x in
      match Tags.find_opt tags c with
      | Some id -> id
      | None -> let id = !next_tag in incr next_tag; Tags.replace tags c id; id
  let tag_of x = tag_of_nonempty intern x
  let phys_eq a b = a == b
end

(* Generic weak hash-consing for HptmapVerified Patricia trees across all cores.
   Top-level non-capturing callbacks write into functor-local scratch refs so
   equal_node, mk_hash, sample_balanced, intern, and intern_rec allocate zero
   CPS closures and zero per-node tuples.  All fields are copied to locals and
   cleared before any nested N.eq / N.hash / N.intern_val / recursive call so
   re-entrancy and GC liveness stay exact (single-threaded Frama-C). *)
module Make_ptree_node_hc (N : sig
  type node
  type value
  val empty : node
  val is_empty : node -> bool
  val leaf : Z.t -> value -> node
  val branch : Z.t -> Z.t -> node -> node -> node
  val case : node -> on_empty:(unit -> 'r) -> on_leaf:(Z.t -> value -> 'r) -> on_branch:(Z.t -> Z.t -> node -> node -> 'r) -> 'r
  val eq : value -> value -> bool
  val hash : value -> int
  val intern_val : value -> value
  val size : int
end) = struct
  type pt_scratch = {
    mutable u_tag : int;
    mutable u_k : Z.t;
    mutable u_p : Z.t;
    mutable u_h : int;
    mutable u_v : N.value option;
    mutable u_l : N.node;
    mutable u_r : N.node;
  }
  let sc = { u_tag = 0; u_k = Z.zero; u_p = Z.zero; u_h = 0; u_v = None; u_l = N.empty; u_r = N.empty }
  let clear_pt_refs () =
    sc.u_v <- None; sc.u_l <- N.empty; sc.u_r <- N.empty; sc.u_k <- Z.zero; sc.u_p <- Z.zero
  let set_empty () = sc.u_tag <- 0
  let set_leaf_val k v = sc.u_tag <- 1; sc.u_k <- k; sc.u_v <- Some v
  let set_leaf_hash k v =
    let hk = Z.hash k in
    let hv = N.hash v in
    sc.u_h <- mix_pt hk hv;
    sc.u_tag <- 1
  let set_branch p m l r = sc.u_tag <- 2; sc.u_p <- p; sc.u_k <- m; sc.u_l <- l; sc.u_r <- r
  let set_branch_tag _p _m _l _r = sc.u_tag <- 2
  let rec sample_balanced b acc n =
    N.case n ~on_empty:set_empty ~on_leaf:set_leaf_hash ~on_branch:set_branch;
    match sc.u_tag with
    | 0 -> acc
    | 1 -> mix_pt acc sc.u_h
    | _ ->
      let p = sc.u_p and m = sc.u_k and l = sc.u_l and r = sc.u_r in
      sc.u_l <- N.empty; sc.u_r <- N.empty; sc.u_k <- Z.zero; sc.u_p <- Z.zero;
      let hp = Z.hash p and hm = Z.hash m in
      let acc0 = mix_pt (mix_pt acc hp) hm in
      if b <= 1 then
        sample_balanced 1 acc0 (if (hp lxor hm) land 1 = 0 then l else r)
      else
        let h = b lsr 1 in
        sample_balanced (b - h) (sample_balanced h acc0 l) r
  let mk_hash b n =
    N.case n ~on_empty:set_empty ~on_leaf:set_leaf_hash ~on_branch:set_branch;
    match sc.u_tag with
    | 0 -> 0x13579bdf
    | 1 -> fmix (mix_pt 1 sc.u_h)
    | _ ->
      let p = sc.u_p and m = sc.u_k and l = sc.u_l and r = sc.u_r in
      sc.u_l <- N.empty; sc.u_r <- N.empty; sc.u_k <- Z.zero; sc.u_p <- Z.zero;
      let hp = Z.hash p and hm = Z.hash m in
      let acc0 = mix_pt (mix_pt 2 hp) hm in
      let acc1 =
        if b <= 1 then
          sample_balanced 1 acc0 (if (hp lxor hm) land 1 = 0 then l else r)
        else
          let h = b lsr 1 in
          sample_balanced (b - h) (sample_balanced h acc0 l) r
      in
      fmix acc1
  let shallow_hash = mk_hash 1 and node_hash = mk_hash 8
  let equal_node a b =
    a == b || (
      N.case a ~on_empty:set_empty ~on_leaf:set_leaf_val ~on_branch:set_branch;
      match sc.u_tag with
      | 0 -> N.is_empty b
      | 1 ->
        let k1 = sc.u_k and ov1 = sc.u_v in
        sc.u_v <- None; sc.u_k <- Z.zero;
        N.case b ~on_empty:set_empty ~on_leaf:set_leaf_val ~on_branch:set_branch;
        if sc.u_tag <> 1 then (clear_pt_refs (); false)
        else
          let k2 = sc.u_k and ov2 = sc.u_v in
          sc.u_v <- None; sc.u_k <- Z.zero;
          (match ov1, ov2 with
           | Some v1, Some v2 -> Z.equal k1 k2 && (v1 == v2 || N.eq v1 v2)
           | _ -> false)
      | _ ->
        let p1 = sc.u_p and m1 = sc.u_k and l1 = sc.u_l and r1 = sc.u_r in
        sc.u_l <- N.empty; sc.u_r <- N.empty; sc.u_k <- Z.zero; sc.u_p <- Z.zero;
        N.case b ~on_empty:set_empty ~on_leaf:set_leaf_val ~on_branch:set_branch;
        if sc.u_tag <> 2 then (clear_pt_refs (); false)
        else
          let p2 = sc.u_p and m2 = sc.u_k and l2 = sc.u_l and r2 = sc.u_r in
          sc.u_l <- N.empty; sc.u_r <- N.empty; sc.u_k <- Z.zero; sc.u_p <- Z.zero;
          l1 == l2 && r1 == r2 && Z.equal m1 m2 && Z.equal p1 p2)
  module W = Make_tagged_weak (struct type t = N.node let equal = equal_node and hash = node_hash and initial_size = N.size end)
  let intern n =
    if N.is_empty n then N.empty
    else (
      N.case n ~on_empty:set_empty ~on_leaf:set_leaf_val ~on_branch:set_branch_tag;
      match sc.u_tag with
      | 0 -> N.empty
      | 1 ->
        let k = sc.u_k and ov = sc.u_v in
        sc.u_v <- None; sc.u_k <- Z.zero;
        (match ov with
         | Some v ->
           let v' = N.intern_val v in
           W.merge (if v' == v then n else N.leaf k v')
         | None -> W.merge n)
      | _ -> W.merge n)
  let rec intern_rec ?(rehash_val = N.intern_val) n =
    N.case n ~on_empty:set_empty ~on_leaf:set_leaf_val ~on_branch:set_branch;
    match sc.u_tag with
    | 0 -> N.empty
    | 1 ->
      let k = sc.u_k and ov = sc.u_v in
      sc.u_v <- None; sc.u_k <- Z.zero;
      (match ov with
       | Some v ->
         let v' = rehash_val v in
         W.merge (if v' == v then n else N.leaf k v')
       | None -> W.merge n)
    | _ ->
      let p = sc.u_p and m = sc.u_k and l = sc.u_l and r = sc.u_r in
      sc.u_l <- N.empty; sc.u_r <- N.empty; sc.u_k <- Z.zero; sc.u_p <- Z.zero;
      let l' = intern_rec ~rehash_val l and r' = intern_rec ~rehash_val r in
      W.merge (if l' == l && r' == r then n else N.branch p m l' r')
  let rehash_tree n = intern_rec ~rehash_val:N.intern_val n
  let tag_of n = if N.is_empty n then 0 else W.tag_of_nonempty intern n
  let tag_of_rec n = if N.is_empty n then 0 else W.tag_of_nonempty rehash_tree n
  let phys_eq = W.phys_eq
end

module Make_ptree_hc_family (P : sig
  type 'a t
  val empty : 'a t
  val is_empty : 'a t -> bool
  val leaf : Z.t -> 'a -> 'a t
  val branch : Z.t -> Z.t -> 'a t -> 'a t -> 'a t
  val case : 'a t -> on_empty:(unit -> 'r) -> on_leaf:(Z.t -> 'a -> 'r) -> on_branch:(Z.t -> Z.t -> 'a t -> 'a t -> 'r) -> 'r
end) = struct
  module Make (V : sig
    type t val eq : t -> t -> bool val hash : t -> int val intern_val : t -> t val size : int
  end) = Make_ptree_node_hc (struct
    type node = V.t P.t and value = V.t
    let empty = P.empty and is_empty = P.is_empty and leaf = P.leaf and branch = P.branch and case = P.case
    let eq = V.eq and hash = V.hash and intern_val = V.intern_val and size = V.size
  end)

  module Make_unit (Cfg : sig val size : int end) = Make (struct
    type t = unit let eq () () = true and hash () = 1 and intern_val = Fun.id and size = Cfg.size
  end)

  module Make_weak (V : sig type t val eq : t -> t -> bool val hash : t -> int val val_size : int val size : int end) = struct
    module Val_hc = Make_weak_val (struct type t = V.t let equal = V.eq and hash = V.hash and initial_size = V.val_size end)
    include Make (struct type t = V.t let eq = ( == ) and hash = V.hash and intern_val = Val_hc.intern and size = V.size end)
  end
end

module Make_ptree_hc (P : sig
  type node type value val empty : node
  val destr : node -> [ `Empty | `Leaf of Z.t * value | `Branch of Z.t * Z.t * node * node ]
  val mk_leaf : Z.t -> value -> node val mk_branch : Z.t -> Z.t -> node -> node -> node
  val intern_val : value -> value val hash_val : value -> int val val_phys_eq : value -> value -> bool val initial_size : int
end) = struct
  include Make_ptree_node_hc (struct
    type node = P.node and value = P.value
    let empty = P.empty and is_empty n = match P.destr n with `Empty -> true | _ -> false
    let leaf = P.mk_leaf and branch = P.mk_branch
    let case n ~on_empty ~on_leaf ~on_branch = match P.destr n with
      | `Empty -> on_empty () | `Leaf (k, v) -> on_leaf k v | `Branch (p, b, l, r) -> on_branch p b l r
    let eq = P.val_phys_eq and hash = P.hash_val and intern_val = P.intern_val and size = P.initial_size
  end)
  let root_hash = node_hash
end

module Make_pset_cache (S : sig
  type pset val name : string val empty : pset val add : Z.t -> pset -> pset val base_id : Base.t -> Z.t val initial_size : int
end) = struct
  module Cache = Make_hptset_cache (struct type value = S.pset let name = S.name and initial_size = S.initial_size end)
  let of_hptset (bases : Base.Hptset.t) : S.pset =
    if Base.Hptset.is_empty bases then S.empty
    else Cache.memo (fun bs -> Base.Hptset.fold (fun b acc -> S.add (S.base_id b) acc) bs S.empty) bases
end
