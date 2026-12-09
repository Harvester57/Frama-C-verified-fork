(* verified-bitwise: an Eva abstract value + domain whose bitwise offsetmap
   value transfers, reduced product with Cvalue, and memory state lattice /
   transfers are the extracted BitwiseOffsm_core
   (../../../bitwise-offsm-verified/rocq/extracted/bitwise_offsm_rocq.ml).

   This file is unverified glue. It mirrors the Frama-C plumbing of the native
   bitwise domain (Frama-C 35.0~~dev, plugins/eva/src/values/offsm_value.ml and
   plugins/eva/src/domains/offsm_domain.ml, LGPL-2.1, CEA): Eva datatype
   boilerplate, bijective Base.t <-> Z.t interning, Frama-C Cvalue.V / Ival /
   Fval / Locations conversions, and Abstractions.Hooks reduced-product wiring.
   It eliminates the catalogued Offsm_value / Offsm_domain defects (#35-#41,
   plus #17 on 0-size garbled paste):
     - #35: normalized slice split remainders inside BitwiseOffsm_core;
     - #36: indeterminate / uninitialized bits read as BitZeroOne, not BitZero;
     - #37: signed widening cast of indeterminate sign bit builds top bits;
     - #38: bitwise not on float-typed values returns sound top without crash;
     - #39: mismatched offsetmap bit-widths return Top without assert false;
     - #40: store on loc.size = `Top invalidates soundly without assert false;
     - #41: reduced product strengthens Cvalue after Shiftlt, Shiftrt, and cast;
     - #17: 0-size paste to garbled destination leaves state unchanged.
   See ./NOTES.md. *)

open Frama_c_kernel
open Lattice_bounds
open Eva
module C = Bitwise_offsm_rocq
module Alarmset = Eva__Alarmset
module Eval_typ = Eva__Eval_typ
module Abstractions = Eva__Abstractions
module Structure = Eva__Structure

let store_redundant = false

open Bottom.Operators

(* ------------------------------------------------------------------------ *)
(* Bases: bijective interning (NULL = 0, every other base >= 1)             *)
(* ------------------------------------------------------------------------ *)

let bid_tbl : int Base.Hashtbl.t = Base.Hashtbl.create 257
let bid_rev : (int, Base.t) Hashtbl.t = Hashtbl.create 257
let bid_counter = ref 0

let bid (b : Base.t) : Z.t =
  if Base.is_null b then C.base_null
  else
    match Base.Hashtbl.find_opt bid_tbl b with
    | Some i -> Z.of_int i
    | None ->
      incr bid_counter;
      Base.Hashtbl.replace bid_tbl b !bid_counter;
      Hashtbl.replace bid_rev !bid_counter b;
      Z.of_int !bid_counter

let base_of_bid (z : Z.t) : Base.t option =
  if Z.equal z C.base_null then Some Base.null
  else if Z.fits_int z then Hashtbl.find_opt bid_rev (Z.to_int z)
  else None

let sort_dedup_z (l : Z.t list) : Z.t list =
  List.sort_uniq Z.compare l

let sort_assoc_z (l : (Z.t * 'a) list) : (Z.t * 'a) list =
  List.sort (fun (k1, _) (k2, _) -> Z.compare k1 k2) l

(* ------------------------------------------------------------------------ *)
(* Model environment: Base.validity / kind / read-only                      *)
(* ------------------------------------------------------------------------ *)

let validity_of_fc : Base.validity -> C.base_validity = function
  | Base.Invalid -> C.VInvalid
  | Base.Empty -> C.VEmpty
  | Base.Known (a, b) -> C.VKnown (a, b)
  | Base.Unknown (a, k, b) ->
    let k' = match k with None -> Z.minus_one | Some m -> m in
    C.VUnknown (a, k', b)
  | Base.Variable v -> C.VVariable (v.Base.weak, v.Base.min_alloc, v.Base.max_alloc)

let base_kind_of_fc : Base.t -> C.base_kind = function
  | Base.Null -> C.BKNull
  | Base.Var (vi, _) ->
    if vi.Cil_types.vglob then C.BKGlobal
    else if vi.Cil_types.vformal then C.BKFormal
    else C.BKLocal
  | Base.CLogic_Var _ -> C.BKLogic
  | Base.Allocated _ -> C.BKAllocated
  | Base.Absolute _ -> C.BKAbsolute

let model_env : C.model_env = fun z ->
  match base_of_bid z with
  | None ->
    { C.bi_kind = C.BKGlobal; bi_validity = C.VInvalid; bi_read_only = false }
  | Some b ->
    {
      C.bi_kind = base_kind_of_fc b;
      bi_validity = validity_of_fc (Base.validity b);
      bi_read_only = Base.is_read_only b;
    }

(* ------------------------------------------------------------------------ *)
(* Conversions: Ival / Fval / Cvalue.V / Locations <-> BitwiseOffsm_core    *)
(* ------------------------------------------------------------------------ *)

let ival_in_of_ival (i : Ival.t) : C.ival_in =
  if Ival.is_bottom i then C.IBot
  else
    try
      let mn, mx, r, m = Ival.min_max_r_mod i in
      let singleton =
        match mn, mx with Some a, Some b -> Z.equal a b | _ -> false
      in
      if singleton || Z.sign m <= 0 then C.IRange (mn, mx, Z.zero, Z.one)
      else C.IRange (mn, mx, r, m)
    with _ -> C.IRange (None, None, Z.zero, Z.one)

let f32_bits_of_float (f : float) : Z.t =
  let i32 = Int32.bits_of_float f in
  let z = Z.of_int32 i32 in
  if Z.sign z < 0 then Z.add z (Z.shift_left Z.one 32) else z

let f64_bits_of_float (f : float) : Z.t =
  let i64 = Int64.bits_of_float f in
  let z = Z.of_int64 i64 in
  if Z.sign z < 0 then Z.add z (Z.shift_left Z.one 64) else z

let float_of_f32_bits (z : Z.t) : float =
  let mask = Z.pred (Z.shift_left Z.one 32) in
  let u = Z.logand z mask in
  let s =
    if Z.geq u (Z.shift_left Z.one 31) then Z.sub u (Z.shift_left Z.one 32) else u
  in
  Int32.float_of_bits (Z.to_int32 s)

let float_of_f64_bits (z : Z.t) : float =
  let mask = Z.pred (Z.shift_left Z.one 64) in
  let u = Z.logand z mask in
  let s =
    if Z.geq u (Z.shift_left Z.one 63) then Z.sub u (Z.shift_left Z.one 64) else u
  in
  Int64.float_of_bits (Z.to_int64 s)

let fval_to_core (is_f32 : bool) (fv : Fval.t) : C.fval =
  match Fval.min_and_max fv with
  | None, _ -> C.FNaN
  | Some (b, e), nan ->
    let fb = Fval.F.to_float b and fe = Fval.F.to_float e in
    if is_f32 then
      C.FItv (C.flt32_of_bits (f32_bits_of_float fb),
              C.flt32_of_bits (f32_bits_of_float fe), nan)
    else
      C.FItv (C.flt64_of_bits (f64_bits_of_float fb),
              C.flt64_of_bits (f64_bits_of_float fe), nan)

let fval_of_core (is_f32 : bool) (cf : C.fval) : Fval.t =
  match cf with
  | C.FNaN -> Fval.nan
  | C.FItv (b, e, nan) ->
    let prec = if is_f32 then Fval.Single else Fval.Double in
    let fb, fe =
      if is_f32 then
        float_of_f32_bits (C.flt32_to_bits b), float_of_f32_bits (C.flt32_to_bits e)
      else
        float_of_f64_bits (C.flt64_to_bits b), float_of_f64_bits (C.flt64_to_bits e)
    in
    Fval.inject ~nan prec (Fval.F.of_float fb) (Fval.F.of_float fe)

(* In Frama-C's Ival, Ival.is_float Ival.zero is true because integer 0 and
   IEEE-754 +0.0 share the zero representation. Exclude integer-representable
   values so integer 0 is never misclassified as a float. *)
let is_pure_float_ival (i : Ival.t) : bool =
  Ival.is_float i && not (Ival.is_int i)

let ival_to_core ?(is_f32 = false) (i : Ival.t) : C.ival =
  if Ival.is_bottom i then C.ISet []
  else if is_pure_float_ival i then
    try
      let fv = Ival.project_float i in
      if is_f32 then C.IFloat32 (fval_to_core true fv)
      else C.IFloat64 (fval_to_core false fv)
    with _ -> C.ITop C.top
  else
    match Ival.project_small_set i with
    | Some l -> C.ISet (sort_dedup_z l)
    | None ->
      try
        let mn, mx, r, m = Ival.min_max_r_mod i in
        let m' = if Z.sign m <= 0 then Z.one else m in
        let r' = if Z.sign m <= 0 then Z.zero else r in
        C.ITop { C.min = mn; max = mx; rem = r'; modu = m' }
      with _ -> C.ITop C.top

let ival_of_core (ci : C.ival) : Ival.t =
  match ci with
  | C.ISet [] -> Ival.bottom
  | C.ISet [ x ] -> Ival.inject_singleton x
  | C.ISet l ->
    List.fold_left (fun acc x -> Ival.join acc (Ival.inject_singleton x)) Ival.bottom l
  | C.IFloat32 fv -> Ival.inject_float (fval_of_core true fv)
  | C.IFloat64 fv -> Ival.inject_float (fval_of_core false fv)
  | C.ITop t ->
    let m = if Z.sign t.C.modu <= 0 then Z.one else t.C.modu in
    let r = Z.erem t.C.rem m in
    try Ival.inject_interval ~min:t.C.min ~max:t.C.max ~rem:r ~modu:m
    with _ -> Ival.inject_range t.C.min t.C.max

let cval_to_core ?(is_f32 = false) (v : Cvalue.V.t) : C.cval =
  match v with
  | Cvalue.V.Top (Base.SetLattice.Top, _) -> C.CVTop (C.BSTop, Z.zero)
  | Cvalue.V.Top (Base.SetLattice.Set s, _) ->
    let bs = Base.Hptset.fold (fun b acc -> bid b :: acc) s [] in
    C.CVTop (C.BSFin (sort_dedup_z bs), Z.zero)
  | Cvalue.V.Map _ ->
    let entries =
      Cvalue.V.fold_topset_ok
        (fun b i acc ->
           if Ival.is_bottom i then acc
           else (bid b, ival_to_core ~is_f32 i) :: acc)
        v []
    in
    C.CVMap (sort_assoc_z entries)

let cval_of_core (cv : C.cval) : Cvalue.V.t =
  match cv with
  | C.CVTop (C.BSTop, _) -> Cvalue.V.top
  | C.CVTop (C.BSFin bs, _) ->
    let s =
      List.fold_left
        (fun acc z ->
           match base_of_bid z with
           | Some b -> Base.Hptset.add b acc
           | None -> acc)
        Base.Hptset.empty bs
    in
    if Base.Hptset.is_empty s then Cvalue.V.top
    else Cvalue.V.inject_top_origin Origin.unknown s
  | C.CVMap entries ->
    List.fold_left
      (fun acc (z, iv) ->
         let i = ival_of_core iv in
         if Ival.is_bottom i then acc
         else
           match base_of_bid z with
           | Some b -> Cvalue.V.join acc (Cvalue.V.inject b i)
           | None -> Cvalue.V.top)
      Cvalue.V.bottom entries

let scalar_type_of_typ (typ : Cil_types.typ) : C.scalar_type option =
  match Eval_typ.classify_as_scalar typ with
  | Some (Eval_typ.TSInt ik) ->
    Some (C.STInt (Z.of_int ik.Eval_typ.i_bits, ik.Eval_typ.i_signed))
  | Some (Eval_typ.TSPtr ik) ->
    Some (C.STPtr (Z.of_int ik.Eval_typ.i_bits))
  | Some (Eval_typ.TSFloat Cil_types.FFloat) -> Some (C.STFloat false)
  | Some (Eval_typ.TSFloat Cil_types.FDouble) -> Some (C.STFloat true)
  | _ -> None

let scalar_type_of_eval_typ : Eval_typ.scalar_typ -> C.scalar_type option = function
  | Eval_typ.TSInt ik ->
    Some (C.STInt (Z.of_int ik.Eval_typ.i_bits, ik.Eval_typ.i_signed))
  | Eval_typ.TSPtr ik ->
    Some (C.STPtr (Z.of_int ik.Eval_typ.i_bits))
  | Eval_typ.TSFloat Cil_types.FFloat -> Some (C.STFloat false)
  | Eval_typ.TSFloat Cil_types.FDouble -> Some (C.STFloat true)
  | Eval_typ.TSFloat _ -> None

let is_bool_eval_typ : Eval_typ.scalar_typ -> bool = function
  | Eval_typ.TSInt ik -> ik.Eval_typ.i_bits = 1 && not ik.Eval_typ.i_signed
  | _ -> false

let is_f32_scalar = function
  | C.STFloat false -> true
  | _ -> false

let addr_bits_of_fc (a : Addresses.Bits.t) : C.addr_bits =
  match a with
  | Addresses.Bits.Top (Base.SetLattice.Top, _) -> C.ABTop (C.BSTop, Z.zero)
  | Addresses.Bits.Top (Base.SetLattice.Set s, _) ->
    let bs = Base.Hptset.fold (fun b acc -> bid b :: acc) s [] in
    C.ABTop (C.BSFin (sort_dedup_z bs), Z.zero)
  | Addresses.Bits.Map _ ->
    let entries =
      Addresses.Bits.fold_topset_ok
        (fun b i acc -> (bid b, ival_in_of_ival i) :: acc)
        a []
    in
    C.ABMap (sort_assoc_z entries)

let location_of_fc (loc : Locations.t) : C.location =
  let loc_size =
    match loc.Locations.size with
    | `Top -> C.STop
    | `Value z -> C.SValue z
  in
  { C.loc_addr = addr_bits_of_fc loc.Locations.addr; loc_size }

let is_single_slice = function
  | [ _ ] -> true
  | _ -> false

(* ------------------------------------------------------------------------ *)
(* Deterministic structural comparisons, hashes, and pretty-printing        *)
(* ------------------------------------------------------------------------ *)

let compare_opt_z a b =
  match a, b with
  | None, None -> 0
  | None, Some _ -> -1
  | Some _, None -> 1
  | Some x, Some y -> Z.compare x y

let compare_v_scalar a b =
  match a, b with
  | C.VBot, C.VBot -> 0
  | C.VBot, _ -> -1
  | _, C.VBot -> 1
  | C.VZero, C.VZero -> 0
  | C.VZero, _ -> -1
  | _, C.VZero -> 1
  | C.VTop, C.VTop -> 0
  | C.VTop, _ -> -1
  | _, C.VTop -> 1
  | C.VInt (mn1, mx1, r1, m1), C.VInt (mn2, mx2, r2, m2) ->
    let c = compare_opt_z mn1 mn2 in
    if c <> 0 then c
    else
      let c = compare_opt_z mx1 mx2 in
      if c <> 0 then c
      else
        let c = Z.compare r1 r2 in
        if c <> 0 then c else Z.compare m1 m2

let compare_vou (a : C.v_or_uninit) (b : C.v_or_uninit) =
  let c = Bool.compare a.C.vou_flags.C.v_init b.C.vou_flags.C.v_init in
  if c <> 0 then c
  else
    let c = Bool.compare a.C.vou_flags.C.v_esc b.C.vou_flags.C.v_esc in
    if c <> 0 then c
    else compare_v_scalar a.C.vou_val b.C.vou_val

let compare_slice (a : C.slice) (b : C.slice) =
  let c = Z.compare a.C.sl_lo b.C.sl_lo in
  if c <> 0 then c
  else
    let c = Z.compare a.C.sl_hi b.C.sl_hi in
    if c <> 0 then c
    else
      let c = Z.compare a.C.sl_rem b.C.sl_rem in
      if c <> 0 then c
      else
        let c = Z.compare a.C.sl_modu b.C.sl_modu in
        if c <> 0 then c else compare_vou a.C.sl_val b.C.sl_val

let compare_offsm (a : C.offsetmap) (b : C.offsetmap) =
  List.compare compare_slice a b

let compare_offsm_or_top a b =
  match a, b with
  | C.Top, C.Top -> 0
  | C.O _, C.Top -> -1
  | C.Top, C.O _ -> 1
  | C.O x, C.O y -> compare_offsm x y

let hash_vou (v : C.v_or_uninit) =
  let sv =
    match v.C.vou_val with
    | C.VBot -> 1
    | C.VZero -> 2
    | C.VTop -> 3
    | C.VInt (mn, mx, r, m) ->
      Hashtbl.hash (Option.map Z.hash mn, Option.map Z.hash mx, Z.hash r, Z.hash m)
  in
  Hashtbl.hash (v.C.vou_flags.C.v_init, v.C.vou_flags.C.v_esc, sv)

let hash_slice_clean (s : C.slice) =
  Hashtbl.hash (Z.hash s.C.sl_lo, Z.hash s.C.sl_hi, Z.hash s.C.sl_rem,
                Z.hash s.C.sl_modu, hash_vou s.C.sl_val)

let hash_offsm (o : C.offsetmap) =
  List.fold_left (fun acc s -> acc * 65599 + hash_slice_clean s) 17 o

let hash_offsm_or_top = function
  | C.Top -> 7895
  | C.O o -> 31 * hash_offsm o + 3

(* ------------------------------------------------------------------------ *)
(* Weak hash-consing for offsetmap leaves and Patricia tree nodes           *)
(* ------------------------------------------------------------------------ *)

let phys_eq (a : 'a) (b : 'a) : bool = a == b

let equal_offsm (a : C.offsetmap) (b : C.offsetmap) =
  a == b || compare_offsm a b = 0

module Weak_offsm = Weak.Make (struct
  type t = C.offsetmap
  let equal = equal_offsm
  let hash = hash_offsm
end)

let offsm_tbl = Weak_offsm.create 4096

let intern_offsm (o : C.offsetmap) : C.offsetmap =
  match o with
  | [] -> []
  | _ -> Weak_offsm.merge offsm_tbl o

let intern_offsm_or_top = function
  | C.Top -> C.Top
  | C.O o -> C.O (intern_offsm o)

let mix_hash h x = (h * 65599) lxor x

let root_tree_hash = function
  | C.Empty -> 0x13579bdf
  | C.Leaf (k, v) -> mix_hash (mix_hash 1 (Z.hash k)) (hash_offsm v)
  | C.Branch (p, b, _, _) -> mix_hash (mix_hash 2 (Z.hash p)) (Z.hash b)

let node_tree_hash = function
  | C.Empty -> 0x13579bdf
  | C.Leaf (k, v) -> mix_hash (mix_hash 1 (Z.hash k)) (hash_offsm v)
  | C.Branch (p, b, l, r) ->
    mix_hash
      (mix_hash (mix_hash (mix_hash 2 (Z.hash p)) (Z.hash b)) (root_tree_hash l))
      (root_tree_hash r)

module Weak_tree = Weak.Make (struct
  type t = C.offsetmap C.ptree

  let equal a b =
    if a == b then true
    else
      match a, b with
      | C.Empty, C.Empty -> true
      | C.Leaf (k1, v1), C.Leaf (k2, v2) ->
        v1 == v2 && Z.equal k1 k2
      | C.Branch (p1, b1, l1, r1), C.Branch (p2, b2, l2, r2) ->
        l1 == l2 && r1 == r2 && Z.equal b1 b2 && Z.equal p1 p2
      | _, _ -> false

  let hash = node_tree_hash
end)

module Tree_tag_map = Ephemeron.K1.Make (struct
  type t = C.offsetmap C.ptree
  let equal a b = a == b
  let hash = node_tree_hash
end)

let tree_tbl = Weak_tree.create 8192
let tree_tags : int Tree_tag_map.t = Tree_tag_map.create 8192
let next_tree_tag = ref 1

let intern_tree (node : C.offsetmap C.ptree) : C.offsetmap C.ptree =
  match node with
  | C.Empty -> C.Empty
  | C.Leaf (k, v) ->
    let v' = intern_offsm v in
    let probe = if v' == v then node else C.Leaf (k, v') in
    Weak_tree.merge tree_tbl probe
  | C.Branch _ ->
    Weak_tree.merge tree_tbl node

let tree_tag (node : C.offsetmap C.ptree) : int =
  match node with
  | C.Empty -> 0
  | _ ->
    match Tree_tag_map.find_opt tree_tags node with
    | Some id -> id
    | None ->
      let c = intern_tree node in
      match Tree_tag_map.find_opt tree_tags c with
      | Some id -> id
      | None ->
        let id = !next_tree_tag in
        incr next_tree_tag;
        Tree_tag_map.replace tree_tags c id;
        id

module Pset_cache = Ephemeron.K1.Make (struct
  type t = Base.Hptset.t
  let equal = Base.Hptset.equal
  let hash = Base.Hptset.hash
end)

let pset_cache : C.pset Pset_cache.t = Pset_cache.create 1024

let pset_of_hptset (bases : Base.Hptset.t) : C.pset =
  if Base.Hptset.is_empty bases then C.ps_empty
  else
    match Pset_cache.find_opt pset_cache bases with
    | Some ps -> ps
    | None ->
      let ps =
        Base.Hptset.fold (fun b acc -> C.ps_add (bid b) acc) bases C.ps_empty
      in
      Pset_cache.replace pset_cache bases ps;
      ps

let pretty_vou fmt (v : C.v_or_uninit) =
  match v.C.vou_val with
  | C.VBot -> Format.pp_print_string fmt "INDET"
  | C.VZero -> Format.pp_print_string fmt "0"
  | C.VTop -> Format.pp_print_string fmt "[--..--]"
  | C.VInt (mn, mx, r, m) ->
    let opt = function None -> "--" | Some z -> Z.to_string z in
    if Z.equal m Z.one then
      Format.fprintf fmt "[%s..%s]" (opt mn) (opt mx)
    else
      Format.fprintf fmt "[%s..%s],%s%%%s" (opt mn) (opt mx) (Z.to_string r) (Z.to_string m)

let pretty_slice fmt (s : C.slice) =
  Format.fprintf fmt "[%s..%s] -> %a"
    (Z.to_string s.C.sl_lo) (Z.to_string s.C.sl_hi) pretty_vou s.C.sl_val

let pretty_offsm fmt (o : C.offsetmap) =
  Format.fprintf fmt "@[<hov 2>{%a}@]"
    (Format.pp_print_list ~pp_sep:(fun fmt () -> Format.fprintf fmt ";@ ") pretty_slice) o

let pretty_offsm_or_top fmt = function
  | C.Top -> Format.pp_print_string fmt "TopO"
  | C.O o -> Format.fprintf fmt "O %a" pretty_offsm o

let equal_state (a : C.bw_state) (b : C.bw_state) =
  if a == b then true
  else
    match a, b with
    | C.BWBottom, C.BWBottom | C.BWTop, C.BWTop -> true
    | C.BWMap ma, C.BWMap mb -> ma == mb
    | _, _ -> false

let compare_state (a : C.bw_state) (b : C.bw_state) =
  if a == b then 0
  else
    match a, b with
    | C.BWBottom, C.BWBottom -> 0
    | C.BWBottom, _ -> -1
    | _, C.BWBottom -> 1
    | C.BWTop, C.BWTop -> 0
    | C.BWTop, _ -> 1
    | _, C.BWTop -> -1
    | C.BWMap ma, C.BWMap mb ->
      if ma == mb then 0 else Int.compare (tree_tag ma) (tree_tag mb)

let hash_state = function
  | C.BWBottom -> 11
  | C.BWTop -> 23
  | C.BWMap m -> 37 + tree_tag m * 65599

let pretty_state fmt = function
  | C.BWBottom -> Format.pp_print_string fmt "BOTTOM"
  | C.BWTop -> Format.pp_print_string fmt "TOP"
  | C.BWMap C.Empty -> Format.pp_print_string fmt "EMPTY"
  | C.BWMap m ->
    Format.fprintf fmt "@[<v>%a@]"
      (Format.pp_print_list
         ~pp_sep:Format.pp_print_cut
         (fun fmt (k, o) ->
            let name =
              match base_of_bid k with
              | Some b -> Format.asprintf "%a" Base.pretty b
              | None -> "#" ^ Z.to_string k
            in
            Format.fprintf fmt "%s -> %a" name pretty_offsm o))
      (C.pt_to_list m)

(* ------------------------------------------------------------------------ *)
(* Verified bitwise abstract value (Abstract_value.Leaf)                    *)
(* ------------------------------------------------------------------------ *)

module Datatype_Verified_Offsm = Datatype.Make_with_collections (struct
  type t = C.offsm_or_top
  let name = "Verified_bitwise.offsm_or_top"
  let rehash = Datatype.identity
  let structural_descr = Structural_descr.t_abstract
  let reprs = [ C.Top; C.O [] ]
  let compare = compare_offsm_or_top
  let equal a b =
    a == b
    ||
    match a, b with
    | C.Top, C.Top -> true
    | C.O x, C.O y -> equal_offsm x y
    | _, _ -> false
  let hash = hash_offsm_or_top
  let copy = Datatype.identity
  let pretty = pretty_offsm_or_top
  let mem_project = Datatype.never_any_project
end)

let le () = Machine.little_endian ()

module Verified_Offsm :
  Abstract_value.Leaf with type t = C.offsm_or_top and type context = unit
= struct
  include Datatype_Verified_Offsm

  type context = unit
  let context = Abstract_context.Leaf (module Unit_context)
  let key = Structure.Key_Value.create_key "verified_bitwise_offsm"

  let pretty_typ _typ fmt v = pretty fmt v

  let top = C.api_ov_top
  let is_included a b =
    if a == b then true
    else
      match a, b with
      | _, C.Top -> true
      | C.O x, C.O y when x == y -> true
      | _ -> C.api_ov_is_included a b

  let join a b =
    if a == b then a
    else
      match a, b with
      | C.Top, _ | _, C.Top -> C.Top
      | C.O x, C.O y when x == y -> a
      | _ -> intern_offsm_or_top (C.api_ov_join a b)

  let narrow a b =
    if a == b then `Value a
    else
      match a, b with
      | C.O x, C.O y when x == y -> `Value a
      | _ ->
        match C.api_ov_narrow (le ()) a b with
        | C.Bottom -> `Bottom
        | C.Value v -> `Value (intern_offsm_or_top v)

  let zero = C.Top
  let top_int = C.Top

  let inject_int typ i =
    try
      let size = Z.of_int (Cil.bitsSizeOf typ) in
      if Z.sign size <= 0 then C.Top
      else C.O (intern_offsm (C.api_ov_inject size (C.vou_singleton i)))
    with Cil.SizeOfError _ -> C.Top

  let assume_non_zero v = `Unknown v
  let assume_bounded _ _ v = `Unknown v
  let assume_not_nan ~assume_finite:_ _ v = `Unknown v
  let assume_pointer v = `Unknown v
  let assume_aligned _ v = `Unknown v
  let assume_comparable _ v1 v2 = `Unknown (v1, v2)

  let constant _context e _c =
    if store_redundant then
      match Eva_ast.fold_to_integer e with
      | Some i -> inject_int e.Eva_ast.typ i
      | None -> C.Top
    else C.Top

  let resolve_functions _ = `Top, true
  let replace_base _substitution v = v

  let forward_unop _context _typ op o =
    let res =
      match op with
      | Eva_ast.BNot -> intern_offsm_or_top (C.api_ov_forward_unop C.BwBNot o)
      | Eva_ast.Neg | Eva_ast.LNot -> C.Top
    in
    `Value res

  let forward_binop _context _typ op o1 o2 =
    let res =
      match op with
      | Eva_ast.BAnd ->
        intern_offsm_or_top (C.api_ov_forward_binop (le ()) C.BwBAnd o1 o2)
      | Eva_ast.BOr ->
        intern_offsm_or_top (C.api_ov_forward_binop (le ()) C.BwBOr o1 o2)
      | Eva_ast.BXor ->
        intern_offsm_or_top (C.api_ov_forward_binop (le ()) C.BwBXor o1 o2)
      | _ -> C.Top
    in
    `Value res

  let backward_binop _context ~input_type:_ ~resulting_type:_
      _op ~left:_ ~right:_ ~result:_ =
    `Value (None, None)

  let backward_unop _context ~typ_arg:_ _unop ~arg:_ ~res:_ = `Value None

  let backward_cast _context ~src_typ:_ ~dst_typ:_ ~src_val:_ ~dst_val:_ =
    `Value None

  let rewrap_integer _context _range o = o

  let forward_cast _context ~src_type ~dst_type o =
    match o, scalar_type_of_eval_typ src_type, scalar_type_of_eval_typ dst_type with
    | C.O m, Some (C.STInt (old_sz, signed)), Some (C.STInt (new_sz, _))
      when is_bool_eval_typ dst_type ->
      `Value (intern_offsm_or_top (C.api_ov_bool_cast_fixed (le ()) old_sz new_sz signed m))
    | C.O _, Some st_src, Some st_dst ->
      `Value (intern_offsm_or_top (C.api_ov_forward_cast (le ()) st_src st_dst o))
    | _ -> `Value C.Top
end

(* ------------------------------------------------------------------------ *)
(* Reduced product hook: CVal <-> Verified_Offsm                            *)
(* Fixes #35-#39 and #41 (strengthens Cvalue after BNot/BAnd/BOr/BXor,      *)
(* Shiftlt/Shiftrt, and forward_cast).                                      *)
(* ------------------------------------------------------------------------ *)

let narrow_cval_from_core (orig : Cvalue.V.t) (cv : C.cval) =
  let v_from_core = cval_of_core cv in
  let narrowed = Cvalue.V.narrow orig v_from_core in
  if Cvalue.V.is_bottom narrowed then `Bottom else `Value narrowed

let to_offsm_for_cval (st : C.scalar_type) (v : Cvalue.V.t) (o : C.offsm_or_top) :
    C.offsm_or_top =
  match o with
  | C.O _ -> o
  | C.Top ->
    (* If v is a singleton float, construct its exact IEEE-754 bit offsetmap
       via the verified float-bits helper so bitwise/reinterpretation stays sound. *)
    (try
       let iv = Cvalue.V.project_ival v in
       if is_pure_float_ival iv then
         match Fval.min_and_max (Ival.project_float iv) with
         | Some (b, e), false when Fval.F.equal b e ->
           let f = Fval.F.to_float b in
           (match st with
            | C.STFloat false -> C.api_ov_float32_bits_to_offsm (f32_bits_of_float f)
            | C.STFloat true -> C.api_ov_float64_bits_to_offsm (f64_bits_of_float f)
            | _ -> C.api_ov_to_offsm st (cval_to_core ~is_f32:(is_f32_scalar st) v) C.Top)
         | _ -> C.api_ov_to_offsm st (cval_to_core ~is_f32:(is_f32_scalar st) v) C.Top
       else
         C.api_ov_to_offsm st (cval_to_core ~is_f32:(is_f32_scalar st) v) C.Top
     with _ ->
       C.api_ov_to_offsm st (cval_to_core ~is_f32:(is_f32_scalar st) v) C.Top)

let () =
  Abstractions.Hooks.register @@ fun (module Abstraction) ->
  let module Val = Abstraction.Val in
  match Val.get Main_values.CVal.key, Val.get Verified_Offsm.key with
  | None, _ | _, None -> (module Abstraction)
  | Some get_cvalue, Some get_offsm ->
    let module Value = struct
      include Abstraction.Val

      let set_cvalue = set Main_values.CVal.key
      let set_offsm = set Verified_Offsm.key

      let strengthen_v_with_st st t =
        match get_offsm t with
        | C.Top -> `Value t
        | C.O _ as o ->
          let orig = get_cvalue t in
          let cv = cval_to_core ~is_f32:(is_f32_scalar st) orig in
          let cv' = C.api_ov_strengthen_v (le ()) st cv o in
          let* v' = narrow_cval_from_core orig cv' in
          `Value (set_cvalue v' t)

      let forward_unop context typ op t =
        match op, scalar_type_of_typ typ with
        | Eva_ast.BNot, Some st ->
          let v = get_cvalue t in
          let o = to_offsm_for_cval st v (get_offsm t) in
          let p = { C.pv_cval = cval_to_core ~is_f32:(is_f32_scalar st) v; pv_offsm = o } in
          let p' = C.api_ov_reduced_unop (le ()) st C.BwBNot p in
          (* Call native forward_unop safely: if Cvalue holds a Float (#38),
             native Cvalue.V.bitwise_signed_not can crash on unpatched kernels,
             so guard float inputs cleanly using the verified core result. *)
          let is_float_val =
            try is_pure_float_ival (Cvalue.V.project_ival v) with _ -> false
          in
          if is_float_val then
            let v' = cval_of_core p'.C.pv_cval in
            `Value (set_offsm p'.C.pv_offsm (set_cvalue v' t))
          else
            let t1 = set_offsm o t in
            let* res = forward_unop context typ op t1 in
            let* v' = narrow_cval_from_core (get_cvalue res) p'.C.pv_cval in
            `Value (set_offsm p'.C.pv_offsm (set_cvalue v' res))
        | _ -> forward_unop context typ op t

      let forward_binop context typ op l r =
        let bw_op =
          match op with
          | Eva_ast.BAnd -> Some C.BwBAnd
          | Eva_ast.BOr -> Some C.BwBOr
          | Eva_ast.BXor -> Some C.BwBXor
          | Eva_ast.Shiftlt -> Some C.BwShiftlt
          | Eva_ast.Shiftrt -> Some C.BwShiftrt
          | _ -> None
        in
        match bw_op, scalar_type_of_typ typ with
        | Some bop, Some st ->
          let lv = get_cvalue l and rv = get_cvalue r in
          let lo = to_offsm_for_cval st lv (get_offsm l) in
          let ro =
            match bop with
            | C.BwShiftlt | C.BwShiftrt -> get_offsm r
            | _ -> to_offsm_for_cval st rv (get_offsm r)
          in
          let l1 = set_offsm lo l and r1 = set_offsm ro r in
          let* res = forward_binop context typ op l1 r1 in
          let is_f32 = is_f32_scalar st in
          let p1 = { C.pv_cval = cval_to_core ~is_f32 lv; pv_offsm = lo } in
          let p2 = { C.pv_cval = cval_to_core ~is_f32 rv; pv_offsm = ro } in
          let cv_res = cval_to_core ~is_f32 (get_cvalue res) in
          let p' = C.api_ov_reduced_binop (le ()) st bop p1 p2 cv_res in
          (match bop with
           | C.BwShiftlt ->
             (* Under Eva's Abstract_value.S protocol, CVal.forward_binop
                returns the unwrapped mathematical left-shift x * 2^s; modular
                wrapping occurs later in rewrap_integer (or truncation in
                handle_integer_overflow for signed overflow). Keep the
                unwrapped CVal here and attach the wrapped bitwise offsetmap so
                rewrap_integer strengthens CVal after wrapping. *)
             `Value (set_offsm p'.C.pv_offsm res)
           | _ ->
             let* v' = narrow_cval_from_core (get_cvalue res) p'.C.pv_cval in
             `Value (set_offsm p'.C.pv_offsm (set_cvalue v' res)))
        | _ -> forward_binop context typ op l r

      let rewrap_integer context range t =
        let res = rewrap_integer context range t in
        let w = Z.of_int range.Eval_typ.i_bits in
        match get_offsm res with
        | C.O m when Z.equal (C.om_size m) w ->
          let st = C.STInt (w, range.Eval_typ.i_signed) in
          (match strengthen_v_with_st st res with
           | `Value res' -> res'
           | `Bottom -> res)
        | _ -> res

      let forward_cast context ~src_type ~dst_type t =
        let* res = forward_cast context ~src_type ~dst_type t in
        match scalar_type_of_eval_typ src_type, scalar_type_of_eval_typ dst_type with
        | Some st_src, Some st_dst ->
          (match get_offsm t with
           | C.Top -> `Value res
           | C.O _ as o ->
             if is_bool_eval_typ dst_type then
               strengthen_v_with_st st_dst res
             else
               let p = {
                 C.pv_cval = cval_to_core ~is_f32:(is_f32_scalar st_src) (get_cvalue t);
                 pv_offsm = o;
               } in
               let cv_res = cval_to_core ~is_f32:(is_f32_scalar st_dst) (get_cvalue res) in
               let p' = C.api_ov_reduced_cast (le ()) st_src st_dst p cv_res in
               let* v' = narrow_cval_from_core (get_cvalue res) p'.C.pv_cval in
               `Value (set_offsm p'.C.pv_offsm (set_cvalue v' res)))
        | _ -> `Value res
    end in
    (module struct
      include Abstraction
      module Val = Value
    end)

(* ------------------------------------------------------------------------ *)
(* Verified bitwise memory domain (Abstract_domain.Leaf)                    *)
(* ------------------------------------------------------------------------ *)

module State_Datatype = Datatype.Make_with_collections (struct
  type t = C.bw_state
  let name = "Verified_bitwise.state"
  let rehash = Datatype.identity
  let structural_descr = Structural_descr.t_abstract
  let reprs = [ C.api_bw_empty; C.api_bw_top; C.api_bw_bottom ]
  let compare = compare_state
  let equal = equal_state
  let hash = hash_state
  let copy = Datatype.identity
  let pretty = pretty_state
  let mem_project = Datatype.never_any_project
end)

module Memory = struct
  include State_Datatype

  let name = "verified-bitwise"

  let top = C.api_bw_top

  let is_included a b =
    if a == b then true
    else C.bw_is_included_hc phys_eq phys_eq model_env a b

  let join a b =
    if a == b then a
    else C.bw_join_hc intern_tree phys_eq phys_eq model_env a b

  let widen _kf _stmt a b =
    if a == b then a
    else C.bw_widen_hc intern_tree phys_eq phys_eq model_env a b

  let narrow a _b = `Value a
end

module Domain :
  Abstract_domain.Leaf
    with type state = C.bw_state
     and type value = C.offsm_or_top
     and type location = Precise_locs.precise_location
= struct
  type value = C.offsm_or_top
  type state = C.bw_state
  type location = Precise_locs.precise_location
  type origin

  let value_dependencies = Abstract_value.Leaf (module Verified_Offsm)
  let location_dependencies = Main_locations.ploc

  include (Memory : sig
    include Datatype.S_with_collections with type t = state
    include Abstract_domain.Lattice with type state := state
  end)

  include Domain_builder.Complete (Memory)

  let empty () = C.api_bw_empty

  let enter_scope _kind vars state =
    match state with
    | C.BWBottom | C.BWTop | C.BWMap C.Empty -> state
    | _ ->
      let ids = List.map (fun vi -> bid (Base.of_varinfo vi)) vars in
      C.bw_enter_scope_hc intern_tree ids state

  let leave_scope _kf vars state =
    match state with
    | C.BWBottom | C.BWTop | C.BWMap C.Empty -> state
    | _ ->
      let ids = List.map (fun vi -> bid (Base.of_varinfo vi)) vars in
      C.bw_leave_scope_hc intern_tree ids state

  let kill_loc (loc : Locations.t) (state : state) : state =
    match state with
    | C.BWBottom | C.BWTop -> state
    | _ ->
      C.bw_kill_hc intern_tree model_env (le ()) (location_of_fc loc) state

  let update _valuation st = `Value st

  let store_loc (loc : Locations.t) (state : state) (v : value) =
    let v' =
      match v with
      | C.Top -> C.Top
      | C.O o ->
        if not store_redundant && is_single_slice o then C.Top
        else C.O (intern_offsm o)
    in
    let cloc = location_of_fc loc in
    let state' = C.bw_store_hc intern_tree model_env (le ()) true cloc v' state in
    match state' with
    | C.BWBottom -> `Bottom
    | _ -> `Value state'

  let generic_assign lv assigned_val state =
    let loc = Precise_locs.imprecise_location lv.Eval.lloc in
    let v =
      match Eval.value_assigned assigned_val with
      | `Value v -> v
      | `Bottom -> C.Top
    in
    store_loc loc state v

  let assign ~pos:_ lv _e assignment _valuation state =
    generic_assign lv assignment state

  let assume ~pos:_ _ _ _ state = `Value state

  let start_call ~pos:_ call _recursion _valuation state =
    let bind acc arg =
      let* st = acc in
      let vi = arg.Eval.formal in
      let loc =
        Locations.make
          (Addresses.Bits.inject (Base.of_varinfo vi) Ival.zero)
          (Bit_utils.sizeof vi.Cil_types.vtype)
      in
      let v =
        match Eval.value_assigned arg.Eval.avalue with
        | `Value v -> v
        | `Bottom -> C.Top
      in
      store_loc loc st v
    in
    List.fold_left bind (`Value state) call.Eval.arguments

  let finalize_call ~pos:_ _call _recursion ~pre:_ ~post = `Value post

  let show_expr _valuation _state _fmt _expr = ()

  let extract_expr ~oracle:_ _context _state _expr =
    `Value (C.Top, None), Alarmset.all

  let extract_lval ~oracle:_ _context state lv locs =
    let res =
      if (not store_redundant
          && (match state with C.BWTop | C.BWMap C.Empty -> true | _ -> false))
         || Main_locations.PLoc.is_volatile locs
         || Ast_types.C.is_volatile lv.Eva_ast.typ
         || not (Ast_types.C.is_scalar lv.Eva_ast.typ)
      then `Value (C.Top, None)
      else
        let aux_loc loc acc =
          let v =
            match C.api_bw_extract_lval model_env (le ()) state (location_of_fc loc) with
            | C.Top -> C.Top
            | C.O o ->
              if not store_redundant && is_single_slice o then C.Top
              else C.O (intern_offsm o)
          in
          Bottom.join Verified_Offsm.join acc (`Value v)
        in
        Precise_locs.fold aux_loc locs `Bottom >>-: fun v -> v, None
    in
    res, Alarmset.all

  (* Memexec *)
  let relate _bases _state = Base.SetLattice.empty

  let filter bases state =
    match state with
    | C.BWBottom | C.BWTop | C.BWMap C.Empty -> state
    | C.BWMap _ ->
      C.bw_filter_shape_hc intern_tree (pset_of_hptset bases) state

  let project = filter

  let overwrite bases ~on:state ~by =
    match state, by with
    | C.BWBottom, _ | _, C.BWBottom -> C.BWBottom
    | C.BWTop, _ | _, C.BWTop -> C.BWTop
    | C.BWMap C.Empty, _ -> by
    | C.BWMap _, C.BWMap _ ->
      C.bw_overwrite_hc intern_tree phys_eq (pset_of_hptset bases) state by

  let reuse bases ~current_input ~previous_output =
    overwrite bases ~on:current_input ~by:previous_output

  let initialize_variable_using_type _ _ state = state
  let initialize_variable _ _ ~initialized:_ _ state = state

  let logic_assign _assign location state =
    let loc = Precise_locs.imprecise_location location in
    kill_loc loc state
end

let registered =
  let name = "verified-bitwise"
  and descr =
    "Rocq-verified bitwise offsetmap domain (BitwiseOffsm_core)."
  in
  Eva.Domain.register ~name ~descr ~priority:6 (module Domain)
