(* verified-symbolic-locs: thin Eva domain adapter backed by HptmapVerified-based
   SymbolicLocs_core + SymLocsCexp (../../../symbolic-locs-verified/rocq/extracted/)
   with weak hash-consed Patricia trees and O(1) (==) subtree sharing.
   Eliminates defects #57-#61. See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Symbolic_locs_core_rocq
module B = Dropin_bridge
module V = Cvalue.V
module Alarmset = Eva__Alarmset
module Deps = Eva__Eva_ast_deps.PreciseDepsOf

let debug = Sys.getenv_opt "SYMLOCS_DBG" = Some "1"
let ( let* ) = Stdlib.Option.bind
let sc () = Z.of_int (Int_set.get_small_cardinal ())

(* Zero-allocation weak hash-consing over SymbolicLocs_core Patricia trees *)
let aval_eq a b = C.aval_eqb a b
let zone_eq a b = C.zone_eqb a b
let bkt_val_eq (a : (C.sym_expr * C.cval) list) b = a == b || C.bkt_eqb aval_eq a b
let bkt_zone_eq (a : (C.sym_expr * C.zone) list) b = a == b || C.bkt_eqb zone_eq a b
let bkt_bmap_eq (a : C.sym_expr list) b = a == b || C.klist_eqb a b
let hash_fval = function C.FNaN -> 7 | C.FItv (lo, hi, n) -> B.mix3 (Int64.hash (Int64.bits_of_float lo)) (Int64.hash (Int64.bits_of_float hi)) (B.hash_bool n)
let hash_ival = function C.ISet l -> B.hash_list Z.hash 11 l | C.IFloat32 f -> B.mix 12 (hash_fval f) | C.IFloat64 f -> B.mix 13 (hash_fval f) | C.ITop i -> B.hash_bounds (i.C.min, i.C.max, i.C.rem, i.C.modu)
let hash_bset = function C.BSTop -> 1 | C.BSFin l -> B.hash_list Z.hash 3 l
let hash_cval = function C.CVTop (bs, o) -> B.mix3 17 (hash_bset bs) (Z.hash o) | C.CVMap m -> B.hash_list (fun (b, iv) -> B.mix (Z.hash b) (hash_ival iv)) 19 m
let hash_itvs = function C.IItvBot -> 1 | C.IItvTop -> 2 | C.IItvList l -> B.hash_list (fun (a, b) -> B.mix (Z.hash a) (Z.hash b)) 3 l
let hash_zone = function C.ZTop (bs, o) -> B.mix3 23 (hash_bset bs) (Z.hash o) | C.ZMap m -> B.hash_list (fun (b, ivs) -> B.mix (Z.hash b) (hash_itvs ivs)) 29 m
let hash_sym_expr k = Z.to_int (C.sym_expr_hash k)
let hash_val_bkt l = B.hash_list (fun (k, v) -> B.mix_pt (hash_sym_expr k) (hash_cval v)) 17 l
let hash_zone_bkt l = B.hash_list (fun (k, z) -> B.mix_pt (hash_sym_expr k) (hash_zone z)) 19 l
let hash_bkt l = B.hash_list hash_sym_expr 23 l

let rec pt_sample_hash hv b acc = function
  | C.Empty -> acc | C.Leaf (k, v) -> B.mix_pt (B.mix_pt acc (Z.hash k)) (hv v)
  | C.Branch (p, m, l, r) -> if b <= 1 then B.mix_pt (B.mix_pt acc (Z.hash p)) (Z.hash m) else let h = b lsr 1 in pt_sample_hash hv (b - h) (pt_sample_hash hv h acc l) r
let pt_node_hash hv = function
  | C.Empty -> 0x13579bdf | C.Leaf (k, v) -> B.mix_pt (B.mix_pt 1 (Z.hash k)) (hv v)
  | C.Branch (p, b, l, r) -> B.mix_pt (B.mix_pt (B.mix_pt 2 (Z.hash p)) (Z.hash b)) (pt_sample_hash hv 4 (pt_sample_hash hv 4 17 l) r)
let pt_node_equal a b = a == b || match a, b with
  | C.Empty, C.Empty -> true | C.Leaf (k1, v1), C.Leaf (k2, v2) -> v1 == v2 && Z.equal k1 k2
  | C.Branch (p1, b1, l1, r1), C.Branch (p2, b2, l2, r2) -> l1 == l2 && r1 == r2 && Z.equal b1 b2 && Z.equal p1 p2 | _ -> false
let rec pt_intern_rec rv merge = function
  | C.Empty -> C.Empty | C.Leaf (k, v) as n -> let v' = rv v in merge (if v' == v then n else C.Leaf (k, v'))
  | C.Branch (p, b, l, r) as n -> let l' = pt_intern_rec rv merge l and r' = pt_intern_rec rv merge r in merge (if l' == l && r' == r then n else C.Branch (p, b, l', r'))

module Val_bkt_hc = B.Make_weak_val (struct type t = (C.sym_expr * C.cval) list let equal = bkt_val_eq let hash = hash_val_bkt let initial_size = 4096 end)
module Zone_bkt_hc = B.Make_weak_val (struct type t = (C.sym_expr * C.zone) list let equal = bkt_zone_eq let hash = hash_zone_bkt let initial_size = 4096 end)
module Bmap_bkt_hc = B.Make_weak_val (struct type t = C.sym_expr list let equal = bkt_bmap_eq let hash = hash_bkt let initial_size = 4096 end)
module Val_hc = B.Make_ptree_hc_fast (struct
  type node = C.cval C.kmap type value = (C.sym_expr * C.cval) list
  let empty = C.Empty let is_empty = function C.Empty -> true | _ -> false
  let equal_node = pt_node_equal let hash_node = pt_node_hash hash_val_bkt let intern_rec_with = pt_intern_rec let initial_size = 8192
  let intern_leaf_val = function C.Leaf (k, v) as n -> let v' = Val_bkt_hc.intern v in if v' == v then n else C.Leaf (k, v') | n -> n
end)
module Zone_hc = B.Make_ptree_hc_fast (struct
  type node = C.zone C.kmap type value = (C.sym_expr * C.zone) list
  let empty = C.Empty let is_empty = function C.Empty -> true | _ -> false
  let equal_node = pt_node_equal let hash_node = pt_node_hash hash_zone_bkt let intern_rec_with = pt_intern_rec let initial_size = 8192
  let intern_leaf_val = function C.Leaf (k, v) as n -> let v' = Zone_bkt_hc.intern v in if v' == v then n else C.Leaf (k, v') | n -> n
end)
module Bmap_hc = B.Make_ptree_hc_fast (struct
  type node = C.bmap type value = C.sym_expr list
  let empty = C.Empty let is_empty = function C.Empty -> true | _ -> false
  let equal_node = pt_node_equal let hash_node = pt_node_hash hash_bkt let intern_rec_with = pt_intern_rec let initial_size = 8192
  let intern_leaf_val = function C.Leaf (k, v) as n -> let v' = Bmap_bkt_hc.intern v in if v' == v then n else C.Leaf (k, v') | n -> n
end)

let hc : C.sl_hc_hooks = {
  C.slhc_intern_val = Val_hc.intern; slhc_fast_eq_val = Val_hc.phys_eq; slhc_val_eq_val = bkt_val_eq;
  slhc_intern_zone = Zone_hc.intern; slhc_fast_eq_zone = Zone_hc.phys_eq; slhc_val_eq_zone = bkt_zone_eq;
  slhc_intern_bmap = Bmap_hc.intern; slhc_fast_eq_bmap = Bmap_hc.phys_eq; slhc_val_eq_bmap = bkt_bmap_eq;
}

(* ------------------------------------------------------------------------ *)
(* Pure Eva AST -> SymLocsCexp raw syntax marshaling                        *)
(* ------------------------------------------------------------------------ *)

let bytes_size (t : Cil_types.typ) : Z.t option =
  try Some (Z.of_int (Cil.bytesSizeOf t)) with Cil.SizeOfError _ -> None

let pointee (t : Cil_types.typ) : Cil_types.typ option =
  match Ast_types.C.unroll_node t with Cil_types.TPtr t' -> Some t' | _ -> None

let raw_typ_of_typ (t : Cil_types.typ) : C.sl_raw_typ =
  match Ast_types.C.unroll_node t with
  | Cil_types.TInt Cil_types.IBool -> C.SRTInt (Z.one, false, true)
  | Cil_types.TInt ik | Cil_types.TEnum { Cil_types.ekind = ik; _ } ->
    C.SRTInt (Z.of_int (Cil.bitsSizeOfInt ik), Cil.isSigned ik, false)
  | Cil_types.TFloat (Cil_types.FFloat | Cil_types.FFloat32) -> C.SRTFloat false
  | Cil_types.TFloat (Cil_types.FDouble | Cil_types.FFloat64) -> C.SRTFloat true
  | Cil_types.TPtr t' -> C.SRTPtr (bytes_size t')
  | _ -> C.SRTOther

let fkind_of_typ (t : Cil_types.typ) : bool option =
  match Ast_types.C.unroll_node t with
  | Cil_types.TFloat (Cil_types.FFloat | Cil_types.FFloat32) -> Some false
  | Cil_types.TFloat (Cil_types.FDouble | Cil_types.FFloat64) -> Some true
  | _ -> None

let raw_binop_of (op : Eva_ast.binop) (e1 : Eva_ast.exp) : C.sl_raw_binop =
  match op with
  | Eva_ast.PlusA -> C.SRBPlusA | Eva_ast.MinusA -> C.SRBMinusA | Eva_ast.Mult -> C.SRBMult
  | Eva_ast.Div -> C.SRBDiv | Eva_ast.Mod -> C.SRBMod
  | Eva_ast.BAnd -> C.SRBBAnd | Eva_ast.BOr -> C.SRBBOr | Eva_ast.BXor -> C.SRBBXor
  | Eva_ast.Lt -> C.SRBLt | Eva_ast.Gt -> C.SRBGt | Eva_ast.Le -> C.SRBLe | Eva_ast.Ge -> C.SRBGe
  | Eva_ast.Eq -> C.SRBEq | Eva_ast.Ne -> C.SRBNe
  | Eva_ast.PlusPI -> C.SRBPlusPI (Stdlib.Option.bind (pointee e1.Eva_ast.typ) bytes_size)
  | Eva_ast.MinusPI -> C.SRBMinusPI (Stdlib.Option.bind (pointee e1.Eva_ast.typ) bytes_size)
  | _ -> C.SRBOther

let rec raw_of_exp tag_lv (e : Eva_ast.exp) : C.sl_cexp =
  match e.Eva_ast.node with
  | Eva_ast.Const (Eva_ast.CInt64 (z, Cil_types.IBool, _)) -> C.SCEConstInt (z, Z.one, false)
  | Eva_ast.Const (Eva_ast.CInt64 (z, ik, _)) -> C.SCEConstInt (z, Z.of_int (Cil.bitsSizeOfInt ik), Cil.isSigned ik)
  | Eva_ast.Const (Eva_ast.CReal (f, (Cil_types.FDouble | Cil_types.FFloat64), _)) ->
    C.SCEConstFloat (B.f64_bits_of_float_u f, true, true)
  | Eva_ast.Const (Eva_ast.CReal (f, (Cil_types.FFloat | Cil_types.FFloat32), _)) ->
    C.SCEConstFloat (B.f32_bits_of_float f, false, B.single_exact f)
  | Eva_ast.Const (Eva_ast.CEnum (_, e1)) -> raw_of_exp tag_lv e1
  | Eva_ast.Const _ | Eva_ast.SizeOfArray _ -> C.SCEOther
  | Eva_ast.Lval lv -> C.SCELval (tag_lv (Some e) lv, raw_of_lval tag_lv lv)
  | Eva_ast.UnOp (op, e1, t) ->
    let rop = match op with Eva_ast.Neg -> C.SRUNeg | Eva_ast.BNot -> C.SRUBNot | Eva_ast.LNot -> C.SRULNot in
    C.SCEUnOp (rop, raw_of_exp tag_lv e1, raw_typ_of_typ t)
  | Eva_ast.BinOp (op, e1, e2, t) ->
    C.SCEBinOp (raw_binop_of op e1, raw_of_exp tag_lv e1, raw_of_exp tag_lv e2, raw_typ_of_typ t)
  | Eva_ast.CastE (t, e1) -> C.SCECast (raw_typ_of_typ t, raw_of_exp tag_lv e1)
  | Eva_ast.AddrOf lv | Eva_ast.StartOf lv -> C.SCEAddrOf (raw_of_lval tag_lv lv)

and raw_of_offset tag_lv (typ : Cil_types.typ) : Eva_ast.offset -> C.sl_coffset = function
  | Eva_ast.NoOffset -> C.SCONoOffset
  | Eva_ast.Field (f, rest) ->
    let bits = try Some (Z.of_int (fst (Cil.fieldBitsOffset f))) with Cil.SizeOfError _ -> None in
    C.SCOField (f.Cil_types.fbitfield <> None, bits, raw_of_offset tag_lv f.Cil_types.ftype rest)
  | Eva_ast.Index (i, rest) ->
    match Ast_types.C.unroll_node typ with
    | Cil_types.TArray (elt, _) ->
      C.SCOIndex (raw_of_exp tag_lv i, bytes_size elt, raw_of_offset tag_lv elt rest)
    | _ -> C.SCOIndex (C.SCEOther, None, C.SCONoOffset)

and raw_of_lval tag_lv (lv : Eva_ast.lval) : C.sl_clval =
  let host, off = lv.Eva_ast.node and rty = raw_typ_of_typ lv.Eva_ast.typ in
  let lvol = Ast_types.C.is_volatile lv.Eva_ast.typ in
  match host with
  | Eva_ast.Var vi ->
    C.SCLVar (B.bijective_bid_vi vi, rty, lvol || Ast_types.C.is_volatile vi.Cil_types.vtype,
              raw_of_offset tag_lv vi.Cil_types.vtype off)
  | Eva_ast.Mem e ->
    match pointee e.Eva_ast.typ with
    | Some pt -> C.SCLMem (raw_of_exp tag_lv e, true, rty, lvol, raw_of_offset tag_lv pt off)
    | None -> C.SCLMem (C.SCEOther, false, rty, lvol, C.SCONoOffset)

let no_tag _ _ = Z.zero

(* ------------------------------------------------------------------------ *)
(* Cvalue.V & Memory_zone <-> SymbolicLocs_core                             *)
(* ------------------------------------------------------------------------ *)

let fval_of (dbl : bool) (f : Fval.t) : C.fval option =
  match Fval.min_and_max f with
  | None, true -> Some C.FNaN | None, false -> None
  | Some (lo, hi), nan ->
    let lo = Fval.F.to_float lo and hi = Fval.F.to_float hi in
    if dbl || (B.single_exact lo && B.single_exact hi) then Some (C.FItv (lo, hi, nan)) else None

let ival_of (fk : bool option) ~(null : bool) (iv : Ival.t) : C.ival option =
  if Ival.is_bottom iv then Some (C.ISet [])
  else match Ival.project_int_val iv with
    | Some _ ->
      (match Ival.project_small_set iv with
       | Some l ->
         let l = B.sort_dedup_z l in
         if Z.leq (Z.of_int (List.length l)) (sc ()) then Some (C.ISet l) else None
       | None ->
         let mn, mx, rem, modu = Ival.min_max_r_mod iv in
         Some (C.ITop { C.min = mn; max = mx; rem; modu }))
    | None ->
      if not null then None else
        let* dbl = fk in
        let* fv = fval_of dbl (Ival.project_float iv) in
        Some (if dbl then C.IFloat64 fv else C.IFloat32 fv)

let fval_back (k : Fval.kind) : C.fval -> Ival.t option = function
  | C.FNaN -> Some (Ival.inject_float Fval.nan)
  | C.FItv (lo, hi, nan) ->
    if Float.is_nan lo || Float.is_nan hi then None
    else
      let flo = Fval.F.of_float lo and fhi = Fval.F.of_float hi in
      let ok = k <> Fval.Single || (B.single_exact lo && B.single_exact hi) in
      if Fval.F.compare flo fhi > 0 || not ok then None
      else Some (Ival.inject_float (Fval.inject ~nan k flo fhi))

let ival_back : C.ival -> Ival.t option = function
  | C.ISet l -> Some (List.fold_left (fun acc z -> Ival.join acc (Ival.inject_singleton z)) Ival.bottom l)
  | C.ITop { C.min; max; rem; modu } ->
    if Z.gt modu Z.zero && Z.leq Z.zero rem && Z.lt rem modu then Some (Ival.inject_interval ~min ~max ~rem ~modu) else None
  | C.IFloat64 fv -> fval_back Fval.Double fv
  | C.IFloat32 fv -> fval_back Fval.Single fv

let v_back : C.cval -> V.t option = function
  | C.CVTop _ -> None
  | C.CVMap m ->
    List.fold_left (fun acc (b, iv) ->
      let* acc = acc in let* base = B.base_of_bijective_bid b in let* ival = ival_back iv in
      Some (if Ival.is_bottom ival then acc else V.add base ival acc)) (Some V.bottom) m

let cval_of_v (fk : bool option) (v : V.t) : C.cval option =
  let raw = match v with
    | V.Top (Base.SetLattice.Top, _) -> Some (C.CVTop (C.BSTop, Z.zero))
    | V.Top (Base.SetLattice.Set s, _) ->
      let ids = List.filter (fun z -> Z.gt z Z.zero) (B.bijective_bids_of_hptset s) in
      Some (C.CVTop (C.BSFin (B.sort_dedup_z ids), Z.zero))
    | V.Map _ ->
      let* entries = V.fold_topset_ok (fun b iv acc ->
        let* acc = acc in let* civ = ival_of fk ~null:(Base.is_null b) iv in
        match civ with C.ISet [] -> Some acc | _ -> Some ((B.bijective_bid b, civ) :: acc)) v (Some []) in
      Some (C.CVMap (B.sort_assoc_z entries))
  in
  let* cv = raw in
  match cv with
  | C.CVTop _ -> Some cv
  | C.CVMap _ -> match v_back cv with Some v' when V.equal v v' -> Some cv | _ -> None

module ZoneMemo = B.Make_project_ephemeron_cache (struct
  type key = Memory_zone.t type value = C.zone
  let name = "Verified_symbolic_locs.ZoneMemo" let equal = Memory_zone.equal let hash = Memory_zone.hash let initial_size = 2048
end)
let zone_of_mz_uncached = function
  | Memory_zone.Top (Base.SetLattice.Top, _) -> C.api_zone_top
  | Memory_zone.Top (Base.SetLattice.Set s, _) -> C.api_zone_of_bit_entries (List.map (fun b -> (b, None)) (B.bijective_bids_of_hptset s))
  | Memory_zone.Map _ as z ->
    C.api_zone_of_bit_entries (Memory_zone.fold_i (fun b itvs acc ->
      (B.bijective_bid b, if Int_Intervals.is_top itvs then None else Some (Int_Intervals.project_set itvs)) :: acc) z [])
let zone_of_mz = ZoneMemo.memo zone_of_mz_uncached

(* ------------------------------------------------------------------------ *)
(* O(1) hash-consed Datatype & pretty-printing                              *)
(* ------------------------------------------------------------------------ *)

let rec pp_sym fmt = function
  | C.EConstInt (v, _, _) -> Format.pp_print_string fmt (Z.to_string v)
  | C.EConstFloat (b, d) -> Format.fprintf fmt "0x%s%s" (Z.format "%x" b) (if d then "" else "f")
  | C.ELVar (v, _, _) -> B.pretty_bijective_bid fmt v
  | C.ELMem (p, _, _) -> Format.fprintf fmt "*(%a)" pp_sym p
  | C.EAddrOf lv -> Format.fprintf fmt "&%a" pp_sym lv
  | C.EUnOp (_, e1, _) -> Format.fprintf fmt "unop(%a)" pp_sym e1
  | C.EBinOp (_, e1, e2, _) -> Format.fprintf fmt "(%a op %a)" pp_sym e1 pp_sym e2
  | C.ECast (_, e1) -> Format.fprintf fmt "(cast)%a" pp_sym e1

let equal_state (a : C.sl_state) (b : C.sl_state) =
  a == b || (a.C.sl_values == b.C.sl_values && a.C.sl_zones == b.C.sl_zones)

let compare_state (a : C.sl_state) (b : C.sl_state) =
  if equal_state a b then 0
  else let c = Int.compare (Val_hc.tag_of a.C.sl_values) (Val_hc.tag_of b.C.sl_values) in
       if c <> 0 then c else Int.compare (Zone_hc.tag_of a.C.sl_zones) (Zone_hc.tag_of b.C.sl_zones)

let hash_state (s : C.sl_state) = B.mix_pt (Val_hc.tag_of s.C.sl_values) (Zone_hc.tag_of s.C.sl_zones)
let rehash_state (s : C.sl_state) : C.sl_state =
  { C.sl_values = Val_hc.intern_rec ~rehash_val:Val_bkt_hc.intern s.C.sl_values;
    sl_zones = Zone_hc.intern_rec ~rehash_val:Zone_bkt_hc.intern s.C.sl_zones;
    sl_deps = Bmap_hc.intern_rec ~rehash_val:Bmap_bkt_hc.intern s.C.sl_deps;
    sl_syn = Bmap_hc.intern_rec ~rehash_val:Bmap_bkt_hc.intern s.C.sl_syn }

module State = struct
  include Datatype.Make_with_collections (struct
    include Datatype.Serializable_undefined
    type t = C.sl_state
    let name = "Verified_symbolic_locs.State"
    let reprs = [ C.api_top ]
    let compare = compare_state let equal = equal_state let hash = hash_state
    let copy = Datatype.identity let rehash = rehash_state
    let pretty fmt s =
      Format.fprintf fmt "@[<v>%a@]"
        (Format.pp_print_list (fun f (k, cv) ->
           let pp_v f cv = match v_back cv with Some v -> V.pretty f v | None -> Format.pp_print_string f "<top>" in
           Format.fprintf f "%a -> %a" pp_sym k pp_v cv))
        (C.api_values_sorted s)
  end)
  let name = "verified-symbolic-locs"
  let top = C.api_top
end

(* ------------------------------------------------------------------------ *)
(* Eva valuation entries & Domain                                           *)
(* ------------------------------------------------------------------------ *)

let lower_cexp_tagged tag_lv e = C.api_lower_cexp_tagged (raw_of_exp tag_lv e)
let sym_expr_eq a b = C.api_sym_expr_eqb a b
let is_interesting_exp imprecise_loc imprecise_val k = C.api_interesting_exp imprecise_loc imprecise_val k
let make_val_entry k cv z = C.api_entry k cv z

let entries (valuation : (V.t, Precise_locs.precise_location, 'o) Abstract_domain.valuation) : C.val_entry list =
  let get_locs lv = valuation.Abstract_domain.find_loc_def lv in
  let aux e (r : (V.t, 'o) Eval.record_val) acc =
    match r.Eval.reductness, r.Eval.value.Eval.v, r.Eval.value.Eval.initialized, r.Eval.value.Eval.escaping with
    | (Eval.Created | Eval.Reduced), `Value v, true, false ->
      let tags : (int, Eva_ast.exp option * Eva_ast.lval) Hashtbl.t = Hashtbl.create 8 in
      let next_id = ref 0 in
      let tag_lv eo lv = incr next_id; Hashtbl.replace tags !next_id (eo, lv); Z.of_int !next_id in
      (match lower_cexp_tagged tag_lv e with
       | None -> acc
       | Some (k, recs) ->
         let lookup s =
           Stdlib.Option.bind (List.find_opt (fun (s', _) -> sym_expr_eq s s') recs)
             (fun (_, id) -> Hashtbl.find_opt tags (Z.to_int id))
         in
         let imprecise_loc s = match lookup s with
           | Some (_, lv) -> not (Precise_locs.cardinal_zero_or_one (get_locs lv)) | None -> false in
         let imprecise_val s = match lookup s with
           | Some (Some e1, _) ->
             (match valuation.Abstract_domain.find e1 with
              | `Top -> true
              | `Value r1 -> match r1.Eval.value.Eval.v with `Bottom -> false | `Value v1 -> not (V.cardinal_zero_or_one v1))
           | _ -> false in
         if not (is_interesting_exp imprecise_loc imprecise_val k) then acc
         else match cval_of_v (fkind_of_typ e.Eva_ast.typ) v with
           | None -> acc
           | Some cv -> make_val_entry k cv (zone_of_mz (Deps.zone_of_exp get_locs e)) :: acc)
    | _ -> acc
  in
  List.rev (valuation.Abstract_domain.fold aux [])

let rec_bases (r : Eval.recursion) : Z.t list =
  List.concat_map (fun (v, v') -> [ B.bijective_bid_vi v; B.bijective_bid_vi v' ]) r.Eval.substitution
  @ B.bijective_bids_of_vis r.Eval.withdrawal @ B.bijective_bids_of_hptset r.Eval.base_withdrawal

let top_query = `Value (V.top, None), Alarmset.all

(* Eva's answer to a query: the value with no alarm when the core knows it,
   otherwise no information ([top_query]). *)
let query_result (o : V.t option) =
  match o with Some v -> `Value (v, None), Alarmset.none | None -> top_query

module Caches = B.Make_domain_caches (struct
  type t = C.sl_state let name = "Verified_symbolic_locs" let equal = equal_state let hash = hash_state
end)
let cached_sc = ref (-1)
let ensure_sc_caches () =
  let cur = Int_set.get_small_cardinal () in if cur <> !cached_sc then (cached_sc := cur; Caches.clear_join_widen ())

module Domain = struct
  include State
  include Domain_builder.Complete (State)
  type nonrec state = State.t and value = V.t and location = Precise_locs.precise_location and origin
  let value_dependencies = Main_values.cval and location_dependencies = Main_locations.ploc
  let top = C.api_top and empty () = C.api_empty
  let is_included a b = Caches.Inc.merge_reflexive true (C.api_is_included_hc hc) a b
  let join a b = ensure_sc_caches (); Caches.Join.merge_idempotent_with Fun.id (C.api_join_hc_fast hc equal_state (sc ())) a b
  let widen _kf _stmt a b = ensure_sc_caches (); Caches.Widen.merge (C.api_widen_hc_fast hc equal_state (sc ()) []) a b
  let narrow a b = B.to_value (C.api_narrow a b)
  let initialize_variable _ _ ~initialized:_ _ state = state
  let initialize_variable_using_type _ _ state = state
  let relate _ _ = Base.SetLattice.empty and project _ _ = C.api_top
  let query_key k_opt state = query_result (Stdlib.Option.bind (C.api_extract_opt k_opt state) v_back)
  let extract_expr ~oracle:_ _ state expr =
    query_key (if state.C.sl_values == C.Empty then None else C.api_lower_cexp (raw_of_exp no_tag expr)) state
  let extract_lval ~oracle:_ _ state lv _ =
    query_key (if state.C.sl_values == C.Empty then None else C.api_lower_clval (raw_of_lval no_tag lv)) state
  let update valuation state = B.to_value (C.api_update_hc hc (entries valuation) state)
  let assume ~pos:_ _ _ valuation state = B.to_value (C.api_assume_hc hc (entries valuation) state)

  let assign ~pos:_ (lv : location Eval.left_value) _expr (v : (location, value) Eval.assigned) valuation state =
    let ents = entries valuation in
    let get_locs lv = valuation.Abstract_domain.find_loc_def lv in
    let loc = Precise_locs.imprecise_location lv.Eval.lloc in
    let z_lv = zone_of_mz (Locations.enumerate_valid_bits Locations.Read loc) in
    let volatile = valuation.Abstract_domain.is_volatile (`Lval lv.Eval.lval)
    and scalar = Ast_types.C.is_scalar lv.Eval.lval.Eva_ast.typ
    and exact = Locations.cardinal_zero_or_one loc in
    let raw = match v with
      | Eval.Assign v -> Some v
      | Eval.Copy (_, fv) ->
        match fv.Eval.v, fv.Eval.initialized, fv.Eval.escaping with `Value v, true, false -> Some v | _ -> None in
    let k_opt = C.api_lower_clval (raw_of_lval no_tag lv.Eval.lval) in
    let z_ind = if k_opt = None then C.api_zone_bottom else zone_of_mz (Deps.indirect_zone_of_lval get_locs lv.Eval.lval) in
    let ov = Stdlib.Option.bind k_opt (fun k -> Stdlib.Option.bind raw (cval_of_v (C.api_expr_fkind k))) in
    let res = C.api_assign_lval_hc hc ents k_opt z_lv z_ind ov exact volatile scalar state in
    if debug then Format.eprintf "DBG assign state=%a@." State.pretty res;
    B.to_value res

  let start_call ~pos:_ _ recursion valuation state =
    B.to_value (C.api_start_call_hc hc (entries valuation) (Option.map rec_bases recursion) state)
  let finalize_call ~pos:_ _ recursion ~pre:_ ~post =
    B.to_value (C.api_finalize_call_hc hc (Option.map rec_bases recursion) post)
  let enter_scope _ vars state = C.api_enter_scope_hc hc (B.bijective_bids_of_vis vars) state
  let leave_scope _ vars state = C.api_leave_scope_hc hc (B.bijective_bids_of_vis vars) state

  let logic_assign assigns location state =
    let loc = Precise_locs.imprecise_location location in
    let is_free = match assigns with Some (Eval.Frees _, _) -> true | _ -> false in
    let free_bases =
      if not is_free then None
      else match loc.Locations.addr with
        | Addresses.Bits.Top _ -> None
        | Addresses.Bits.Map _ -> Some (Addresses.Bits.fold_bases (fun b acc -> B.bijective_bid b :: acc) loc.Locations.addr []) in
    let z = if is_free then C.api_zone_bottom else zone_of_mz (Locations.enumerate_valid_bits Locations.Read loc) in
    C.api_logic_assign_dispatch_hc hc is_free free_bases z state

  let filter bases state = C.api_filter_hc hc (B.bijective_bids_of_hptset bases) state
  let reuse bases ~current_input ~previous_output =
    C.api_reuse_hc hc (B.bijective_bids_of_hptset bases) current_input previous_output
  let overwrite bases ~on ~by:_ = C.api_overwrite_hc hc (B.bijective_bids_of_hptset bases) on
end

let registered =
  Eva.Domain.register ~name:"verified-symbolic-locs"
    ~descr:"Symbolic locations domain whose state, lattice, invalidation, \
            transfer functions and Mem_exec hooks are the extracted, \
            Rocq-verified SymbolicLocs_core on HptmapVerified."
    ~priority:9 (module Domain)
