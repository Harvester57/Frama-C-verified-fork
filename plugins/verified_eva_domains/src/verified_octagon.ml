(* verified-octagon: thin Eva domain adapter delegating relational diamond/
   octagon state, HptmapVerified Patricia maps, lattice, saturation, bit-level
   vdeps/modified tracking with incremental reverse index, C-expression
   rewriting & overflow/downcast/pointer-scaling guards (#10), self-indirect
   assignment invalidation (#9), Ne evaluation, and recursive copy-base
   reversion (#32) to the extracted, Rocq-verified Octagons_core
   (../../../octagons-verified/rocq/extracted/). Shared Ival/Fval/Zone
   marshaling and structural helpers live in Dropin_bridge. See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Octagons_core_rocq
module G = Dropin_glue
module B = Dropin_bridge
module Alarmset = Eva__Alarmset
module Eval_typ = Eva__Eval_typ
module Parameters = Eva__Parameters
module Self = Eva__Self
module PreciseDepsOf = Eva__Eva_ast_deps.PreciseDepsOf

let saturate_octagons = true
let infer_intervals = true
let intraprocedural () = not (Parameters.OctagonCall.get ())

(* Variables: deterministic bijective interning into C.var_id (Z.t) *)

type ovar = OVar of Cil_types.varinfo | OInt of Cil_types.varinfo | OStartOf of Cil_types.varinfo | OLval of Eva_ast.lval

module Lval_id = B.Make_project_interner (Eva_ast.Lval.Hashtbl) (struct let name = "Verified_octagon.Lval_id" let size = 257 end)
module Var_rev = B.Make_project_int_tbl (struct
  type t = ovar let name = "Verified_octagon.Var_rev" let repr = OVar (List.hd Cil_datatype.Varinfo.reprs) let size = 257
end)

let vid (v : ovar) : C.var_id =
  let id =
    match v with
    | OVar vi -> 4 * vi.Cil_types.vid
    | OInt vi -> 4 * vi.Cil_types.vid + 1
    | OStartOf vi -> 4 * vi.Cil_types.vid + 2
    | OLval lv -> 4 * Lval_id.intern_int lv + 3
  in
  if not (Var_rev.mem id) then Var_rev.replace id v;
  Z.of_int id

let var_of_vid z = if Z.fits_int z then Var_rev.find_opt (Z.to_int z) else None
let make_lval_var (lv : Eva_ast.lval) = match lv.Eva_ast.node with Eva_ast.Var vi, Eva_ast.NoOffset -> OVar vi | _ -> OLval lv
let typ_kind t = match Ast_types.C.unroll_node t with Cil_types.TFloat _ -> C.VKFloat | _ -> C.VKInt
let var_kind = function OVar vi -> typ_kind vi.Cil_types.vtype | OInt _ | OStartOf _ -> C.VKInt | OLval lv -> typ_kind lv.Eva_ast.typ
let var_lval = function OVar vi -> Some (Eva_ast.Build.var vi) | OLval lv -> Some lv | OInt _ | OStartOf _ -> None

let pp_vid fmt z =
  match var_of_vid z with
  | Some (OVar vi | OStartOf vi) -> Printer.pp_varinfo fmt vi
  | Some (OInt vi) -> Format.fprintf fmt "(integer)%a" Printer.pp_varinfo vi
  | Some (OLval lv) -> Eva_ast.Lval.pretty fmt lv
  | None -> Format.fprintf fmt "#v%s" (Z.to_string z)

(* Marshaling via Dropin_bridge: Ival <-> C.oct_val and Memory_zone -> C.oct_mzone *)

let ov_of_or_bottom = function C.Value t -> Some (C.OVInt t) | C.Bottom -> None

let ov_of_int_bounds (b : B.int_bounds) : C.oct_val option =
  match b.B.ib_min, b.B.ib_max with
  | Some a, Some c when Z.equal a c -> Some (C.api_ov_singleton_int a)
  | _ -> ov_of_or_bottom (C.make_or_bottom b.B.ib_min b.B.ib_max b.B.ib_rem b.B.ib_modu)

let oct_val_of_ival (kind : C.var_kind) (iv : Ival.t) : C.oct_val option =
  if Ival.is_bottom iv then None
  else match kind with
    | C.VKInt ->
      (match B.ival_to_bounds iv with
       | None -> Some C.api_ov_top_int
       | Some b -> ov_of_int_bounds b)
    | C.VKFloat ->
      (match B.ival_to_fval_bits iv with
       | None -> None | Some B.FBNaN -> Some (C.OVFloat C.FNaN)
       | Some (B.FBItv (lo, hi, nan)) -> Some (C.OVFloat (C.FItv (B.bits_to_float lo, B.bits_to_float hi, nan))))

let ival_of_oct_val = function
  | C.OVInt t -> B.bounds_to_ival { B.ib_min = t.C.min; ib_max = t.C.max; ib_rem = t.C.rem; ib_modu = t.C.modu }
  | C.OVFloat C.FNaN -> Ival.inject_float Fval.nan
  | C.OVFloat (C.FItv (lo, hi, nan)) -> Ival.inject_float (B.bits_to_fval (B.FBItv (B.float_to_bits lo, B.float_to_bits hi, nan)))

(* Weak hash-consing for HptmapVerified Patricia tree nodes: allocation-free
   O(1) bounded leaf-sampling hash, O(1) Branch equality via ( == ), and lazy
   Ephemeron.K1 tags allocated only when State.compare/hash asks for a tag. *)
module Make_ptree_hc (V : sig type t val equal : t -> t -> bool val hash : t -> int end) = struct
  let rec sample_hash budget acc = function
    | C.Empty -> acc | C.Leaf (k, v) -> B.mix3 acc (Z.hash k) (V.hash v)
    | C.Branch (p, m, l, r) -> if budget <= 1 then B.mix3 acc (Z.hash p) (Z.hash m) else let h = budget lsr 1 in sample_hash (budget - h) (sample_hash h acc l) r
  let mk_hash b = function
    | C.Empty -> 0x13579bdf | C.Leaf (k, v) -> B.mix3 1 (Z.hash k) (V.hash v)
    | C.Branch (p, m, l, r) -> B.mix (B.mix3 2 (Z.hash p) (Z.hash m)) (sample_hash b (sample_hash b 17 l) r)
  let shallow_hash = mk_hash 1 and node_hash = mk_hash 2
  let node_equal a b = a == b || match a, b with
    | C.Empty, C.Empty -> true | C.Leaf (k1, v1), C.Leaf (k2, v2) -> Z.equal k1 k2 && (v1 == v2 || V.equal v1 v2)
    | C.Branch (p1, m1, l1, r1), C.Branch (p2, m2, l2, r2) -> l1 == l2 && r1 == r2 && Z.equal m1 m2 && Z.equal p1 p2 | _ -> false
  module Tbl = Weak.Make (struct type t = V.t C.ptree let equal = node_equal let hash = node_hash end)
  module Tags = Ephemeron.K1.Make (struct type t = V.t C.ptree let equal = ( == ) let hash = node_hash end)
  let tbl = Tbl.create 8192 and tags : int Tags.t = Tags.create 8192 and next_id = ref 1
  let intern = function C.Empty -> C.Empty | t -> Tbl.merge tbl t
  let rec intern_rec ?(rehash_val = fun v -> v) = function
    | C.Empty -> C.Empty
    | C.Leaf (k, v) as t -> let v' = rehash_val v in Tbl.merge tbl (if v' == v then t else C.Leaf (k, v'))
    | C.Branch (p, m, l, r) as t -> let l' = intern_rec ~rehash_val l and r' = intern_rec ~rehash_val r in Tbl.merge tbl (if l' == l && r' == r then t else C.Branch (p, m, l', r'))
  let tag_of = function
    | C.Empty -> 0
    | t -> match Tags.find_opt tags t with Some id -> id | None ->
      let t' = intern t in
      match Tags.find_opt tags t' with Some id -> id | None -> let id = !next_id in incr next_id; Tags.replace tags t' id; id
end

let hash_ov = function
  | C.OVInt i -> B.mix4 (B.hash_z_opt i.C.min) (B.hash_z_opt i.C.max) (Z.hash i.C.rem) (Z.hash i.C.modu)
  | C.OVFloat C.FNaN -> 7
  | C.OVFloat (C.FItv (l, h, n)) -> B.mix3 (Int64.hash (Int64.bits_of_float l)) (Int64.hash (Int64.bits_of_float h)) (B.hash_bool n)
let hash_br = B.hash_opt (B.hash_list (fun (x, y) -> B.mix (Z.hash x) (Z.hash y)) 3)
let ov_eq a b = a == b || C.api_ov_eqb a b
let diam_eq a b = a == b || C.api_diamond_eqb a b
let br_eq a b = a == b || C.api_bit_ranges_eqb a b

module Row_hc = Make_ptree_hc (struct type t = C.diamond let equal = diam_eq let hash d = B.mix (hash_ov d.C.d_add) (hash_ov d.C.d_sub) end)
module Oct_hc = Make_ptree_hc (struct type t = C.oct_row let equal = ( == ) let hash = Row_hc.shallow_hash end)
module Itv_hc = Make_ptree_hc (struct type t = C.oct_val let equal = ov_eq let hash = hash_ov end)
module Omz_hc = Make_ptree_hc (struct type t = C.bit_ranges let equal = br_eq let hash = hash_br end)

let mzone_equal a b = a == b || match a, b with C.OMZTop, C.OMZTop -> true | C.OMZMap m1, C.OMZMap m2 -> m1 == m2 | _ -> false
let mzone_hash = function C.OMZTop -> -1 | C.OMZMap m -> Omz_hc.shallow_hash m
let mzone_tag = function C.OMZTop -> -1 | C.OMZMap m -> Omz_hc.tag_of m
let vdep_eq a b = a == b || (Z.equal a.C.vd_var b.C.vd_var && mzone_equal a.C.vd_data b.C.vd_data && mzone_equal a.C.vd_indirect b.C.vd_indirect)

module Vdep_hc = Make_ptree_hc (struct
  type t = C.oct_vdep let equal = vdep_eq
  let hash d = B.mix3 (Z.hash d.C.vd_var) (mzone_hash d.C.vd_data) (mzone_hash d.C.vd_indirect)
end)

(* Parametric Rocq-verified hooks: unconditional ( == ) for O(1) subtree skip.
   Pset/Pmap (os_rels, os_deps, oes_rev) are never compared in eq_state, so
   Fun.id avoids weak-table churn while preserving persistent ( == ) sharing. *)
let hooks : C.oct_hc_hooks =
  C.api_mk_oct_hc_hooks Row_hc.intern ( == ) diam_eq Oct_hc.intern ( == ) Itv_hc.intern ( == ) ov_eq
    Fun.id ( == ) Fun.id ( == ) Omz_hc.intern ( == ) br_eq Vdep_hc.intern ( == ) vdep_eq

module ZoneMemo = B.Make_project_ephemeron_cache (struct
  type key = Memory_zone.t type value = C.oct_mzone
  let name = "Verified_octagon.ZoneMemo" let equal = Memory_zone.equal let hash = Memory_zone.hash let initial_size = 2048
end)
let omz_of_entries entries = C.api_omz_of_list_hc hooks entries
let mzone_of_uncached z =
  match B.zone_to_core z with
  | B.CZTop B.CBSTop -> C.OMZTop
  | B.CZTop (B.CBSFin ids) -> omz_of_entries (List.map (fun k -> (k, None)) ids)
  | B.CZMap entries -> omz_of_entries (List.map (fun (k, br) -> (k, match br with B.CBRTop -> None | B.CBRList rs -> Some rs)) entries)
let mzone_of = ZoneMemo.memo mzone_of_uncached

module PsetMemo = B.Make_project_ephemeron_cache (struct
  type key = Base.Hptset.t type value = C.pset
  let name = "Verified_octagon.PsetMemo" let equal = Base.Hptset.equal let hash = Base.Hptset.hash let initial_size = 1024
end)
let pset_of_bases_uncached bs = C.api_ps_of_list_hc Fun.id (G.zids_of_hptset bs)
let pset_of_bases = PsetMemo.memo pset_of_bases_uncached

let vdep_of_ovar ~eval_loc (v : ovar) : C.oct_vdep =
  let data, indirect = match v with
    | OVar vi | OInt vi -> Locations.zone_of_varinfo vi, Memory_zone.bottom
    | OStartOf _ -> Memory_zone.bottom, Memory_zone.bottom
    | OLval lv -> let d = PreciseDepsOf.deps_of_lval eval_loc Locations.Read lv in d.Deps.data, d.Deps.indirect
  in
  { C.vd_var = vid v; vd_data = mzone_of data; vd_indirect = mzone_of indirect }

(* O(1) hash-consed Datatype operations over C.oct_ext_state *)
let eq_state (a : C.oct_ext_state) (b : C.oct_ext_state) =
  a == b || (a.C.oes_core.C.os_octs == b.C.oes_core.C.os_octs && a.C.oes_core.C.os_itvs == b.C.oes_core.C.os_itvs
             && mzone_equal a.C.oes_modified b.C.oes_modified && a.C.oes_vdeps == b.C.oes_vdeps)
let cmp_state (a : C.oct_ext_state) (b : C.oct_ext_state) =
  if a == b then 0 else
    B.cmp4 (Int.compare (Oct_hc.tag_of a.C.oes_core.C.os_octs) (Oct_hc.tag_of b.C.oes_core.C.os_octs))
      (fun () -> Int.compare (Itv_hc.tag_of a.C.oes_core.C.os_itvs) (Itv_hc.tag_of b.C.oes_core.C.os_itvs))
      (fun () -> Int.compare (mzone_tag a.C.oes_modified) (mzone_tag b.C.oes_modified))
      (fun () -> Int.compare (Vdep_hc.tag_of a.C.oes_vdeps) (Vdep_hc.tag_of b.C.oes_vdeps))
let hash_state (s : C.oct_ext_state) =
  B.mix4 (Oct_hc.tag_of s.C.oes_core.C.os_octs) (Itv_hc.tag_of s.C.oes_core.C.os_itvs) (mzone_tag s.C.oes_modified) (Vdep_hc.tag_of s.C.oes_vdeps)

let is_non_top_ov (ov : C.oct_val) : bool = not (C.api_ov_is_top ov)

let pp_oct_entries fmt = function
  | [] -> Format.pp_print_string fmt "TOP"
  | octs ->
    Format.fprintf fmt "@[<v>{%a}@]"
      (Format.pp_print_list ~pp_sep:(fun f () -> Format.fprintf f ";@ ") (fun f (oe : C.oct_entry) ->
           let x = oe.C.oe_pair.C.vp_fst and y = oe.C.oe_pair.C.vp_snd and d = oe.C.oe_diamond in
           if is_non_top_ov d.C.d_add then Format.fprintf f "%a + %a in %a" pp_vid x pp_vid y Ival.pretty (ival_of_oct_val d.C.d_add);
           if is_non_top_ov d.C.d_sub then Format.fprintf f "%a - %a in %a" pp_vid x pp_vid y Ival.pretty (ival_of_oct_val d.C.d_sub)))
      octs

let pp_state fmt (s : C.oct_ext_state) =
  pp_oct_entries fmt (C.api_oct_entries s.C.oes_core)

(* Thin Eva_ast -> C.oct_cexp projection *)

let ctyp_of_typ (typ : Cil_types.typ) : C.oct_ctyp =
  let flags r = if r.Eval_typ.i_signed then Kernel.SignedOverflow.get (), Kernel.SignedDowncast.get () else Kernel.UnsignedOverflow.get (), Kernel.UnsignedDowncast.get () in
  match Eval_typ.classify_as_scalar typ with
  | None -> C.OTOther | Some (Eval_typ.TSFloat _) -> C.OTFloat
  | Some (Eval_typ.TSInt r) -> let ov, dc = flags r in C.OTInt (Eval_typ.range_lower_bound r, Eval_typ.range_upper_bound r, ov, dc)
  | Some (Eval_typ.TSPtr r) -> let ov, dc = flags r in C.OTPtr (Eval_typ.range_lower_bound r, Eval_typ.range_upper_bound r, ov, dc)

let project_ov kind = function
  | `Top -> None
  | `Value cv -> try oct_val_of_ival kind (Cvalue.V.project_ival cv) with Cvalue.V.Not_based_on_null -> None

let project_ov_of_ctyp ty v = project_ov (C.oct_ctyp_kind ty) v

let ov_add_byte_offset bytes sc = C.api_ov_add (C.api_ov_singleton_int bytes) sc
let ov_add_scaled_offset stride idx sc = C.api_ov_add (C.api_ov_scale_int stride idx) sc

let field_byte_offset fi =
  try Some (Z.of_int (fst (Cil.fieldBitsOffset fi) / 8)) with Cil.SizeOfError _ -> None

let typ_byte_size ty =
  try Some (Z.of_int (Cil.bytesSizeOf ty)) with Cil.SizeOfError _ -> None

let rec offset_to_coeff eval base_type = function
  | Eva_ast.NoOffset -> Some C.api_ov_zero_int
  | Eva_ast.Field (fi, sub) ->
    Stdlib.Option.bind (offset_to_coeff eval fi.Cil_types.ftype sub) (fun sc ->
        Stdlib.Option.map (fun bytes -> ov_add_byte_offset bytes sc) (field_byte_offset fi))
  | Eva_ast.Index (exp, sub) ->
    let elt = Ast_types.C.direct_array_element base_type in
    match project_ov C.VKInt (eval exp), offset_to_coeff eval elt sub with
    | Some idx, Some sc ->
      Stdlib.Option.map (fun stride -> ov_add_scaled_offset stride idx sc) (typ_byte_size elt)
    | _ -> None

let mk_var eval (e : Eva_ast.exp) =
  let is_single = match eval e with `Value v -> Cvalue.V.cardinal_zero_or_one v | `Top -> false in
  match e.Eva_ast.node with
  | Eva_ast.Lval lv when Ast_types.C.is_integral_or_pointer lv.Eva_ast.typ && not is_single -> Some (make_lval_var lv, C.api_ov_zero_int)
  | Eva_ast.CastE (typ, { Eva_ast.node = Eva_ast.Lval { Eva_ast.node = Eva_ast.Var vi, Eva_ast.NoOffset; _ }; _ })
    when Ast_types.C.is_integral typ && Ast_types.C.is_float vi.Cil_types.vtype && not is_single -> Some (OInt vi, C.api_ov_zero_int)
  | Eva_ast.StartOf { Eva_ast.node = Eva_ast.Var vi, off; _ } | Eva_ast.AddrOf { Eva_ast.node = Eva_ast.Var vi, off; _ } ->
    Stdlib.Option.map (fun c -> (OStartOf vi, c)) (offset_to_coeff eval vi.Cil_types.vtype off)
  | _ -> None

let proj_cexp ?eval_deps eval (root : Eva_ast.exp) : C.oct_cexp * C.oct_vdep list =
  let deps = ref [] in
  let rec go (e : Eva_ast.exp) : C.oct_cexp =
    let ty = ctyp_of_typ e.Eva_ast.typ in
    let ov = project_ov_of_ctyp ty (eval e) in
    match mk_var eval e with
    | Some (v, coeff) ->
      Stdlib.Option.iter (fun f ->
          let d = f v in
          if not (List.exists (fun x -> Z.equal x.C.vd_var d.C.vd_var) !deps) then deps := d :: !deps)
        eval_deps;
      C.OLval (vid v, coeff, ov, ty)
    | None ->
      match e.Eva_ast.node with
      | Eva_ast.UnOp (Eva_ast.Neg, e1, _) -> C.OUnop (C.OUNeg, go e1, ov, ty)
      | Eva_ast.CastE (_, e1) -> C.OCast (ty, go e1, ov)
      | Eva_ast.BinOp (op, e1, e2, _) ->
        let bop =
          match op with
          | Eva_ast.PlusA -> Some C.OBPlusA | Eva_ast.MinusA -> Some C.OBMinusA
          | Eva_ast.PlusPI -> Some (C.OBPlusPI (B.ptr_elem_bytes e1.Eva_ast.typ))
          | Eva_ast.MinusPI -> Some (C.OBMinusPI (B.ptr_elem_bytes e1.Eva_ast.typ))
          | Eva_ast.MinusPP -> Some (C.OBMinusPP (B.ptr_elem_bytes e1.Eva_ast.typ))
          | Eva_ast.Lt -> Some (C.OBCmp C.RLt) | Eva_ast.Gt -> Some (C.OBCmp C.RGt)
          | Eva_ast.Le -> Some (C.OBCmp C.RLe) | Eva_ast.Ge -> Some (C.OBCmp C.RGe)
          | Eva_ast.Eq -> Some (C.OBCmp C.REq) | Eva_ast.Ne -> Some (C.OBCmp C.RNe)
          | _ -> None
        in
        Stdlib.Option.fold ~none:(C.OConst (ov, ty)) ~some:(fun b -> C.OBinop (b, go e1, go e2, ov, ty)) bop
      | _ -> C.OConst (ov, ty)
  in
  let ce = go root in ce, !deps

(* State & Eva Domain *)

(* Eva's answer for an extracted [oct_result]. *)
let oct_or_bottom = function C.OBot -> `Bottom | C.OVal s -> `Value s

let base_set_of_pset ps = B.base_set_of_zids (C.api_ps_elements ps)

(* Representation conversion of an extracted base set into Eva's: [None] is top. *)
let base_set_of_core = Stdlib.Option.fold ~none:Base.SetLattice.top ~some:base_set_of_pset

let rehash_mzone = function C.OMZTop -> C.OMZTop | C.OMZMap m -> C.OMZMap (Omz_hc.intern_rec m)
let rehash_state (s : C.oct_ext_state) : C.oct_ext_state =
  let rehash_vd (d : C.oct_vdep) = { d with C.vd_data = rehash_mzone d.C.vd_data; vd_indirect = rehash_mzone d.C.vd_indirect } in
  { s with C.oes_core = { s.C.oes_core with C.os_octs = Oct_hc.intern_rec ~rehash_val:(fun r -> Row_hc.intern_rec r) s.C.oes_core.C.os_octs;
                                            os_itvs = Itv_hc.intern_rec s.C.oes_core.C.os_itvs };
    oes_modified = rehash_mzone s.C.oes_modified; oes_vdeps = Vdep_hc.intern_rec ~rehash_val:rehash_vd s.C.oes_vdeps }

module Caches = B.Make_domain_caches (struct
  type t = C.oct_ext_state let name = "Verified_octagon" let equal = eq_state let hash = hash_state
end)
module Narrow_cache = B.Make_binary_cache (struct
  type key = C.oct_ext_state type res = C.oct_ext_state C.oct_result
  let name = "Verified_octagon.Narrow_oct" let equal = eq_state let hash = hash_state let symmetric = true let size = 2048
end)
let oct_val_of x = C.OVal x

module State = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = C.oct_ext_state
      let name = "Verified_octagon.State" and reprs = [ C.api_oct_ext_top; C.api_oct_ext_empty ]
      let compare = cmp_state and equal = eq_state and hash = hash_state and pretty = pp_state
      let mem_project = Datatype.never_any_project and copy = Datatype.identity and rehash = rehash_state
    end)
  let name = "verified-octagon"
  let top = C.api_oct_ext_top
  let empty () = C.api_oct_ext_empty
  let is_included a b = Caches.Inc.merge_reflexive true (C.api_oct_ext_is_included_hc hooks) a b
  (* The equal-state shortcut is the core's ([api_oct_ext_*_fast_hc]). *)
  let join a b = Caches.Join.merge_idempotent_with Fun.id (C.api_oct_ext_join_fast_hc hooks eq_state infer_intervals) a b
  let widen _kf _stmt a b = Caches.Widen.merge_idempotent_with Fun.id (C.api_oct_ext_widen_fast_hc hooks eq_state infer_intervals []) a b
  let narrow a b = oct_or_bottom (Narrow_cache.merge_idempotent_with oct_val_of (C.api_oct_ext_narrow_fast_hc hooks eq_state) a b)
end

module Domain = struct
  include State
  include Domain_builder.Complete (State)

  type state = t and value = Cvalue.V.t and location = Precise_locs.precise_location and origin
  let value_dependencies = Main_values.cval
  let location_dependencies = Main_locations.ploc
  let top_value = `Value (Cvalue.V.top, None), Alarmset.all

  let eval_of_oracle oracle e = match fst (oracle e) with `Value (Cvalue.V.Top _) | `Bottom -> `Top | `Value cv -> `Value cv

  let eval_of_valuation valuation =
    let ev e = match valuation.Abstract_domain.find e with `Value { Eval.value = { Eval.v = `Value (Cvalue.V.Top _); _ }; _ } -> `Top | `Value { Eval.value = { Eval.v = `Value cv; _ }; _ } -> `Value cv | _ -> `Top in
    ev, fun v -> vdep_of_ovar ~eval_loc:valuation.Abstract_domain.find_loc_def v

  let decode_oct_eval expr = function
    | None -> None
    | Some res ->
      match res with
      | C.OBot -> Some (`Bottom, Alarmset.all)
      | C.OVal ov ->
        let iv = ival_of_oct_val ov in
        let alarms =
          match expr.Eva_ast.node with
          | Eva_ast.BinOp ((Eva_ast.PlusA | Eva_ast.MinusA), _, _, typ) -> B.overflow_alarms typ expr iv
          | _ -> Alarmset.all
        in
        Some (`Value (Cvalue.V.inject_ival iv, None), alarms)

  let eval_oct_cexp state expr oracle =
    let ce, _ = proj_cexp (eval_of_oracle oracle) expr in
    decode_oct_eval expr (C.api_oct_eval_cexp state.C.oes_core ce)

  let extract_expr ~oracle _ctx state expr =
    if state.C.oes_core.C.os_octs == C.Empty then top_value
    else match expr.Eva_ast.node with
      | Eva_ast.BinOp ((Eva_ast.PlusA | Eva_ast.MinusA | Eva_ast.Lt | Eva_ast.Gt | Eva_ast.Le | Eva_ast.Ge | Eva_ast.Eq | Eva_ast.Ne), _, _, _) ->
        Stdlib.Option.value ~default:top_value (eval_oct_cexp state expr oracle)
      | _ -> top_value

  let extract_lval ~oracle:_ _ctx _state _lval _loc = top_value

  let reduce_diamond (k : C.var_kind) (x_ov : C.oct_val) (d : C.diamond) : C.oct_val C.oct_result =
    let y1 = if C.api_ov_is_top d.C.d_add then C.api_ov_top k else C.api_ov_sub d.C.d_add x_ov in
    let y2 = if C.api_ov_is_top d.C.d_sub then C.api_ov_top k else C.api_ov_sub x_ov d.C.d_sub in
    C.api_ov_narrow y1 y2

  let related_diamonds (v : ovar) (state : C.oct_ext_state) =
    C.api_oct_related_diamonds (vid v) state.C.oes_core

  let reduce_further state (expr : Eva_ast.exp) (value : Cvalue.V.t) =
    if state.C.oes_core.C.os_octs == C.Empty then []
    else match expr.Eva_ast.node with
    | Eva_ast.Lval lv when Ast_types.C.is_integral_or_pointer lv.Eva_ast.typ ->
      (try
         let v = make_lval_var lv in let k = var_kind v in
         match oct_val_of_ival k (Cvalue.V.project_ival value) with
         | None -> []
         | Some x_ov ->
           List.fold_left (fun acc (y_id, (d : C.diamond)) ->
               match Stdlib.Option.bind (var_of_vid y_id) var_lval with
               | None -> acc
               | Some y_lv ->
                 match reduce_diamond k x_ov d with
                 | C.OBot -> (Eva_ast.Build.lval y_lv, Cvalue.V.bottom) :: acc
                 | C.OVal y_ov when is_non_top_ov y_ov -> (Eva_ast.Build.lval y_lv, Cvalue.V.inject_ival (ival_of_oct_val y_ov)) :: acc
                 | C.OVal _ -> acc) [] (related_diamonds v state)
       with Cvalue.V.Not_based_on_null -> [])
    | _ -> []

  let kill z state = C.api_oct_ext_kill_mzone_hc hooks (mzone_of z) state
  (* [oct_ext_kill_varinfos_hc] returns the state unchanged on an empty base list. *)
  let kill_varinfos vis state =
    C.api_oct_ext_kill_varinfos_hc hooks (List.map (fun vi -> G.zid (Base.of_varinfo vi)) vis) (mzone_of (B.zone_of_varinfos vis)) state

  let cexp_var_kind ce = C.oct_ctyp_kind (C.oct_cexp_typ ce)

  let set_lval_interval dep ov st =
    B.to_value (C.api_oct_ext_set_interval_hc hooks infer_intervals dep ov st)

  let add_oct_constraint deps (c : C.oct_constraint) s =
    oct_or_bottom
      (C.api_oct_ext_add_rel_hc hooks saturate_octagons infer_intervals
         (C.api_vdeps_list_find c.C.oc_x deps) (C.api_vdeps_list_find c.C.oc_y deps)
         c.C.oc_x c.C.oc_y c.C.oc_op c.C.oc_val s)

  let apply_oct_constraints deps st cs =
    List.fold_left (fun a c -> match a with `Bottom -> `Bottom | `Value s -> add_oct_constraint deps c s) (`Value st) cs

  let add_binop_octagons deps ce ov st =
    apply_oct_constraints deps st (C.api_oct_make_octagons ce ov)

  let update valuation state =
    let eval_exp, eval_deps = eval_of_valuation valuation in
    let aux (expr : Eva_ast.exp) (r : _ Eval.record_val) acc =
      match acc, r.Eval.reductness, r.Eval.value, expr.Eva_ast.node with
      | `Value st, (Eval.Created | Eval.Reduced), { Eval.v = `Value cv; initialized = true; escaping = false }, Eva_ast.Lval lv when Ast_types.C.is_integral lv.Eva_ast.typ ->
        (try let v = make_lval_var lv in
             Stdlib.Option.fold ~none:(`Value st) ~some:(fun ov -> set_lval_interval (eval_deps v) ov st) (oct_val_of_ival (var_kind v) (Cvalue.V.project_ival cv))
         with Cvalue.V.Not_based_on_null -> `Value st)
      | `Value st, (Eval.Created | Eval.Reduced), { Eval.v = `Value cv; initialized = true; escaping = false },
        Eva_ast.BinOp ((Eva_ast.PlusA | Eva_ast.MinusA | Eva_ast.PlusPI | Eva_ast.MinusPI | Eva_ast.MinusPP | Eva_ast.Lt | Eva_ast.Gt | Eva_ast.Le | Eva_ast.Ge | Eva_ast.Eq | Eva_ast.Ne), _, _, _) ->
        (try
           let ce, deps = proj_cexp ~eval_deps eval_exp expr in
           match oct_val_of_ival (cexp_var_kind ce) (Cvalue.V.project_ival cv) with
           | None -> `Value st
           | Some ov -> add_binop_octagons deps ce ov st
         with Cvalue.V.Not_based_on_null -> `Value st)
      | _ -> acc
    in
    valuation.Abstract_domain.fold aux (`Value state)

  let assume ~pos:_ _exp _bool = update

  let assign_variable lvalue expr assigned valuation state =
    let eval_exp, eval_deps = eval_of_valuation valuation in
    let v = make_lval_var lvalue in let lv_dep = eval_deps v in
    let lhs_ov =
      match assigned with
      | Eval.Assign cv | Eval.Copy (_, { Eval.v = `Value cv; initialized = true; escaping = false }) ->
        (try oct_val_of_ival (var_kind v) (Cvalue.V.project_ival cv) with Cvalue.V.Not_based_on_null -> None)
      | _ -> None
    in
    let lhs_ce, _ = proj_cexp eval_exp (Eva_ast.Build.lval lvalue) in
    let rhs_ce, rhs_deps = proj_cexp ~eval_deps eval_exp expr in
    oct_or_bottom (C.api_oct_assign_cexp_hc hooks saturate_octagons infer_intervals (vid v) lv_dep.C.vd_data lv_dep.C.vd_indirect lhs_ov lhs_ce rhs_ce rhs_deps state)

  let assign ~pos (lv : _ Eval.left_value) expr assigned valuation state =
    if Eva__Position.is_local pos && Ast_types.C.is_integral_or_pointer lv.Eval.lval.Eva_ast.typ
       && not (valuation.Abstract_domain.is_volatile (`Lval lv.Eval.lval)) && not (valuation.Abstract_domain.is_volatile (`Expr expr))
    then assign_variable lv.Eval.lval expr assigned valuation state
    else `Value (kill (B.write_zone_of_ploc lv.Eval.lloc) state)

  let start_call ~pos:_ (call : _ Eval.call) recursion valuation state =
    if intraprocedural () then `Value (State.empty ())
    else
      let state = { state with C.oes_modified = C.api_omz_bottom } in
      match recursion with
      | Some r -> `Value (kill_varinfos (List.map fst r.Eval.substitution @ r.Eval.withdrawal) state)
      | None ->
        List.fold_left (fun acc (a : _ Eval.argument) ->
            match acc with `Bottom -> `Bottom | `Value st ->
            if Ast_types.C.is_integral_or_pointer a.Eval.formal.Cil_types.vtype && not (valuation.Abstract_domain.is_volatile (`Expr a.Eval.concrete))
            then assign_variable (Eva_ast.Build.var a.Eval.formal) a.Eval.concrete a.Eval.avalue valuation st
            else `Value st) (`Value state) call.Eval.arguments

  let finalize_call ~pos:_ _call recursion ~pre ~post =
    let subst = match recursion with None -> [] | Some r -> List.map (fun (c, o) -> (mzone_of (Locations.zone_of_varinfo c), mzone_of (Locations.zone_of_varinfo o))) r.Eval.substitution in
    B.to_value (C.api_oct_finalize_recursive_hc hooks (intraprocedural ()) subst pre post)

  let logic_assign _assigns loc state = kill (B.write_zone_of_ploc loc) state
  let enter_scope _kind _vis state = state
  let leave_scope _kf vis state = kill_varinfos vis state
  let initialize_variable _ _ ~initialized:_ _ state = state
  let initialize_variable_using_type _ _ state = state

  (* The intraprocedural setting is decided by the core ([api_oct_ext_*_cfg_hc]). *)
  let relate bases state =
    base_set_of_core (C.api_oct_ext_relate_bases_cfg_hc hooks (intraprocedural ()) (pset_of_bases bases) state)

  let filter bases state =
    C.api_oct_ext_filter_bases_cfg_hc hooks (intraprocedural ()) (pset_of_bases bases) state

  let reuse _bases ~current_input ~previous_output =
    let res, conflict = C.api_oct_ext_reuse_cfg_hc hooks (intraprocedural ()) saturate_octagons current_input previous_output in
    if conflict then Self.warning ~current:true ~once:true "verified-octagon: memexec reuse produced bottom; dropping conflicting relation";
    res

  let overwrite bases ~on ~by:_ = C.api_oct_ext_kill_varinfos_hc hooks (G.zids_of_hptset bases) (mzone_of (Memory_zone.of_bases bases)) on
end

let registered =
  Eva.Domain.register ~name:"verified-octagon"
    ~descr:"Octagon domain whose diamond/octagon state, lattice, saturation, \
            C-expression rewriting, overflow/pointer-scaling guards, self-indirect \
            invalidation, comparison evaluation, and recursive call reversion are \
            the extracted, Rocq-verified Octagons_core."
    ~priority:8 (module Domain)
