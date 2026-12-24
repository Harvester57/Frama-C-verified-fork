(* verified-multidim: thin Eva domain adapter backed by MultidimGlue_core +
   MultidimGlueCexp (../../../multidim-glue-verified/rocq/extracted/) and
   shared Dropin_bridge marshaling + weak hash-consed HptmapVerified trees.
   Eliminates defects #24-#31 and both live crashes. See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Multidim_glue_rocq
module B = Dropin_bridge
module Alarmset = Eva__Alarmset
module Parameters = Eva__Parameters
module Abstractions = Eva__Abstractions
module Evaluation = Eva__Evaluation

(* Zero-allocation weak hash-consing over Multidim_glue_rocq ptree / pset / mem *)
let rec pt_sample_hash hv b acc = function
  | C.Empty -> acc | C.Leaf (k, v) -> B.mix_pt (B.mix_pt acc (Z.hash k)) (hv v)
  | C.Branch (p, m, l, r) -> if b <= 1 then B.mix_pt (B.mix_pt acc (Z.hash p)) (Z.hash m) else let h = b lsr 1 in pt_sample_hash hv (b - h) (pt_sample_hash hv h acc l) r
let pt_node_hash hv = function
  | C.Empty -> 0x13579bdf | C.Leaf (k, v) -> B.mix_pt (B.mix_pt 1 (Z.hash k)) (hv v)
  | C.Branch (p, b, l, r) -> B.mix_pt (B.mix_pt (B.mix_pt 2 (Z.hash p)) (Z.hash b)) (pt_sample_hash hv 4 (pt_sample_hash hv 4 17 l) r)
let pt_node_equal veq a b = a == b || match a, b with
  | C.Empty, C.Empty -> true | C.Leaf (k1, v1), C.Leaf (k2, v2) -> veq v1 v2 && Z.equal k1 k2
  | C.Branch (p1, b1, l1, r1), C.Branch (p2, b2, l2, r2) -> l1 == l2 && r1 == r2 && Z.equal b1 b2 && Z.equal p1 p2 | _ -> false
let rec pt_intern_rec rv merge = function
  | C.Empty -> C.Empty | C.Leaf (k, v) as n -> let v' = rv v in merge (if v' == v then n else C.Leaf (k, v'))
  | C.Branch (p, b, l, r) as n -> let l' = pt_intern_rec rv merge l and r' = pt_intern_rec rv merge r in merge (if l' == l && r' == r then n else C.Branch (p, b, l', r'))

module Ps_hc = B.Make_ptree_hc_fast (struct
  type node = C.pset type value = unit
  let empty = C.Empty let is_empty = function C.Empty -> true | _ -> false
  let equal_node = pt_node_equal (fun () () -> true) let hash_node = pt_node_hash (fun () -> 1)
  let intern_leaf_val n = n let intern_rec_with = pt_intern_rec let initial_size = 1024
end)

let hash_init = function C.SurelyInit -> 1 | C.MaybeUninit -> 2
let hash_bases = function C.BasesTop -> 3 | C.BasesSet l -> B.hash_list Z.hash 5 l
let hash_bit = function C.BUninit -> 11 | C.BZero i -> B.mix_pt 12 (hash_init i) | C.BAny (bs, i) -> B.mix_pt (B.mix_pt 13 (hash_bases bs)) (hash_init i)
let hash_sval = function C.SBot -> 21 | C.SInt i -> B.hash_bounds (i.C.min, i.C.max0, i.C.rem, i.C.modu) | C.SAny bs -> B.mix_pt 23 (hash_bases bs)
let rec hash_mem_k f k acc = function [] -> acc | _ when k <= 0 -> acc | x :: tl -> hash_mem_k f (k - 1) (f acc x) tl
let rec hash_mem_b d = function
  | C.MRaw b -> B.mix_pt 31 (hash_bit b)
  | C.MScalar (mv, _) -> B.mix_pt 32 (B.mix_pt (hash_sval mv.C.mv_v) (hash_init mv.C.mv_init))
  | C.MStruct (cid, b, fs) ->
    let h = B.mix_pt (B.mix_pt 33 (Z.hash cid)) (hash_bit b) in
    if d <= 0 then h else hash_mem_k (fun a (fid, m) -> B.mix_pt (B.mix_pt a (Z.hash fid)) (hash_mem_b (d - 1) m)) 4 h fs
  | C.MDisj (cid, ds) ->
    let h = B.mix_pt 34 (Z.hash cid) in
    if d <= 0 then h else hash_mem_k (fun a (_, m) -> B.mix_pt a (hash_mem_b (d - 1) m)) 3 h ds
  | C.MUnion (fid, b, m) ->
    let h = B.mix_pt (B.mix_pt 35 (Z.hash fid)) (hash_bit b) in if d <= 0 then h else B.mix_pt h (hash_mem_b (d - 1) m)
  | C.MArray (_, (_, o0), segs, b) ->
    let h = B.mix_pt (B.mix_pt 36 (Z.hash o0)) (hash_bit b) in
    if d <= 0 then h else hash_mem_k (fun a (m, (_, o)) -> B.mix_pt (B.mix_pt a (Z.hash o)) (hash_mem_b (d - 1) m)) 4 h segs
let hash_mem (m : C.mem) = hash_mem_b 2 m
module Mem_hc = B.Make_weak_val (struct type t = C.mem let equal a b = a == b || a = b let hash = hash_mem let initial_size = 2048 end)
let entry_hash ((m, r) : C.cm_entry) = B.mix_pt (hash_mem m) (Ps_hc.node_hash r)
module Entry_hc = B.Make_weak_val (struct
  type t = C.cm_entry let equal a b = a == b || (fst a == fst b && snd a == snd b) let hash = entry_hash let initial_size = 2048
end)
module Map_hc = B.Make_ptree_hc_fast (struct
  type node = C.cm_entry C.ptree type value = C.cm_entry
  let empty = C.Empty let is_empty = function C.Empty -> true | _ -> false
  let equal_node = pt_node_equal ( == ) let hash_node = pt_node_hash entry_hash let intern_rec_with = pt_intern_rec let initial_size = 2048
  let intern_leaf_val = function C.Leaf (k, v) as n -> let v' = Entry_hc.intern v in if v' == v then n else C.Leaf (k, v') | n -> n
end)

module Pset_cache = B.Make_pset_cache (struct
  type pset = C.pset
  let name = "Verified_multidim.Pset_cache"
  let empty = C.api_glue_ps_empty
  let add = C.api_glue_ps_add_hc Ps_hc.intern
  let base_id = B.bijective_bid
  let initial_size = 256
end)

let hc : C.cm_hc =
  C.api_glue_mk_cm_hc Map_hc.intern Map_hc.phys_eq Ps_hc.intern Ps_hc.phys_eq
    Mem_hc.intern ( == ) Entry_hc.intern ( == )

let opt_ps_eq a b = match a, b with None, None -> true | Some x, Some y -> x == y | _ -> false
let opt_ps_tag = function None -> -1 | Some s -> Ps_hc.tag_of s

(* Project-scoped Comp / Field interning and C types -> C.mtyp *)
module Fid_intern = B.Make_project_interner (Cil_datatype.Fieldinfo.Hashtbl) (struct
  let name = "Verified_multidim.Fid" let size = 127
end)
let fid (fi : Cil_types.fieldinfo) : Z.t = Fid_intern.intern_z fi

module Comp_env_tbl = B.Make_project_int_tbl (struct
  type t = C.comp_info let name = "Verified_multidim.Comp_env"
  let repr = { C.cmp_id = Z.zero; cmp_struct = true; cmp_fields = [] } let size = 64
end)
module Comp_keys_tbl = B.Make_project_int_tbl (struct
  type t = C.field_id list let name = "Verified_multidim.Comp_keys" let repr = [] let size = 64
end)
module Comp_env_data = B.Make_serializable_data (struct
  type t = C.comp_env let name = "Verified_multidim.comp_env" let repr = []
end)
module Comp_env_cache = State_builder.Option_ref (Comp_env_data) (struct
  let name = "Verified_multidim.Comp_env_cache" let dependencies = [ Ast.self ]
end)
module Bid_mtyp_tbl = B.Make_project_int_tbl (struct
  type t = C.mtyp let name = "Verified_multidim.Bid_mtyp" let repr = C.TVoid let size = 257
end)
let () = Ast.add_monotonic_state Comp_env_cache.self

let rec mtyp_of_typ (ty : Cil_types.typ) : C.mtyp =
  match Ast_types.C.unroll_node ty with
  | Cil_types.TVoid | Cil_types.TBuiltin_va_list | Cil_types.TNamed _ -> C.TVoid
  | Cil_types.TInt ik -> C.TInt (Z.of_int (Cil.bitsSizeOfInt ik), Cil.isSigned ik)
  | Cil_types.TEnum ei -> C.TInt (Z.of_int (Cil.bitsSizeOfInt ei.Cil_types.ekind), Cil.isSigned ei.Cil_types.ekind)
  | Cil_types.TFloat fk ->
    let bits = match fk with
      | Cil_types.FFloat -> 32 | Cil_types.FDouble -> 64
      | _ -> (try Cil.bitsSizeOf ty with Cil.SizeOfError _ -> 64)
    in C.TFloat (Z.of_int bits)
  | Cil_types.TPtr _ | Cil_types.TFun _ -> C.TPtr
  | Cil_types.TArray (elem, len_opt) ->
    let len = Stdlib.Option.bind len_opt (fun e -> match Cil.constFoldToInt e with Some n when Z.sign n >= 0 -> Some n | _ -> None) in
    C.TArr (mtyp_of_typ elem, len)
  | Cil_types.TComp ci ->
    let sz = try Some (Z.of_int (Cil.bitsSizeOf ty)) with Cil.SizeOfError _ -> None in
    register_comp ci;
    C.TComp (Z.of_int ci.Cil_types.ckey, ci.Cil_types.cstruct, sz)

and register_comp (ci : Cil_types.compinfo) : unit =
  let ckey = ci.Cil_types.ckey in
  if not (Comp_env_tbl.mem ckey) then begin
    Comp_env_tbl.replace ckey { C.cmp_id = Z.of_int ckey; cmp_struct = ci.Cil_types.cstruct; cmp_fields = [] };
    let key_ids = ref [] in
    let cfields = List.map (fun fi ->
      let f_id = fid fi in
      let f_off, f_width = try let o, w = Cil.fieldBitsOffset fi in Z.of_int o, Z.of_int w with Cil.SizeOfError _ -> Z.zero, Z.zero in
      if Ast_types.C.is_integral fi.Cil_types.ftype then key_ids := f_id :: !key_ids;
      { C.fd_id = f_id; fd_typ = mtyp_of_typ fi.Cil_types.ftype; fd_off = f_off;
        fd_width = f_width; fd_volatile = Ast_types.C.is_volatile fi.Cil_types.ftype })
      (Option.value ~default:[] ci.Cil_types.cfields) in
    Comp_env_tbl.replace ckey { C.cmp_id = Z.of_int ckey; cmp_struct = ci.Cil_types.cstruct; cmp_fields = cfields };
    Comp_keys_tbl.replace ckey (List.rev !key_ids);
    Comp_env_cache.clear ()
  end

let current_comp_env () =
  Comp_env_cache.memo (fun () -> Comp_env_tbl.fold (fun _ ci acc -> ci :: acc) [])

let current_cfg () =
  let keys cid = if Z.fits_int cid then Option.value ~default:[] (Comp_keys_tbl.find_opt (Z.to_int cid)) else [] in
  C.api_mk_cfg (Parameters.MultidimDisjunctiveInvariants.get ()) (max 1 (Parameters.MultidimSegmentLimit.get ())) keys

let base_typ_fn (z : C.base_id0) : C.mtyp option =
  if not (Z.fits_int z) then None
  else
    let i = Z.to_int z in
    match Bid_mtyp_tbl.find_opt i with
    | Some _ as r -> r
    | None ->
      match B.varinfo_of_bijective_bid z with
      | Some vi -> let mt = mtyp_of_typ vi.Cil_types.vtype in Bid_mtyp_tbl.replace i mt; Some mt
      | None -> None

let is_weak_base z = match B.base_of_bijective_bid z with Some b -> Base.is_weak b | None -> true

let ityp_of_typ (ty : Cil_types.typ) : C.ityp =
  match Ast_types.C.unroll_node ty with
  | Cil_types.TInt ik | Cil_types.TEnum { Cil_types.ekind = ik; _ } ->
    let bits = Z.of_int (Cil.bitsSizeOfInt ik) in
    if Cil.isSigned ik then C.ISigned bits else C.IUnsigned bits
  | _ -> C.IUnbounded

(* Ival / Cvalue.V <-> Multidim_glue itv / sval / mval *)
let itv_of_ival (i : Ival.t) : C.itv option =
  Option.map (fun b -> { C.min = b.B.ib_min; max0 = b.B.ib_max; rem = b.B.ib_rem; modu = b.B.ib_modu }) (B.ival_to_bounds i)

let ival_of_itv (i : C.itv) : Ival.t =
  let m = if Z.sign i.C.modu <= 0 then Z.one else i.C.modu in
  B.bounds_to_ival { B.ib_min = i.C.min; ib_max = i.C.max0; ib_rem = Z.erem i.C.rem m; ib_modu = m }

let sval_of_cvalue (v : Cvalue.V.t) : C.sval =
  if Cvalue.V.is_bottom v then C.SBot
  else
    try match itv_of_ival (Cvalue.V.project_ival v) with Some itv -> C.SInt itv | None -> C.SAny (C.BasesSet [])
    with Cvalue.V.Not_based_on_null ->
      match Cvalue.V.get_bases v with
      | Base.SetLattice.Top -> C.SAny C.BasesTop
      | Base.SetLattice.Set hs -> C.SAny (C.BasesSet (B.sort_dedup_z (B.bijective_bids_of_hptset hs)))

let cvalue_of_sval : C.sval -> Cvalue.V.t = function
  | C.SBot -> Cvalue.V.bottom
  | C.SInt itv -> Cvalue.V.inject_ival (ival_of_itv itv)
  | C.SAny C.BasesTop -> Cvalue.V.top
  | C.SAny (C.BasesSet []) -> Cvalue.V.inject_ival Ival.top
  | C.SAny (C.BasesSet l) ->
    let hs = List.fold_left (fun acc z ->
      match B.base_of_bijective_bid z with Some b -> Base.Hptset.add b acc | None -> acc) Base.Hptset.empty l in
    if Base.Hptset.is_empty hs then Cvalue.V.top else Cvalue.V.inject_top_origin Origin.unknown hs

let mval_of_cvalue ?(initialized = true) v =
  { C.mv_v = sval_of_cvalue v; mv_init = if initialized then C.SurelyInit else C.MaybeUninit }

let mval_of_flagged (fv : Cvalue.V.t Eval.flagged_value) =
  { C.mv_v = (match fv.Eval.v with `Bottom -> C.SBot | `Value v -> sval_of_cvalue v);
    mv_init = if fv.Eval.initialized then C.SurelyInit else C.MaybeUninit }

let bit_of_flagged (fv : Cvalue.V.t Eval.flagged_value) : C.bit =
  C.api_mv_to_bit (mval_of_flagged fv)

(* Bound expressions & raw offset lowering -> MultidimGlueCexp *)
let vars_of_eva_exp (e : Eva_ast.exp) =
  Cil_datatype.Varinfo.Set.fold (fun vi acc -> B.bijective_bid_vi vi :: acc) (Eva_ast.vars_in_exp e) []

let rec collect_offset_indices = function
  | Eva_ast.NoOffset -> []
  | Eva_ast.Field (_, sub) -> collect_offset_indices sub
  | Eva_ast.Index (e, sub) -> bexp_of_exp e :: collect_offset_indices sub

and lval_base_and_indices (lv : Eva_ast.lval) =
  match lv.Eva_ast.node with Eva_ast.Var vi, off -> Some (B.bijective_bid_vi vi, collect_offset_indices off) | _ -> None

and bexp_of_exp (e : Eva_ast.exp) : C.bexp =
  match e.Eva_ast.node with
  | Eva_ast.Const (Eva_ast.CInt64 (z, _, _)) -> C.BEConst z
  | Eva_ast.Const (Eva_ast.CChr ch) -> C.BEConst (Z.of_int (Char.code ch))
  | Eva_ast.Const (Eva_ast.CEnum (ei, _)) ->
    (match Cil.constFoldToInt ei.Cil_types.eival with Some z -> C.BEConst z | None -> C.BEOther [])
  | Eva_ast.Lval { Eva_ast.node = Eva_ast.Var vi, Eva_ast.NoOffset; _ } -> C.BEVar (B.bijective_bid_vi vi)
  | Eva_ast.UnOp (Eva_ast.Neg, e1, _) -> C.BENeg (ityp_of_typ e.Eva_ast.typ, bexp_of_exp e1)
  | Eva_ast.BinOp (Eva_ast.PlusA, e1, e2, _) -> C.BEAdd (ityp_of_typ e.Eva_ast.typ, bexp_of_exp e1, bexp_of_exp e2)
  | Eva_ast.BinOp (Eva_ast.MinusA, e1, e2, _) -> C.BESub (ityp_of_typ e.Eva_ast.typ, bexp_of_exp e1, bexp_of_exp e2)
  | Eva_ast.CastE (dst_ty, e1) -> C.BECast (ityp_of_typ dst_ty, bexp_of_exp e1)
  | Eva_ast.AddrOf lv ->
    (match lval_base_and_indices lv with Some (b, idxs) -> C.BEAddrOf (b, idxs) | None -> C.BEOther (vars_of_eva_exp e))
  | Eva_ast.StartOf lv ->
    (match lval_base_and_indices lv with Some (b, idxs) -> C.BEStartOf (b, idxs) | None -> C.BEOther (vars_of_eva_exp e))
  | Eva_ast.BinOp (Eva_ast.MinusPP, e1, e2, _) ->
    let f ex = match ex.Eva_ast.node with Eva_ast.AddrOf lv | Eva_ast.StartOf lv -> lval_base_and_indices lv | _ -> None in
    (match f e1, f e2 with
     | Some (id1, idx1), Some (id2, idx2) when Z.equal id1 id2 -> C.BEAddrDiff (id1, idx1, idx2)
     | _ -> C.BEOther (vars_of_eva_exp e))
  | _ -> C.BEOther (vars_of_eva_exp e)

let mk_mem_oracle (state : C.cm_state) : C.oracle = fun v ->
  match base_typ_fn v with
  | None -> C.top
  | Some ty ->
    match C.api_glue_cm_get (fun _ -> C.top) state (C.api_glue_cloc_of_var v ty) with
    | Some { C.mv_v = C.SInt itv; _ } -> itv | _ -> C.top

let mk_exp_oracle eval_exp state : C.oracle =
  let mem_o = mk_mem_oracle state in
  fun v -> match B.varinfo_of_bijective_bid v with
    | None -> mem_o v
    | Some vi -> match sval_of_cvalue (eval_exp (Eva_ast.Build.var_exp vi)) with C.SInt itv -> itv | _ -> mem_o v

let valuation_eval_exp state valuation (e : Eva_ast.exp) =
  match valuation.Abstract_domain.find e with
  | `Value { Eval.value = { Eval.v = `Value cv; _ }; _ } -> cv
  | `Value { Eval.value = { Eval.v = `Bottom; _ }; _ } -> Cvalue.V.bottom
  | `Top -> match e.Eva_ast.node with
    | Eva_ast.Lval { Eva_ast.node = Eva_ast.Var vi, Eva_ast.NoOffset; _ } ->
      Cvalue.V.inject_ival (ival_of_itv (mk_mem_oracle state (B.bijective_bid_vi vi)))
    | _ -> Cvalue.V.top

let rec raw_offset_of_eva eval_exp (host_typ : Cil_types.typ) : Eva_ast.offset -> C.md_raw_offset = function
  | Eva_ast.NoOffset -> C.MRONoOffset (mtyp_of_typ host_typ)
  | Eva_ast.Field (fi, sub) ->
    let ci = fi.Cil_types.fcomp in register_comp ci;
    C.MROField (Z.of_int ci.Cil_types.ckey, ci.Cil_types.cstruct, fid fi,
                Ast_types.C.is_volatile fi.Cil_types.ftype, raw_offset_of_eva eval_exp fi.Cil_types.ftype sub)
  | Eva_ast.Index (idx_e, sub) ->
    let idx_civ = match sval_of_cvalue (eval_exp idx_e) with C.SInt itv -> Some itv | _ -> None in
    match Ast_types.C.unroll_node host_typ with
    | Cil_types.TArray (elem_typ, _) ->
      C.MROIndex (mtyp_of_typ host_typ, mtyp_of_typ elem_typ, true, bexp_of_exp idx_e, idx_civ,
                  raw_offset_of_eva eval_exp elem_typ sub)
    | _ ->
      C.MROIndex (mtyp_of_typ host_typ, C.TVoid, false, bexp_of_exp idx_e, idx_civ, C.MRONoOffset C.TVoid)

let cloc_of_eva_lval eval_exp o (lv : Eva_ast.lval) : C.cloc option =
  match lv.Eva_ast.node with
  | Eva_ast.Var vi, off ->
    Some (C.api_glue_cexp_cloc_of_var_raw o (B.bijective_bid_vi vi) (raw_offset_of_eva eval_exp vi.Cil_types.vtype off))
  | Eva_ast.Mem ptr_e, off ->
    let pointed_typ = match Ast_types.C.unroll_node ptr_e.Eva_ast.typ with Cil_types.TPtr t -> t | _ -> lv.Eva_ast.typ in
    let base_ptr, idx_opt = match ptr_e.Eva_ast.node with
      | Eva_ast.BinOp (Eva_ast.PlusPI, p, idx, _) ->
        (match C.api_glue_bound_of_exp_guarded o (bexp_of_exp idx) with Some b -> p, Some b | None -> ptr_e, None)
      | _ -> ptr_e, None in
    (* The bases the pointer may point to; [None] when they are unknown, for which
       [api_glue_cexp_cloc_of_mem_raw_opt] answers no location. *)
    let entries = match eval_exp base_ptr with
      | Cvalue.V.Top _ -> None
      | Cvalue.V.Map _ as pv ->
        Some (Cvalue.V.fold_topset_ok (fun b iv acc ->
          if Ival.is_bottom iv then acc else (B.bijective_bid b, itv_of_ival iv) :: acc) pv []) in
    C.api_glue_cexp_cloc_of_mem_raw_opt (current_comp_env ()) base_typ_fn o (mtyp_of_typ pointed_typ)
      idx_opt (raw_offset_of_eva eval_exp pointed_typ off) entries

(* O(1) hash-consed Datatype & Domain *)
let equal_state (a : C.cm_state) (b : C.cm_state) =
  a == b || (a.C.cm_map == b.C.cm_map && opt_ps_eq a.C.cm_tracked b.C.cm_tracked)
let compare_state a b =
  if equal_state a b then 0
  else let c = Int.compare (Map_hc.tag_of a.C.cm_map) (Map_hc.tag_of b.C.cm_map) in
       if c <> 0 then c else Int.compare (opt_ps_tag a.C.cm_tracked) (opt_ps_tag b.C.cm_tracked)
let hash_state s = B.mix_pt (Map_hc.tag_of s.C.cm_map) (opt_ps_tag s.C.cm_tracked)
let pp_cm_state_summary fmt is_empty card =
  if is_empty then Format.pp_print_string fmt "TOP"
  else Format.fprintf fmt "@[<v>{%d bases}@]" card
let pretty_state fmt s =
  pp_cm_state_summary fmt (C.api_glue_cm_is_empty s) (C.api_glue_cm_cardinal s)

let mk_bioracle s1 s2 =
  let o1 = mk_mem_oracle s1 and o2 = mk_mem_oracle s2 in
  function C.SLeft -> o1 | C.SRight -> o2

let rehash_entry ((m, r) : C.cm_entry) : C.cm_entry = Entry_hc.intern (Mem_hc.intern m, Ps_hc.intern_rec r)
let rehash_state (s : C.cm_state) : C.cm_state =
  { C.cm_map = Map_hc.intern_rec ~rehash_val:rehash_entry s.C.cm_map;
    cm_tracked = Option.map (fun ps -> Ps_hc.intern_rec ps) s.C.cm_tracked }

module Caches = B.Make_domain_caches (struct
  type t = C.cm_state let name = "Verified_multidim" let equal = equal_state let hash = hash_state
end)

module Lattice = struct
  include Datatype.Make_with_collections (struct
    type t = C.cm_state
    let name = "Verified_multidim.state"
    let rehash = rehash_state and structural_descr = Structural_descr.t_abstract and reprs = [ C.api_glue_cm_top ]
    let compare = compare_state and equal = equal_state and hash = hash_state
    let copy = Datatype.identity and pretty = pretty_state and mem_project = Datatype.never_any_project
  end)
  let name = "verified-multidim" and top = C.api_glue_cm_top
  let is_included a b = Caches.Inc.merge_reflexive true (C.api_glue_cm_is_included_hc hc) a b
  (* The equal-state shortcut is the core's: the [_fast_hc] operations return their
     first argument when [equal_state] holds. *)
  let join a b = C.api_glue_cm_join_fast_hc hc equal_state (current_cfg ()) (mk_bioracle a b) a b
  let widen kf stmt a b =
    let _, hint = Eva__Widen.getWidenHints kf stmt in
    let hints_fn z = match B.base_of_bijective_bid z with Some b_fc -> Z.Set.elements (fst (hint b_fc)) | None -> [] in
    C.api_glue_cm_widen_fast_hc hc equal_state (current_cfg ()) (mk_bioracle a b) hints_fn a b
  let narrow a b = B.to_value (Caches.Narrow.merge_idempotent_with Fun.id (C.api_glue_cm_narrow_fast_hc hc equal_state) a b)
end

module Domain :
  Abstract_domain.Leaf
    with type state = C.cm_state and type value = Cvalue.V.t and type location = Precise_locs.precise_location
= struct
  type value = Cvalue.V.t
  type state = C.cm_state
  type location = Precise_locs.precise_location
  type origin
  let value_dependencies = Abstract_value.Leaf (module Main_values.CVal)
  let location_dependencies = Main_locations.ploc
  include (Lattice : sig
    include Datatype.S_with_collections with type t = state
    include Abstract_domain.Lattice with type state := state
  end)
  include Domain_builder.Complete (Lattice)

  let empty () = C.api_glue_cm_top
  let extract_expr ~oracle:_ _ _ _ = `Value (Cvalue.V.top, None), Alarmset.all

  (* Eva's answer for the core's [md_extract_res]: no information, bottom, or a value
     whose initialization the core may guarantee. *)
  let extract_result (lv : Eva_ast.lval) (r : C.md_extract_res) =
    match r with
    | C.MDExtTop -> `Value (Cvalue.V.top, None), Alarmset.all
    | C.MDExtBottom -> `Bottom, Alarmset.all
    | C.MDExtVal (mv, surely_init) ->
      let cv = cvalue_of_sval mv.C.mv_v in
      let alarms = if surely_init then Alarmset.(set (Alarms.Uninitialized (Eva_ast.to_cil_lval lv)) True all) else Alarmset.all in
      (if Cvalue.V.is_bottom cv then `Bottom else `Value (cv, None)), alarms
  let show_expr _ _ _ _ = ()
  let relate _ _ = Base.SetLattice.empty

  let extract_lval ~oracle _context state lv _loc =
    let is_sc = Ast_types.C.is_scalar lv.Eva_ast.typ and is_vol = Ast_types.C.is_volatile lv.Eva_ast.typ in
    let o, cl_opt =
      if state.C.cm_map == C.Empty || not is_sc || is_vol then (fun _ -> C.top), None
      else
        let eval_exp exp = match oracle exp with `Value v, a when Alarmset.is_empty a -> v | _ -> Cvalue.V.top in
        let o = mk_exp_oracle eval_exp state in
        o, cloc_of_eva_lval eval_exp o lv
    in
    extract_result lv (C.api_glue_cexp_extract_lval is_sc is_vol o state cl_opt)

  (* One step per entry of the valuation, in the order its fold visits them; each reads the
     state the previous steps left. [None]: not a reduced scalar lvalue, the core keeps the state. *)
  let assume_steps valuation =
    List.rev (valuation.Abstract_domain.fold (fun expr record acc ->
      (fun st -> match expr.Eva_ast.node, record.Eval.reductness with
        | Eva_ast.Lval lv, (Eval.Reduced | Eval.Created) when Ast_types.C.is_scalar lv.Eva_ast.typ ->
          let eval_exp = valuation_eval_exp st valuation in
          let o = mk_exp_oracle eval_exp st in
          Some (((o, cloc_of_eva_lval eval_exp o lv), mval_of_flagged record.Eval.value), record.Eval.value.Eval.escaping)
        | _ -> None) :: acc) [])

  let assume_valuation valuation state =
    B.opt_to_bottom (C.api_glue_cexp_assume_step_hc_fold hc (current_cfg ()) is_weak_base (assume_steps valuation) state)

  let update valuation state = assume_valuation valuation state
  let assume ~pos:_ _ _ valuation state = assume_valuation valuation state

  let assigned_to_core eval_exp o = function
    | Eval.Assign v -> C.DAssign (mval_of_cvalue v)
    | Eval.Copy (right, fv) ->
      match cloc_of_eva_lval eval_exp o right.Eval.lval with
      | Some src_cl -> C.DCopy src_cl | None -> C.DErase (bit_of_flagged fv)

  (* A zero-size lvalue keeps the state (decided by the core); otherwise the valuation is
     assumed first and [mk] reads the arguments of the assignment from the resulting state. *)
  let assign ~pos:_ lv src assigned_value valuation state =
    let is_z0 = Z_or_top.is_zero (Bit_utils.sizeof lv.Eval.lval.Eva_ast.typ) in
    let mk st =
      let eval_exp = valuation_eval_exp st valuation in
      let o = mk_exp_oracle eval_exp st in
      let av = assigned_to_core eval_exp o assigned_value in
      let se = Some (bexp_of_exp src) in
      (((o, cloc_of_eva_lval eval_exp o lv.Eval.lval), se), av) in
    B.opt_to_bottom (C.api_glue_cexp_assign_hc_after_steps hc (current_cfg ()) is_weak_base base_typ_fn is_z0
                       (assume_steps valuation) mk state)

  let start_call ~pos:_ call recursion valuation state =
    let eval_exp = valuation_eval_exp state valuation in
    let o = mk_exp_oracle eval_exp state in
    let args = if recursion <> None then [] else List.map (fun arg ->
      (((B.bijective_bid_vi arg.Eval.formal, mtyp_of_typ arg.Eval.formal.Cil_types.vtype),
        Some (bexp_of_exp arg.Eval.concrete)), assigned_to_core eval_exp o arg.Eval.avalue)) call.Eval.arguments in
    B.to_value (C.api_glue_cexp_start_call_hc hc (current_cfg ()) is_weak_base base_typ_fn o (recursion <> None) args state)

  let finalize_call ~pos:_ _call recursion ~pre:_ ~post =
    B.to_value (C.api_glue_cexp_finalize_call_hc (recursion <> None) post)

  let enter_scope _kind vars state =
    C.api_glue_dom_enter_scope_hc hc (current_cfg ()) is_weak_base (mk_mem_oracle state)
      (List.map (fun vi -> B.bijective_bid_vi vi, mtyp_of_typ vi.Cil_types.vtype) vars) state

  let leave_scope _kf vars state =
    C.api_glue_dom_leave_scope_hc hc (current_cfg ()) (mk_mem_oracle state) (B.bijective_bids_of_vis vars) state

  let logic_assign assign location state =
    let loc = Precise_locs.imprecise_location location in
    let dst = match loc.Locations.addr with
      | Addresses.Bits.Top _ -> None
      | Addresses.Bits.Map _ -> C.api_glue_cexp_cloc_of_bases (B.non_null_bijective_bids loc) in
    let empty_from = match assign with Some (Eval.Assigns (_, []), _) -> true | _ -> false in
    C.api_glue_cexp_logic_assign_hc hc (current_cfg ()) is_weak_base base_typ_fn (mk_mem_oracle state) dst empty_from state

  (* The extension as the core's input; any other extension, or a scope of another domain, is
     [ExtOther], for which the core keeps the state. *)
  let interpret_acsl_extension extension _env state =
    let ext = match extension.Cil_types.ext_name with
      | "array_partition" ->
        let vi, offset, bounds = Eva_annotations.read_array_segmentation extension in
        let o = mk_mem_oracle state in
        let eval_exp e = Cvalue.V.inject_ival (ival_of_itv (C.api_glue_co_eval_exp o (bexp_of_exp e))) in
        let dst = cloc_of_eva_lval eval_exp o (Eva_ast.translate_lval (Cil_types.Var vi, offset)) in
        C.ExtArrayPartition (o, dst, List.map (fun e -> bexp_of_exp (Eva_ast.translate_exp e)) bounds)
      | "eva_domain_scope" ->
        let domain, vars = Eva_annotations.read_domain_scope extension in
        if domain = "verified-multidim" || domain = "multidim" then C.ExtDomainScope (B.bijective_bids_of_vis vars)
        else C.ExtOther
      | _ -> C.ExtOther in
    C.api_glue_dom_acsl_extension_hc hc (current_cfg ()) ext state

  let initialize_variable lval _loc ~initialized:_ init_value state =
    let o = mk_mem_oracle state in
    let dst = cloc_of_eva_lval (fun _ -> Cvalue.V.top) o lval in
    C.api_glue_cexp_init_var_hc hc (current_cfg ()) is_weak_base base_typ_fn o dst (init_value = Abstract_domain.Zero) state

  let initialize_variable_using_type _kind vi state =
    C.api_glue_cexp_init_var_type_hc hc (current_cfg ()) is_weak_base base_typ_fn (mk_mem_oracle state)
      (B.bijective_bid_vi vi) (mtyp_of_typ vi.Cil_types.vtype) state

  let filter bases state = C.api_glue_cm_filter_ps_hc hc (Pset_cache.of_hptset bases) state
  let project = filter
  let overwrite bases ~on ~by = C.api_glue_cm_overwrite_ps_hc hc (current_cfg ()) (Pset_cache.of_hptset bases) on by
  let reuse bases ~current_input ~previous_output = overwrite bases ~on:current_input ~by:previous_output
end

let registered =
  Eva.Domain.register ~name:"verified-multidim"
    ~descr:"Rocq-verified multidimensional array and struct domain (MultidimGlue_core + Multidim_core)."
    ~priority:7 (module Domain)

let join_states_with_oracles oa ob sa sb =
  C.api_glue_cm_join_fast_hc hc equal_state (current_cfg ()) (function C.SLeft -> oa | C.SRight -> ob) sa sb

(* Join hook: feed Cvalue oracle from both join sides into MultidimGlue_core cm_join. *)
let () =
  Abstractions.Hooks.register @@ fun (module Abstract : Abstractions.S) ->
  match Abstract.Val.get Main_values.CVal.key, Abstract.Dom.get Domain.key with
  | None, _ | _, None -> (module Abstract)
  | Some get_cval, Some get_state ->
    let module Eval_mod = Evaluation.Make (Abstract.Ctx) (Abstract.Val) (Abstract.Loc) (Abstract.Dom) in
    let module Dom = struct
      include Abstract.Dom
      let join a b =
        if a == b then a
        else
          let sa = get_state a and sb = get_state b in
          if equal_state sa sb then join a b
          else begin
            let r = join (set Domain.key C.api_glue_cm_top a) (set Domain.key C.api_glue_cm_top b) in
            (* Building the oracles evaluates nothing: [eval_side] evaluates only when called. *)
            let eval_side side_state =
              let vref = ref Eval_mod.Valuation.empty in
              fun exp ->
                match fst (Eval_mod.evaluate ~valuation:!vref side_state exp) with
                | `Bottom -> Cvalue.V.top
                | `Value (valuation, vl) -> vref := valuation; get_cval vl
            in
            let oa = mk_exp_oracle (eval_side a) sa and ob = mk_exp_oracle (eval_side b) sb in
            set Domain.key (join_states_with_oracles oa ob sa sb) r
          end
    end in
    (module struct module Ctx = Abstract.Ctx module Val = Abstract.Val module Loc = Abstract.Loc module Dom = Dom end)
