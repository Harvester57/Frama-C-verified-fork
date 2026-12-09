(* verified-multidim: an Eva abstract domain whose typed memory, symbolic
   array segmentation, wraparound-guarded bound expressions, checked cell
   locations, multi-base referer-preserving cell memory, and domain transfer
   functions are the extracted MultidimGlue_core + Multidim_core
   (../../../multidim-glue-verified/rocq/extracted/multidim_glue_rocq.ml).

   This file is unverified glue. It mirrors the Frama-C plumbing of the native
   multidim domain (Frama-C 35.0~~dev, plugins/eva/src/domains/multidim/,
   LGPL-2.1, CEA): Eva datatype boilerplate, bijective Base/Comp/Field
   interning, C type & expression translation into MultidimGlue_core types,
   oracle construction, ACSL extension parsing (array_partition and
   eva_domain_scope), and Eva domain + join_hook registration.
   It eliminates all 8 live Multidim soundness defects (#24-#31) and both live
   crashes (oracle_addrof_crash, partition_empty_crash), and handles recursive
   calls soundly (without aborting). See ./NOTES.md. *)

open Frama_c_kernel
open Lattice_bounds
open Eva
module C = Multidim_glue_rocq
module Alarmset = Eva__Alarmset
module Parameters = Eva__Parameters
module Abstractions = Eva__Abstractions
module Evaluation = Eva__Evaluation

open Bottom.Operators

(* ------------------------------------------------------------------------ *)
(* Local weak hash-consing over Multidim_glue_rocq ptree / pset / mem       *)
(* ------------------------------------------------------------------------ *)

let mix h x = (h * 65599) lxor x

module Ps_hc = struct
  let root_hash = function
    | C.Empty -> 0x13579bdf
    | C.Leaf (k, ()) -> mix 1 (Z.hash k)
    | C.Branch (p, b, _, _) -> mix (mix 2 (Z.hash p)) (Z.hash b)

  let node_hash = function
    | C.Empty -> 0x13579bdf
    | C.Leaf (k, ()) -> mix 1 (Z.hash k)
    | C.Branch (p, b, l, r) ->
      mix (mix (mix (mix 2 (Z.hash p)) (Z.hash b)) (root_hash l)) (root_hash r)

  module Weak_node = Weak.Make (struct
    type t = C.pset

    let equal a b =
      if a == b then true
      else
        match a, b with
        | C.Empty, C.Empty -> true
        | C.Leaf (k1, ()), C.Leaf (k2, ()) -> Z.equal k1 k2
        | C.Branch (p1, b1, l1, r1), C.Branch (p2, b2, l2, r2) ->
          l1 == l2 && r1 == r2 && Z.equal p1 p2 && Z.equal b1 b2
        | _, _ -> false

    let hash = node_hash
  end)

  module Tag_map = Ephemeron.K1.Make (struct
    type t = C.pset
    let equal a b = a == b
    let hash = node_hash
  end)

  let table = Weak_node.create 1024
  let tags : int Tag_map.t = Tag_map.create 1024
  let next_tag = ref 1

  let intern (node : C.pset) : C.pset =
    match node with
    | C.Empty -> C.Empty
    | _ -> Weak_node.merge table node

  let tag_of (node : C.pset) : int =
    match node with
    | C.Empty -> 0
    | _ ->
      (match Tag_map.find_opt tags node with
       | Some id -> id
       | None ->
         let id = !next_tag in
         incr next_tag;
         Tag_map.replace tags node id;
         id)
end

module Mem_hc = struct
  module Weak_mem = Weak.Make (struct
    type t = C.mem
    let equal a b = a == b || a = b
    let hash = Hashtbl.hash
  end)

  let table = Weak_mem.create 2048

  let intern (m : C.mem) : C.mem = Weak_mem.merge table m
end

module Entry_hc = struct
  let entry_hash ((m, r) : C.cm_entry) : int =
    mix (Hashtbl.hash m) (Ps_hc.root_hash r)

  module Weak_entry = Weak.Make (struct
    type t = C.cm_entry
    let equal a b = a == b || (fst a == fst b && snd a == snd b)
    let hash = entry_hash
  end)

  let table = Weak_entry.create 2048

  let intern (e : C.cm_entry) : C.cm_entry = Weak_entry.merge table e
end

module Map_hc = struct
  let root_hash = function
    | C.Empty -> 0x13579bdf
    | C.Leaf (k, e) -> mix (mix 1 (Z.hash k)) (Entry_hc.entry_hash e)
    | C.Branch (p, b, _, _) -> mix (mix 2 (Z.hash p)) (Z.hash b)

  let node_hash = function
    | C.Empty -> 0x13579bdf
    | C.Leaf (k, e) -> mix (mix 1 (Z.hash k)) (Entry_hc.entry_hash e)
    | C.Branch (p, b, l, r) ->
      mix (mix (mix (mix 2 (Z.hash p)) (Z.hash b)) (root_hash l)) (root_hash r)

  module Weak_node = Weak.Make (struct
    type t = C.cm_entry C.ptree

    let equal a b =
      if a == b then true
      else
        match a, b with
        | C.Empty, C.Empty -> true
        | C.Leaf (k1, e1), C.Leaf (k2, e2) -> e1 == e2 && Z.equal k1 k2
        | C.Branch (p1, b1, l1, r1), C.Branch (p2, b2, l2, r2) ->
          l1 == l2 && r1 == r2 && Z.equal p1 p2 && Z.equal b1 b2
        | _, _ -> false

    let hash = node_hash
  end)

  module Tag_map = Ephemeron.K1.Make (struct
    type t = C.cm_entry C.ptree
    let equal a b = a == b
    let hash = node_hash
  end)

  let table = Weak_node.create 2048
  let tags : int Tag_map.t = Tag_map.create 2048
  let next_tag = ref 1

  let intern (node : C.cm_entry C.ptree) : C.cm_entry C.ptree =
    match node with
    | C.Empty -> C.Empty
    | _ -> Weak_node.merge table node

  let tag_of (node : C.cm_entry C.ptree) : int =
    match node with
    | C.Empty -> 0
    | _ ->
      (match Tag_map.find_opt tags node with
       | Some id -> id
       | None ->
         let id = !next_tag in
         incr next_tag;
         Tag_map.replace tags node id;
         id)
end

(* Parametric verified fast_eq = (==) and canonical weak hash-consing hooks. *)
let hc : C.cm_hc =
  C.api_glue_mk_cm_hc
    Map_hc.intern ( == )
    Ps_hc.intern ( == )
    Mem_hc.intern ( == )
    Entry_hc.intern ( == )

let opt_ps_phys_eq (a : C.pset option) (b : C.pset option) : bool =
  match a, b with
  | None, None -> true
  | Some x, Some y -> x == y
  | _, _ -> false

let opt_ps_tag : C.pset option -> int = function
  | None -> -1
  | Some s -> Ps_hc.tag_of s

(* ------------------------------------------------------------------------ *)
(* Bijective interning: Base.t, compinfo, fieldinfo -> Z.t                  *)
(* ------------------------------------------------------------------------ *)

let bid_tbl : int Base.Hashtbl.t = Base.Hashtbl.create 257
let bid_rev : (int, Base.t) Hashtbl.t = Hashtbl.create 257
let bid_counter = ref 0

let bid (b : Base.t) : Z.t =
  if Base.is_null b then Z.zero
  else
    match Base.Hashtbl.find_opt bid_tbl b with
    | Some i -> Z.of_int i
    | None ->
      incr bid_counter;
      Base.Hashtbl.replace bid_tbl b !bid_counter;
      Hashtbl.replace bid_rev !bid_counter b;
      Z.of_int !bid_counter

let vid (vi : Cil_types.varinfo) : Z.t = bid (Base.of_varinfo vi)

let base_of_bid (z : Z.t) : Base.t option =
  if Z.equal z Z.zero then Some Base.null
  else if Z.fits_int z then Hashtbl.find_opt bid_rev (Z.to_int z)
  else None

let varinfo_of_bid (z : Z.t) : Cil_types.varinfo option =
  match base_of_bid z with
  | Some (Base.Var (vi, _)) -> Some vi
  | _ -> None

let fid_tbl : int Cil_datatype.Fieldinfo.Hashtbl.t =
  Cil_datatype.Fieldinfo.Hashtbl.create 127
let fid_counter = ref 0

let fid (fi : Cil_types.fieldinfo) : Z.t =
  match Cil_datatype.Fieldinfo.Hashtbl.find_opt fid_tbl fi with
  | Some i -> Z.of_int i
  | None ->
    incr fid_counter;
    Cil_datatype.Fieldinfo.Hashtbl.replace fid_tbl fi !fid_counter;
    Z.of_int !fid_counter

let comp_env_tbl : (int, C.comp_info) Hashtbl.t = Hashtbl.create 64
let comp_keys_tbl : (int, C.field_id list) Hashtbl.t = Hashtbl.create 64
let comp_env_cache : C.comp_env option ref = ref None
let bid_mtyp_tbl : (int, C.mtyp) Hashtbl.t = Hashtbl.create 257

(* ------------------------------------------------------------------------ *)
(* C types -> C.mtyp and comp_env registration                              *)
(* ------------------------------------------------------------------------ *)

let rec mtyp_of_typ (ty : Cil_types.typ) : C.mtyp =
  match Ast_types.C.unroll_node ty with
  | Cil_types.TVoid -> C.TVoid
  | Cil_types.TInt ik ->
    C.TInt (Z.of_int (Cil.bitsSizeOfInt ik), Cil.isSigned ik)
  | Cil_types.TEnum ei ->
    C.TInt (Z.of_int (Cil.bitsSizeOfInt ei.Cil_types.ekind),
            Cil.isSigned ei.Cil_types.ekind)
  | Cil_types.TFloat fk ->
    let bits =
      match fk with
      | Cil_types.FFloat -> 32
      | Cil_types.FDouble -> 64
      | _ -> (try Cil.bitsSizeOf ty with Cil.SizeOfError _ -> 64)
    in
    C.TFloat (Z.of_int bits)
  | Cil_types.TPtr _ | Cil_types.TFun _ -> C.TPtr
  | Cil_types.TArray (elem, len_opt) ->
    let len =
      match len_opt with
      | None -> None
      | Some e ->
        (match Cil.constFoldToInt e with
         | Some n when Z.sign n >= 0 -> Some n
         | _ -> None)
    in
    C.TArr (mtyp_of_typ elem, len)
  | Cil_types.TComp ci ->
    let sz =
      try Some (Z.of_int (Cil.bitsSizeOf ty))
      with Cil.SizeOfError _ -> None
    in
    register_comp ci;
    C.TComp (Z.of_int ci.Cil_types.ckey, ci.Cil_types.cstruct, sz)
  | Cil_types.TBuiltin_va_list | Cil_types.TNamed _ -> C.TVoid

and register_comp (ci : Cil_types.compinfo) : unit =
  let ckey = ci.Cil_types.ckey in
  if not (Hashtbl.mem comp_env_tbl ckey) then begin
    (* Insert placeholder first to break recursive pointer/struct cycles. *)
    Hashtbl.replace comp_env_tbl ckey
      { C.cmp_id = Z.of_int ckey; cmp_struct = ci.Cil_types.cstruct; cmp_fields = [] };
    let fields = Option.value ~default:[] ci.Cil_types.cfields in
    let key_ids = ref [] in
    let cfields =
      List.map
        (fun fi ->
           let f_id = fid fi in
           let f_off, f_width =
             try
               let o, w = Cil.fieldBitsOffset fi in
               Z.of_int o, Z.of_int w
             with Cil.SizeOfError _ -> Z.zero, Z.zero
           in
           let f_typ = mtyp_of_typ fi.Cil_types.ftype in
           let f_vol = Ast_types.C.is_volatile fi.Cil_types.ftype in
           if Ast_types.C.is_integral fi.Cil_types.ftype then
             key_ids := f_id :: !key_ids;
           { C.fd_id = f_id; fd_typ = f_typ; fd_off = f_off;
             fd_width = f_width; fd_volatile = f_vol })
        fields
    in
    Hashtbl.replace comp_env_tbl ckey
      { C.cmp_id = Z.of_int ckey; cmp_struct = ci.Cil_types.cstruct; cmp_fields = cfields };
    Hashtbl.replace comp_keys_tbl ckey (List.rev !key_ids);
    comp_env_cache := None
  end

let current_comp_env () : C.comp_env =
  match !comp_env_cache with
  | Some env -> env
  | None ->
    let env = Hashtbl.fold (fun _ ci acc -> ci :: acc) comp_env_tbl [] in
    comp_env_cache := Some env;
    env

let current_cfg () : C.cfg =
  let disj = Parameters.MultidimDisjunctiveInvariants.get () in
  let limit = max 1 (Parameters.MultidimSegmentLimit.get ()) in
  let keys cid =
    if Z.fits_int cid then
      Option.value ~default:[] (Hashtbl.find_opt comp_keys_tbl (Z.to_int cid))
    else []
  in
  C.api_mk_cfg disj limit keys

let base_typ_fn (z : C.base_id0) : C.mtyp option =
  if Z.fits_int z then
    let i = Z.to_int z in
    match Hashtbl.find_opt bid_mtyp_tbl i with
    | Some _ as res -> res
    | None ->
      (match base_of_bid z with
       | Some (Base.Var (vi, _)) ->
         let mt = mtyp_of_typ vi.Cil_types.vtype in
         Hashtbl.replace bid_mtyp_tbl i mt;
         Some mt
       | _ -> None)
  else None

let is_weak_base (z : C.base_id0) : bool =
  match base_of_bid z with
  | Some b -> Base.is_weak b
  | None -> true

let ityp_of_typ (ty : Cil_types.typ) : C.ityp =
  match Ast_types.C.unroll_node ty with
  | Cil_types.TInt ik ->
    let bits = Z.of_int (Cil.bitsSizeOfInt ik) in
    if Cil.isSigned ik then C.ISigned bits else C.IUnsigned bits
  | Cil_types.TEnum ei ->
    let bits = Z.of_int (Cil.bitsSizeOfInt ei.Cil_types.ekind) in
    if Cil.isSigned ei.Cil_types.ekind then C.ISigned bits else C.IUnsigned bits
  | _ -> C.IUnbounded

(* ------------------------------------------------------------------------ *)
(* Conversions: Ival / Cvalue.V / Flagged_value <-> Multidim_glue itv/mval  *)
(* ------------------------------------------------------------------------ *)

let itv_of_ival (i : Ival.t) : C.itv option =
  if Ival.is_bottom i || (Ival.is_float i && not (Ival.is_zero i)) then None
  else
    try
      let mn, mx, r, m = Ival.min_max_r_mod i in
      let singleton =
        match mn, mx with Some a, Some b -> Z.equal a b | _ -> false
      in
      if singleton || Z.sign m <= 0 then
        Some { C.min = mn; max0 = mx; rem = Z.zero; modu = Z.one }
      else
        Some { C.min = mn; max0 = mx; rem = r; modu = m }
    with _ -> None

let ival_of_itv (i : C.itv) : Ival.t =
  let m = if Z.sign i.C.modu <= 0 then Z.one else i.C.modu in
  let r = Z.erem i.C.rem m in
  try Ival.inject_interval ~min:i.C.min ~max:i.C.max0 ~rem:r ~modu:m
  with _ -> Ival.inject_range i.C.min i.C.max0

let bases_of_hptset_lat (s : Base.SetLattice.t) : C.bases =
  match s with
  | Base.SetLattice.Top -> C.BasesTop
  | Base.SetLattice.Set hs ->
    let l = Base.Hptset.fold (fun b acc -> bid b :: acc) hs [] in
    C.BasesSet (List.sort_uniq Z.compare l)

let bases_to_v (bs : C.bases) : Cvalue.V.t =
  match bs with
  | C.BasesTop -> Cvalue.V.top
  | C.BasesSet [] -> Cvalue.V.inject_ival Ival.top
  | C.BasesSet l ->
    let hs =
      List.fold_left
        (fun acc z ->
           match base_of_bid z with
           | Some b -> Base.Hptset.add b acc
           | None -> acc)
        Base.Hptset.empty l
    in
    if Base.Hptset.is_empty hs then Cvalue.V.top
    else Cvalue.V.inject_top_origin Origin.unknown hs

let sval_of_cvalue (v : Cvalue.V.t) : C.sval =
  if Cvalue.V.is_bottom v then C.SBot
  else
    try
      let iv = Cvalue.V.project_ival v in
      match itv_of_ival iv with
      | Some itv -> C.SInt itv
      | None -> C.SAny (C.BasesSet [])
    with Cvalue.V.Not_based_on_null ->
      C.SAny (bases_of_hptset_lat (Cvalue.V.get_bases v))

let cvalue_of_sval (sv : C.sval) : Cvalue.V.t =
  match sv with
  | C.SBot -> Cvalue.V.bottom
  | C.SInt itv -> Cvalue.V.inject_ival (ival_of_itv itv)
  | C.SAny bs -> bases_to_v bs

let mval_of_cvalue ?(initialized = true) (v : Cvalue.V.t) : C.mval =
  { C.mv_v = sval_of_cvalue v;
    mv_init = if initialized then C.SurelyInit else C.MaybeUninit }

let mval_of_flagged (fv : Cvalue.V.t Eval.flagged_value) : C.mval =
  let sv =
    match fv.Eval.v with
    | `Bottom -> C.SBot
    | `Value v -> sval_of_cvalue v
  in
  let init = if fv.Eval.initialized then C.SurelyInit else C.MaybeUninit in
  { C.mv_v = sv; mv_init = init }

let bit_of_flagged (fv : Cvalue.V.t Eval.flagged_value) : C.bit =
  C.api_mv_to_bit (mval_of_flagged fv)

(* ------------------------------------------------------------------------ *)
(* Bound expressions (Eva_ast.exp -> C.bexp)                                *)
(* ------------------------------------------------------------------------ *)

let vars_of_eva_exp (e : Eva_ast.exp) : C.var_id list =
  let s = Eva_ast.vars_in_exp e in
  Cil_datatype.Varinfo.Set.fold (fun vi acc -> vid vi :: acc) s []

let rec collect_offset_indices (off : Eva_ast.offset) : C.bexp list =
  match off with
  | Eva_ast.NoOffset -> []
  | Eva_ast.Field (_, sub) -> collect_offset_indices sub
  | Eva_ast.Index (e, sub) -> bexp_of_exp e :: collect_offset_indices sub

and lval_base_and_indices (lv : Eva_ast.lval) : (C.base_id0 * C.bexp list) option =
  match lv.Eva_ast.node with
  | Eva_ast.Var vi, off -> Some (vid vi, collect_offset_indices off)
  | Eva_ast.Mem _, _ -> None

and bexp_of_exp (e : Eva_ast.exp) : C.bexp =
  match e.Eva_ast.node with
  | Eva_ast.Const (Eva_ast.CInt64 (z, _, _)) -> C.BEConst z
  | Eva_ast.Const (Eva_ast.CChr ch) -> C.BEConst (Z.of_int (Char.code ch))
  | Eva_ast.Const (Eva_ast.CEnum (ei, _)) ->
    (match Cil.constFoldToInt ei.Cil_types.eival with
     | Some z -> C.BEConst z
     | None -> C.BEOther [])
  | Eva_ast.Lval ({ Eva_ast.node = Eva_ast.Var vi, Eva_ast.NoOffset; _ }) ->
    C.BEVar (vid vi)
  | Eva_ast.UnOp (Eva_ast.Neg, e1, _) ->
    C.BENeg (ityp_of_typ e.Eva_ast.typ, bexp_of_exp e1)
  | Eva_ast.BinOp (Eva_ast.PlusA, e1, e2, _) ->
    C.BEAdd (ityp_of_typ e.Eva_ast.typ, bexp_of_exp e1, bexp_of_exp e2)
  | Eva_ast.BinOp (Eva_ast.MinusA, e1, e2, _) ->
    C.BESub (ityp_of_typ e.Eva_ast.typ, bexp_of_exp e1, bexp_of_exp e2)
  | Eva_ast.CastE (dst_ty, e1) ->
    C.BECast (ityp_of_typ dst_ty, bexp_of_exp e1)
  | Eva_ast.AddrOf lv ->
    (match lval_base_and_indices lv with
     | Some (b, idxs) -> C.BEAddrOf (b, idxs)
     | None -> C.BEOther (vars_of_eva_exp e))
  | Eva_ast.StartOf lv ->
    (match lval_base_and_indices lv with
     | Some (b, idxs) -> C.BEStartOf (b, idxs)
     | None -> C.BEOther (vars_of_eva_exp e))
  | Eva_ast.BinOp (Eva_ast.MinusPP, e1, e2, _) ->
    let b1 =
      match e1.Eva_ast.node with
      | Eva_ast.AddrOf lv | Eva_ast.StartOf lv -> lval_base_and_indices lv
      | _ -> None
    and b2 =
      match e2.Eva_ast.node with
      | Eva_ast.AddrOf lv | Eva_ast.StartOf lv -> lval_base_and_indices lv
      | _ -> None
    in
    (match b1, b2 with
     | Some (id1, idx1), Some (id2, idx2) when Z.equal id1 id2 ->
       C.BEAddrDiff (id1, idx1, idx2)
     | _ -> C.BEOther (vars_of_eva_exp e))
  | _ -> C.BEOther (vars_of_eva_exp e)

(* ------------------------------------------------------------------------ *)
(* Oracle construction and checked CellLocation translation                 *)
(* ------------------------------------------------------------------------ *)

let mk_mem_oracle (state : C.cm_state) : C.oracle =
  fun v ->
    match base_typ_fn v with
    | None -> C.top
    | Some ty ->
      let loc = C.api_glue_cloc_of_var v ty in
      match C.api_glue_cm_get (fun _ -> C.top) state loc with
      | Some { C.mv_v = C.SInt itv; _ } -> itv
      | _ -> C.top

let mk_exp_oracle_from_fn (eval_exp : Eva_ast.exp -> Cvalue.V.t) (state : C.cm_state) :
    C.oracle =
  let mem_o = mk_mem_oracle state in
  fun v ->
    match varinfo_of_bid v with
    | None -> mem_o v
    | Some vi ->
      let e = Eva_ast.Build.var_exp vi in
      let cv = eval_exp e in
      match sval_of_cvalue cv with
      | C.SInt itv -> itv
      | _ -> mem_o v

let valuation_eval_exp (state : C.cm_state) valuation (e : Eva_ast.exp) : Cvalue.V.t =
  match valuation.Abstract_domain.find e with
  | `Value { Eval.value = { Eval.v = `Value cv; _ }; _ } -> cv
  | `Value { Eval.value = { Eval.v = `Bottom; _ }; _ } -> Cvalue.V.bottom
  | `Top ->
    (match e.Eva_ast.node with
     | Eva_ast.Lval ({ Eva_ast.node = Eva_ast.Var vi, Eva_ast.NoOffset; _ }) ->
       let v = vid vi in
       let itv = mk_mem_oracle state v in
       Cvalue.V.inject_ival (ival_of_itv itv)
     | _ -> Cvalue.V.top)

let bound_bounds_of_exp (eval_exp : Eva_ast.exp -> Cvalue.V.t) (o : C.oracle)
    (e : Eva_ast.exp) : (C.mbound * C.mbound) option =
  let be = bexp_of_exp e in
  match C.api_glue_bound_of_exp_guarded o be with
  | Some b -> Some (b, b)
  | None ->
    (* Fallback to constant interval bounds from the Cvalue oracle (sound). *)
    let cv = eval_exp e in
    (match sval_of_cvalue cv with
     | C.SInt itv ->
       (match itv.C.min, itv.C.max0 with
        | Some lo, Some hi -> Some (C.BConst lo, C.BConst hi)
        | _ -> None)
     | _ ->
       let itv = C.api_glue_co_eval_exp o be in
       (match itv.C.min, itv.C.max0 with
        | Some lo, Some hi -> Some (C.BConst lo, C.BConst hi)
        | _ -> None))

let rec aoffset_of_eva_offset (eval_exp : Eva_ast.exp -> Cvalue.V.t) (o : C.oracle)
    (host_typ : Cil_types.typ) (off : Eva_ast.offset) : C.aoffset option =
  match off with
  | Eva_ast.NoOffset -> Some (C.ANoOffset (mtyp_of_typ host_typ))
  | Eva_ast.Field (fi, sub) ->
    let ci = fi.Cil_types.fcomp in
    register_comp ci;
    if Ast_types.C.is_volatile fi.Cil_types.ftype then None
    else
      (match aoffset_of_eva_offset eval_exp o fi.Cil_types.ftype sub with
       | Some sub_ao ->
         Some (C.AField (Z.of_int ci.Cil_types.ckey, ci.Cil_types.cstruct, fid fi, sub_ao))
       | None -> None)
  | Eva_ast.Index (idx_e, sub) ->
    (match Ast_types.C.unroll_node host_typ with
     | Cil_types.TArray (elem_typ, _) ->
       (match aoffset_of_eva_offset eval_exp o elem_typ sub,
              bound_bounds_of_exp eval_exp o idx_e with
        | Some sub_ao, Some (lo_b, hi_b) ->
          let ao = C.AIndex (lo_b, hi_b, mtyp_of_typ elem_typ, sub_ao) in
          if C.api_glue_ao_in_bounds o (mtyp_of_typ host_typ) ao then Some ao
          else None
        | _ -> None)
     | _ -> None)

let bits_pts_of_cvalue (v : Cvalue.V.t) : (C.base_id0 * C.itv) list option =
  match v with
  | Cvalue.V.Top _ -> None
  | Cvalue.V.Map _ ->
    let ok = ref true in
    let entries =
      Cvalue.V.fold_topset_ok
        (fun b byte_iv acc ->
           if Base.is_null b || Ival.is_bottom byte_iv then acc
           else
             let bit_iv = Ival.scale (Z.of_int 8) byte_iv in
             match itv_of_ival bit_iv with
             | Some itv -> (bid b, itv) :: acc
             | None -> ok := false; acc)
        v []
    in
    if !ok && entries <> [] then Some entries else None

let cloc_of_eva_lval (eval_exp : Eva_ast.exp -> Cvalue.V.t) (o : C.oracle)
    (lv : Eva_ast.lval) : C.cloc option =
  match lv.Eva_ast.node with
  | Eva_ast.Var vi, off ->
    let ao = aoffset_of_eva_offset eval_exp o vi.Cil_types.vtype off in
    Some (C.api_glue_cloc_of_lval_var (vid vi) ao)
  | Eva_ast.Mem ptr_e, off ->
    let pointed_typ =
      match Ast_types.C.unroll_node ptr_e.Eva_ast.typ with
      | Cil_types.TPtr t -> t
      | _ -> lv.Eva_ast.typ
    in
    let base_ptr, idx_opt =
      match ptr_e.Eva_ast.node with
      | Eva_ast.BinOp (Eva_ast.PlusPI, p, idx, _) ->
        (match C.api_glue_bound_of_exp_guarded o (bexp_of_exp idx) with
         | Some b -> p, Some b
         | None -> ptr_e, None)
      | _ -> ptr_e, None
    in
    let ptr_val = eval_exp base_ptr in
    (match bits_pts_of_cvalue ptr_val with
     | None -> None
     | Some pts ->
       let sub_ao = aoffset_of_eva_offset eval_exp o pointed_typ off in
       let cl =
         C.api_glue_cloc_of_lval_mem (current_comp_env ()) base_typ_fn o
           (mtyp_of_typ pointed_typ) idx_opt sub_ao pts
       in
       if cl = [] then None else Some cl)

let cloc_of_precise_loc (_o : C.oracle) (ploc : Precise_locs.precise_location) :
    C.cloc option =
  (* Imprecise/builtin assigns locations (e.g., memcpy/memset/ACSL assigns)
     may span multiple elements or bytes; erase the whole touched base soundly
     by passing None for the sub-offset. *)
  let loc = Precise_locs.imprecise_location ploc in
  match loc.Locations.addr with
  | Addresses.Bits.Top _ -> None
  | Addresses.Bits.Map _ ->
    let entries =
      Addresses.Bits.fold_topset_ok
        (fun b _iv acc ->
           if Base.is_null b then acc else (bid b, None) :: acc)
        loc.Locations.addr []
    in
    if entries = [] then None else Some entries

(* ------------------------------------------------------------------------ *)
(* O(1) hash-consed Datatype helpers for C.cm_state                         *)
(* ------------------------------------------------------------------------ *)

let equal_state (a : C.cm_state) (b : C.cm_state) : bool =
  a == b
  || (a.C.cm_map == b.C.cm_map
      && opt_ps_phys_eq a.C.cm_tracked b.C.cm_tracked)

let compare_state (a : C.cm_state) (b : C.cm_state) : int =
  if equal_state a b then 0
  else
    let c = Int.compare (Map_hc.tag_of a.C.cm_map) (Map_hc.tag_of b.C.cm_map) in
    if c <> 0 then c
    else Int.compare (opt_ps_tag a.C.cm_tracked) (opt_ps_tag b.C.cm_tracked)

let hash_state (s : C.cm_state) : int =
  mix (Map_hc.tag_of s.C.cm_map) (opt_ps_tag s.C.cm_tracked)

let pretty_state fmt (s : C.cm_state) : unit =
  if C.api_glue_cm_is_empty s then Format.pp_print_string fmt "TOP"
  else
    Format.fprintf fmt "@[<v>{%d bases}@]" (C.api_glue_cm_cardinal s)

module State_Datatype = Datatype.Make_with_collections (struct
  type t = C.cm_state
  let name = "Verified_multidim.state"
  let rehash = Datatype.identity
  let structural_descr = Structural_descr.t_abstract
  let reprs = [ C.api_glue_cm_top ]
  let compare = compare_state
  let equal = equal_state
  let hash = hash_state
  let copy = Datatype.identity
  let pretty = pretty_state
  let mem_project = Datatype.never_any_project
end)

(* ------------------------------------------------------------------------ *)
(* Verified Multidim Eva Domain                                             *)
(* ------------------------------------------------------------------------ *)

let mk_bioracle (s1 : C.cm_state) (s2 : C.cm_state) : C.bioracle =
  let o1 = mk_mem_oracle s1 and o2 = mk_mem_oracle s2 in
  function C.SLeft -> o1 | C.SRight -> o2

module Lattice = struct
  include State_Datatype

  let name = "verified-multidim"

  let top = C.api_glue_cm_top

  let is_included a b =
    if equal_state a b then true else C.api_glue_cm_is_included_hc hc a b

  let join a b =
    if equal_state a b then a
    else C.api_glue_cm_join_hc hc (current_cfg ()) (mk_bioracle a b) a b

  let widen kf stmt a b =
    if equal_state a b then a
    else
      let _prio, hint = Eva__Widen.getWidenHints kf stmt in
      let hints_fn z =
        match base_of_bid z with
        | Some b_fc ->
          let h = hint b_fc in
          Z.Set.elements (fst h)
        | None -> []
      in
      C.api_glue_cm_widen_hc hc (current_cfg ()) (mk_bioracle a b) hints_fn a b

  let narrow a b =
    if equal_state a b then `Value a
    else `Value (C.api_glue_cm_narrow_hc hc a b)
end

module Domain :
  Abstract_domain.Leaf
    with type state = C.cm_state
     and type value = Cvalue.V.t
     and type location = Precise_locs.precise_location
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

  let extract_expr ~oracle:_ _context _state _expr =
    `Value (Cvalue.V.top, None), Alarmset.all

  let extract_lval ~oracle _context state lv _loc =
    if not (Ast_types.C.is_scalar lv.Eva_ast.typ)
       || Ast_types.C.is_volatile lv.Eva_ast.typ
    then `Value (Cvalue.V.top, None), Alarmset.all
    else
      let eval_exp exp =
        match oracle exp with
        | `Value v, alarms when Alarmset.is_empty alarms -> v
        | _ -> Cvalue.V.top
      in
      let o = mk_exp_oracle_from_fn eval_exp state in
      match cloc_of_eva_lval eval_exp o lv with
      | None -> `Value (Cvalue.V.top, None), Alarmset.all
      | Some cl ->
        (match C.api_glue_cm_get o state cl with
         | None -> `Bottom, Alarmset.all
         | Some mv ->
           let cv = cvalue_of_sval mv.C.mv_v in
           let res =
             if Cvalue.V.is_bottom cv then `Bottom else `Value (cv, None)
           in
           let alarms =
             if C.api_mv_is_initialized mv then
               let origin = Eva_ast.to_cil_lval lv in
               Alarmset.(set (Alarms.Uninitialized origin) True all)
             else Alarmset.all
           in
           res, alarms)

  let assume_valuation valuation (state : state) =
    let aux expr record acc =
      let* st = acc in
      match expr.Eva_ast.node, record.Eval.reductness with
      | Eva_ast.Lval lv, (Eval.Reduced | Eval.Created)
        when Ast_types.C.is_scalar lv.Eva_ast.typ ->
        let eval_exp = valuation_eval_exp st valuation in
        let o = mk_exp_oracle_from_fn eval_exp st in
        let cl_opt = cloc_of_eva_lval eval_exp o lv in
        let incoming = mval_of_flagged record.Eval.value in
        let reduce mv' =
          match C.api_mv_narrow incoming mv' with
          | Some v -> Some v
          | None ->
            if record.Eval.value.Eval.escaping then Some C.mv_uninit else None
        in
        (match C.api_glue_dom_assume_hc hc (current_cfg ()) is_weak_base o cl_opt reduce st with
         | Some st' -> `Value st'
         | None -> `Bottom)
      | _ -> `Value st
    in
    valuation.Abstract_domain.fold aux (`Value state)

  let update valuation state = assume_valuation valuation state

  let assume ~pos:_ _expr _pos valuation state = assume_valuation valuation state

  let assigned_to_core eval_exp o av : C.dom_assigned_val =
    match av with
    | Eval.Assign v -> C.DAssign (mval_of_cvalue v)
    | Eval.Copy (right, fv) ->
      (match cloc_of_eva_lval eval_exp o right.Eval.lval with
       | Some src_cl -> C.DCopy src_cl
       | None -> C.DErase (bit_of_flagged fv))

  let assign ~pos:_ lv src assigned_value valuation state =
    if Z_or_top.is_zero (Bit_utils.sizeof lv.Eval.lval.Eva_ast.typ) then
      `Value state
    else
      let+ st = assume_valuation valuation state in
      let eval_exp = valuation_eval_exp st valuation in
      let o = mk_exp_oracle_from_fn eval_exp st in
      let dst_cl = cloc_of_eva_lval eval_exp o lv.Eval.lval in
      let src_be = Some (bexp_of_exp src) in
      let av = assigned_to_core eval_exp o assigned_value in
      C.api_glue_dom_assign_hc hc (current_cfg ()) is_weak_base base_typ_fn o dst_cl src_be av st

  let start_call ~pos:_ call recursion valuation state =
    if recursion <> None then
      (* Sound fallback for recursive calls (native multidim aborts). *)
      `Value C.api_glue_cm_top
    else
      let eval_exp = valuation_eval_exp state valuation in
      let o = mk_exp_oracle_from_fn eval_exp state in
      let args =
        List.map
          (fun arg ->
             let f_id = vid arg.Eval.formal in
             let f_ty = mtyp_of_typ arg.Eval.formal.Cil_types.vtype in
             let c_be = Some (bexp_of_exp arg.Eval.concrete) in
             let av = assigned_to_core eval_exp o arg.Eval.avalue in
             (((f_id, f_ty), c_be), av))
          call.Eval.arguments
      in
      `Value (C.api_glue_dom_start_call_hc hc (current_cfg ()) is_weak_base base_typ_fn o args state)

  let finalize_call ~pos:_ _call recursion ~pre:_ ~post =
    if recursion <> None then `Value C.api_glue_cm_top
    else `Value post

  let show_expr _valuation _state _fmt _expr = ()

  let enter_scope _kind vars state =
    let o = mk_mem_oracle state in
    let vs = List.map (fun vi -> vid vi, mtyp_of_typ vi.Cil_types.vtype) vars in
    C.api_glue_dom_enter_scope_hc hc (current_cfg ()) is_weak_base o vs state

  let leave_scope _kf vars state =
    let o = mk_mem_oracle state in
    let vs = List.map vid vars in
    C.api_glue_dom_leave_scope_hc hc (current_cfg ()) o vs state

  let logic_assign assign location state =
    let o = mk_mem_oracle state in
    let dst = cloc_of_precise_loc o location in
    let b =
      match assign with
      | None
      | Some (Eval.Frees _, _)
      | Some (Eval.Allocates _, _)
      | Some (Eval.Assigns (_, _ :: _), _) -> C.bit_top
      | Some (Eval.Assigns (_, []), _) -> C.BAny (C.BasesSet [], C.SurelyInit)
    in
    C.api_glue_dom_assign_hc hc (current_cfg ()) is_weak_base base_typ_fn o dst None (C.DErase b) state

  let interpret_acsl_extension extension _env state =
    match extension.Cil_types.ext_name with
    | "array_partition" ->
      let vi, offset, bounds = Eva_annotations.read_array_segmentation extension in
      let bounds_eva = List.map Eva_ast.translate_exp bounds in
      let lval = Eva_ast.translate_lval (Cil_types.Var vi, offset) in
      let o = mk_mem_oracle state in
      let eval_exp e =
        let itv = C.api_glue_co_eval_exp o (bexp_of_exp e) in
        Cvalue.V.inject_ival (ival_of_itv itv)
      in
      let dst = cloc_of_eva_lval eval_exp o lval in
      let bexps = List.map bexp_of_exp bounds_eva in
      C.api_glue_dom_array_partition_hc hc (current_cfg ()) o dst bexps state
    | "eva_domain_scope" ->
      let domain, vars = Eva_annotations.read_domain_scope extension in
      if domain = "verified-multidim" || domain = "multidim" then
        let bs = List.map vid vars in
        C.api_glue_dom_eva_domain_scope_hc hc bs state
      else state
    | _ -> state

  let initialize_variable lval _loc ~initialized:_ init_value state =
    let o = mk_mem_oracle state in
    let eval_exp _ = Cvalue.V.top in
    let dst = cloc_of_eva_lval eval_exp o lval in
    let b =
      match init_value with
      | Abstract_domain.Top -> C.bit_top
      | Abstract_domain.Zero -> C.BZero C.SurelyInit
    in
    C.api_glue_dom_assign_hc hc (current_cfg ()) is_weak_base base_typ_fn o dst None (C.DErase b) state

  let initialize_variable_using_type _kind vi state =
    let o = mk_mem_oracle state in
    let dst = Some (C.api_glue_cloc_of_var (vid vi) (mtyp_of_typ vi.Cil_types.vtype)) in
    C.api_glue_dom_assign_hc hc (current_cfg ()) is_weak_base base_typ_fn o dst None (C.DErase C.bit_top) state

  let relate _bases _state = Base.SetLattice.empty

  module Base_hptset_cache = Ephemeron.K1.Make (struct
    type t = Base.Hptset.t
    let equal a b = a == b
    let hash = Base.Hptset.hash
  end)

  let base_hptset_cache : C.pset Base_hptset_cache.t = Base_hptset_cache.create 256

  let pset_of_base_hptset (bases : Base.Hptset.t) : C.pset =
    match Base_hptset_cache.find_opt base_hptset_cache bases with
    | Some ps -> ps
    | None ->
      let ps =
        Base.Hptset.fold
          (fun b acc -> C.api_glue_ps_add_hc Ps_hc.intern (bid b) acc)
          bases C.api_glue_ps_empty
      in
      Base_hptset_cache.replace base_hptset_cache bases ps;
      ps

  let filter bases state =
    let keep = pset_of_base_hptset bases in
    C.api_glue_cm_filter_ps_hc hc keep state

  let project = filter

  let overwrite bases ~on ~by =
    let mods = pset_of_base_hptset bases in
    C.api_glue_cm_overwrite_ps_hc hc (current_cfg ()) mods on by

  let reuse bases ~current_input ~previous_output =
    overwrite bases ~on:current_input ~by:previous_output
end

let registered =
  let name = "verified-multidim"
  and descr =
    "Rocq-verified multidimensional array and struct domain (MultidimGlue_core + Multidim_core)."
  in
  Eva.Domain.register ~name ~descr ~priority:7 (module Domain)

(* Join hook: feed Cvalue oracle from both join sides into MultidimGlue_core
   cm_join so symbolic segment bounds compare precisely against cvalue bounds. *)
let () =
  Abstractions.Hooks.register @@ fun (module Abstract : Abstractions.S) ->
  match Abstract.Val.get Main_values.CVal.key, Abstract.Dom.get Domain.key with
  | None, _ | _, None -> (module Abstract)
  | Some get_cval, Some get_state ->
    let module Eval_mod =
      Evaluation.Make
        (Abstract.Ctx) (Abstract.Val) (Abstract.Loc) (Abstract.Dom)
    in
    let module Dom = struct
      include Abstract.Dom

      let join a b =
        let r = join (set Domain.key C.api_glue_cm_top a)
            (set Domain.key C.api_glue_cm_top b) in
        let sa = get_state a and sb = get_state b in
        if equal_state sa sb then set Domain.key sa r
        else
          let eval_side side_state =
            let vref = ref Eval_mod.Valuation.empty in
            fun exp ->
              let v, _alarms = Eval_mod.evaluate ~valuation:!vref side_state exp in
              match v with
              | `Bottom -> Cvalue.V.top
              | `Value (valuation, vl) ->
                vref := valuation;
                get_cval vl
          in
          let oa = mk_exp_oracle_from_fn (eval_side a) sa in
          let ob = mk_exp_oracle_from_fn (eval_side b) sb in
          let bio = function C.SLeft -> oa | C.SRight -> ob in
          let joined = C.api_glue_cm_join_hc hc (current_cfg ()) bio sa sb in
          set Domain.key joined r
    end in
    (module struct
      module Ctx = Abstract.Ctx
      module Val = Abstract.Val
      module Loc = Abstract.Loc
      module Dom = Dom
    end)
