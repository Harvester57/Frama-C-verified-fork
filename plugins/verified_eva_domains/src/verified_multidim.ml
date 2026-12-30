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

(* Zero-closure weak hash-consing over Multidim_glue_rocq ptree / pset / mem
   (avoids Dropin_bridge CPS case closure allocations in Weak.Make.find_aux).
   Uses balanced bounded leaf sampling (descending to a leaf when b <= 1). *)
module Make_ptree_hc_fast (V : sig type t val eq : t -> t -> bool val hash : t -> int val val_size : int val size : int val budget : int end) = struct
  module Val_hc = B.Make_weak_val (struct type t = V.t let equal = V.eq and hash = V.hash and initial_size = V.val_size end)
  let rec descend_leaf acc = function
    | C.Empty -> acc
    | C.Leaf (k, v) -> B.mix_pt (B.mix_pt acc (Z.hash k)) (V.hash v)
    | C.Branch (p, m, l, r) ->
      let hp = Z.hash p and hm = Z.hash m in
      let acc' = B.mix_pt (B.mix_pt acc hp) hm in
      descend_leaf acc' (if (hp lxor hm) land 1 = 0 then l else r)
  let rec sample_balanced b acc = function
    | C.Empty -> acc
    | C.Leaf (k, v) -> B.mix_pt (B.mix_pt acc (Z.hash k)) (V.hash v)
    | C.Branch (p, m, l, r) ->
      let hp = Z.hash p and hm = Z.hash m in
      let acc' = B.mix_pt (B.mix_pt acc hp) hm in
      if b <= 1 then descend_leaf acc' (if (hp lxor hm) land 1 = 0 then l else r)
      else let h = b lsr 1 in sample_balanced (b - h) (sample_balanced h acc' l) r
  let shallow_hash = function
    | C.Empty -> 0x13579bdf
    | C.Leaf (k, v) -> B.fmix (B.mix_pt (B.mix_pt 1 (Z.hash k)) (V.hash v))
    | C.Branch (p, m, l, r) ->
      let hp = Z.hash p and hm = Z.hash m in
      B.fmix (descend_leaf (B.mix_pt (B.mix_pt 2 hp) hm) (if (hp lxor hm) land 1 = 0 then l else r))
  let node_hash = function
    | C.Empty -> 0x13579bdf
    | C.Leaf (k, v) -> B.fmix (B.mix_pt (B.mix_pt 1 (Z.hash k)) (V.hash v))
    | C.Branch (p, m, l, r) ->
      let acc0 = B.mix_pt (B.mix_pt 2 (Z.hash p)) (Z.hash m) in
      let h = V.budget lsr 1 in
      B.fmix (sample_balanced (V.budget - h) (sample_balanced h acc0 l) r)
  let equal_node a b =
    a == b || match a, b with
    | C.Empty, C.Empty -> true
    | C.Leaf (k1, v1), C.Leaf (k2, v2) -> v1 == v2 && Z.equal k1 k2
    | C.Branch (p1, m1, l1, r1), C.Branch (p2, m2, l2, r2) -> l1 == l2 && r1 == r2 && Z.equal m1 m2 && Z.equal p1 p2
    | _ -> false
  module W = B.Make_tagged_weak (struct type t = V.t C.ptree let equal = equal_node and hash = node_hash and initial_size = V.size end)
  let intern n = match n with
    | C.Empty -> C.Empty
    | C.Leaf (k, v) -> let v' = Val_hc.intern v in W.merge (if v' == v then n else C.Leaf (k, v'))
    | C.Branch _ -> W.merge n
  let rec intern_rec ?(rehash_val = Val_hc.intern) n = match n with
    | C.Empty -> C.Empty
    | C.Leaf (k, v) -> let v' = rehash_val v in W.merge (if v' == v then n else C.Leaf (k, v'))
    | C.Branch (p, m, l, r) ->
      let l' = intern_rec ~rehash_val l and r' = intern_rec ~rehash_val r in
      W.merge (if l' == l && r' == r then n else C.Branch (p, m, l', r'))
  let tag_of n = match n with C.Empty -> 0 | _ -> W.tag_of_nonempty intern n
  let phys_eq = W.phys_eq
end

module Ps_hc = Make_ptree_hc_fast (struct type t = unit let eq () () = true and hash () = 1 and val_size = 16 and size = 1024 and budget = 4 end)

let hash_init = function C.SurelyInit -> 1 | C.MaybeUninit -> 2
let hash_bases = function C.BasesTop -> 3 | C.BasesSet l -> B.hash_list Z.hash 5 l
let hash_bit = function C.BUninit -> 11 | C.BZero i -> B.mix_pt 12 (hash_init i) | C.BAny (bs, i) -> B.mix_pt (B.mix_pt 13 (hash_bases bs)) (hash_init i)
let hash_sval = function C.SBot -> 21 | C.SInt i -> B.hash_bounds (i.C.min, i.C.max0, i.C.rem, i.C.modu) | C.SAny bs -> B.mix_pt 23 (hash_bases bs)
let rec hash_mem_k f k acc = function [] -> acc | _ when k <= 0 -> acc | x :: tl -> hash_mem_k f (k - 1) (f acc x) tl
let rec hash_mem_b d = function
  | C.MRaw b -> B.mix_pt 31 (hash_bit b)
  | C.MScalar (mv, _) -> B.mix_pt 32 (B.mix_pt (hash_sval mv.C.mv_v) (hash_init mv.C.mv_init))
  | C.MStruct (cid, b, fs) ->
    let h = B.mix_pt (B.mix_pt (B.mix_pt 33 (Z.hash cid)) (hash_bit b)) (List.length fs) in
    if d <= 0 then h else hash_mem_k (fun a (fid, m) -> B.mix_pt (B.mix_pt a (Z.hash fid)) (hash_mem_b (d - 1) m)) 4 h fs
  | C.MDisj (cid, ds) ->
    let h = B.mix_pt (B.mix_pt 34 (Z.hash cid)) (List.length ds) in
    if d <= 0 then h else hash_mem_k (fun a (_, m) -> B.mix_pt a (hash_mem_b (d - 1) m)) 3 h ds
  | C.MUnion (fid, b, m) -> let h = B.mix_pt (B.mix_pt 35 (Z.hash fid)) (hash_bit b) in if d <= 0 then h else B.mix_pt h (hash_mem_b (d - 1) m)
  | C.MArray (_, (_, o0), segs, b) ->
    let h = B.mix_pt (B.mix_pt (B.mix_pt 36 (Z.hash o0)) (hash_bit b)) (List.length segs) in
    if d <= 0 then h else hash_mem_k (fun a (m, (_, o)) -> B.mix_pt (B.mix_pt a (Z.hash o)) (hash_mem_b (d - 1) m)) 4 h segs

let hash_mem (m : C.mem) = B.fmix (hash_mem_b 1 m)
let opt_z_eq a b = match a, b with None, None -> true | Some x, Some y -> Z.equal x y | _ -> false
let itv_eq (a : C.itv) (b : C.itv) =
  a == b || (opt_z_eq a.C.min b.C.min && opt_z_eq a.C.max0 b.C.max0 && Z.equal a.C.rem b.C.rem && Z.equal a.C.modu b.C.modu)
let bases_eq a b = match a, b with C.BasesTop, C.BasesTop -> true | C.BasesSet l1, C.BasesSet l2 -> B.list_equal Z.equal l1 l2 | _ -> false
let bit_eq a b = a == b || match a, b with
  | C.BUninit, C.BUninit -> true | C.BZero i1, C.BZero i2 -> i1 = i2
  | C.BAny (b1, i1), C.BAny (b2, i2) -> i1 = i2 && bases_eq b1 b2 | _ -> false
let sval_eq a b = a == b || match a, b with
  | C.SBot, C.SBot -> true | C.SInt i1, C.SInt i2 -> itv_eq i1 i2
  | C.SAny b1, C.SAny b2 -> bases_eq b1 b2 | _ -> false
let mval_eq (a : C.mval) (b : C.mval) = a == b || (a.C.mv_init = b.C.mv_init && sval_eq a.C.mv_v b.C.mv_v)
let rec mtyp_eq a b = a == b || match a, b with
  | C.TVoid, C.TVoid | C.TPtr, C.TPtr -> true
  | C.TInt (w1, s1), C.TInt (w2, s2) -> s1 = s2 && Z.equal w1 w2
  | C.TFloat w1, C.TFloat w2 -> Z.equal w1 w2
  | C.TArr (e1, l1), C.TArr (e2, l2) -> opt_z_eq l1 l2 && mtyp_eq e1 e2
  | C.TComp (i1, s1, sz1), C.TComp (i2, s2, sz2) -> s1 = s2 && Z.equal i1 i2 && opt_z_eq sz1 sz2 | _ -> false
let mbound_eq a b = a == b || match a, b with
  | C.BConst x, C.BConst y -> Z.equal x y | C.BVar (v1, c1), C.BVar (v2, c2) -> Z.equal v1 v2 && Z.equal c1 c2 | _ -> false
let abound_eq (b1, a1) (b2, a2) = Z.equal a1 a2 && mbound_eq b1 b2
let val_list_eq l1 l2 = B.list_equal (fun (f1, v1) (f2, v2) -> Z.equal f1 f2 && Z.equal v1 v2) l1 l2
let rec mem_fast_eq (a : C.mem) (b : C.mem) = a == b || match a, b with
  | C.MRaw b1, C.MRaw b2 -> bit_eq b1 b2
  | C.MScalar (v1, t1), C.MScalar (v2, t2) -> mval_eq v1 v2 && mtyp_eq t1 t2
  | C.MStruct (c1, b1, fs1), C.MStruct (c2, b2, fs2) ->
    Z.equal c1 c2 && bit_eq b1 b2 && B.list_equal (fun (f1, m1) (f2, m2) -> Z.equal f1 f2 && mem_fast_eq m1 m2) fs1 fs2
  | C.MDisj (c1, ds1), C.MDisj (c2, ds2) ->
    Z.equal c1 c2 && B.list_equal (fun (v1, m1) (v2, m2) -> val_list_eq v1 v2 && mem_fast_eq m1 m2) ds1 ds2
  | C.MUnion (f1, b1, m1), C.MUnion (f2, b2, m2) -> Z.equal f1 f2 && bit_eq b1 b2 && mem_fast_eq m1 m2
  | C.MArray (t1, a1, s1, b1), C.MArray (t2, a2, s2, b2) ->
    mtyp_eq t1 t2 && abound_eq a1 a2 && bit_eq b1 b2 && B.list_equal (fun (m1, x1) (m2, x2) -> mem_fast_eq m1 m2 && abound_eq x1 x2) s1 s2
  | _ -> false
module Mem_hc = B.Make_weak_val (struct type t = C.mem let equal = mem_fast_eq and hash = hash_mem and initial_size = 16384 end)
let entry_hash ((m, r) : C.cm_entry) = B.mix_pt (hash_mem m) (Ps_hc.shallow_hash r)
module Map_hc = Make_ptree_hc_fast (struct
  type t = C.cm_entry let eq a b = a == b || (fst a == fst b && snd a == snd b) and hash = entry_hash and val_size = 16384 and size = 65536 and budget = 8
end)
module Pset_cache = B.Make_pset_cache (struct
  type pset = C.pset let name = "Verified_multidim.Pset_cache" and empty = C.api_glue_ps_empty
  let add k s = C.api_glue_ps_add_hc Ps_hc.intern k s and base_id = B.bijective_bid and initial_size = 256
end)

(* Direct Patricia lookup matching HptKeyBits.encode_key (fail-closed true if bit overflows int). *)
let pt_mem_z (k : Z.t) (t : 'a C.ptree) : bool =
  let u = if Z.sign k >= 0 then Z.shift_left k 1 else Z.pred (Z.neg (Z.shift_left k 1)) in
  let rec go = function
    | C.Empty -> false
    | C.Leaf (k', _) -> Z.equal k k'
    | C.Branch (_, b, l, r) ->
      if not (Z.fits_int b) then true
      else let bi = Z.to_int b in if bi < 0 then go l else if Z.testbit u bi then go r else go l
  in go t

let hc : C.cm_hc =
  C.api_glue_mk_cm_hc Map_hc.intern Map_hc.phys_eq Ps_hc.intern Ps_hc.phys_eq Mem_hc.intern ( == ) Map_hc.Val_hc.intern ( == )
let opt_ps_eq a b = match a, b with None, None -> true | Some x, Some y -> x == y | _ -> false
let opt_ps_tag = function None -> -1 | Some s -> Ps_hc.tag_of s

(* Project-scoped Comp / Field interning and C types -> C.mtyp *)
module Fid_intern = B.Make_project_interner (Cil_datatype.Fieldinfo.Hashtbl) (struct let name = "Verified_multidim.Fid" and size = 127 end)
let fid (fi : Cil_types.fieldinfo) = Fid_intern.intern_z fi
module Comp_env_tbl = B.Make_project_int_tbl (struct
  type t = C.comp_info let name = "Verified_multidim.Comp_env" and repr = { C.cmp_id = Z.zero; cmp_struct = true; cmp_fields = [] } and size = 64
end)
module Comp_keys_tbl = B.Make_project_int_tbl (struct type t = C.field_id list let name = "Verified_multidim.Comp_keys" and repr = [] and size = 64 end)
module Comp_env_data = B.Make_serializable_data (struct type t = C.comp_env let name = "Verified_multidim.comp_env" and repr = [] end)
module Comp_env_cache = State_builder.Option_ref (Comp_env_data) (struct let name = "Verified_multidim.Comp_env_cache" and dependencies = [ Ast.self ] end)
module Bid_mtyp_tbl = B.Make_project_int_tbl (struct type t = C.mtyp let name = "Verified_multidim.Bid_mtyp" and repr = C.TVoid and size = 257 end)
(* Non-marshaled project-scoped mutable cache state with explicit dependencies. *)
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

(* Cached per-project cfg with direct invalidation hooks (no global epoch refs). *)
type cfg_slot = { mutable cs_disj : bool; mutable cs_limit : int; mutable cs_gen : int; mutable cs_cfg : C.cfg option }
let cfg_clear_hooks : (unit -> unit) list ref = ref []
let register_cfg_clear_hook fn = cfg_clear_hooks := fn :: !cfg_clear_hooks
let clear_cfg_caches () = List.iter (fun fn -> fn ()) !cfg_clear_hooks
module Cfg_cache = struct
  include B.Make_ephemeral_project_ref (struct
    type t = cfg_slot let name = "Verified_multidim.Cfg_cache" and label = "Cfg"
    let create () = { cs_disj = false; cs_limit = 0; cs_gen = 0; cs_cfg = None }
    let clear s = s.cs_gen <- s.cs_gen + 1; s.cs_cfg <- None; clear_cfg_caches ()
  end)
  let get_or_build mk disj limit =
    let s = !cell in
    match s.cs_cfg with
    | Some cfg when s.cs_disj = disj && s.cs_limit = limit -> cfg
    | _ ->
      let cfg = mk disj limit in
      if s.cs_disj <> disj || s.cs_limit <> limit then clear_cfg_caches ();
      s.cs_disj <- disj; s.cs_limit <- limit; s.cs_cfg <- Some cfg; cfg
end
let bump_cfg_cache () =
  let s = !Cfg_cache.cell in s.cs_gen <- s.cs_gen + 1; s.cs_cfg <- None; clear_cfg_caches ()

let () = Ast.add_monotonic_state Comp_env_cache.self

let rec mtyp_of_typ (ty : Cil_types.typ) : C.mtyp = match Ast_types.C.unroll_node ty with
  | Cil_types.TVoid | Cil_types.TBuiltin_va_list | Cil_types.TNamed _ -> C.TVoid
  | Cil_types.TInt ik -> C.TInt (Z.of_int (Cil.bitsSizeOfInt ik), Cil.isSigned ik)
  | Cil_types.TEnum ei -> C.TInt (Z.of_int (Cil.bitsSizeOfInt ei.Cil_types.ekind), Cil.isSigned ei.Cil_types.ekind)
  | Cil_types.TFloat fk ->
    C.TFloat (match fk with Cil_types.FFloat -> Z.of_int 32 | Cil_types.FDouble -> Z.of_int 64 | _ -> Option.value ~default:(Z.of_int 64) (B.typ_bits_size_opt ty))
  | Cil_types.TPtr _ | Cil_types.TFun _ -> C.TPtr
  | Cil_types.TArray (elem, len_opt) ->
    C.TArr (mtyp_of_typ elem, Stdlib.Option.bind len_opt (fun e -> match Cil.constFoldToInt e with Some n when Z.sign n >= 0 -> Some n | _ -> None))
  | Cil_types.TComp ci -> register_comp ci; C.TComp (Z.of_int ci.Cil_types.ckey, ci.Cil_types.cstruct, B.typ_bits_size_opt ty)

and register_comp (ci : Cil_types.compinfo) : unit =
  let ckey = ci.Cil_types.ckey in
  if not (Comp_env_tbl.mem ckey) then begin
    Comp_env_tbl.replace ckey { C.cmp_id = Z.of_int ckey; cmp_struct = ci.Cil_types.cstruct; cmp_fields = [] };
    let key_ids = ref [] in
    let cfields = List.map (fun fi ->
      let f_id = fid fi and f_off, f_width = Option.value ~default:(Z.zero, Z.zero) (B.field_bits_offset_opt fi) in
      if Ast_types.C.is_integral fi.Cil_types.ftype then key_ids := f_id :: !key_ids;
      { C.fd_id = f_id; fd_typ = mtyp_of_typ fi.Cil_types.ftype; fd_off = f_off; fd_width = f_width; fd_volatile = Ast_types.C.is_volatile fi.Cil_types.ftype })
      (Option.value ~default:[] ci.Cil_types.cfields) in
    Comp_env_tbl.replace ckey { C.cmp_id = Z.of_int ckey; cmp_struct = ci.Cil_types.cstruct; cmp_fields = cfields };
    Comp_keys_tbl.replace ckey (List.rev !key_ids); Comp_env_cache.clear (); bump_cfg_cache ()
  end

let current_comp_env () = Comp_env_cache.memo (fun () -> Comp_env_tbl.fold (fun _ ci acc -> ci :: acc) [])
let mk_cfg_fresh disj limit =
  let keys cid = if Z.fits_int cid then Option.value ~default:[] (Comp_keys_tbl.find_opt (Z.to_int cid)) else [] in
  C.api_mk_cfg disj limit keys
let current_cfg () =
  Cfg_cache.get_or_build mk_cfg_fresh (Parameters.MultidimDisjunctiveInvariants.get ()) (max 1 (Parameters.MultidimSegmentLimit.get ()))

let base_typ_fn (z : C.base_id0) : C.mtyp option =
  if not (Z.fits_int z) then None
  else let i = Z.to_int z in match Bid_mtyp_tbl.find_opt i with
    | Some _ as r -> r
    | None -> Option.map (fun vi -> let mt = mtyp_of_typ vi.Cil_types.vtype in Bid_mtyp_tbl.replace i mt; mt) (B.varinfo_of_bijective_bid z)

let is_weak_base z = match B.base_of_bijective_bid z with Some b -> Base.is_weak b | None -> true
let ityp_of_typ (ty : Cil_types.typ) : C.ityp = match Ast_types.C.unroll_node ty with
  | Cil_types.TInt ik | Cil_types.TEnum { Cil_types.ekind = ik; _ } ->
    let bits = Z.of_int (Cil.bitsSizeOfInt ik) in if Cil.isSigned ik then C.ISigned bits else C.IUnsigned bits
  | _ -> C.IUnbounded

(* Ival / Cvalue.V <-> Multidim_glue itv / sval / mval *)
let itv_of_ival i = Option.map (fun b -> { C.min = b.B.ib_min; max0 = b.B.ib_max; rem = b.B.ib_rem; modu = b.B.ib_modu }) (B.ival_to_bounds i)
let ival_of_itv (i : C.itv) = B.ival_of_bounds_norm ~min:i.C.min ~max:i.C.max0 ~rem:i.C.rem ~modu:i.C.modu

let sval_of_cvalue (v : Cvalue.V.t) : C.sval =
  if Cvalue.V.is_bottom v then C.SBot
  else try match itv_of_ival (Cvalue.V.project_ival v) with Some itv -> C.SInt itv | None -> C.SAny (C.BasesSet [])
  with Cvalue.V.Not_based_on_null -> match Cvalue.V.get_bases v with
    | Base.SetLattice.Top -> C.SAny C.BasesTop
    | Base.SetLattice.Set hs -> C.SAny (C.BasesSet (B.sort_dedup_z (B.bijective_bids_of_hptset hs)))

(* Fail-closed reverse marshaling: unknown base id -> Cvalue.V.top; non-integral SAny([]) -> Cvalue.V.top. *)
let cvalue_of_sval ~(is_integral : bool) : C.sval -> Cvalue.V.t = function
  | C.SBot -> Cvalue.V.bottom | C.SInt itv -> Cvalue.V.inject_ival (ival_of_itv itv) | C.SAny C.BasesTop -> Cvalue.V.top
  | C.SAny (C.BasesSet []) -> if is_integral then Cvalue.V.inject_ival Ival.top else Cvalue.V.top
  | C.SAny (C.BasesSet l) -> B.cval_top_of_bijective_bids l

let mval_of_cvalue ?(initialized = true) v = { C.mv_v = sval_of_cvalue v; mv_init = if initialized then C.SurelyInit else C.MaybeUninit }
let mval_of_flagged (fv : Cvalue.V.t Eval.flagged_value) =
  { C.mv_v = (match fv.Eval.v with `Bottom -> C.SBot | `Value v -> sval_of_cvalue v);
    mv_init = if fv.Eval.initialized then C.SurelyInit else C.MaybeUninit }
let bit_of_flagged fv = C.api_mv_to_bit (mval_of_flagged fv)

(* Bound expressions & raw offset lowering -> MultidimGlueCexp *)
let vars_of_eva_exp e = Cil_datatype.Varinfo.Set.fold (fun vi acc -> B.bijective_bid_vi vi :: acc) (Eva_ast.vars_in_exp e) []
let rec collect_offset_indices = function
  | Eva_ast.NoOffset -> [] | Eva_ast.Field (_, sub) -> collect_offset_indices sub | Eva_ast.Index (e, sub) -> bexp_of_exp e :: collect_offset_indices sub
and lval_base_and_indices (lv : Eva_ast.lval) = match lv.Eva_ast.node with Eva_ast.Var vi, off -> Some (B.bijective_bid_vi vi, collect_offset_indices off) | _ -> None
and bexp_of_exp (e : Eva_ast.exp) : C.bexp = match e.Eva_ast.node with
  | Eva_ast.Const (Eva_ast.CInt64 (z, _, _)) -> C.BEConst z
  | Eva_ast.Const (Eva_ast.CChr ch) -> C.BEConst (Z.of_int (Char.code ch))
  | Eva_ast.Const (Eva_ast.CEnum (ei, _)) -> (match Cil.constFoldToInt ei.Cil_types.eival with Some z -> C.BEConst z | None -> C.BEOther [])
  | Eva_ast.Lval { Eva_ast.node = Eva_ast.Var vi, Eva_ast.NoOffset; _ } -> C.BEVar (B.bijective_bid_vi vi)
  | Eva_ast.UnOp (Eva_ast.Neg, e1, _) -> C.BENeg (ityp_of_typ e.Eva_ast.typ, bexp_of_exp e1)
  | Eva_ast.BinOp (Eva_ast.PlusA, e1, e2, _) -> C.BEAdd (ityp_of_typ e.Eva_ast.typ, bexp_of_exp e1, bexp_of_exp e2)
  | Eva_ast.BinOp (Eva_ast.MinusA, e1, e2, _) -> C.BESub (ityp_of_typ e.Eva_ast.typ, bexp_of_exp e1, bexp_of_exp e2)
  | Eva_ast.CastE (dst_ty, e1) -> C.BECast (ityp_of_typ dst_ty, bexp_of_exp e1)
  | Eva_ast.AddrOf lv -> (match lval_base_and_indices lv with Some (b, idxs) -> C.BEAddrOf (b, idxs) | None -> C.BEOther (vars_of_eva_exp e))
  | Eva_ast.StartOf lv -> (match lval_base_and_indices lv with Some (b, idxs) -> C.BEStartOf (b, idxs) | None -> C.BEOther (vars_of_eva_exp e))
  | Eva_ast.BinOp (Eva_ast.MinusPP, e1, e2, _) ->
    let f ex = match ex.Eva_ast.node with Eva_ast.AddrOf lv | Eva_ast.StartOf lv -> lval_base_and_indices lv | _ -> None in
    (match f e1, f e2 with Some (id1, idx1), Some (id2, idx2) when Z.equal id1 id2 -> C.BEAddrDiff (id1, idx1, idx2) | _ -> C.BEOther (vars_of_eva_exp e))
  | _ -> C.BEOther (vars_of_eva_exp e)

(* Lazily memoized per-call oracles (zero table allocation when never queried;
   zero cross-call state, so always exact and leak-free). *)
module Z_tbl = Hashtbl.Make (struct type t = Z.t let equal = Z.equal and hash = Z.hash end)
let mk_memo_oracle (compute : C.var_id -> C.itv) : C.oracle =
  let tbl = ref None in
  fun v ->
    let t = match !tbl with Some t -> t | None -> let t = Z_tbl.create 16 in tbl := Some t; t in
    match Z_tbl.find_opt t v with Some iv -> iv | None -> let iv = compute v in Z_tbl.replace t v iv; iv

let top_oracle : C.oracle = fun _ -> C.top
let query_mem_var (state : C.cm_state) v =
  if not (pt_mem_z v state.C.cm_map) then C.top
  else match base_typ_fn v with None -> C.top
    | Some ty -> match C.api_glue_cm_get top_oracle state (C.api_glue_cloc_of_var v ty) with Some { C.mv_v = C.SInt itv; _ } -> itv | _ -> C.top
let mk_mem_oracle (state : C.cm_state) : C.oracle =
  if state.C.cm_map == C.Empty then top_oracle
  else mk_memo_oracle (query_mem_var state)

let mk_exp_oracle eval_exp state : C.oracle =
  let mem_o = mk_mem_oracle state in
  mk_memo_oracle (fun v ->
    match B.varinfo_of_bijective_bid v with
    | None -> mem_o v | Some vi -> match sval_of_cvalue (eval_exp (Eva_ast.Build.var_exp vi)) with C.SInt itv -> itv | _ -> mem_o v)

let valuation_eval_exp state valuation (e : Eva_ast.exp) = match valuation.Abstract_domain.find e with
  | `Value { Eval.value = { Eval.v = `Value cv; _ }; _ } -> cv
  | `Value { Eval.value = { Eval.v = `Bottom; _ }; _ } -> Cvalue.V.bottom
  | `Top -> match e.Eva_ast.node with
    | Eva_ast.Lval { Eva_ast.node = Eva_ast.Var vi, Eva_ast.NoOffset; _ } -> Cvalue.V.inject_ival (ival_of_itv (mk_mem_oracle state (B.bijective_bid_vi vi)))
    | _ -> Cvalue.V.top

let rec raw_offset_of_eva eval_exp (host_typ : Cil_types.typ) : Eva_ast.offset -> C.md_raw_offset = function
  | Eva_ast.NoOffset -> C.MRONoOffset (mtyp_of_typ host_typ)
  | Eva_ast.Field (fi, sub) ->
    let ci = fi.Cil_types.fcomp in register_comp ci;
    C.MROField (Z.of_int ci.Cil_types.ckey, ci.Cil_types.cstruct, fid fi, Ast_types.C.is_volatile fi.Cil_types.ftype, raw_offset_of_eva eval_exp fi.Cil_types.ftype sub)
  | Eva_ast.Index (idx_e, sub) ->
    let idx_civ = match sval_of_cvalue (eval_exp idx_e) with C.SInt itv -> Some itv | _ -> None in
    match B.array_elem_typ_opt host_typ with
    | Some elem_typ -> C.MROIndex (mtyp_of_typ host_typ, mtyp_of_typ elem_typ, true, bexp_of_exp idx_e, idx_civ, raw_offset_of_eva eval_exp elem_typ sub)
    | None -> C.MROIndex (mtyp_of_typ host_typ, C.TVoid, false, bexp_of_exp idx_e, idx_civ, C.MRONoOffset C.TVoid)

let cloc_of_eva_lval eval_exp o (lv : Eva_ast.lval) : C.cloc option = match lv.Eva_ast.node with
  | Eva_ast.Var vi, off -> Some (C.api_glue_cexp_cloc_of_var_raw o (B.bijective_bid_vi vi) (raw_offset_of_eva eval_exp vi.Cil_types.vtype off))
  | Eva_ast.Mem ptr_e, off ->
    let pointed_typ = Option.value ~default:lv.Eva_ast.typ (B.pointee_typ_opt ptr_e.Eva_ast.typ) in
    let base_ptr, idx_opt = match ptr_e.Eva_ast.node with
      | Eva_ast.BinOp (Eva_ast.PlusPI, p, idx, _) ->
        (match C.api_glue_bound_of_exp_guarded o (bexp_of_exp idx) with Some b -> p, Some b | None -> ptr_e, None)
      | _ -> ptr_e, None in
    let entries = match eval_exp base_ptr with
      | Cvalue.V.Top _ -> None
      | Cvalue.V.Map _ as pv ->
        Some (Cvalue.V.fold_topset_ok (fun b iv acc -> if Ival.is_bottom iv then acc else (B.bijective_bid b, itv_of_ival iv) :: acc) pv []) in
    C.api_glue_cexp_cloc_of_mem_raw_opt (current_comp_env ()) base_typ_fn o (mtyp_of_typ pointed_typ)
      idx_opt (raw_offset_of_eva eval_exp pointed_typ off) entries

(* O(1) hash-consed Datatype & Domain *)
let equal_state (a : C.cm_state) (b : C.cm_state) = a == b || (a.C.cm_map == b.C.cm_map && opt_ps_eq a.C.cm_tracked b.C.cm_tracked)
let compare_state a b =
  if equal_state a b then 0
  else B.cmp2 (Int.compare (Map_hc.tag_of a.C.cm_map) (Map_hc.tag_of b.C.cm_map)) (fun () -> Int.compare (opt_ps_tag a.C.cm_tracked) (opt_ps_tag b.C.cm_tracked))
let opt_ps_hash = function None -> 0 | Some s -> Ps_hc.node_hash s
let hash_state s = B.mix_pt (Map_hc.node_hash s.C.cm_map) (opt_ps_hash s.C.cm_tracked)
let pp_cm_state_summary fmt is_empty card = if is_empty then Format.pp_print_string fmt "TOP" else Format.fprintf fmt "@[<v>{%d bases}@]" card
let pretty_state fmt s = pp_cm_state_summary fmt (C.api_glue_cm_is_empty s) (C.api_glue_cm_cardinal s)
let mk_bioracle s1 s2 = let o1 = mk_mem_oracle s1 and o2 = mk_mem_oracle s2 in function C.SLeft -> o1 | C.SRight -> o2
let rehash_entry ((m, r) : C.cm_entry) = Map_hc.Val_hc.intern (Mem_hc.intern m, Ps_hc.intern_rec r)
let rehash_state (s : C.cm_state) =
  { C.cm_map = Map_hc.intern_rec ~rehash_val:rehash_entry s.C.cm_map; cm_tracked = Option.map (fun ps -> Ps_hc.intern_rec ps) s.C.cm_tracked }

(* Bounded project-scoped binary caches.
   - Inc_cache keys only on cm_map (cm_is_included_hc ignores cm_tracked).
   - Join_map_cache is NON-symmetric (TypedMemory keeps left operand's type) and
     keys on ordered (a, b) with equal_state (so cm_tracked is merged inside
     Rocq on misses), cleared directly by Cfg_cache/deps.
   - Widen_cache keys on (kf_id, stmt_sid, a, b) with equal_state AND validates
     exact per-base int widen hints from Eva__Widen.getWidenHints so
     mid-analysis dynamic widen-hint updates never return stale outputs.
   - Narrow_cache is non-symmetric (cm_narrow_hc favors its first non-top operand). *)
let cfg_deps =
  [ Ast.self; Parameters.MultidimDisjunctiveInvariants.self; Parameters.MultidimSegmentLimit.self ]
let eval_deps =
  Ast.self :: Parameters.MultidimDisjunctiveInvariants.self :: Parameters.MultidimSegmentLimit.self
  :: Parameters.OracleDepth.self :: Parameters.ReductionDepth.self :: Parameters.WarnPointerComparison.self
  :: Parameters.UndefinedPointerComparisonPropagateAll.self :: Parameters.WarnSignedConvertedDowncast.self
  :: Parameters.SubdivideNonLinear.self :: Parameters.SubdivideNonLinearFunction.self
  :: Parameters.SLevel.self :: Parameters.SlevelFunction.self :: []

module Inc_cache = B.Make_binary_cache (struct
  type key = C.cm_state type res = bool
  let name = "Verified_multidim.Inc" and equal a b = a.C.cm_map == b.C.cm_map and hash a = Map_hc.node_hash a.C.cm_map and symmetric = false and size = 16384
end)
module Join_map_cache = struct
  type slot = JEmpty | JEntry of C.cm_state * C.cm_state * C.cm_state
  let size = 16384 and mask = 16383
  module Ref = Make_ephemeral_project_ref_deps (struct
    type t = slot array let name = "Verified_multidim.Join_map" and label = "Arr"
    let dependencies = cfg_deps
    let create () = Array.make size JEmpty and clear a = Array.fill a 0 size JEmpty
  end)
  let () = register_cfg_clear_hook (fun () -> let a = !Ref.cell in Array.fill a 0 size JEmpty)
  let slot_idx ha hb = ((ha * 65599) lxor (hb * 17) lxor (hb lsr 12)) land mask
  let merge_idempotent_bioracle mk_bo f (a : C.cm_state) (b : C.cm_state) =
    if equal_state a b then a
    else
      let arr = !Ref.cell and idx = slot_idx (hash_state a) (hash_state b) in
      match Array.unsafe_get arr idx with
      | JEntry (a', b', r) when equal_state a a' && equal_state b b' -> r
      | _ -> let r = f (mk_bo a b) a b in Array.unsafe_set arr idx (JEntry (a, b, r)); r
end
module Widen_cache = struct
  type slot = WEmpty | WEntry of int * int * C.cm_state * C.cm_state * (Base.t * Z.Set.t) list * C.cm_state
  let size = 4096 and mask = 4095
  module Ref = Make_ephemeral_project_ref_deps (struct
    type t = slot array let name = "Verified_multidim.Widen" and label = "Arr"
    let dependencies = cfg_deps
    let create () = Array.make size WEmpty and clear a = Array.fill a 0 size WEmpty
  end)
  let () = register_cfg_clear_hook (fun () -> let a = !Ref.cell in Array.fill a 0 size WEmpty)
  let slot_idx kf_id sid ha hb = (((kf_id * 131 + sid) * 65599) lxor (ha * 17) lxor hb) land mask
  let rec collect_bases acc = function
    | C.Empty -> acc
    | C.Leaf (k, _) ->
      (match B.base_of_bijective_bid k with Some b_fc -> Base.Set.add b_fc acc | None -> acc)
    | C.Branch (_, _, l, r) -> collect_bases (collect_bases acc l) r
  let hints_snap hint_fn m1 m2 =
    Base.Set.fold (fun b acc -> (b, fst (hint_fn b)) :: acc) (collect_bases (collect_bases Base.Set.empty m1) m2) []
  let snap_matches hint_fn snap =
    List.for_all (fun (b, s) -> let cur = fst (hint_fn b) in cur == s || Z.Set.equal cur s) snap
  let merge_widen kf stmt mk_bo f (a : C.cm_state) (b : C.cm_state) =
    if equal_state a b then a
    else
      let kf_id = Kernel_function.get_id kf and sid = stmt.Cil_types.sid in
      let _, hint_fn = Eva__Widen.getWidenHints kf stmt in
      let arr = !Ref.cell in
      let idx = slot_idx kf_id sid (hash_state a) (hash_state b) in
      match Array.unsafe_get arr idx with
      | WEntry (k', s', a', b', snap, r)
        when k' = kf_id && s' = sid && equal_state a a' && equal_state b b' && snap_matches hint_fn snap -> r
      | _ ->
        let hints z = match B.base_of_bijective_bid z with Some b_fc -> Z.Set.elements (fst (hint_fn b_fc)) | None -> [] in
        let r = f (mk_bo a b) hints a b in
        let snap = hints_snap hint_fn a.C.cm_map b.C.cm_map in
        Array.unsafe_set arr idx (WEntry (kf_id, sid, a, b, snap, r)); r
end
module Narrow_cache = B.Make_binary_cache (struct
  type key = C.cm_state type res = C.cm_state
  let name = "Verified_multidim.Narrow" and equal = equal_state and hash = hash_state and symmetric = false and size = 4096
end)

module Lattice = struct
  include B.Make_domain_state (struct
    type t = C.cm_state
    let datatype_name = "Verified_multidim.state" and domain_name = "verified-multidim" and top = C.api_glue_cm_top and reprs = [ C.api_glue_cm_top ]
    let compare = compare_state and equal = equal_state and hash = hash_state and copy = Datatype.identity and pretty = pretty_state and rehash = rehash_state
  end)
  let is_included a b =
    Inc_cache.merge_reflexive_or (fun _ b -> b.C.cm_map == C.Empty) true (C.api_glue_cm_is_included_hc hc) a b
  let join a b =
    let cfg = current_cfg () in
    Join_map_cache.merge_idempotent_bioracle mk_bioracle (C.api_glue_cm_join_fast_hc hc equal_state cfg) a b
  let widen kf stmt a b =
    let cfg = current_cfg () in
    Widen_cache.merge_widen kf stmt mk_bioracle (C.api_glue_cm_widen_fast_hc hc equal_state cfg) a b
  let narrow a b = B.to_value (Narrow_cache.merge_idempotent_with Fun.id (C.api_glue_cm_narrow_fast_hc hc equal_state) a b)
end

module Domain :
  Abstract_domain.Leaf with type state = C.cm_state and type value = Cvalue.V.t and type location = Precise_locs.precise_location
= struct
  type value = Cvalue.V.t and state = C.cm_state and location = Precise_locs.precise_location and origin
  let value_dependencies = Abstract_value.Leaf (module Main_values.CVal) and location_dependencies = Main_locations.ploc
  include (Lattice : sig include Datatype.S_with_collections with type t = state include Abstract_domain.Lattice with type state := state end)
  include Domain_builder.Complete (Lattice)

  let empty () = C.api_glue_cm_top and extract_expr ~oracle:_ _ _ _ = B.top_cval_query
  let show_expr _ _ _ _ = () and relate _ _ = Base.SetLattice.empty

  let extract_result (lv : Eva_ast.lval) = function
    | C.MDExtTop -> B.top_cval_query
    | C.MDExtBottom -> `Bottom, Alarmset.all
    | C.MDExtVal (mv, surely_init) ->
      let cv = cvalue_of_sval ~is_integral:(Ast_types.C.is_integral lv.Eva_ast.typ) mv.C.mv_v in
      let alarms = if surely_init then Alarmset.(set (Alarms.Uninitialized (Eva_ast.to_cil_lval lv)) True all) else Alarmset.all in
      (if Cvalue.V.is_bottom cv then `Bottom else `Value (cv, None)), alarms

  let extract_lval ~oracle _context state lv _loc =
    let is_sc = Ast_types.C.is_scalar lv.Eva_ast.typ and is_vol = Ast_types.C.is_volatile lv.Eva_ast.typ in
    let o, cl_opt =
      if state.C.cm_map == C.Empty || not is_sc || is_vol then top_oracle, None
      else
        let absent_var = match lv.Eva_ast.node with
          | Eva_ast.Var vi, _ -> not (pt_mem_z (B.bijective_bid_vi vi) state.C.cm_map)
          | _ -> false
        in
        if absent_var then top_oracle, None
        else
          let eval_exp exp = match oracle exp with `Value v, a when Alarmset.is_empty a -> v | _ -> Cvalue.V.top in
          let o = mk_exp_oracle eval_exp state in
          match cloc_of_eva_lval eval_exp o lv with
          | Some ((_ :: _) as cl) when List.for_all (fun (b, _) -> not (pt_mem_z b state.C.cm_map)) cl -> o, None
          | cl_opt -> o, cl_opt
    in
    extract_result lv (C.api_glue_cexp_extract_lval is_sc is_vol o state cl_opt)

  let var_no_off_cloc vi = C.api_glue_cloc_of_var (B.bijective_bid_vi vi) (mtyp_of_typ vi.Cil_types.vtype)
  let assume_steps valuation =
    List.rev (valuation.Abstract_domain.fold (fun expr record acc ->
      match expr.Eva_ast.node, record.Eval.reductness with
      | Eva_ast.Lval lv, (Eval.Reduced | Eval.Created) when Ast_types.C.is_scalar lv.Eva_ast.typ ->
        let step st =
          match lv.Eva_ast.node with
          | Eva_ast.Var vi, Eva_ast.NoOffset ->
            Some (((top_oracle, Some (var_no_off_cloc vi)), mval_of_flagged record.Eval.value), record.Eval.value.Eval.escaping)
          | _ ->
            let eval_exp = valuation_eval_exp st valuation in let o = mk_exp_oracle eval_exp st in
            Some (((o, cloc_of_eva_lval eval_exp o lv), mval_of_flagged record.Eval.value), record.Eval.value.Eval.escaping)
        in step :: acc
      | _ -> acc) [])

  let assume_valuation valuation state =
    B.opt_to_bottom (C.api_glue_cexp_assume_step_hc_fold hc (current_cfg ()) is_weak_base (assume_steps valuation) state)
  let update valuation state = assume_valuation valuation state and assume ~pos:_ _ _ valuation state = assume_valuation valuation state

  let assigned_to_core eval_exp o = function
    | Eval.Assign v -> C.DAssign (mval_of_cvalue v)
    | Eval.Copy (right, fv) -> match cloc_of_eva_lval eval_exp o right.Eval.lval with Some src_cl -> C.DCopy src_cl | None -> C.DErase (bit_of_flagged fv)

  let assign ~pos:_ lv src assigned_value valuation state =
    let z0 = Z_or_top.is_zero (Bit_utils.sizeof lv.Eval.lval.Eva_ast.typ) in
    let steps = if z0 then [] else assume_steps valuation in
    let mk st =
      let eval_exp = valuation_eval_exp st valuation in let o = mk_exp_oracle eval_exp st in
      (((o, cloc_of_eva_lval eval_exp o lv.Eval.lval), Some (bexp_of_exp src)), assigned_to_core eval_exp o assigned_value) in
    B.opt_to_bottom (C.api_glue_cexp_assign_hc_after_steps hc (current_cfg ()) is_weak_base base_typ_fn z0 steps mk state)

  let start_call ~pos:_ call recursion valuation state =
    let eval_exp = valuation_eval_exp state valuation in let o = mk_exp_oracle eval_exp state in
    let args = if recursion <> None then [] else List.map (fun arg ->
      (((B.bijective_bid_vi arg.Eval.formal, mtyp_of_typ arg.Eval.formal.Cil_types.vtype),
        Some (bexp_of_exp arg.Eval.concrete)), assigned_to_core eval_exp o arg.Eval.avalue)) call.Eval.arguments in
    B.to_value (C.api_glue_cexp_start_call_hc hc (current_cfg ()) is_weak_base base_typ_fn o (recursion <> None) args state)

  let finalize_call ~pos:_ _call recursion ~pre:_ ~post = B.to_value (C.api_glue_cexp_finalize_call_hc (recursion <> None) post)
  let enter_scope _kind vars state =
    C.api_glue_dom_enter_scope_hc hc (current_cfg ()) is_weak_base (mk_mem_oracle state) (List.map (fun vi -> B.bijective_bid_vi vi, mtyp_of_typ vi.Cil_types.vtype) vars) state
  let leave_scope _kf vars state = C.api_glue_dom_leave_scope_hc hc (current_cfg ()) (mk_mem_oracle state) (B.bijective_bids_of_vis vars) state

  let logic_assign assign location state =
    let loc = Precise_locs.imprecise_location location in
    let dst = match loc.Locations.addr with Addresses.Bits.Top _ -> None | Addresses.Bits.Map _ -> C.api_glue_cexp_cloc_of_bases (B.non_null_bijective_bids loc) in
    let empty_from = match assign with Some (Eval.Assigns (_, []), _) -> true | _ -> false in
    C.api_glue_cexp_logic_assign_hc hc (current_cfg ()) is_weak_base base_typ_fn (mk_mem_oracle state) dst empty_from state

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
        if domain = "verified-multidim" || domain = "multidim" then C.ExtDomainScope (B.bijective_bids_of_vis vars) else C.ExtOther
      | _ -> C.ExtOther in
    C.api_glue_dom_acsl_extension_hc hc (current_cfg ()) ext state

  let initialize_variable lval _loc ~initialized:_ init_value state =
    let o = mk_mem_oracle state in
    C.api_glue_cexp_init_var_hc hc (current_cfg ()) is_weak_base base_typ_fn o (cloc_of_eva_lval (fun _ -> Cvalue.V.top) o lval) (init_value = Abstract_domain.Zero) state
  let initialize_variable_using_type _kind vi state =
    C.api_glue_cexp_init_var_type_hc hc (current_cfg ()) is_weak_base base_typ_fn (mk_mem_oracle state) (B.bijective_bid_vi vi) (mtyp_of_typ vi.Cil_types.vtype) state
  let filter bases state = C.api_glue_cm_filter_ps_hc hc (Pset_cache.of_hptset bases) state
  let project = filter
  let overwrite bases ~on ~by = C.api_glue_cm_overwrite_ps_hc hc (current_cfg ()) (Pset_cache.of_hptset bases) on by
  let reuse bases ~current_input ~previous_output = overwrite bases ~on:current_input ~by:previous_output
end

let registered =
  Eva.Domain.register ~name:"verified-multidim"
    ~descr:"Rocq-verified multidimensional array and struct domain (MultidimGlue_core + Multidim_core)." ~priority:7 (module Domain)

let join_states_with_oracles oa ob sa sb =
  C.api_glue_cm_join_fast_hc hc equal_state (current_cfg ()) (function C.SLeft -> oa | C.SRight -> ob) sa sb

type 'd prod_join_slot = PEmpty | PEntry of 'd * 'd * C.cm_state
type pure_join_slot = QEmpty | QEntry of C.cm_state * C.cm_state * C.cm_state
type 'd prod_join_state = {
  mutable pe_od : int;
  mutable pe_rd : int;
  mutable pe_wpc : [ `All | `Pointer | `None ];
  mutable pe_upcp : bool;
  mutable pe_wscd : bool;
  mutable pe_sub : int;
  mutable pe_subf : Parameters.SubdivideNonLinearFunction.t;
  mutable pe_sl : int;
  mutable pe_slf : Parameters.SlevelFunction.t;
  pe_arr : 'd prod_join_slot array;
}
let hook_counter = ref 0

let () =
  Abstractions.Hooks.register @@ fun (module Abstract : Abstractions.S) ->
  match Abstract.Val.get Main_values.CVal.key, Abstract.Dom.get Domain.key with
  | None, _ | _, None -> (module Abstract)
  | Some get_cval, Some get_state ->
    let module Eval_mod = Evaluation.Make (Abstract.Ctx) (Abstract.Val) (Abstract.Loc) (Abstract.Dom) in
    incr hook_counter;
    let hook_id = !hook_counter in
    let pure_size = 16384 and pure_mask = 16383 in
    let pj_size = 4096 and pj_mask = 4095 in
    let mk_pj_state () = {
      pe_od = Parameters.OracleDepth.get ();
      pe_rd = Parameters.ReductionDepth.get ();
      pe_wpc = Parameters.WarnPointerComparison.get ();
      pe_upcp = Parameters.UndefinedPointerComparisonPropagateAll.get ();
      pe_wscd = Parameters.WarnSignedConvertedDowncast.get ();
      pe_sub = Parameters.SubdivideNonLinear.get ();
      pe_subf = Parameters.SubdivideNonLinearFunction.get ();
      pe_sl = Parameters.SLevel.get ();
      pe_slf = Parameters.SlevelFunction.get ();
      pe_arr = Array.make pj_size PEmpty;
    } in
    let module Pure_join_ref = Make_ephemeral_project_ref_deps (struct
      type t = pure_join_slot array
      let name = Printf.sprintf "Verified_multidim.Pure_join_%d" hook_id and label = "Arr"
      let dependencies = cfg_deps
      let create () = Array.make pure_size QEmpty
      let clear a = Array.fill a 0 pure_size QEmpty
    end) in
    let module Prod_join_ref = Make_ephemeral_project_ref_deps (struct
      type t = Abstract.Dom.t prod_join_state
      let name = Printf.sprintf "Verified_multidim.Prod_join_%d" hook_id and label = "Arr"
      let dependencies = eval_deps
      let create = mk_pj_state
      let clear s = Array.fill s.pe_arr 0 pj_size PEmpty
    end) in
    let () = register_cfg_clear_hook (fun () -> Array.fill !Pure_join_ref.cell 0 pure_size QEmpty) in
    let () = register_cfg_clear_hook (fun () -> Array.fill (!Prod_join_ref.cell).pe_arr 0 pj_size PEmpty) in
    let sync_pj_params s =
      let od = Parameters.OracleDepth.get ()
      and rd = Parameters.ReductionDepth.get ()
      and wpc = Parameters.WarnPointerComparison.get ()
      and upcp = Parameters.UndefinedPointerComparisonPropagateAll.get ()
      and wscd = Parameters.WarnSignedConvertedDowncast.get ()
      and sub = Parameters.SubdivideNonLinear.get ()
      and subf = Parameters.SubdivideNonLinearFunction.get ()
      and sl = Parameters.SLevel.get ()
      and slf = Parameters.SlevelFunction.get () in
      if s.pe_od <> od || s.pe_rd <> rd || s.pe_wpc <> wpc || s.pe_upcp <> upcp
         || s.pe_wscd <> wscd || s.pe_sub <> sub || s.pe_subf != subf
         || s.pe_sl <> sl || s.pe_slf != slf
      then (
        Array.fill s.pe_arr 0 pj_size PEmpty;
        s.pe_od <- od; s.pe_rd <- rd; s.pe_wpc <- wpc; s.pe_upcp <- upcp;
        s.pe_wscd <- wscd; s.pe_sub <- sub; s.pe_subf <- subf;
        s.pe_sl <- sl; s.pe_slf <- slf
      )
    in
    let slot_idx mask ha hb = ((ha * 65599) lxor (hb * 17) lxor (hb lsr 12)) land mask in
    let module Dom = struct
      include Abstract.Dom
      let join a b =
        if a == b then a
        else let sa = get_state a and sb = get_state b in
          if equal_state sa sb then join a b
          else begin
            let r = join (set Domain.key C.api_glue_cm_top a) (set Domain.key C.api_glue_cm_top b) in
            ignore (current_cfg ());
            let pure_arr = !Pure_join_ref.cell in
            let qidx = slot_idx pure_mask (hash_state sa) (hash_state sb) in
            match Array.unsafe_get pure_arr qidx with
            | QEntry (sa', sb', cm) when equal_state sa sa' && equal_state sb sb' ->
              set Domain.key cm r
            | _ ->
              let pjs = !Prod_join_ref.cell in
              sync_pj_params pjs;
              let pj_arr = pjs.pe_arr in
              let idx = slot_idx pj_mask (Abstract.Dom.hash a) (Abstract.Dom.hash b) in
              match Array.unsafe_get pj_arr idx with
              | PEntry (a', b', cm)
                when (a == a' || Abstract.Dom.equal a a') && (b == b' || Abstract.Dom.equal b b') ->
                set Domain.key cm r
              | _ ->
                let queried = ref false in
                let eval_side side_state =
                  let vref = ref Eval_mod.Valuation.empty in
                  fun exp ->
                    queried := true;
                    match fst (Eval_mod.evaluate ~valuation:!vref side_state exp) with
                    | `Bottom -> Cvalue.V.top | `Value (valuation, vl) -> vref := valuation; get_cval vl
                in
                let cm = join_states_with_oracles (mk_exp_oracle (eval_side a) sa) (mk_exp_oracle (eval_side b) sb) sa sb in
                if not !queried then Array.unsafe_set pure_arr qidx (QEntry (sa, sb, cm))
                else Array.unsafe_set pj_arr idx (PEntry (a, b, cm));
                set Domain.key cm r
          end
    end in
    (module struct module Ctx = Abstract.Ctx module Val = Abstract.Val module Loc = Abstract.Loc module Dom = Dom end)
