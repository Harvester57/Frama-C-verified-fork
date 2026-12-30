(* verified-equality: Eva domain adapter delegating partition, lattice, kills,
   C-expression key canonicalization, bit-exact float keying (#117),
   AddrOf/StartOf address/dependency extraction (#21), scope sentinels, and
   call/recursion lifecycle to the extracted, Rocq-verified Equality_core
   (../../../equality-verified/rocq/extracted/), backed by HptmapVerified
   Patricia trees with weak hash-consing via Dropin_bridge. Keeps #198
   Alarmset.all. See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Equality_core_rocq
module G = Dropin_glue
module B = Dropin_bridge
module Alarmset = Eva__Alarmset
module Parameters = Eva__Parameters
module Cvalue_forward = Eva__Cvalue_forward

(* Weak hash-consing + lazy Ephemeron.K1 unique tags via Dropin_bridge *)

let rec hash_list_k k f acc = function
  | [] -> acc
  | _ when k <= 0 -> acc
  | x :: tl -> hash_list_k (k - 1) f (B.mix acc (f x)) tl

let hash_unop o = Z.hash (C.unop_tag o)
let hash_binop o = Z.hash (C.binop_tag o)

let hash_sty = function C.TyInt (b, s) -> B.mix3 1 (Z.hash b) (B.hash_bool s) | C.TyFloat d -> B.mix 2 (B.hash_bool d) | C.TyPtr -> 3
let rec hash_sym_d d = function
  | C.EConstInt (v, b, s) -> B.mix4 11 (Z.hash v) (Z.hash b) (B.hash_bool s)
  | C.EConstFloat (v, dbl) -> B.mix3 12 (Z.hash v) (B.hash_bool dbl)
  | C.ELVar (v, t, vol) -> B.mix4 13 (Z.hash v) (hash_sty t) (B.hash_bool vol)
  | C.ELMem (p, t, vol) ->
    let hp = if d <= 0 then 0 else hash_sym_d (d - 1) p in
    B.mix4 14 hp (hash_sty t) (B.hash_bool vol)
  | C.EAddrOf l -> B.mix 15 (if d <= 0 then 0 else hash_sym_d (d - 1) l)
  | C.EUnOp (o, a, t) ->
    let ha = if d <= 0 then 0 else hash_sym_d (d - 1) a in
    B.mix4 16 (hash_unop o) ha (hash_sty t)
  | C.EBinOp (o, a, b, t) ->
    let ha = if d <= 0 then 0 else hash_sym_d (d - 1) a in
    let hb = if d <= 0 then 0 else hash_sym_d (d - 1) b in
    B.mix (B.mix4 17 (hash_binop o) ha hb) (hash_sty t)
  | C.ECast (t, a) -> B.mix3 18 (hash_sty t) (if d <= 0 then 0 else hash_sym_d (d - 1) a)
let hash_sym e = hash_sym_d 5 e

let sym_fast_eq (a : C.sym_expr) (b : C.sym_expr) = a == b || C.api_sym_expr_eqb a b
module Sym_hc = B.Make_tagged_weak (struct type t = C.sym_expr let equal = sym_fast_eq and hash = hash_sym and initial_size = 4096 end)

let rec intern_sym = function
  | (C.EConstInt _ | C.EConstFloat _ | C.ELVar _) as e -> Sym_hc.intern e
  | C.ELMem (p, t, vol) -> Sym_hc.intern (C.ELMem (intern_sym p, t, vol))
  | C.EAddrOf l -> Sym_hc.intern (C.EAddrOf (intern_sym l))
  | C.EUnOp (o, a, t) -> Sym_hc.intern (C.EUnOp (o, intern_sym a, t))
  | C.EBinOp (o, a, b, t) -> Sym_hc.intern (C.EBinOp (o, intern_sym a, intern_sym b, t))
  | C.ECast (t, a) -> Sym_hc.intern (C.ECast (t, intern_sym a))

let hash_itv = function
  | C.IItvBot -> 1 | C.IItvTop -> 2
  | C.IItvList l -> hash_list_k 16 (fun (a, b) -> B.mix (Z.hash a) (Z.hash b)) (List.length l) l

let rec hash_zmap acc = function
  | [] -> acc
  | (k, i) :: tl -> hash_zmap (B.mix (B.mix acc (Z.hash k)) (hash_itv i)) tl
let rec hash_zlist acc = function
  | [] -> acc
  | x :: tl -> hash_zlist (B.mix acc (Z.hash x)) tl
let hash_zone = function
  | C.ZTop (C.BSTop, o) -> B.mix 5 (Z.hash o)
  | C.ZTop (C.BSFin l, o) -> hash_zlist (B.mix 6 (Z.hash o)) l
  | C.ZMap m -> hash_zmap 7 m

let zone_fast_eq (a : C.zone) (b : C.zone) = a == b || C.api_zone_eqb a b
module Zone_hc = B.Make_tagged_weak (struct type t = C.zone let equal = zone_fast_eq and hash = hash_zone and initial_size = 4096 end)
let z_bottom_hc = Zone_hc.intern C.z_bottom and z_top_hc = Zone_hc.intern C.z_top

(* Zero-closure weak hash-consing for C.ptree (avoids Dropin_bridge CPS case closures).
   Uses balanced bounded leaf sampling (budget 8, descending to a leaf when b <= 1). *)
module Make_ptree_hc_fast (V : sig type t val eq : t -> t -> bool val hash : t -> int val val_size : int val size : int end) = struct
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
  let node_hash = function
    | C.Empty -> 0x13579bdf
    | C.Leaf (k, v) -> B.fmix (B.mix_pt (B.mix_pt 1 (Z.hash k)) (V.hash v))
    | C.Branch (p, m, l, r) ->
      let acc0 = B.mix_pt (B.mix_pt 2 (Z.hash p)) (Z.hash m) in
      B.fmix (sample_balanced 4 (sample_balanced 4 acc0 l) r)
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
end

let hash_sym_list l = hash_list_k 16 hash_sym 7 l
let eq_class_equal c1 c2 = B.list_equal sym_fast_eq c1 c2 and eq_class_hash c = hash_sym_list c
(* Hash-cons bucket values via Make_ptree_hc_fast so identical buckets share pointer
   identity and hooks' ( == ) value equality hits in O(1) with zero CPS closures. *)
module Eqs_hc = Make_ptree_hc_fast (struct
  type t = C.eq_bucket let val_size = 16384 and size = 16384
  let eq = B.list_equal (fun (e1, c1) (e2, c2) -> sym_fast_eq e1 e2 && eq_class_equal c1 c2)
  let hash = hash_list_k 16 (fun (e, c) -> B.mix (hash_sym e) (eq_class_hash c)) 11
end)
module Dep_hc = Make_ptree_hc_fast (struct
  type t = C.dep_bucket let val_size = 16384 and size = 16384
  let eq = B.list_equal (fun (e1, z1) (e2, z2) -> sym_fast_eq e1 e2 && zone_fast_eq z1 z2)
  let hash = hash_list_k 16 (fun (e, z) -> B.mix (hash_sym e) (hash_zone z)) 13
end)
module Rev_hc = Make_ptree_hc_fast (struct
  type t = C.sym_expr list let eq = eq_class_equal and hash = eq_class_hash and val_size = 16384 and size = 16384
end)

let hooks : C.eq_hc_hooks =
  C.api_mk_eq_hc_hooks Eqs_hc.intern ( == ) ( == ) Dep_hc.intern ( == ) ( == ) Rev_hc.intern ( == ) ( == ) Zone_hc.intern ( == )
let register_deps deps st = C.api_eq_register_deps_hc hooks deps st

let equal_state (s1 : C.eq_domain_state) (s2 : C.eq_domain_state) =
  s1 == s2 || ((s1.C.eds_eqs == s2.C.eds_eqs || Eqs_hc.tag_of s1.C.eds_eqs = Eqs_hc.tag_of s2.C.eds_eqs)
               && (s1.C.eds_deps == s2.C.eds_deps || Dep_hc.tag_of s1.C.eds_deps = Dep_hc.tag_of s2.C.eds_deps)
               && (s1.C.eds_modified == s2.C.eds_modified || Zone_hc.tag_of s1.C.eds_modified = Zone_hc.tag_of s2.C.eds_modified))
let cmp_state (s1 : C.eq_domain_state) (s2 : C.eq_domain_state) =
  if s1 == s2 then 0 else
    B.cmp3 (Int.compare (Eqs_hc.tag_of s1.C.eds_eqs) (Eqs_hc.tag_of s2.C.eds_eqs))
      (fun () -> Int.compare (Dep_hc.tag_of s1.C.eds_deps) (Dep_hc.tag_of s2.C.eds_deps))
      (fun () -> Int.compare (Zone_hc.tag_of s1.C.eds_modified) (Zone_hc.tag_of s2.C.eds_modified))
let hash_state (s : C.eq_domain_state) =
  B.mix3 (Eqs_hc.node_hash s.C.eds_eqs) (Dep_hc.node_hash s.C.eds_deps) (hash_zone s.C.eds_modified)
let rehash_state (s : C.eq_domain_state) : C.eq_domain_state =
  { C.eds_eqs = Eqs_hc.intern_rec ~rehash_val:(fun b -> Eqs_hc.Val_hc.intern (List.map (fun (e, c) -> (intern_sym e, List.map intern_sym c)) b)) s.C.eds_eqs;
    eds_deps = Dep_hc.intern_rec ~rehash_val:(fun b -> Dep_hc.Val_hc.intern (List.map (fun (e, z) -> (intern_sym e, Zone_hc.intern z)) b)) s.C.eds_deps;
    eds_modified = Zone_hc.intern s.C.eds_modified;
    eds_rev = { C.eri_by_base = Rev_hc.intern_rec ~rehash_val:(fun l -> Rev_hc.Val_hc.intern (List.map intern_sym l)) s.C.eds_rev.C.eri_by_base;
                eri_top = List.map intern_sym s.C.eds_rev.C.eri_top } }

let rec pretty_sym_raw fmt = function
  | C.EConstInt (v, _, _) -> Format.pp_print_string fmt (Z.to_string v)
  | C.EConstFloat (v, d) -> Format.fprintf fmt "float%s(0x%s)" (if d then "64" else "32") (Z.format "%x" v)
  | C.ELVar (v, _, _) -> G.pretty_zid fmt v | C.ELMem (p, _, _) -> Format.fprintf fmt "*(%a)" pretty_sym_raw p
  | C.EAddrOf l -> Format.fprintf fmt "&(%a)" pretty_sym_raw l
  | C.EUnOp (_, a, _) | C.ECast (_, a) -> Format.fprintf fmt "op(%a)" pretty_sym_raw a
  | C.EBinOp (_, a, b, _) -> Format.fprintf fmt "op(%a, %a)" pretty_sym_raw a pretty_sym_raw b

module Sym_key = Datatype.Make_with_hashtbl (struct
  include Datatype.Serializable_undefined
  type t = C.sym_expr
  let name = "Verified_equality.Sym_key" and reprs = [ C.EConstInt (Z.zero, Z.one, false) ]
  let equal = sym_fast_eq and compare = Datatype.undefined and hash = hash_sym and copy = Datatype.identity and pretty = pretty_sym_raw
end)
module Eva_exp_data = B.Make_serializable_data (struct
  type t = Eva_ast.exp let name = "Verified_equality.Eva_exp_data" and repr = List.hd Eva_ast.Exp.reprs
end)
module Reverse_tbl = State_builder.Hashtbl (Sym_key.Hashtbl) (Eva_exp_data) (struct
  let name = "Verified_equality.Reverse_tbl" and dependencies = [ Ast.self ] and size = 1024
end)
let () = Ast.add_monotonic_state Reverse_tbl.self

let remember key e = if not (Reverse_tbl.mem key) then Reverse_tbl.replace key e
let eva_exp_of key = Reverse_tbl.find_opt key
let pretty_sym fmt e = match eva_exp_of e with Some x -> Eva_ast.Exp.pretty fmt x | None -> pretty_sym_raw fmt e
let pretty_class fmt c = Format.fprintf fmt "@[<hov 1>{%a}@]" (Format.pp_print_list ~pp_sep:(fun f () -> Format.fprintf f "@ = ") pretty_sym) c
let eqs_is_empty (s : C.eq_domain_state) = C.api_eqs_is_empty s.C.eds_eqs
let equivalent_exps key state = List.filter_map eva_exp_of (C.api_eqd_find_equivalents key state)
let pretty_eqs_classes fmt = function [] -> Format.pp_print_string fmt "{}" | cs -> Format.fprintf fmt "@[<v>%a@]" (Format.pp_print_list pretty_class) cs
let pretty_state fmt (s : C.eq_domain_state) = pretty_eqs_classes fmt (C.api_eqs_classes s.C.eds_eqs)

module ZoneMemo = B.Make_zone_cache (struct type value = C.zone let name = "Verified_equality.ZoneMemo" and initial_size = 2048 end)
let zone_of = ZoneMemo.memo (fun z ->
  match B.zone_to_core z with
  | B.CZTop B.CBSTop -> z_top_hc | B.CZTop (B.CBSFin ids) -> Zone_hc.intern (C.ZTop (C.BSFin ids, Z.zero)) | B.CZMap [] -> z_bottom_hc
  | B.CZMap entries ->
    match List.filter_map (fun (bid, br) -> match br with
      | B.CBRTop -> Some (bid, C.IItvTop) | B.CBRList [] -> None
      | B.CBRList rs -> match B.coalesce_sorted_itvs rs with [] -> None | m -> Some (bid, C.IItvList m)) entries with
    | [] -> z_bottom_hc | mapped -> Zone_hc.intern (C.ZMap mapped))
let zone_of_vars vars = Zone_hc.intern (C.api_eq_zone_of_vars (List.map (fun vi -> (G.zid_of_varinfo vi, zone_of (Locations.zone_of_varinfo vi))) vars))

(* Thin Eva_ast -> C.eq_cexp / C.eq_clval projection *)

exception Untranslatable
exception Top_location
let unwrap = function Some x -> x | None -> raise Untranslatable
let ity = function Cil_types.IBool -> C.TyInt (Z.one, false) | ik -> C.TyInt (Z.of_int (Cil.bitsSizeOfInt ik), Cil.isSigned ik)

let sty (t : Cil_types.typ) : C.scalar_ty =
  if List.exists (fun (n, _) -> n = Ast_attributes.bitfield_attribute_name) t.Cil_types.tattr then raise Untranslatable
  else match B.classify_int_typ t, B.fkind_is_double_opt t, Ast_types.C.unroll_node t with
    | Some (bits, signed, _), _, _ -> C.TyInt (bits, signed)
    | None, Some is_dbl, _ -> C.TyFloat is_dbl
    | None, None, Cil_types.TPtr _ -> C.TyPtr
    | _ -> raise Untranslatable

let bits_size t = unwrap (B.typ_bits_size_opt t)
let pointee t = unwrap (B.pointee_typ_opt t)
let array_elt t = unwrap (B.array_elem_typ_opt t)
let unop_of = function Eva_ast.Neg -> C.UNeg | Eva_ast.BNot -> C.UBitNot | Eva_ast.LNot -> C.ULNot
let binop_of = function
  | Eva_ast.PlusA -> C.BAdd | Eva_ast.MinusA -> C.BSub | Eva_ast.Mult -> C.BMul | Eva_ast.Div -> C.BDiv
  | Eva_ast.Mod -> C.BMod | Eva_ast.BAnd -> C.BBitAnd | Eva_ast.BOr -> C.BBitOr | Eva_ast.BXor -> C.BBitXor
  | Eva_ast.Shiftlt -> C.BShl | Eva_ast.Shiftrt -> C.BShr | Eva_ast.Eq -> C.BEq | Eva_ast.Ne -> C.BNe
  | Eva_ast.Lt -> C.BLt | Eva_ast.Le -> C.BLe | Eva_ast.Gt -> C.BGt | Eva_ast.Ge -> C.BGe | _ -> raise Untranslatable

let rec proj_cexp zlv (e : Eva_ast.exp) : C.eq_cexp = match e.node with
  | Eva_ast.Const c -> proj_const c
  | Eva_ast.Lval lv -> C.ECLval (proj_clval ~for_addr:false zlv lv)
  | Eva_ast.AddrOf lv -> C.ECAddrOf (proj_clval ~for_addr:true zlv lv)
  | Eva_ast.StartOf lv -> C.ECStartOf (proj_clval ~for_addr:true zlv lv)
  | Eva_ast.UnOp (op, a, t) -> C.ECUnop (unop_of op, proj_cexp zlv a, sty t)
  | Eva_ast.BinOp ((Eva_ast.PlusPI | Eva_ast.MinusPI) as op, p, i, _) ->
    C.ECPtrArith (op = Eva_ast.MinusPI, proj_cexp zlv p, proj_cexp zlv i, bits_size (pointee p.typ))
  | Eva_ast.BinOp (op, a, b, t) -> C.ECBinop (binop_of op, proj_cexp zlv a, proj_cexp zlv b, sty t)
  | Eva_ast.CastE (t, a) -> C.ECCast (sty t, proj_cexp zlv a)
  | Eva_ast.SizeOfArray _ -> raise Untranslatable
and proj_const = function
  | Eva_ast.CInt64 (z, ik, _) -> (match ity ik with C.TyInt (b, s) -> C.ECConstInt (z, b, s) | _ -> raise Untranslatable)
  | Eva_ast.CReal (f, Cil_types.FDouble, _) -> C.ECConstF64 (B.float_to_bits f)
  | Eva_ast.CReal (f, Cil_types.FFloat, _) -> C.ECConstF32 (B.float_to_bits f)
  | Eva_ast.CEnum (_, e) -> proj_const_exp e | _ -> raise Untranslatable
and proj_const_exp e = match e.node with
  | Eva_ast.Const c -> proj_const c | Eva_ast.CastE (t, a) -> C.ECCast (sty t, proj_const_exp a) | _ -> raise Untranslatable
and proj_clval ~for_addr zlv (lv : Eva_ast.lval) : C.eq_clval =
  let ty, vol, rz = if for_addr then C.TyPtr, false, z_bottom_hc else sty lv.typ, Ast_types.C.is_volatile lv.typ, zlv lv in
  match lv.node with
  | Eva_ast.Var vi, off ->
    let vol = if (not for_addr) && off = Eva_ast.NoOffset then vol || Ast_types.C.is_volatile vi.vtype else vol in
    C.ECLVar (G.zid_of_varinfo vi, proj_off zlv vi.vtype off, ty, vol, rz)
  | Eva_ast.Mem p, off -> C.ECLMem (proj_cexp zlv p, proj_off zlv (pointee p.typ) off, ty, vol, rz)
and proj_off zlv t = function
  | Eva_ast.NoOffset -> C.ECOffNo
  | Eva_ast.Field (fi, o') ->
    if fi.Cil_types.fbitfield <> None then raise Untranslatable;
    C.ECOffField (fst (unwrap (B.field_bits_offset_opt fi)), proj_off zlv fi.Cil_types.ftype o')
  | Eva_ast.Index (i, o') -> let elt = array_elt t in C.ECOffIndex (proj_cexp zlv i, bits_size elt, proj_off zlv elt o')

let intern_encoded e (k, d) =
  let k = intern_sym k in remember k e; Some (k, List.map (fun (dk, dz) -> (intern_sym dk, Zone_hc.intern dz)) d)
let intern_encoded_key e (k, _) = let k = intern_sym k in remember k e; Some k

(* Fail closed on translation failure: queries widen to Top, assigns kill wz, assumes keep state. *)
let proj_cexp_opt zlv e = try Some (proj_cexp zlv e) with Untranslatable | Cil.Not_representable | Top_location -> None
let proj_clval_opt zlv lv = try Some (proj_clval ~for_addr:false zlv lv) with Untranslatable | Cil.Not_representable | Top_location -> None
let encode_cexp_core e ce = Stdlib.Option.bind (C.api_eq_encode_cexp ce) (intern_encoded e)
let encode_clval_core lv clv = Stdlib.Option.bind (C.api_eq_encode_clval clv) (intern_encoded (Eva_ast.Build.lval lv))
let encode_exp zlv e = Stdlib.Option.bind (proj_cexp_opt zlv e) (encode_cexp_core e)
let encode_lval zlv lv = Stdlib.Option.bind (proj_clval_opt zlv lv) (encode_clval_core lv)

(* State & Eva Domain *)

let relate_result = function
  | C.BSTop -> Base.SetLattice.top
  | C.BSFin [] -> Base.SetLattice.empty
  | C.BSFin ids -> B.base_set_of_zids ids
let empty_state : C.eq_domain_state = { C.api_eqd_empty with C.eds_modified = z_bottom_hc }
let top_state : C.eq_domain_state = { C.api_eqd_top with C.eds_modified = z_top_hc }
let no_zone_static _ = z_bottom_hc

module Exp_key_memo = B.Make_project_ephemeron_cache (struct
  type key = Eva_ast.exp type value = C.sym_expr option
  let name = "Verified_equality.Exp_key_memo" and equal = Eva_ast.Exp.equal and hash = Eva_ast.Exp.hash and initial_size = 2048
end)
module Lval_key_memo = B.Make_project_ephemeron_cache (struct
  type key = Eva_ast.lval type value = C.sym_expr option
  let name = "Verified_equality.Lval_key_memo" and equal = Eva_ast.Lval.equal and hash = Eva_ast.Lval.hash and initial_size = 2048
end)
let encode_cexp_key_core e ce = Stdlib.Option.bind (C.api_eq_encode_cexp ce) (intern_encoded_key e)
let encode_clval_key_core lv clv = Stdlib.Option.bind (C.api_eq_encode_clval clv) (intern_encoded_key (Eva_ast.Build.lval lv))
let encode_exp_key_raw e =
  let e' = Eva_ast.const_fold e in
  Stdlib.Option.bind (proj_cexp_opt no_zone_static e') (encode_cexp_key_core e')
let encode_lval_key_raw lv =
  Stdlib.Option.bind (proj_clval_opt no_zone_static lv) (encode_clval_key_core lv)
let encode_exp_key = Exp_key_memo.memo encode_exp_key_raw
let encode_lval_key = Lval_key_memo.memo encode_lval_key_raw

let call_init_state kf =
  let s = try Parameters.EqualityCallFunction.find kf with Not_found -> Parameters.EqualityCall.get () in
  match s with "all" -> C.CallISCaller | "none" -> C.CallISEmpty | _ -> C.CallISFormals

(* Bounded project-scoped binary caches keyed on hash-consed component pointers
   (zero Ephemeron tag lookups on hits; cleared on Ast.self, swapped on Project.set_current). *)
let rev_fast_eq (r1 : C.eq_rev_index) (r2 : C.eq_rev_index) =
  r1 == r2 || (r1.C.eri_by_base == r2.C.eri_by_base && B.list_equal sym_fast_eq r1.C.eri_top r2.C.eri_top)
let rev_hash (r : C.eq_rev_index) = B.mix (Rev_hc.node_hash r.C.eri_by_base) (hash_sym_list r.C.eri_top)

module Eqs_inc_cache = struct
  include B.Make_binary_cache (struct
    type key = C.eq_set type res = bool
    let name = "Verified_equality.Eqs_inc" and equal = ( == ) and hash = Eqs_hc.node_hash and symmetric = false and size = 16384
  end)
  let merge_no_mod f (a : C.eq_domain_state) (b : C.eq_domain_state) =
    let e1 = a.C.eds_eqs and e2 = b.C.eds_eqs in
    if e1 == e2 then true
    else
      let arr = !Ref.cell and idx = slot_idx (Eqs_hc.node_hash e2) (Eqs_hc.node_hash e1) in
      match Array.unsafe_get arr idx with
      | Entry (a', b', r) when e2 == a' && e1 == b' -> r
      | _ ->
        let r = f { a with C.eds_modified = z_bottom_hc } { b with C.eds_modified = z_bottom_hc } in
        Array.unsafe_set arr idx (Entry (e2, e1, r)); r
end
module Mod_inc_cache = struct
  include B.Make_binary_cache (struct
    type key = C.zone type res = bool
    let name = "Verified_equality.Mod_inc" and equal = ( == ) and hash = hash_zone and symmetric = false and size = 8192
  end)
  let merge_reflexive_or1 pred on_true f1 a b =
    if a == b || pred a b then on_true
    else
      let arr = !Ref.cell and idx = slot_idx (hash_zone a) (hash_zone b) in
      match Array.unsafe_get arr idx with
      | Entry (a', b', r) when a == a' && b == b' -> r
      | _ -> let r = f1 b in Array.unsafe_set arr idx (Entry (a, b, r)); r
end
module Mod_join_cache = struct
  include B.Make_binary_cache (struct
    type key = C.zone type res = C.zone
    let name = "Verified_equality.Mod_join" and equal = ( == ) and hash = hash_zone and symmetric = true and size = 8192
  end)
  let merge_intern1 intern f1 a b =
    if a == b then a
    else if a == z_top_hc || b == z_top_hc then z_top_hc
    else if a == z_bottom_hc then b
    else if b == z_bottom_hc then a
    else
      let arr = !Ref.cell and idx = slot_idx (hash_zone a) (hash_zone b) in
      match Array.unsafe_get arr idx with
      | Entry (a', b', r) when (a == a' && b == b') || (a == b' && b == a') -> r
      | _ -> let r = intern (f1 b) in Array.unsafe_set arr idx (Entry (a, b, r)); r
end
module Join_ed_cache = struct
  type slot =
    | JEmpty
    | JEntry of C.eq_set * C.dep_map * C.eq_rev_index * C.eq_set * C.dep_map * C.eq_rev_index * C.eq_set * C.dep_map * C.eq_rev_index
  let size = 16384 and mask = 16383
  module Ref = B.Make_ephemeral_project_ref (struct
    type t = slot array let name = "Verified_equality.Join_ed" and label = "Arr"
    let create () = Array.make size JEmpty and clear a = Array.fill a 0 (Array.length a) JEmpty
  end)
  let slot_idx ha hb =
    let lo, hi = if ha <= hb then ha, hb else hb, ha in
    ((lo * 65599) lxor (hi * 17) lxor (hi lsr 12)) land mask
  let ed_hash e d r = B.mix3 (Eqs_hc.node_hash e) (Dep_hc.node_hash d) (rev_hash r)
  let merge_join mod_join_fn f (a : C.eq_domain_state) (b : C.eq_domain_state) : C.eq_domain_state =
    if a == b then a
    else
      let e1 = a.C.eds_eqs and e2 = b.C.eds_eqs in
      if e1 == C.Empty || e2 == C.Empty then
        { empty_state with C.eds_modified = mod_join_fn a.C.eds_modified b.C.eds_modified }
      else
        let d1 = a.C.eds_deps and d2 = b.C.eds_deps in
        if e1 == e2 && d1 == d2 then
          { a with C.eds_modified = mod_join_fn a.C.eds_modified b.C.eds_modified }
        else
          let r1 = a.C.eds_rev and r2 = b.C.eds_rev in
          let arr = !Ref.cell in
          let idx = slot_idx (ed_hash e1 d1 r1) (ed_hash e2 d2 r2) in
          match Array.unsafe_get arr idx with
          | JEntry (ae, ad, ar, be, bd, br, re, rd, rr)
            when (e1 == ae && d1 == ad && e2 == be && d2 == bd && rev_fast_eq r1 ar && rev_fast_eq r2 br)
              || (e1 == be && d1 == bd && e2 == ae && d2 == ad && rev_fast_eq r1 br && rev_fast_eq r2 ar) ->
            { C.eds_eqs = re; eds_deps = rd; eds_modified = mod_join_fn a.C.eds_modified b.C.eds_modified; eds_rev = rr }
          | _ ->
            let res = f a b in
            Array.unsafe_set arr idx (JEntry (e1, d1, r1, e2, d2, r2, res.C.eds_eqs, res.C.eds_deps, res.C.eds_rev));
            res
end
module Widen_cache = B.Make_binary_cache (struct
  type key = C.eq_domain_state type res = C.eq_domain_state
  let name = "Verified_equality.Widen" and equal = equal_state and hash = hash_state and symmetric = false and size = 4096
end)
module Narrow_cache = B.Make_binary_cache (struct
  type key = C.eq_domain_state type res = C.eq_domain_state
  let name = "Verified_equality.Narrow" and equal = equal_state and hash = hash_state and symmetric = false and size = 4096
end)

let mod_join m1 m2 = Mod_join_cache.merge_intern1 Zone_hc.intern (C.api_eq_z_join m1) m1 m2
let mod_inc m1 m2 = Mod_inc_cache.merge_reflexive_or1 (fun a b -> b == z_top_hc || a == z_bottom_hc) true (C.z_is_included m1) m1 m2
let eqs_inc a b = Eqs_inc_cache.merge_no_mod (C.api_eqd_is_included_hc hooks) a b
let join_states a b = Join_ed_cache.merge_join mod_join (C.api_eqd_join_fast_hc hooks ( == )) a b

module Internal = struct
  include B.Make_domain_state (struct
    type t = C.eq_domain_state
    let datatype_name = "Verified_equality.State" and domain_name = "verified-equality" and top = top_state and reprs = [ top_state ]
    let compare = cmp_state and equal = equal_state and hash = hash_state and copy = Datatype.identity and pretty = pretty_state and rehash = rehash_state
  end)
  type state = t
  let is_included a b = a == b || (eqs_inc a b && mod_inc a.C.eds_modified b.C.eds_modified)
  let join a b = join_states a b
  let widen _kf _stmt a b = Widen_cache.merge_idempotent_with Fun.id (C.api_eqd_widen_fast_hc hooks ( == )) a b
  let narrow a b = B.to_value (Narrow_cache.merge_idempotent_with Fun.id (C.api_eqd_narrow_fast_hc hooks ( == )) a b)
end
module Store = Domain_builder.Complete (Internal)

module Make (Context : Domain.Context) (Value : Domain.Value with type context = Context.t) = struct
  include Internal
  include Store
  let get_cvalue = Value.get Main_values.CVal.key
  type context = Context.t and value = Value.t and location = Precise_locs.precise_location and origin
  let build_context _ = `Value Context.top and top_q = `Value (Value.top, None), Alarmset.all
  let find_loc valuation lv = match valuation.Abstract_domain.find_loc lv with `Top -> raise Top_location | `Value r -> r.Eval.loc
  let lval_zone valuation (lv : Eva_ast.lval) = match lv.node with
    | Eva_ast.Var vi, Eva_ast.NoOffset -> zone_of (Locations.zone_of_varinfo vi)
    | _ -> zone_of (Eva_ast.PreciseDepsOf.zone_of_exp (find_loc valuation) (Eva_ast.Build.lval lv))
  let imprecise_origin = match get_cvalue with
    | None -> fun v -> v
    | Some get -> fun v -> let c = get v in if Cvalue.V.is_imprecise c then Value.set Main_values.CVal.key (Cvalue.V.topify_with_origin Origin.unknown c) v else v
  (* Keep #198 Alarmset.all so domain product preserves cvalue's alarms. *)
  let coop_eval oracle state key =
    let rec go acc = function
      | [] -> Lattice_bounds.Bottom.map (fun v -> imprecise_origin v, None) acc
      | s :: rest ->
        if sym_fast_eq s key then go acc rest
        else match eva_exp_of s with
          | None -> go acc rest
          | Some e ->
            let acc' = Lattice_bounds.Bottom.narrow Value.narrow acc (fst (oracle e)) in
            match acc' with `Bottom -> `Bottom | `Value _ -> go acc' rest
    in
    let rec go_any = function
      | [] -> `Value (Value.top, None)
      | s :: rest ->
        if sym_fast_eq s key then go_any rest
        else match eva_exp_of s with
          | None -> go_any rest
          | Some e ->
            match fst (oracle e) with
            | `Bottom -> `Bottom
            | `Value _ as v -> go v rest
    in
    go_any (C.api_eqd_find_equivalents key state), Alarmset.all
  let extract_expr ~oracle _ctx state expr =
    if eqs_is_empty state then top_q else Stdlib.Option.fold ~none:top_q ~some:(fun k -> coop_eval oracle state k) (encode_exp_key expr)
  let extract_lval ~oracle _ctx state lval _loc =
    if eqs_is_empty state then top_q else Stdlib.Option.fold ~none:top_q ~some:(fun k -> coop_eval oracle state k) (encode_lval_key lval)
  let reduce_further state expr value =
    if eqs_is_empty state then [] else match encode_exp_key expr with None -> []
    | Some key -> List.filter_map (fun e -> if Eva_ast.Exp.equal e expr then None else Some (e, value)) (equivalent_exps key state)
  let kill kt z state = C.api_eqd_kill_prune_hc hooks kt (zone_of z) state
  (* Fail closed on `Bottom or `Top valuation: widen to Value.top so assume skips equality. *)
  let find_val valuation e = match valuation.Abstract_domain.find e with
    | `Value { Eval.value = { Eval.v = `Value v; _ }; _ } -> v | _ -> Value.top
  let cvalue_facts = match get_cvalue with
    | None -> fun _ _ _ -> false, false
    | Some get -> fun valuation e1 e2 ->
      let c1 = get (find_val valuation e1) and c2 = get (find_val valuation e2) in
      Cvalue_forward.are_comparable Cil_types.Req c1 c2, not (B.incompatible_signed_zeros c1 c2)
  let update _valuation state = `Value state
  let is_singleton = match get_cvalue with None -> fun _ -> false | Some get -> function `Bottom -> true | `Value v -> Cvalue.V.cardinal_zero_or_one (get v)
  let expr_singleton valuation e = match valuation.Abstract_domain.find e with `Value { Eval.value = { Eval.v; _ }; _ } -> is_singleton v | `Top -> false
  let expr_singleton_loc valuation (e : Eva_ast.exp) = match e.node with
    | Eva_ast.Lval lv -> (match valuation.Abstract_domain.find_loc lv with `Value loc -> Precise_locs.cardinal_zero_or_one loc.Eval.loc | `Top -> false) | _ -> false
  let indeterminate_copy = function Eval.Assign _ -> false | Eval.Copy (_, v) -> not v.Eval.initialized || v.Eval.escaping

  let assign ~pos:_ (lv : _ Eval.left_value) rhs value valuation state =
    let left_loc = Precise_locs.imprecise_location lv.Eval.lloc in
    let wz = zone_of (Locations.enumerate_valid_bits Locations.Write left_loc) and lval = lv.Eval.lval in
    if not (Ast_types.C.is_scalar lval.typ) || indeterminate_copy value
       || valuation.Abstract_domain.is_volatile (`Lval lval) || valuation.Abstract_domain.is_volatile (`Expr rhs)
       || (is_singleton (Eval.value_assigned value) && Locations.cardinal_zero_or_one left_loc)
    then B.to_value (C.api_eqd_kill_prune_hc hooks C.KModified wz state)
    else let zlv = lval_zone valuation in
      match encode_lval zlv lval, encode_exp zlv (Eva_ast.const_fold rhs) with
      | Some (lk, ld), Some (rk, rd) ->
        B.to_value (C.api_eqd_prune_empty_deps (C.api_eqd_assign_hc hooks lk rk wz (C.api_eq_register_deps_hc hooks (ld @ rd) state)))
      | _ -> B.to_value (C.api_eqd_kill_prune_hc hooks C.KModified wz state)

  let formals_of valuation (call : (_, _) Eval.call) state =
    let zlv = lval_zone valuation in
    let ps, st = List.fold_left (fun (ps, st) (a : (_, _) Eval.argument) ->
      if is_singleton (Eval.value_assigned a.Eval.avalue) || valuation.Abstract_domain.is_volatile (`Expr a.Eval.concrete) then ps, st
      else match encode_lval zlv (Eva_ast.Build.var a.Eval.formal), encode_exp zlv (Eva_ast.const_fold a.Eval.concrete) with
        | Some (fk, fd), Some (ak, ad) -> (((fk, ak), zone_of (Locations.zone_of_varinfo a.Eval.formal)) :: ps), register_deps (fd @ ad) st
        | _ -> ps, st) ([], state) call.Eval.arguments in List.rev ps, st

  let assume ~pos:_ expr positive valuation state =
    let o = match positive, (expr : Eva_ast.exp).node with
      | true, Eva_ast.BinOp (Eva_ast.Eq, e1, e2, _) | false, Eva_ast.BinOp (Eva_ast.Ne, e1, e2, _) ->
        let comparable, no_zero_conflict = cvalue_facts valuation e1 e2 in
        if not comparable || valuation.Abstract_domain.is_volatile (`Expr e1) || valuation.Abstract_domain.is_volatile (`Expr e2)
           || not (Ast_types.C.is_scalar e1.typ)
           || (expr_singleton_loc valuation e1 && expr_singleton valuation e2) || (expr_singleton_loc valuation e2 && expr_singleton valuation e1)
        then None
        else let zlv = lval_zone valuation in
          (match encode_exp zlv (Eva_ast.const_fold e1), encode_exp zlv (Eva_ast.const_fold e2) with
           | Some (k1, d1), Some (k2, d2) -> Some (((k1, k2), no_zero_conflict), d1 @ d2) | _ -> None)
      | _ -> None in
    B.to_value (C.api_eqd_assume_eq_hc_opt hooks o state)

  let start_call ~pos:_ (call : (_, _) Eval.call) recursion valuation state =
    let mode = call_init_state call.Eval.kf in
    match recursion with
    | Some r -> B.to_value (C.api_eqd_prune_empty_deps (C.api_eqd_start_recursive_call_hc hooks mode (B.recursion_subst_zids r) (G.zids_of_hptset r.Eval.base_withdrawal) state))
    | None ->
      let formals, st = match mode with
        | C.CallISEmpty -> [], empty_state | C.CallISFormals -> formals_of valuation call empty_state | C.CallISCaller -> formals_of valuation call state
      in B.to_value (C.api_eqd_prune_empty_deps (C.api_eqd_start_call_hc hooks mode formals st))

  let finalize_call ~pos:_ (call : (_, _) Eval.call) recursion ~pre ~post =
    let mode = call_init_state call.Eval.kf in
    match recursion with
    | None -> B.to_value (C.api_eqd_prune_empty_deps (C.api_eqd_finalize_call_hc hooks mode pre post))
    | Some r -> B.to_value (C.api_eqd_prune_empty_deps (C.api_eqd_finalize_recursive_call_hc hooks mode (B.recursion_subst_zids r) (G.zids_of_hptset r.Eval.base_withdrawal) pre post))

  let show_eqs_class fmt k eqs = Stdlib.Option.iter (pretty_class fmt) (C.api_eqs_find k eqs)
  let show_expr _valuation state fmt expr =
    if not (eqs_is_empty state) then Stdlib.Option.iter (fun k -> show_eqs_class fmt k state.C.eds_eqs) (encode_exp_key expr)
  let logic_assign _assigns loc state = kill C.KModified (B.write_zone_of_ploc loc) state
  let scope_zone vars state = if eqs_is_empty state || vars = [] then z_bottom_hc else zone_of_vars vars
  let enter_scope _kind vars state = C.api_eqd_enter_scope_fast_hc hooks (scope_zone vars state) state
  let leave_scope _kf vars state = C.api_eqd_leave_scope_fast_hc hooks (scope_zone vars state) state
  let empty () = empty_state and initialize_variable = B.default_init_var and initialize_variable_using_type = B.default_init_var_type
  let relate bases state =
    let ids = if eqs_is_empty state then [] else G.zids_of_hptset bases in
    relate_result (C.api_eqd_relate ids state)
  let overwrite bases ~on ~by:_ = kill C.KModified (Memory_zone.of_bases bases) on
end

module Functor = struct
  type location = Precise_locs.precise_location
  let location_dependencies = Main_locations.ploc
  module Make (Ctx : Domain.Context) (V : Domain.Value with type context = Ctx.t) = Make (Ctx) (V)
end

let registered =
  Eva.Domain.register_functor ~name:"verified-equality" ~priority:9
    ~descr:"Equality domain whose partition, lattice, kills, C-expression encoding, \
            bit-exact float keying, dependency extraction, scopes and calls are the \
            extracted, Rocq-verified Equality_core."
    (module Functor)
