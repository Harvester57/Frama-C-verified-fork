(* verified-equality: Eva domain adapter delegating partition, lattice, kills,
   C-expression key canonicalization, bit-exact float keying (#117),
   AddrOf/StartOf address/dependency extraction (#21), scope sentinels, and
   call/recursion lifecycle to the extracted, Rocq-verified Equality_core
   (../../../equality-verified/rocq/extracted/), backed by HptmapVerified
   Patricia trees with weak hash-consing (Weak.Make + Ephemeron.K1) and an
   incremental reverse base index. Shared zone/float marshaling lives in
   Dropin_bridge. Keeps #198 Alarmset.all. See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Equality_core_rocq
module G = Dropin_glue
module B = Dropin_bridge
module Alarmset = Eva__Alarmset
module Parameters = Eva__Parameters
module Cvalue_forward = Eva__Cvalue_forward

(* Weak hash-consing + lazy Ephemeron.K1 unique tags *)

let rec list_equal eq l1 l2 =
  l1 == l2
  || match l1, l2 with
  | [], [] -> true
  | x1 :: t1, x2 :: t2 -> eq x1 x2 && list_equal eq t1 t2
  | _ -> false

let hash_sty = function
  | C.TyInt (b, s) -> B.mix3 1 (Z.hash b) (B.hash_bool s)
  | C.TyFloat d -> B.mix 2 (B.hash_bool d)
  | C.TyPtr -> 3

module Make_hc (K : sig
    type t
    val equal : t -> t -> bool
    val hash : t -> int
  end) =
struct
  module Tags = Ephemeron.K1.Make (struct
      type t = K.t
      let equal = ( == )
      let hash = K.hash
    end)
  let tags : int Tags.t = Tags.create 4096
  let next_id = ref 1
  let assign x =
    let id = !next_id in
    incr next_id; Tags.replace tags x id; id
  module Tbl = Weak.Make (K)
  let tbl = Tbl.create 4096
  let intern x = Tbl.merge tbl x
  let tag_of x =
    match Tags.find_opt tags x with
    | Some id -> id
    | None ->
      let x' = intern x in
      match Tags.find_opt tags x' with Some id -> id | None -> assign x'
end

let hash_unop o = Z.hash (C.unop_tag o)
let hash_binop o = Z.hash (C.binop_tag o)

let rec hash_sym = function
  | C.EConstInt (v, b, s) -> B.mix4 11 (Z.hash v) (Z.hash b) (B.hash_bool s)
  | C.EConstFloat (v, d) -> B.mix3 12 (Z.hash v) (B.hash_bool d)
  | C.ELVar (v, t, vol) -> B.mix4 13 (Z.hash v) (hash_sty t) (B.hash_bool vol)
  | C.ELMem (p, t, vol) -> B.mix4 14 (hash_sym p) (hash_sty t) (B.hash_bool vol)
  | C.EAddrOf l -> B.mix 15 (hash_sym l)
  | C.EUnOp (o, a, t) -> B.mix4 16 (hash_unop o) (hash_sym a) (hash_sty t)
  | C.EBinOp (o, a, b, t) ->
    B.mix (B.mix4 17 (hash_binop o) (hash_sym a) (hash_sym b)) (hash_sty t)
  | C.ECast (t, a) -> B.mix3 18 (hash_sty t) (hash_sym a)

(* Bit-exact weak hash-consing for C.sym_expr: api_sym_expr_eqb compares raw
   IEEE-754 bit patterns via Z.eqb, preserving -0.0 <> +0.0 (#117). *)
let sym_fast_eq (a : C.sym_expr) (b : C.sym_expr) = a == b || C.api_sym_expr_eqb a b

module Sym_hc = Make_hc (struct
    type t = C.sym_expr
    let equal = sym_fast_eq
    let hash = hash_sym
  end)

let rec intern_sym = function
  | (C.EConstInt _ | C.EConstFloat _ | C.ELVar _) as e -> Sym_hc.intern e
  | C.ELMem (p, t, vol) -> Sym_hc.intern (C.ELMem (intern_sym p, t, vol))
  | C.EAddrOf l -> Sym_hc.intern (C.EAddrOf (intern_sym l))
  | C.EUnOp (o, a, t) -> Sym_hc.intern (C.EUnOp (o, intern_sym a, t))
  | C.EBinOp (o, a, b, t) -> Sym_hc.intern (C.EBinOp (o, intern_sym a, intern_sym b, t))
  | C.ECast (t, a) -> Sym_hc.intern (C.ECast (t, intern_sym a))

let hash_zone = function
  | C.ZTop (C.BSTop, o) -> B.mix 5 (Z.hash o)
  | C.ZTop (C.BSFin l, o) -> B.hash_list Z.hash (B.mix 6 (Z.hash o)) l
  | C.ZMap m ->
    B.hash_list (fun (k, i) ->
        let hi = match i with
          | C.IItvBot -> 1 | C.IItvTop -> 2
          | C.IItvList l -> B.hash_list (fun (a, b) -> B.mix (Z.hash a) (Z.hash b)) 3 l
        in
        B.mix (Z.hash k) hi) 7 m

let zone_fast_eq (a : C.zone) (b : C.zone) = a == b || C.api_zone_eqb a b

module Zone_hc = Make_hc (struct
    type t = C.zone
    let equal = zone_fast_eq
    let hash = hash_zone
  end)

let z_bottom_hc = Zone_hc.intern C.z_bottom
let z_top_hc = Zone_hc.intern C.z_top

module Make_ptree_hc (V : sig type t val equal : t -> t -> bool val hash : t -> int end) = struct
  let rec sample_hash b acc = function
    | C.Empty -> acc | C.Leaf (k, v) -> B.mix_pt (B.mix_pt acc (Z.hash k)) (V.hash v)
    | C.Branch (p, m, l, r) -> if b <= 1 then B.mix_pt (B.mix_pt acc (Z.hash p)) (Z.hash m) else let h = b lsr 1 in sample_hash (b - h) (sample_hash h acc l) r
  let node_hash = function
    | C.Empty -> 0x13579bdf | C.Leaf (k, v) -> B.mix_pt (B.mix_pt 1 (Z.hash k)) (V.hash v)
    | C.Branch (p, m, l, r) -> B.mix_pt (B.mix_pt (B.mix_pt 2 (Z.hash p)) (Z.hash m)) (sample_hash 4 (sample_hash 4 17 l) r)
  let node_equal a b = a == b || match a, b with
    | C.Empty, C.Empty -> true | C.Leaf (k1, v1), C.Leaf (k2, v2) -> Z.equal k1 k2 && (v1 == v2 || V.equal v1 v2)
    | C.Branch (p1, m1, l1, r1), C.Branch (p2, m2, l2, r2) -> l1 == l2 && r1 == r2 && Z.equal m1 m2 && Z.equal p1 p2 | _ -> false
  module Tbl = Weak.Make (struct type t = V.t C.ptree let equal = node_equal let hash = node_hash end)
  module Tags = Ephemeron.K1.Make (struct type t = V.t C.ptree let equal = ( == ) let hash = node_hash end)
  let tbl = Tbl.create 8192 and tags : int Tags.t = Tags.create 8192 and next_id = ref 1
  let assign t = let id = !next_id in incr next_id; Tags.replace tags t id; id
  let intern = function C.Empty -> C.Empty | t -> Tbl.merge tbl t
  let rec intern_rec ?(rehash_val = fun v -> v) = function
    | C.Empty -> C.Empty
    | C.Leaf (k, v) as t -> let v' = rehash_val v in intern (if v' == v then t else C.Leaf (k, v'))
    | C.Branch (p, m, l, r) as t -> let l' = intern_rec ~rehash_val l and r' = intern_rec ~rehash_val r in intern (if l' == l && r' == r then t else C.Branch (p, m, l', r'))
  let tag_of = function
    | C.Empty -> 0
    | t -> match Tags.find_opt tags t with Some id -> id | None -> let t' = intern t in match Tags.find_opt tags t' with Some id -> id | None -> assign t'
end

let eq_class_equal c1 c2 = list_equal sym_fast_eq c1 c2
let eq_class_hash c = B.hash_list hash_sym 7 c

module Eqs_hc = Make_ptree_hc (struct
    type t = C.eq_bucket
    let equal = list_equal (fun (e1, c1) (e2, c2) -> sym_fast_eq e1 e2 && eq_class_equal c1 c2)
    let hash = B.hash_list (fun (e, c) -> B.mix (hash_sym e) (eq_class_hash c)) 11
  end)

module Dep_hc = Make_ptree_hc (struct
    type t = C.dep_bucket
    let equal = list_equal (fun (e1, z1) (e2, z2) -> sym_fast_eq e1 e2 && zone_fast_eq z1 z2)
    let hash = B.hash_list (fun (e, z) -> B.mix (hash_sym e) (hash_zone z)) 13
  end)

module Rev_hc = Make_ptree_hc (struct
    type t = C.sym_expr list
    let equal = eq_class_equal
    let hash = eq_class_hash
  end)

(* Unconditional verified ( == ) hooks proved sound in Rocq (wf_hc_hooks). *)
let hooks : C.eq_hc_hooks =
  C.api_mk_eq_hc_hooks
    Eqs_hc.intern ( == ) ( == )
    Dep_hc.intern ( == ) ( == )
    Rev_hc.intern ( == ) ( == )
    Zone_hc.intern ( == )

let register_deps deps st = C.api_eq_register_deps_hc hooks deps st

(* O(1) Datatype ops on canonical tags, ignoring derived eds_rev. *)
let equal_state (s1 : C.eq_domain_state) (s2 : C.eq_domain_state) =
  s1 == s2
  || (Eqs_hc.tag_of s1.C.eds_eqs = Eqs_hc.tag_of s2.C.eds_eqs
      && Dep_hc.tag_of s1.C.eds_deps = Dep_hc.tag_of s2.C.eds_deps
      && Zone_hc.tag_of s1.C.eds_modified = Zone_hc.tag_of s2.C.eds_modified)

let cmp_state (s1 : C.eq_domain_state) (s2 : C.eq_domain_state) =
  if s1 == s2 then 0
  else
    B.cmp3 (Int.compare (Eqs_hc.tag_of s1.C.eds_eqs) (Eqs_hc.tag_of s2.C.eds_eqs))
      (fun () -> Int.compare (Dep_hc.tag_of s1.C.eds_deps) (Dep_hc.tag_of s2.C.eds_deps))
      (fun () -> Int.compare (Zone_hc.tag_of s1.C.eds_modified) (Zone_hc.tag_of s2.C.eds_modified))

let hash_state (s : C.eq_domain_state) =
  B.mix3 (Eqs_hc.tag_of s.C.eds_eqs) (Dep_hc.tag_of s.C.eds_deps) (Zone_hc.tag_of s.C.eds_modified)

let rehash_state (s : C.eq_domain_state) : C.eq_domain_state =
  let rehash_eqs = List.map (fun (e, c) -> (intern_sym e, List.map intern_sym c)) in
  let rehash_deps = List.map (fun (e, z) -> (intern_sym e, Zone_hc.intern z)) in
  let rehash_rev = List.map intern_sym in
  { C.eds_eqs = Eqs_hc.intern_rec ~rehash_val:rehash_eqs s.C.eds_eqs;
    eds_deps = Dep_hc.intern_rec ~rehash_val:rehash_deps s.C.eds_deps;
    eds_modified = Zone_hc.intern s.C.eds_modified;
    eds_rev = { C.eri_by_base = Rev_hc.intern_rec ~rehash_val:rehash_rev s.C.eds_rev.C.eri_by_base;
                eri_top = List.map intern_sym s.C.eds_rev.C.eri_top } }

let rec pretty_sym_raw fmt = function
  | C.EConstInt (v, _, _) -> Format.pp_print_string fmt (Z.to_string v)
  | C.EConstFloat (v, d) -> Format.fprintf fmt "float%s(0x%s)" (if d then "64" else "32") (Z.format "%x" v)
  | C.ELVar (v, _, _) -> G.pretty_zid fmt v
  | C.ELMem (p, _, _) -> Format.fprintf fmt "*(%a)" pretty_sym_raw p
  | C.EAddrOf l -> Format.fprintf fmt "&(%a)" pretty_sym_raw l
  | C.EUnOp (_, a, _) | C.ECast (_, a) -> Format.fprintf fmt "op(%a)" pretty_sym_raw a
  | C.EBinOp (_, a, b, _) -> Format.fprintf fmt "op(%a, %a)" pretty_sym_raw a pretty_sym_raw b

module Sym_key = Datatype.Make_with_collections (struct
  include Datatype.Serializable_undefined
  type t = C.sym_expr
  let name = "Verified_equality.Sym_key"
  let reprs = [ C.EConstInt (Z.zero, Z.one, false) ]
  let equal = sym_fast_eq and compare = C.api_sym_expr_cmp and hash = hash_sym
  let copy = Datatype.identity and pretty = pretty_sym_raw
end)

module Eva_exp_data = B.Make_serializable_data (struct
  type t = Eva_ast.exp let name = "Verified_equality.Eva_exp_data" let repr = List.hd Eva_ast.Exp.reprs
end)

module Reverse_tbl = State_builder.Hashtbl (Sym_key.Hashtbl) (Eva_exp_data) (struct
  let name = "Verified_equality.Reverse_tbl" let dependencies = [ Ast.self ] let size = 1024
end)
let () = Ast.add_monotonic_state Reverse_tbl.self

let remember key e = if not (Reverse_tbl.mem key) then Reverse_tbl.replace key e
let eva_exp_of key = Reverse_tbl.find_opt key

let pretty_sym fmt e =
  match eva_exp_of e with Some x -> Eva_ast.Exp.pretty fmt x | None -> pretty_sym_raw fmt e

let pretty_class fmt c =
  Format.fprintf fmt "@[<hov 1>{%a}@]" (Format.pp_print_list ~pp_sep:(fun f () -> Format.fprintf f "@ = ") pretty_sym) c

let eqs_is_empty (s : C.eq_domain_state) : bool = C.api_eqs_is_empty s.C.eds_eqs

let equivalent_exps key state =
  List.filter_map eva_exp_of (C.api_eqd_find_equivalents key state)

let pretty_eqs_classes fmt = function
  | [] -> Format.pp_print_string fmt "{}"
  | cs -> Format.fprintf fmt "@[<v>%a@]" (Format.pp_print_list pretty_class) cs

let pretty_state fmt (s : C.eq_domain_state) =
  pretty_eqs_classes fmt (C.api_eqs_classes s.C.eds_eqs)

(* Project-scoped memoized zone marshaling via Dropin_bridge + verified scope sentinels *)

module ZoneMemo = B.Make_project_ephemeron_cache (struct
  type key = Memory_zone.t type value = C.zone
  let name = "Verified_equality.ZoneMemo" let equal = Memory_zone.equal let hash = Memory_zone.hash let initial_size = 2048
end)

let coalesce_sorted_itvs = function
  | [] -> []
  | (lo, hi) :: tl ->
    let rec loop acc lo hi = function
      | [] -> List.rev ((lo, hi) :: acc)
      | (a, b) :: rest -> if Z.leq a (Z.succ hi) then loop acc lo (Z.max hi b) rest else loop ((lo, hi) :: acc) a b rest
    in loop [] lo hi tl

let zone_of_uncached (z : Memory_zone.t) : C.zone =
  match B.zone_to_core z with
  | B.CZTop B.CBSTop -> z_top_hc | B.CZTop (B.CBSFin ids) -> Zone_hc.intern (C.ZTop (C.BSFin ids, Z.zero)) | B.CZMap [] -> z_bottom_hc
  | B.CZMap entries ->
    match List.filter_map (fun (bid, br) -> match br with
      | B.CBRTop -> Some (bid, C.IItvTop) | B.CBRList [] -> None
      | B.CBRList rs -> match coalesce_sorted_itvs rs with [] -> None | m -> Some (bid, C.IItvList m)) entries with
    | [] -> z_bottom_hc | mapped -> Zone_hc.intern (C.ZMap mapped)

let zone_of = ZoneMemo.memo zone_of_uncached

let zone_of_vars vars =
  Zone_hc.intern (C.api_eq_zone_of_vars
      (List.map (fun vi -> (G.zid_of_varinfo vi, zone_of (Locations.zone_of_varinfo vi))) vars))

(* Thin Eva_ast -> C.eq_cexp / C.eq_clval projection *)

exception Untranslatable
exception Top_location

let ity = function Cil_types.IBool -> C.TyInt (Z.one, false) | ik -> C.TyInt (Z.of_int (Cil.bitsSizeOfInt ik), Cil.isSigned ik)

let sty (t : Cil_types.typ) : C.scalar_ty =
  if List.exists (fun (n, _) -> n = Ast_attributes.bitfield_attribute_name) t.Cil_types.tattr then raise Untranslatable
  else match Ast_types.C.unroll_node t with
    | Cil_types.TInt ik | Cil_types.TEnum { Cil_types.ekind = ik; _ } -> ity ik
    | Cil_types.TFloat Cil_types.FFloat -> C.TyFloat false
    | Cil_types.TFloat Cil_types.FDouble -> C.TyFloat true
    | Cil_types.TPtr _ -> C.TyPtr
    | _ -> raise Untranslatable

let bits_size t = match Cil.bitsSizeOf t with n when n > 0 -> Z.of_int n | _ -> raise Untranslatable | exception _ -> raise Untranslatable
let pointee t = match Ast_types.C.unroll_node t with Cil_types.TPtr t' -> t' | _ -> raise Untranslatable
let array_elt t = match Ast_types.C.unroll_node t with Cil_types.TArray (e, _) -> e | _ -> raise Untranslatable
let unop_of = function Eva_ast.Neg -> C.UNeg | Eva_ast.BNot -> C.UBitNot | Eva_ast.LNot -> C.ULNot

let binop_of = function
  | Eva_ast.PlusA -> C.BAdd | Eva_ast.MinusA -> C.BSub | Eva_ast.Mult -> C.BMul | Eva_ast.Div -> C.BDiv
  | Eva_ast.Mod -> C.BMod | Eva_ast.BAnd -> C.BBitAnd | Eva_ast.BOr -> C.BBitOr | Eva_ast.BXor -> C.BBitXor
  | Eva_ast.Shiftlt -> C.BShl | Eva_ast.Shiftrt -> C.BShr | Eva_ast.Eq -> C.BEq | Eva_ast.Ne -> C.BNe
  | Eva_ast.Lt -> C.BLt | Eva_ast.Le -> C.BLe | Eva_ast.Gt -> C.BGt | Eva_ast.Ge -> C.BGe
  | _ -> raise Untranslatable

let rec proj_cexp zlv (e : Eva_ast.exp) : C.eq_cexp =
  match e.node with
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
  | Eva_ast.CEnum (_, e) -> proj_const_exp e
  | _ -> raise Untranslatable

and proj_const_exp e =
  match e.node with Eva_ast.Const c -> proj_const c | Eva_ast.CastE (t, a) -> C.ECCast (sty t, proj_const_exp a) | _ -> raise Untranslatable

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
    C.ECOffField (Z.of_int (fst (Cil.fieldBitsOffset fi)), proj_off zlv fi.Cil_types.ftype o')
  | Eva_ast.Index (i, o') ->
    let elt = array_elt t in C.ECOffIndex (proj_cexp zlv i, bits_size elt, proj_off zlv elt o')

let intern_encoded e (k, d) =
  let k = intern_sym k in
  remember k e;
  Some (k, List.map (fun (dk, dz) -> (intern_sym dk, Zone_hc.intern dz)) d)

let proj_cexp_opt zlv e =
  try Some (proj_cexp zlv e)
  with Untranslatable | Cil.Not_representable | Top_location -> None

let proj_clval_opt zlv lv =
  try Some (proj_clval ~for_addr:false zlv lv)
  with Untranslatable | Cil.Not_representable | Top_location -> None

let encode_cexp_core e ce =
  Stdlib.Option.bind (C.api_eq_encode_cexp ce) (intern_encoded e)

let encode_clval_core lv clv =
  Stdlib.Option.bind (C.api_eq_encode_clval clv) (intern_encoded (Eva_ast.Build.lval lv))

let encode_exp zlv e =
  Stdlib.Option.bind (proj_cexp_opt zlv e) (encode_cexp_core e)

let encode_lval zlv lv =
  Stdlib.Option.bind (proj_clval_opt zlv lv) (encode_clval_core lv)

(* State & Eva Domain *)

(* Eva's answer for the extracted related-base set: no base, or every base. *)
let relate_result = function C.BSFin [] -> Base.SetLattice.empty | _ -> Base.SetLattice.top

let empty_state : C.eq_domain_state = { C.api_eqd_empty with C.eds_modified = z_bottom_hc }
let top_state : C.eq_domain_state = { C.api_eqd_top with C.eds_modified = z_top_hc }

let call_init_state kf =
  let s = try Parameters.EqualityCallFunction.find kf with Not_found -> Parameters.EqualityCall.get () in
  match s with "all" -> C.CallISCaller | "none" -> C.CallISEmpty | _ -> C.CallISFormals

module Caches = B.Make_domain_caches (struct
  type t = C.eq_domain_state let name = "Verified_equality" let equal = equal_state let hash = hash_state
end)

module Internal = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = C.eq_domain_state
      let name = "Verified_equality.State" and reprs = [ top_state ]
      let compare = cmp_state and equal = equal_state and hash = hash_state and pretty = pretty_state
      let copy = Datatype.identity and rehash = rehash_state
    end)
  type state = t
  let name = "verified-equality" and top = top_state
  let is_included a b = Caches.Inc.merge_reflexive true (C.api_eqd_is_included_hc hooks) a b
  (* The equal-state shortcut is the core's ([api_eqd_*_fast_hc]). *)
  let join a b = Caches.Join.merge_idempotent_with Fun.id (C.api_eqd_join_fast_hc hooks ( == )) a b
  let widen _kf _stmt a b = Caches.Widen.merge_idempotent_with Fun.id (C.api_eqd_widen_fast_hc hooks ( == )) a b
  let narrow a b = B.to_value (Caches.Narrow.merge_idempotent_with Fun.id (C.api_eqd_narrow_fast_hc hooks ( == )) a b)
end
module Store = Domain_builder.Complete (Internal)

module Make (Context : Domain.Context) (Value : Domain.Value with type context = Context.t) = struct
  include Internal
  include Store
  let get_cvalue = Value.get Main_values.CVal.key
  type context = Context.t and value = Value.t and location = Precise_locs.precise_location and origin
  let build_context _ = `Value Context.top and no_zone _ = z_bottom_hc
  let find_loc valuation lv = match valuation.Abstract_domain.find_loc lv with `Top -> raise Top_location | `Value r -> r.Eval.loc
  let lval_zone valuation (lv : Eva_ast.lval) =
    match lv.node with
    | Eva_ast.Var vi, Eva_ast.NoOffset -> zone_of (Locations.zone_of_varinfo vi)
    | _ -> zone_of (Eva_ast.PreciseDepsOf.zone_of_exp (find_loc valuation) (Eva_ast.Build.lval lv))
  let imprecise_origin = match get_cvalue with
    | None -> fun v -> v
    | Some get -> fun v -> let c = get v in if Cvalue.V.is_imprecise c then Value.set Main_values.CVal.key (Cvalue.V.topify_with_origin Origin.unknown c) v else v
  (* Keep #198 Alarmset.all so domain product preserves cvalue's alarms. *)
  let coop_eval oracle state key =
    match equivalent_exps key state with
    | [] -> `Value (Value.top, None), Alarmset.all
    | exps ->
      let v = List.fold_left (fun acc e -> Lattice_bounds.Bottom.narrow Value.narrow acc (fst (oracle e))) (`Value Value.top) exps in
      Lattice_bounds.Bottom.map (fun v -> imprecise_origin v, None) v, Alarmset.all
  let extract_expr ~oracle _ctx state expr =
    if eqs_is_empty state then `Value (Value.top, None), Alarmset.all
    else Stdlib.Option.fold ~none:(`Value (Value.top, None), Alarmset.all) ~some:(fun (k, _) -> coop_eval oracle state k) (encode_exp no_zone (Eva_ast.const_fold expr))
  let extract_lval ~oracle _ctx state lval _loc =
    if eqs_is_empty state then `Value (Value.top, None), Alarmset.all
    else Stdlib.Option.fold ~none:(`Value (Value.top, None), Alarmset.all) ~some:(fun (k, _) -> coop_eval oracle state k) (encode_lval no_zone lval)
  let reduce_further state expr value =
    if eqs_is_empty state then []
    else match encode_exp no_zone expr with None -> []
    | Some (key, _) -> List.filter_map (fun e -> if Eva_ast.Exp.equal e expr then None else Some (e, value)) (equivalent_exps key state)
  let kill kt z state = C.api_eqd_kill_prune_hc hooks kt (zone_of z) state
  let find_val valuation e = match valuation.Abstract_domain.find e with `Top -> Value.top | `Value r -> Lattice_bounds.Bottom.non_bottom r.Eval.value.Eval.v
  let cvalue_facts = match get_cvalue with
    | None -> fun _ _ _ -> false, false
    | Some get -> fun valuation e1 e2 ->
      let c1 = get (find_val valuation e1) and c2 = get (find_val valuation e2) in
      Cvalue_forward.are_comparable Cil_types.Req c1 c2, not (B.incompatible_signed_zeros c1 c2)
  let update _valuation state = `Value state
  let is_singleton = match get_cvalue with None -> fun _ -> false | Some get -> function `Bottom -> true | `Value v -> Cvalue.V.cardinal_zero_or_one (get v)
  let expr_singleton valuation e = match valuation.Abstract_domain.find e with `Value { Eval.value = { Eval.v; _ }; _ } -> is_singleton v | `Top -> false
  let expr_singleton_loc valuation (e : Eva_ast.exp) =
    match e.node with Eva_ast.Lval lv -> (match valuation.Abstract_domain.find_loc lv with `Value loc -> Precise_locs.cardinal_zero_or_one loc.Eval.loc | `Top -> false) | _ -> false
  let indeterminate_copy = function Eval.Assign _ -> false | Eval.Copy (_, v) -> not v.Eval.initialized || v.Eval.escaping

  let assign ~pos:_ (lv : _ Eval.left_value) rhs value valuation state =
    let left_loc = Precise_locs.imprecise_location lv.Eval.lloc in
    let wz = zone_of (Locations.enumerate_valid_bits Locations.Write left_loc) in
    let lval = lv.Eval.lval in
    if not (Ast_types.C.is_scalar lval.typ) || indeterminate_copy value
       || valuation.Abstract_domain.is_volatile (`Lval lval) || valuation.Abstract_domain.is_volatile (`Expr rhs)
       || (is_singleton (Eval.value_assigned value) && Locations.cardinal_zero_or_one left_loc)
    then B.to_value (C.api_eqd_kill_prune_hc hooks C.KModified wz state)
    else
      let zlv = lval_zone valuation in
      match encode_lval zlv lval, encode_exp zlv (Eva_ast.const_fold rhs) with
      | Some (lk, ld), Some (rk, rd) ->
        B.to_value (C.api_eqd_prune_empty_deps (C.api_eqd_assign_hc hooks lk rk wz (C.api_eq_register_deps_hc hooks (ld @ rd) state)))
      | _ -> B.to_value (C.api_eqd_kill_prune_hc hooks C.KModified wz state)

  let formals_of valuation (call : (_, _) Eval.call) state =
    let zlv = lval_zone valuation in
    let ps, st =
      List.fold_left (fun (ps, st) (a : (_, _) Eval.argument) ->
          if is_singleton (Eval.value_assigned a.Eval.avalue) || valuation.Abstract_domain.is_volatile (`Expr a.Eval.concrete) then ps, st
          else match encode_lval zlv (Eva_ast.Build.var a.Eval.formal), encode_exp zlv (Eva_ast.const_fold a.Eval.concrete) with
            | Some (fk, fd), Some (ak, ad) ->
              (((fk, ak), zone_of (Locations.zone_of_varinfo a.Eval.formal)) :: ps), register_deps (fd @ ad) st
            | _ -> ps, st) ([], state) call.Eval.arguments
    in List.rev ps, st

  (* The equality the core assumes, or [None]; the core returns the state for [None]. *)
  let assume ~pos:_ expr positive valuation state =
    let o = match positive, (expr : Eva_ast.exp).node with
      | true, Eva_ast.BinOp (Eva_ast.Eq, e1, e2, _) | false, Eva_ast.BinOp (Eva_ast.Ne, e1, e2, _) ->
        let comparable, no_zero_conflict = cvalue_facts valuation e1 e2 in
        if not comparable || valuation.Abstract_domain.is_volatile (`Expr e1) || valuation.Abstract_domain.is_volatile (`Expr e2)
           || not (Ast_types.C.is_scalar e1.typ)
           || (expr_singleton_loc valuation e1 && expr_singleton valuation e2)
           || (expr_singleton_loc valuation e2 && expr_singleton valuation e1)
        then None
        else
          let zlv = lval_zone valuation in
          (match encode_exp zlv (Eva_ast.const_fold e1), encode_exp zlv (Eva_ast.const_fold e2) with
           | Some (k1, d1), Some (k2, d2) -> Some (((k1, k2), no_zero_conflict), d1 @ d2)
           | _ -> None)
      | _ -> None
    in
    B.to_value (C.api_eqd_assume_eq_hc_opt hooks o state)

  let subst_of (r : Eval.recursion) = List.map (fun (a, b) -> (G.zid_of_varinfo a, G.zid_of_varinfo b)) r.Eval.substitution

  let start_call ~pos:_ (call : (_, _) Eval.call) recursion valuation state =
    let mode = call_init_state call.Eval.kf in
    match recursion with
    | Some r ->
      B.to_value (C.api_eqd_prune_empty_deps
          (C.api_eqd_start_recursive_call_hc hooks mode (subst_of r) (G.zids_of_hptset r.Eval.base_withdrawal) state))
    | None ->
      (* CallISEmpty keeps the deps of its input state, here those of empty_state. *)
      let formals, st = match mode with
        | C.CallISEmpty -> [], empty_state
        | C.CallISFormals -> formals_of valuation call empty_state
        | C.CallISCaller -> formals_of valuation call state
      in
      B.to_value (C.api_eqd_prune_empty_deps (C.api_eqd_start_call_hc hooks mode formals st))

  let finalize_call ~pos:_ (call : (_, _) Eval.call) recursion ~pre ~post =
    let mode = call_init_state call.Eval.kf in
    match recursion with
    | None -> B.to_value (C.api_eqd_prune_empty_deps (C.api_eqd_finalize_call_hc hooks mode pre post))
    | Some r ->
      B.to_value (C.api_eqd_prune_empty_deps
          (C.api_eqd_finalize_recursive_call_hc hooks mode (subst_of r) (G.zids_of_hptset r.Eval.base_withdrawal) pre post))

  let show_eqs_class fmt k eqs =
    Stdlib.Option.iter (pretty_class fmt) (C.api_eqs_find k eqs)

  let show_expr _valuation state fmt expr =
    if not (eqs_is_empty state) then
      Stdlib.Option.iter (fun (k, _) -> show_eqs_class fmt k state.C.eds_eqs) (encode_exp no_zone expr)

  let logic_assign _assigns loc state = kill C.KModified (B.write_zone_of_ploc loc) state
  (* The empty-partition shortcut is the core's ([api_eqd_*_scope_fast_hc]). *)
  let enter_scope _kind vars state = C.api_eqd_enter_scope_fast_hc hooks (zone_of_vars vars) state
  let leave_scope _kf vars state = C.api_eqd_leave_scope_fast_hc hooks (zone_of_vars vars) state
  let empty () = empty_state
  let initialize_variable _ _ ~initialized:_ _ state = state
  let initialize_variable_using_type _ _ state = state
  let relate _bases state = relate_result (C.api_eqd_relate state)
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
