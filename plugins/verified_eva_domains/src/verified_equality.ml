(* verified-equality: thin Eva domain adapter delegating partition, lattice,
   kills, C-expression key canonicalization, bit-exact float keying (#117),
   AddrOf/StartOf address/dependency extraction (#21), scope sentinels, and
   call/recursion lifecycle to the extracted, Rocq-verified Equality_core
   (../../../equality-verified/rocq/extracted/). Shared zone/float marshaling
   and structural helpers live in Dropin_bridge. Keeps #198 Alarmset.all.
   See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Equality_core_rocq
module G = Dropin_glue
module B = Dropin_bridge
module Alarmset = Eva__Alarmset
module Parameters = Eva__Parameters
module Cvalue_forward = Eva__Cvalue_forward

let fast_path = Sys.getenv_opt "DROPIN_FAST_PATH" = Some "1"

let cmp_itvs a b =
  match a, b with
  | C.IItvBot, C.IItvBot | C.IItvTop, C.IItvTop -> 0
  | C.IItvList l1, C.IItvList l2 -> B.cmp_list (B.cmp_kv Z.compare) l1 l2
  | C.IItvBot, _ -> -1 | _, C.IItvBot -> 1 | C.IItvTop, _ -> -1 | _, C.IItvTop -> 1

let cmp_zone a b =
  match a, b with
  | C.ZTop (C.BSTop, o1), C.ZTop (C.BSTop, o2) -> Z.compare o1 o2
  | C.ZTop (C.BSTop, _), C.ZTop (C.BSFin _, _) -> -1 | C.ZTop (C.BSFin _, _), C.ZTop (C.BSTop, _) -> 1
  | C.ZTop (C.BSFin l1, o1), C.ZTop (C.BSFin l2, o2) -> B.cmp2 (B.cmp_list Z.compare l1 l2) (fun () -> Z.compare o1 o2)
  | C.ZTop _, C.ZMap _ -> -1 | C.ZMap _, C.ZTop _ -> 1
  | C.ZMap m1, C.ZMap m2 -> B.cmp_list (B.cmp_kv cmp_itvs) m1 m2

let cmp_state (s1 : C.eq_domain_state) (s2 : C.eq_domain_state) =
  B.cmp3 (B.cmp_list (B.cmp_list C.api_sym_expr_cmp) s1.C.eds_eqs s2.C.eds_eqs)
    (fun () -> B.cmp_list (fun (e1, z1) (e2, z2) -> B.cmp2 (C.api_sym_expr_cmp e1 e2) (fun () -> cmp_zone z1 z2))
        (C.api_dep_bindings s1.C.eds_deps) (C.api_dep_bindings s2.C.eds_deps))
    (fun () -> cmp_zone s1.C.eds_modified s2.C.eds_modified)

let hash_sty = function C.TyInt (b, s) -> B.mix3 1 (Z.hash b) (B.hash_bool s) | C.TyFloat d -> B.mix 2 (B.hash_bool d) | C.TyPtr -> 3

let rec hash_sym = function
  | C.EConstInt (v, b, s) -> B.mix4 11 (Z.hash v) (Z.hash b) (B.hash_bool s)
  | C.EConstFloat (v, d) -> B.mix3 12 (Z.hash v) (B.hash_bool d)
  | C.ELVar (v, t, vol) -> B.mix4 13 (Z.hash v) (hash_sty t) (B.hash_bool vol)
  | C.ELMem (p, t, vol) -> B.mix4 14 (hash_sym p) (hash_sty t) (B.hash_bool vol)
  | C.EAddrOf l -> B.mix 15 (hash_sym l)
  | C.EUnOp (o, a, t) -> B.mix4 16 (Z.hash (C.unop_tag o)) (hash_sym a) (hash_sty t)
  | C.EBinOp (o, a, b, t) -> B.mix (B.mix4 17 (Z.hash (C.binop_tag o)) (hash_sym a) (hash_sym b)) (hash_sty t)
  | C.ECast (t, a) -> B.mix3 18 (hash_sty t) (hash_sym a)

let hash_zone = function
  | C.ZTop (C.BSTop, o) -> B.mix 5 (Z.hash o)
  | C.ZTop (C.BSFin l, o) -> B.hash_list Z.hash (B.mix 6 (Z.hash o)) l
  | C.ZMap m ->
    B.hash_list (fun (k, i) ->
        let hi = match i with C.IItvBot -> 1 | C.IItvTop -> 2 | C.IItvList l -> B.hash_list (fun (a, b) -> B.mix (Z.hash a) (Z.hash b)) 3 l in
        B.mix (Z.hash k) hi) 7 m

let hash_state (s : C.eq_domain_state) =
  let h = B.hash_list (B.hash_list hash_sym 19) 17 s.C.eds_eqs in
  B.mix (B.hash_list (fun (e, z) -> B.mix (hash_sym e) (hash_zone z)) h (C.api_dep_bindings s.C.eds_deps)) (hash_zone s.C.eds_modified)

module SymTbl = Hashtbl.Make (struct type t = C.sym_expr let equal = C.api_sym_expr_eqb let hash = hash_sym end)
let reverse : Eva_ast.exp SymTbl.t = SymTbl.create 1024
let remember key e = if not (SymTbl.mem reverse key) then SymTbl.replace reverse key e
let eva_exp_of key = SymTbl.find_opt reverse key

let rec pretty_sym fmt e =
  match eva_exp_of e with
  | Some x -> Eva_ast.Exp.pretty fmt x
  | None -> match e with
    | C.EConstInt (v, _, _) -> Format.pp_print_string fmt (Z.to_string v)
    | C.EConstFloat (v, d) -> Format.fprintf fmt "float%s(0x%s)" (if d then "64" else "32") (Z.format "%x" v)
    | C.ELVar (v, _, _) -> G.pretty_zid fmt v
    | C.ELMem (p, _, _) -> Format.fprintf fmt "*(%a)" pretty_sym p
    | C.EAddrOf l -> Format.fprintf fmt "&(%a)" pretty_sym l
    | C.EUnOp (_, a, _) | C.ECast (_, a) -> Format.fprintf fmt "op(%a)" pretty_sym a
    | C.EBinOp (_, a, b, _) -> Format.fprintf fmt "op(%a, %a)" pretty_sym a pretty_sym b

let pretty_class fmt c =
  Format.fprintf fmt "@[<hov 1>{%a}@]" (Format.pp_print_list ~pp_sep:(fun f () -> Format.fprintf f "@ = ") pretty_sym) c

let pretty_state fmt (s : C.eq_domain_state) =
  if C.api_eqs_is_empty s.C.eds_eqs then Format.pp_print_string fmt "{}"
  else Format.fprintf fmt "@[<v>%a@]" (Format.pp_print_list pretty_class) s.C.eds_eqs

(* Memory zone conversion via Dropin_bridge & verified scope sentinels *)

let zone_of (z : Memory_zone.t) : C.zone =
  match B.zone_to_core z with
  | B.CZTop B.CBSTop -> C.ZTop (C.BSTop, Z.zero)
  | B.CZTop (B.CBSFin ids) -> C.ZTop (C.BSFin ids, Z.zero)
  | B.CZMap entries ->
    List.fold_left (fun acc (bid, br) ->
        let itvs = match br with
          | B.CBRTop -> C.IItvTop
          | B.CBRList rs -> C.itv_of_list (List.fold_left (fun l (lo, hi) -> C.insert_itv lo hi l) [] rs)
        in
        C.z_join acc (C.ZMap [ (bid, itvs) ])) C.z_bottom entries

let zone_of_vars vars =
  C.api_eq_zone_of_vars (List.map (fun vi -> (G.zid_of_varinfo vi, zone_of (Locations.zone_of_varinfo vi))) vars)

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
  let ty, vol, rz = if for_addr then C.TyPtr, false, C.z_bottom else sty lv.typ, Ast_types.C.is_volatile lv.typ, zlv lv in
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

let encode_exp zlv e =
  try match C.api_eq_encode_cexp (proj_cexp zlv e) with Some (k, d) -> remember k e; Some (k, d) | None -> None
  with Untranslatable | Cil.Not_representable | Top_location -> None

let encode_lval zlv lv =
  try match C.api_eq_encode_clval (proj_clval ~for_addr:false zlv lv) with Some (k, d) -> remember k (Eva_ast.Build.lval lv); Some (k, d) | None -> None
  with Untranslatable | Cil.Not_representable | Top_location -> None

(* State & Eva Domain *)

let call_init_state kf =
  let s = try Parameters.EqualityCallFunction.find kf with Not_found -> Parameters.EqualityCall.get () in
  match s with "all" -> C.CallISCaller | "none" -> C.CallISEmpty | _ -> C.CallISFormals

module Internal = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = C.eq_domain_state
      let name = "Verified_equality.State" and reprs = [ C.api_eqd_top ]
      let compare = cmp_state and equal a b = cmp_state a b = 0
      let hash = hash_state and pretty = pretty_state
    end)
  type state = t
  let name = "verified-equality" and top = C.api_eqd_top
  let is_included a b = (fast_path && a == b) || C.api_eqd_is_included a b
  let join a b = if fast_path && a == b then a else C.api_eqd_join a b
  let widen _kf _stmt a b = C.api_eqd_widen a b
  let narrow a b = `Value (C.api_eqd_narrow a b)
end
module Store = Domain_builder.Complete (Internal)

module Make (Context : Domain.Context) (Value : Domain.Value with type context = Context.t) = struct
  include Internal
  include Store
  let get_cvalue = Value.get Main_values.CVal.key
  type context = Context.t and value = Value.t and location = Precise_locs.precise_location and origin
  let build_context _ = `Value Context.top and no_zone _ = C.z_bottom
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
    match C.api_eqd_find_equivalents key state |> List.filter_map eva_exp_of with
    | [] -> `Value (Value.top, None), Alarmset.all
    | exps ->
      let v = List.fold_left (fun acc e -> Lattice_bounds.Bottom.narrow Value.narrow acc (fst (oracle e))) (`Value Value.top) exps in
      Lattice_bounds.Bottom.map (fun v -> imprecise_origin v, None) v, Alarmset.all
  let extract_expr ~oracle _ctx state expr =
    Stdlib.Option.fold ~none:(`Value (Value.top, None), Alarmset.all) ~some:(fun (k, _) -> coop_eval oracle state k) (encode_exp no_zone (Eva_ast.const_fold expr))
  let extract_lval ~oracle _ctx state lval _loc =
    Stdlib.Option.fold ~none:(`Value (Value.top, None), Alarmset.all) ~some:(fun (k, _) -> coop_eval oracle state k) (encode_lval no_zone lval)
  let reduce_further state expr value =
    match encode_exp no_zone expr with None -> []
    | Some (key, _) -> List.filter_map (fun k -> match eva_exp_of k with Some e when not (Eva_ast.Exp.equal e expr) -> Some (e, value) | _ -> None) (C.api_eqd_find_equivalents key state)
  let kill kt z state = C.api_eqd_kill_zone kt (zone_of z) state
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
    let killed () = `Value (C.api_eqd_kill_zone C.KModified wz state) in
    let lval = lv.Eval.lval in
    if not (Ast_types.C.is_scalar lval.typ) || indeterminate_copy value
       || valuation.Abstract_domain.is_volatile (`Lval lval) || valuation.Abstract_domain.is_volatile (`Expr rhs)
       || (is_singleton (Eval.value_assigned value) && Locations.cardinal_zero_or_one left_loc)
    then killed ()
    else
      let zlv = lval_zone valuation in
      match encode_lval zlv lval, encode_exp zlv (Eva_ast.const_fold rhs) with
      | Some (lk, ld), Some (rk, rd) -> `Value (C.api_eqd_assign lk rk wz (C.api_eq_register_deps (ld @ rd) state))
      | _ -> killed ()

  let formals_of valuation (call : (_, _) Eval.call) state =
    let zlv = lval_zone valuation in
    let ps, st =
      List.fold_left (fun (ps, st) (a : (_, _) Eval.argument) ->
          if is_singleton (Eval.value_assigned a.Eval.avalue) || valuation.Abstract_domain.is_volatile (`Expr a.Eval.concrete) then ps, st
          else match encode_lval zlv (Eva_ast.Build.var a.Eval.formal), encode_exp zlv (Eva_ast.const_fold a.Eval.concrete) with
            | Some (fk, fd), Some (ak, ad) ->
              (((fk, ak), zone_of (Locations.zone_of_varinfo a.Eval.formal)) :: ps), C.api_eq_register_deps (fd @ ad) st
            | _ -> ps, st) ([], state) call.Eval.arguments
    in List.rev ps, st

  let assume ~pos:_ expr positive valuation state =
    match positive, (expr : Eva_ast.exp).node with
    | true, Eva_ast.BinOp (Eva_ast.Eq, e1, e2, _) | false, Eva_ast.BinOp (Eva_ast.Ne, e1, e2, _) ->
      let comparable, no_zero_conflict = cvalue_facts valuation e1 e2 in
      if not comparable || valuation.Abstract_domain.is_volatile (`Expr e1) || valuation.Abstract_domain.is_volatile (`Expr e2)
         || not (Ast_types.C.is_scalar e1.typ)
         || (expr_singleton_loc valuation e1 && expr_singleton valuation e2)
         || (expr_singleton_loc valuation e2 && expr_singleton valuation e1)
      then `Value state
      else
        let zlv = lval_zone valuation in
        (match encode_exp zlv (Eva_ast.const_fold e1), encode_exp zlv (Eva_ast.const_fold e2) with
         | Some (k1, d1), Some (k2, d2) -> `Value (C.api_eqd_assume_eq k1 k2 no_zero_conflict (C.api_eq_register_deps (d1 @ d2) state))
         | _ -> `Value state)
    | _ -> `Value state

  let subst_of (r : Eval.recursion) = List.map (fun (a, b) -> (G.zid_of_varinfo a, G.zid_of_varinfo b)) r.Eval.substitution

  let start_call ~pos:_ (call : (_, _) Eval.call) recursion valuation state =
    let mode = call_init_state call.Eval.kf in
    match recursion with
    | Some r -> `Value (C.api_eqd_start_recursive_call mode (subst_of r) (G.zids_of_hptset r.Eval.base_withdrawal) state)
    | None ->
      let formals, st = match mode with C.CallISEmpty -> [], state | _ -> formals_of valuation call state in
      `Value (C.api_eqd_start_call mode formals st)

  let finalize_call ~pos:_ (call : (_, _) Eval.call) recursion ~pre ~post =
    let mode = call_init_state call.Eval.kf in
    match recursion with
    | None -> `Value (C.api_eqd_finalize_call mode pre post)
    | Some r -> `Value (C.api_eqd_finalize_recursive_call mode (subst_of r) (G.zids_of_hptset r.Eval.base_withdrawal) pre post)

  let show_expr _valuation state fmt expr =
    Stdlib.Option.iter (fun (k, _) -> Stdlib.Option.iter (pretty_class fmt) (C.api_eqs_find k state.C.eds_eqs)) (encode_exp no_zone expr)

  let logic_assign _assigns loc state = kill C.KModified (B.write_zone_of_ploc loc) state
  let enter_scope _kind vars state = C.api_eqd_enter_scope (zone_of_vars vars) state
  let leave_scope _kf vars state = C.api_eqd_leave_scope (zone_of_vars vars) state
  let empty () = C.api_eqd_empty
  let initialize_variable _ _ ~initialized:_ _ state = state
  let initialize_variable_using_type _ _ state = state
  let relate _bases state = match C.api_eqd_relate state with C.BSFin [] -> Base.SetLattice.empty | _ -> Base.SetLattice.top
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
