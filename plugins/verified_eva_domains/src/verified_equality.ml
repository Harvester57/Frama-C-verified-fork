(* verified-equality: an Eva abstract domain whose state, lattice, kills,
   assignments, assumptions, scopes and call lifecycle are the extracted
   Equality_core (../../../equality-verified/rocq/extracted/, API in
   ../../../equality-verified/rocq/EqApi.v).

   This file is unverified glue. It mirrors the structure of Frama-C's native
   equality domain (Frama-C 34.0~beta, src/plugins/eva/domains/equality/
   {equality,equality_domain}.ml and domains/hcexprs.ml, LGPL-2.1, CEA): same
   functor over the value abstraction, same reads of the valuation and of the
   cvalue component, same option -eva-equality-through-calls, same priority.
   Every decision about equalities (partition, transitive closure, inclusion,
   join, widening, narrowing, kills, the core's own guards of assignments
   and assumptions, scope entry and exit, call entry and exit) is made by
   the extracted core; the adapter keeps the native Eva-side preconditions
   read from the valuation (volatile, singleton, comparable pointers,
   indeterminate copies). See ./NOTES.md.

   Expressions. The native domain hash-conses Eva_ast expressions in
   Hcexprs; Eva_ast equality compares floating-point constants with OCaml's
   float [=], so [a * -0.] and [a * -(-0.)] are one HCE (issue #117). This
   adapter does not use Hcexprs at all. Each Eva_ast expression is translated
   into the core's own [sym_expr], whose floating-point constants are
   IEEE-754 bit patterns compared by the verified [sym_expr_cmp]
   (Int64.bits_of_float, -0. and +0. are distinct keys). Addresses are
   translated to explicit bit-level arithmetic so that the key of an address
   expression mentions every lvalue its value depends on (issue #21). *)

open Frama_c_kernel
open Eva
module C = Equality_core_rocq
module G = Dropin_glue
module Alarmset = Eva__Alarmset
module Parameters = Eva__Parameters
module Cvalue_forward = Eva__Cvalue_forward

let fast_path = Sys.getenv_opt "DROPIN_FAST_PATH" = Some "1"

(* ------------------------------------------------------------------------ *)
(* Structural comparison, hashing and printing of core values               *)
(* ------------------------------------------------------------------------ *)

let rec cmp_list cmp l1 l2 =
  match l1, l2 with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | x1 :: t1, x2 :: t2 ->
    let c = cmp x1 x2 in
    if c <> 0 then c else cmp_list cmp t1 t2

let cmp_bool (a : bool) (b : bool) = Stdlib.compare a b

let cmp_itvs (a : C.int_intervals) (b : C.int_intervals) =
  match a, b with
  | C.IItvBot, C.IItvBot | C.IItvTop, C.IItvTop -> 0
  | C.IItvList l1, C.IItvList l2 ->
    cmp_list
      (fun (a1, b1) (a2, b2) ->
         let c = Z.compare a1 a2 in
         if c <> 0 then c else Z.compare b1 b2)
      l1 l2
  | C.IItvBot, _ -> -1
  | _, C.IItvBot -> 1
  | C.IItvTop, _ -> -1
  | _, C.IItvTop -> 1

let cmp_bs (a : C.base_set) (b : C.base_set) =
  match a, b with
  | C.BSTop, C.BSTop -> 0
  | C.BSTop, C.BSFin _ -> -1
  | C.BSFin _, C.BSTop -> 1
  | C.BSFin l1, C.BSFin l2 -> cmp_list Z.compare l1 l2

let cmp_zone (a : C.zone) (b : C.zone) =
  match a, b with
  | C.ZTop (s1, o1), C.ZTop (s2, o2) ->
    let c = cmp_bs s1 s2 in
    if c <> 0 then c else Z.compare o1 o2
  | C.ZTop _, C.ZMap _ -> -1
  | C.ZMap _, C.ZTop _ -> 1
  | C.ZMap m1, C.ZMap m2 ->
    cmp_list
      (fun (k1, i1) (k2, i2) ->
         let c = Z.compare k1 k2 in
         if c <> 0 then c else cmp_itvs i1 i2)
      m1 m2

(* The core's total order on expressions (floating-point constants by bit
   pattern). *)
let cmp_sym : C.sym_expr -> C.sym_expr -> int = C.api_sym_expr_cmp

let cmp_state (s1 : C.eq_domain_state) (s2 : C.eq_domain_state) =
  let c = cmp_list (cmp_list cmp_sym) s1.C.eds_eqs s2.C.eds_eqs in
  if c <> 0 then c
  else
    let c =
      cmp_list
        (fun (e1, z1) (e2, z2) ->
           let c = cmp_sym e1 e2 in
           if c <> 0 then c else cmp_zone z1 z2)
        (* the dependency map is a search tree of non-canonical shape: its
           bindings, enumerated by the core in key order, are canonical *)
        (C.api_dep_bindings s1.C.eds_deps) (C.api_dep_bindings s2.C.eds_deps)
    in
    if c <> 0 then c else cmp_zone s1.C.eds_modified s2.C.eds_modified

let mix acc h = (acc * 31) + h

let hash_bool b = if b then 1 else 0

let hash_sty = function
  | C.TyInt (b, s) -> mix (mix 1 (Z.hash b)) (hash_bool s)
  | C.TyFloat d -> mix 2 (hash_bool d)
  | C.TyPtr -> 3

let rec hash_sym (e : C.sym_expr) =
  match e with
  | C.EConstInt (v, b, s) -> mix (mix (mix 11 (Z.hash v)) (Z.hash b)) (hash_bool s)
  | C.EConstFloat (v, d) -> mix (mix 12 (Z.hash v)) (hash_bool d)
  | C.ELVar (v, t, vol) -> mix (mix (mix 13 (Z.hash v)) (hash_sty t)) (hash_bool vol)
  | C.ELMem (p, t, vol) -> mix (mix (mix 14 (hash_sym p)) (hash_sty t)) (hash_bool vol)
  | C.EAddrOf l -> mix 15 (hash_sym l)
  | C.EUnOp (o, a, t) -> mix (mix (mix 16 (Z.hash (C.unop_tag o))) (hash_sym a)) (hash_sty t)
  | C.EBinOp (o, a, b, t) ->
    mix (mix (mix (mix 17 (Z.hash (C.binop_tag o))) (hash_sym a)) (hash_sym b)) (hash_sty t)
  | C.ECast (t, a) -> mix (mix 18 (hash_sty t)) (hash_sym a)

let hash_itvs = function
  | C.IItvBot -> 1
  | C.IItvTop -> 2
  | C.IItvList l -> List.fold_left (fun acc (a, b) -> mix (mix acc (Z.hash a)) (Z.hash b)) 3 l

let hash_zone = function
  | C.ZTop (C.BSTop, o) -> mix 5 (Z.hash o)
  | C.ZTop (C.BSFin l, o) -> List.fold_left (fun acc b -> mix acc (Z.hash b)) (mix 6 (Z.hash o)) l
  | C.ZMap m -> List.fold_left (fun acc (k, i) -> mix (mix acc (Z.hash k)) (hash_itvs i)) 7 m

let hash_state (s : C.eq_domain_state) =
  let h = List.fold_left (List.fold_left (fun acc e -> mix acc (hash_sym e))) 17 s.C.eds_eqs in
  let h =
    List.fold_left (fun acc (e, z) -> mix (mix acc (hash_sym e)) (hash_zone z)) h
      (C.api_dep_bindings s.C.eds_deps)
  in
  mix h (hash_zone s.C.eds_modified)

(* Reverse table: for each expression key, the first Eva_ast expression that
   was translated to it. Needed to give the evaluation oracle an Eva
   expression for the members of a class (the core stores keys only). Two
   Eva expressions with the same key have the same concrete value (see the
   translation below), so any of them can stand for the key. *)
module SymTbl = Hashtbl.Make (struct
    type t = C.sym_expr
    let equal = C.api_sym_expr_eqb
    let hash = hash_sym
  end)

let reverse : Eva_ast.exp SymTbl.t = SymTbl.create 1024

let remember key (e : Eva_ast.exp) =
  if not (SymTbl.mem reverse key) then SymTbl.replace reverse key e

let eva_exp_of key = SymTbl.find_opt reverse key

let pretty_sty fmt = function
  | C.TyInt (b, s) -> Format.fprintf fmt "%sint%s" (if s then "" else "u") (Z.to_string b)
  | C.TyFloat d -> Format.pp_print_string fmt (if d then "double" else "float")
  | C.TyPtr -> Format.pp_print_string fmt "ptr"

let rec pretty_sym fmt (e : C.sym_expr) =
  match eva_exp_of e with
  | Some x -> Eva_ast.Exp.pretty fmt x
  | None ->
    match e with
    | C.EConstInt (v, _, _) -> Format.pp_print_string fmt (Z.to_string v)
    | C.EConstFloat (v, d) ->
      Format.fprintf fmt "float%s(0x%s)" (if d then "64" else "32") (Z.format "%x" v)
    | C.ELVar (v, _, _) -> G.pretty_zid fmt v
    | C.ELMem (p, t, _) -> Format.fprintf fmt "*(%a)(%a)" pretty_sty t pretty_sym p
    | C.EAddrOf l -> Format.fprintf fmt "&(%a)" pretty_sym l
    | C.EUnOp (_, a, _) -> Format.fprintf fmt "op(%a)" pretty_sym a
    | C.EBinOp (_, a, b, _) -> Format.fprintf fmt "op(%a, %a)" pretty_sym a pretty_sym b
    | C.ECast (t, a) -> Format.fprintf fmt "(%a)%a" pretty_sty t pretty_sym a

let pretty_class fmt (c : C.eq_class) =
  Format.fprintf fmt "@[<hov 1>{%a}@]"
    (Format.pp_print_list ~pp_sep:(fun fmt () -> Format.fprintf fmt "@ = ") pretty_sym)
    c

let pretty_state fmt (s : C.eq_domain_state) =
  if C.api_eqs_is_empty s.C.eds_eqs then Format.pp_print_string fmt "{}"
  else
    Format.fprintf fmt "@[<v>%a@]"
      (Format.pp_print_list pretty_class) s.C.eds_eqs

(* ------------------------------------------------------------------------ *)
(* Memory zones: Memory_zone.t to the core's zone                           *)
(* ------------------------------------------------------------------------ *)

let itvs_of (i : Int_Intervals.t) : C.int_intervals =
  if Int_Intervals.is_top i then C.IItvTop
  else C.itv_of_list (Int_Intervals.fold (fun (lo, hi) acc -> C.insert_itv lo hi acc) i [])

(* Every base is added through the core's own [z_join], so that the result
   is a well-formed (sorted) core zone. Origins are not modelled (0). *)
let zone_of (z : Memory_zone.t) : C.zone =
  match z with
  | Memory_zone.Top (Base.SetLattice.Top, _) -> C.ZTop (C.BSTop, Z.zero)
  | Memory_zone.Top (Base.SetLattice.Set s, _) ->
    C.ZTop (C.BSFin (List.sort_uniq Z.compare (G.zids_of_hptset s)), Z.zero)
  | Memory_zone.Map _ ->
    Memory_zone.fold_i
      (fun b i acc ->
         match itvs_of i with
         | C.IItvBot -> acc
         | itvs -> C.z_join acc (C.ZMap [ (G.zid b, itvs) ]))
      z C.z_bottom

(* Scope sentinel of a variable: the bit at offset -1 of its base. No write
   (valid bits only) ever reaches it; scope operations on the variable add
   it to their zone. It is the footprint of the variable's address (see
   [Base] below), so that only the variable's scope exit (or a Mem_exec
   overwrite of the whole base) removes the addresses of a dead local, as
   the native domain does on Deleted kills. *)
let sentinel (vi : Cil_types.varinfo) : C.zone =
  C.ZMap [ (G.zid_of_varinfo vi, C.IItvList [ (Z.minus_one, Z.minus_one) ]) ]

(* Zone of variables entering or leaving the scope, sentinels included. *)
let zone_of_vars (vars : Cil_types.varinfo list) : C.zone =
  List.fold_left
    (fun acc vi -> C.z_join acc (sentinel vi))
    (zone_of
       (List.fold_left
          (fun acc vi -> Memory_zone.join acc (Locations.zone_of_varinfo vi))
          Memory_zone.bottom vars))
    vars

(* ------------------------------------------------------------------------ *)
(* Expressions: Eva_ast.exp to the core's sym_expr                          *)
(* ------------------------------------------------------------------------ *)

exception Untranslatable

(* Scalar type of address arithmetic. No C type is mapped to an integer type
   of 0 bits, so address nodes never share a key with a C expression. *)
let aty = C.TyInt (Z.zero, false)

let has_bitfield_attr (t : Cil_types.typ) =
  List.exists (fun (n, _) -> n = Ast_attributes.bitfield_attribute_name) t.Cil_types.tattr

let ity (ik : Cil_types.ikind) : C.scalar_ty =
  match ik with
  | Cil_types.IBool -> C.TyInt (Z.one, false) (* _Bool: two values; not uchar *)
  | _ -> C.TyInt (Z.of_int (Cil.bitsSizeOfInt ik), Cil.isSigned ik)

(* Scalar types whose values the core can tell apart. [long double] and
   bitfield-attributed types are not translated. *)
let sty_opt (t : Cil_types.typ) : C.scalar_ty option =
  if has_bitfield_attr t then None
  else
    match Ast_types.C.unroll_node t with
    | Cil_types.TInt ik | Cil_types.TEnum { Cil_types.ekind = ik; _ } -> Some (ity ik)
    | Cil_types.TFloat Cil_types.FFloat -> Some (C.TyFloat false)
    | Cil_types.TFloat Cil_types.FDouble -> Some (C.TyFloat true)
    | Cil_types.TPtr _ -> Some C.TyPtr
    | _ -> None

let sty t = match sty_opt t with Some s -> s | None -> raise Untranslatable

let bits_size (t : Cil_types.typ) : int =
  match Cil.bitsSizeOf t with
  | n when n > 0 -> n
  | _ -> raise Untranslatable
  | exception _ -> raise Untranslatable

let pointee (t : Cil_types.typ) : Cil_types.typ =
  match Ast_types.C.unroll_node t with
  | Cil_types.TPtr t' -> t'
  | _ -> raise Untranslatable

let array_elt (t : Cil_types.typ) : Cil_types.typ =
  match Ast_types.C.unroll_node t with
  | Cil_types.TArray (elt, _) -> elt
  | _ -> raise Untranslatable

(* What the dependency map records for a key: the footprint of a read
   lvalue, or the scope sentinel of a variable whose address is taken. *)
type dep_source =
  | Read of Eva_ast.lval
  | Base of Cil_types.varinfo

(* Address keys have pointer type, as the lvalues they are assigned to. *)
let as_ptr (a : C.sym_expr) : C.sym_expr =
  match C.api_expr_ty a with
  | C.TyPtr -> a
  | _ -> C.api_ecast C.TyPtr a

let scaled (i : C.sym_expr) (bits : int) : C.sym_expr =
  C.api_ebinop C.BMul i (C.api_econst_int (Z.of_int bits) Z.zero false) aty

let unop_of = function
  | Eva_ast.Neg -> C.UNeg
  | Eva_ast.BNot -> C.UBitNot
  | Eva_ast.LNot -> C.ULNot

let binop_of (op : Eva_ast.binop) : C.binop =
  match op with
  | Eva_ast.PlusA -> C.BAdd
  | Eva_ast.MinusA -> C.BSub
  | Eva_ast.Mult -> C.BMul
  | Eva_ast.Div -> C.BDiv
  | Eva_ast.Mod -> C.BMod
  | Eva_ast.BAnd -> C.BBitAnd
  | Eva_ast.BOr -> C.BBitOr
  | Eva_ast.BXor -> C.BBitXor
  | Eva_ast.Shiftlt -> C.BShl
  | Eva_ast.Shiftrt -> C.BShr
  | Eva_ast.Eq -> C.BEq
  | Eva_ast.Ne -> C.BNe
  | Eva_ast.Lt -> C.BLt
  | Eva_ast.Le -> C.BLe
  | Eva_ast.Gt -> C.BGt
  | Eva_ast.Ge -> C.BGe
  | Eva_ast.PlusPI | Eva_ast.MinusPI | Eva_ast.MinusPP
  | Eva_ast.LAnd | Eva_ast.LOr -> raise Untranslatable

(* [lvals] accumulates every lvalue read by the expression, with its key, so
   that the adapter can register its memory footprint in the core's
   dependency map. *)
let rec tr_exp lvals (e : Eva_ast.exp) : C.sym_expr =
  match e.node with
  | Eva_ast.Const c -> tr_const c
  | Eva_ast.Lval lv -> tr_lval lvals lv
  | Eva_ast.UnOp (op, a, t) -> C.api_eunop (unop_of op) (tr_exp lvals a) (sty t)
  | Eva_ast.BinOp ((Eva_ast.PlusPI | Eva_ast.MinusPI) as op, p, i, _) ->
    let bits = bits_size (pointee p.typ) in
    let op = match op with Eva_ast.MinusPI -> C.BSub | _ -> C.BAdd in
    as_ptr (C.api_ebinop op (tr_exp lvals p) (scaled (tr_exp lvals i) bits) aty)
  | Eva_ast.BinOp (op, a, b, t) ->
    let op = binop_of op in
    C.api_ebinop op (tr_exp lvals a) (tr_exp lvals b) (sty t)
  | Eva_ast.CastE (t, a) -> C.api_ecast (sty t) (tr_exp lvals a)
  | Eva_ast.AddrOf lv | Eva_ast.StartOf lv -> as_ptr (tr_addr lvals lv)
  | Eva_ast.SizeOfArray _ -> raise Untranslatable

and tr_const (c : Eva_ast.constant) : C.sym_expr =
  match c with
  | Eva_ast.CInt64 (z, ik, _) ->
    (match ity ik with
     | C.TyInt (bits, signed) -> C.api_econst_int z bits signed
     | _ -> raise Untranslatable)
  | Eva_ast.CReal (f, Cil_types.FDouble, _) ->
    C.api_econst_float (Z.of_int64 (Int64.bits_of_float f)) true
  | Eva_ast.CReal (f, Cil_types.FFloat, _) ->
    C.api_econst_float (Z.of_int64 (Int64.bits_of_float f)) false
  | Eva_ast.CReal (_, (Cil_types.FLongDouble | Cil_types.FFloat32 | Cil_types.FFloat64), _) ->
    raise Untranslatable
  | Eva_ast.CEnum (_, e) -> tr_const_exp e
  | Eva_ast.CTopInt _ | Eva_ast.CChr _ -> raise Untranslatable

(* The translated expression of an enumeration item is a constant. *)
and tr_const_exp (e : Eva_ast.exp) : C.sym_expr =
  match e.node with
  | Eva_ast.Const c -> tr_const c
  | Eva_ast.CastE (t, a) -> C.api_ecast (sty t) (tr_const_exp a)
  | _ -> raise Untranslatable

(* An lvalue of scalar type. A plain variable is an [ELVar]; any other
   lvalue is a read [ELMem] at its explicit address. *)
and tr_lval lvals (lv : Eva_ast.lval) : C.sym_expr =
  let ty = sty lv.typ in
  let vol = Ast_types.C.is_volatile lv.typ in
  let key =
    match lv.node with
    | Eva_ast.Var vi, Eva_ast.NoOffset ->
      C.api_elvar (G.zid_of_varinfo vi) ty (vol || Ast_types.C.is_volatile vi.vtype)
    | _ -> C.api_elmem (tr_addr lvals lv) ty vol
  in
  lvals := (key, Read lv) :: !lvals;
  key

(* The address of an lvalue, in bits: base address plus field offsets plus
   index times element size. Its key contains every lvalue the address
   depends on (index variables, pointers). *)
and tr_addr lvals (lv : Eva_ast.lval) : C.sym_expr =
  let host, offset = lv.node in
  let base, t0 =
    match host with
    | Eva_ast.Var vi ->
      (* Base address of a variable: a marker key (0-bit type, never a C
         expression) whose dependency is the variable's scope sentinel, so
         that scope exit removes every address of the variable. *)
      let marker = C.api_elvar (G.zid_of_varinfo vi) aty false in
      lvals := (marker, Base vi) :: !lvals;
      C.api_ecast C.TyPtr marker, vi.vtype
    | Eva_ast.Mem p -> tr_exp lvals p, pointee p.typ
  in
  tr_offset lvals base t0 offset

and tr_offset lvals addr t (o : Eva_ast.offset) : C.sym_expr =
  match o with
  | Eva_ast.NoOffset -> addr
  | Eva_ast.Field (fi, o') ->
    if fi.Cil_types.fbitfield <> None then raise Untranslatable;
    let bits, _ = Cil.fieldBitsOffset fi in
    let addr' = C.api_ebinop C.BAdd addr (C.api_econst_int (Z.of_int bits) Z.zero false) aty in
    tr_offset lvals addr' fi.Cil_types.ftype o'
  | Eva_ast.Index (i, o') ->
    let elt = array_elt t in
    let addr' = C.api_ebinop C.BAdd addr (scaled (tr_exp lvals i) (bits_size elt)) aty in
    tr_offset lvals addr' elt o'

(* Translation of a whole expression: [Some (key, read lvalues)] or [None]
   when some sub-expression is not represented in the core (the adapter then
   infers no equality, which is sound). *)
let translate_exp (e : Eva_ast.exp) =
  let lvals = ref [] in
  match tr_exp lvals e with
  | key -> remember key e; Some (key, !lvals)
  | exception Untranslatable -> None
  | exception Cil.Not_representable -> None

let translate_lval (lv : Eva_ast.lval) =
  let lvals = ref [] in
  match tr_lval lvals lv with
  | key -> remember key (Eva_ast.Build.lval lv); Some (key, !lvals)
  | exception Untranslatable -> None
  | exception Cil.Not_representable -> None

(* ------------------------------------------------------------------------ *)
(* State                                                                    *)
(* ------------------------------------------------------------------------ *)

type call_init_state = C.call_init_mode

let call_init_state kf : call_init_state =
  let str =
    try Parameters.EqualityCallFunction.find kf
    with Not_found -> Parameters.EqualityCall.get ()
  in
  match str with
  | "all" -> C.CallISCaller
  | "none" -> C.CallISEmpty
  | _ -> C.CallISFormals

module Internal = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = C.eq_domain_state
      let name = "Verified_equality.State"
      let reprs = [ C.api_eqd_top ]
      let compare = cmp_state
      let equal a b = cmp_state a b = 0
      let hash = hash_state
      let pretty = pretty_state
    end)

  type state = t
  let name = "verified-equality"
  let top = C.api_eqd_top
  let is_included a b = (fast_path && a == b) || C.api_eqd_is_included a b
  let join a b = if fast_path && a == b then a else C.api_eqd_join a b
  let widen _kf _stmt a b = C.api_eqd_widen a b
  let narrow a b = `Value (C.api_eqd_narrow a b)
end

module Store = Domain_builder.Complete (Internal)

(* ------------------------------------------------------------------------ *)
(* The domain                                                               *)
(* ------------------------------------------------------------------------ *)

module Make (Context : Domain.Context) (Value : Domain.Value with type context = Context.t) =
struct
  include Internal
  include Store

  let get_cvalue = Value.get Main_values.CVal.key

  type context = Context.t
  type value = Value.t
  type location = Precise_locs.precise_location
  type origin

  let build_context _ = `Value Context.top

  exception Top_location

  let find_loc valuation lval =
    match valuation.Abstract_domain.find_loc lval with
    | `Top -> raise Top_location
    | `Value record -> record.Eval.loc

  (* Memory footprint of a read lvalue, computed by Frama-C as in the native
     [add_one_dep]: the variable itself, or the zone of the lvalue expression
     (cell plus pointer and index dependencies) in the current valuation. *)
  let lval_zone valuation (lv : Eva_ast.lval) : C.zone =
    match lv.node with
    | Eva_ast.Var vi, Eva_ast.NoOffset -> zone_of (Locations.zone_of_varinfo vi)
    | _ ->
      zone_of
        (Eva_ast.PreciseDepsOf.zone_of_exp (find_loc valuation) (Eva_ast.Build.lval lv))

  (* Registers in the core's dependency map the footprint of every lvalue
     read by a translated expression (core [dep_add]). May raise
     [Top_location]. *)
  let register_deps valuation lvals (s : C.eq_domain_state) : C.eq_domain_state =
    let deps =
      List.fold_left
        (fun dm (key, source) ->
           match source with
           | Read lv ->
             remember key (Eva_ast.Build.lval lv);
             C.api_dep_add key (lval_zone valuation lv) dm
           | Base vi ->
             (* The address of a variable is constant: any zone is a sound
                footprint. Its scope sentinel is chosen, so that its scope
                exit kills the address as the native domain does, while no
                write to the variable does. *)
             C.api_dep_add key (sentinel vi) dm)
        s.C.eds_deps lvals
    in
    C.api_state_make s.C.eds_eqs deps s.C.eds_modified

  (* Remove all 'origin' information from the Cvalue component of a value
     (native code, unchanged). *)
  let imprecise_origin =
    match get_cvalue with
    | None -> fun v -> v
    | Some get ->
      fun v ->
        let c = get v in
        if Cvalue.V.is_imprecise c then
          let c' = Cvalue.V.topify_with_origin Origin.unknown c in
          Value.set Main_values.CVal.key c' v
        else v

  (* The equivalents of [key] are given by the core; each is evaluated by the
     oracle through an Eva expression with the same key, and the results are
     narrowed, as in the native [coop_eval].
     Alarms: [Alarmset.all], not the native [Alarmset.none] (issue #198). The
     domain product intersects the alarms of every domain, so [none] would
     erase the [!\dangling] and [\initialized] statuses that cvalue computes
     for [key]: equalities survive [free] and the end of the scope of a
     pointed local, which make pointer values indeterminate without writing
     them. [all] is neutral for the intersection (EvaGlue_core theorem
     [fixed_eq_coop_eval_preserves_alarms]); the narrowed value is kept. *)
  let coop_eval oracle state key =
    match C.api_eqd_find_equivalents key state with
    | [] -> `Value (Value.top, None), Alarmset.all
    | equivalents ->
      let exps = List.filter_map eva_exp_of equivalents in
      if exps = [] then `Value (Value.top, None), Alarmset.all
      else
        let aux acc e =
          let v', _alarms = oracle e in
          Lattice_bounds.Bottom.narrow Value.narrow acc v'
        in
        let v = List.fold_left aux (`Value Value.top) exps in
        let v = Lattice_bounds.Bottom.map (fun v -> imprecise_origin v, None) v in
        v, Alarmset.all

  let extract_expr ~oracle _context state expr =
    let expr = Eva_ast.const_fold expr in
    match translate_exp expr with
    | None -> `Value (Value.top, None), Alarmset.all
    | Some (key, _) -> coop_eval oracle state key

  let extract_lval ~oracle _context state lval _location =
    match translate_lval lval with
    | None -> `Value (Value.top, None), Alarmset.all
    | Some (key, _) -> coop_eval oracle state key

  let reduce_further state expr value =
    match translate_exp expr with
    | None -> []
    | Some (key, _) ->
      List.filter_map
        (fun k ->
           match eva_exp_of k with
           | Some e when not (Eva_ast.Exp.equal e expr) -> Some (e, value)
           | _ -> None)
        (C.api_eqd_find_equivalents key state)

  let kill kt (zone : Memory_zone.t) state = C.api_eqd_kill_zone kt (zone_of zone) state

  let find_val valuation expr =
    match valuation.Abstract_domain.find expr with
    | `Top -> Value.top
    | `Value record -> Lattice_bounds.Bottom.non_bottom record.Eval.value.Eval.v

  let minus_zero = Cvalue.V.inject_float Fval.minus_zero
  let plus_zero = Cvalue.V.inject_float Fval.plus_zero

  let incompatible_zeros v1 v2 =
    let aux v1 v2 = Cvalue.V.(is_included minus_zero v1 && is_included plus_zero v2) in
    aux v1 v2 || aux v2 v1

  (* Facts read from the cvalue component, passed to the core:
     [comparable] (pointer comparability, native guard kept in the adapter
     because the core does not model pointer provenance) and
     [no_signed_zero_conflict] (the core's float guard input). *)
  let cvalue_facts =
    match get_cvalue with
    | None -> fun _ _ _ -> false, false
    | Some get_cvalue ->
      fun valuation e1 e2 ->
        let c1 = get_cvalue (find_val valuation e1)
        and c2 = get_cvalue (find_val valuation e2) in
        Cvalue_forward.are_comparable Cil_types.Req c1 c2,
        not (incompatible_zeros c1 c2)

  let update _valuation state = `Value state

  let is_singleton =
    match get_cvalue with
    | None -> fun _ -> false
    | Some get ->
      (function
        | `Bottom -> true
        | `Value v -> Cvalue.V.cardinal_zero_or_one (get v))

  let expr_cardinal_zero_or_one valuation e =
    match valuation.Abstract_domain.find e with
    | `Top -> false
    | `Value { Eval.value = { Eval.v; _ }; _ } -> is_singleton v

  let expr_is_cardinal_zero_or_one_loc valuation (e : Eva_ast.exp) =
    match e.node with
    | Eva_ast.Lval lv -> begin
        match valuation.Abstract_domain.find_loc lv with
        | `Top -> false
        | `Value loc -> Precise_locs.cardinal_zero_or_one loc.Eval.loc
      end
    | _ -> false

  let indeterminate_copy = function
    | Eval.Assign _ -> false
    | Eval.Copy (_loc, value) -> not value.Eval.initialized || value.Eval.escaping

  let assign ~pos:_ (left_value : _ Eval.left_value) right_expr value valuation state =
    let left_loc = Precise_locs.imprecise_location left_value.Eval.lloc in
    let write_zone = zone_of (Locations.enumerate_valid_bits Locations.Write left_loc) in
    let killed () = `Value (C.api_eqd_kill_zone C.KModified write_zone state) in
    let lval = left_value.Eval.lval in
    (* Native preconditions on the Eva side: aggregate destination,
       indeterminate copy, volatile accesses, singleton value at a singleton
       location (inferred by cvalue anyway). *)
    if not (Ast_types.C.is_scalar lval.typ) || indeterminate_copy value
       || valuation.Abstract_domain.is_volatile (`Lval lval)
       || valuation.Abstract_domain.is_volatile (`Expr right_expr)
       || (is_singleton (Eval.value_assigned value) && Locations.cardinal_zero_or_one left_loc)
    then killed ()
    else
      let right_expr = Eva_ast.const_fold right_expr in
      match translate_lval lval, translate_exp right_expr with
      | Some (lkey, llvals), Some (rkey, rlvals) -> begin
          try
            let state = register_deps valuation (llvals @ rlvals) state in
            (* The core kills [write_zone], then unites [lkey] and [rkey] only
               if neither the value of the right expression nor the address
               of the left lvalue depends on [write_zone]. *)
            `Value (C.api_eqd_assign lkey rkey write_zone state)
          with Top_location -> killed ()
        end
      | _ -> killed ()

  (* Formal/actual pairs for the core's [start_call]. *)
  let formals_of valuation (call : (_, _) Eval.call) state =
    List.fold_left
      (fun (pairs, state) (arg : (_, _) Eval.argument) ->
         if is_singleton (Eval.value_assigned arg.Eval.avalue)
         || valuation.Abstract_domain.is_volatile (`Expr arg.Eval.concrete)
         then (pairs, state)
         else
           let actual = Eva_ast.const_fold arg.Eval.concrete in
           match translate_lval (Eva_ast.Build.var arg.Eval.formal), translate_exp actual with
           | Some (fkey, flvals), Some (akey, alvals) -> begin
               try
                 let state = register_deps valuation (flvals @ alvals) state in
                 let wz = zone_of (Locations.zone_of_varinfo arg.Eval.formal) in
                 (((fkey, akey), wz) :: pairs, state)
               with Top_location -> (pairs, state)
             end
           | _ -> (pairs, state))
      ([], state) call.Eval.arguments
    |> fun (pairs, state) -> List.rev pairs, state

  let assume ~pos:_ expr positive valuation state =
    match positive, (expr : Eva_ast.exp).node with
    | true, Eva_ast.BinOp (Eva_ast.Eq, e1, e2, _)
    | false, Eva_ast.BinOp (Eva_ast.Ne, e1, e2, _) ->
      let comparable, no_signed_zero_conflict = cvalue_facts valuation e1 e2 in
      if not comparable
      || valuation.Abstract_domain.is_volatile (`Expr e1)
      || valuation.Abstract_domain.is_volatile (`Expr e2)
      || not (Ast_types.C.is_scalar e1.typ)
      || (expr_is_cardinal_zero_or_one_loc valuation e1 && expr_cardinal_zero_or_one valuation e2)
      || (expr_is_cardinal_zero_or_one_loc valuation e2 && expr_cardinal_zero_or_one valuation e1)
      then `Value state
      else begin
        let e1 = Eva_ast.const_fold e1 and e2 = Eva_ast.const_fold e2 in
        match translate_exp e1, translate_exp e2 with
        | Some (k1, l1), Some (k2, l2) -> begin
            try
              let state = register_deps valuation (l1 @ l2) state in
              (* The core refuses volatile keys, mismatched scalar types and,
                 for floating-point types, a possible -0./+0. pair. *)
              `Value (C.api_eqd_assume_eq k1 k2 no_signed_zero_conflict state)
            with Top_location -> `Value state
          end
        | _ -> `Value state
      end
    | _ -> `Value state

  let subst_of (r : Eval.recursion) =
    List.map (fun (a, b) -> (G.zid_of_varinfo a, G.zid_of_varinfo b)) r.Eval.substitution

  let start_call ~pos:_ (call : (_, _) Eval.call) recursion valuation state =
    let mode = call_init_state call.Eval.kf in
    match recursion with
    | Some (r : Eval.recursion) ->
      let withdrawal = G.zids_of_hptset r.Eval.base_withdrawal in
      `Value (C.api_eqd_start_recursive_call mode (subst_of r) withdrawal state)
    | None ->
      let formals, state =
        match mode with
        | C.CallISEmpty -> [], state
        | _ -> formals_of valuation call state
      in
      `Value (C.api_eqd_start_call mode formals state)

  let finalize_call ~pos:_ (call : (_, _) Eval.call) recursion ~pre ~post =
    let mode = call_init_state call.Eval.kf in
    match recursion with
    | None -> `Value (C.api_eqd_finalize_call mode pre post)
    | Some (r : Eval.recursion) ->
      let withdrawal = G.zids_of_hptset r.Eval.base_withdrawal in
      `Value (C.api_eqd_finalize_recursive_call mode (subst_of r) withdrawal pre post)

  let show_expr _valuation state fmt expr =
    match translate_exp expr with
    | None -> ()
    | Some (key, _) ->
      match C.api_eqs_find key state.C.eds_eqs with
      | Some c -> pretty_class fmt c
      | None -> ()

  let logic_assign _assigns location state =
    let loc = Precise_locs.imprecise_location location in
    kill C.KModified (Locations.enumerate_valid_bits Locations.Write loc) state

  let enter_scope _kind vars state = C.api_eqd_enter_scope (zone_of_vars vars) state
  let leave_scope _kf vars state = C.api_eqd_leave_scope (zone_of_vars vars) state

  let empty () = C.api_eqd_empty
  let initialize_variable _ _ ~initialized:_ _ state = state
  let initialize_variable_using_type _ _ state = state

  (* Mem_exec. [relate] is computed by the core ([api_eqd_relate]: empty when
     no equalities are tracked, top otherwise). [filter] and [reuse] are the
     identity and [previous_output] of Domain_builder.Complete, as in the
     native domain; [overwrite] is a core kill. *)
  let relate _bases state =
    match C.api_eqd_relate state with
    | C.BSTop -> Base.SetLattice.top
    | C.BSFin [] -> Base.SetLattice.empty
    | C.BSFin _ -> Base.SetLattice.top

  let overwrite bases ~on:state ~by:_ = kill C.KModified (Memory_zone.of_bases bases) state
end

module Functor = struct
  type location = Precise_locs.precise_location
  let location_dependencies = Main_locations.ploc
  module Make (Ctx : Domain.Context) (V : Domain.Value with type context = Ctx.t) = Make (Ctx) (V)
end

let registered =
  Eva.Domain.register_functor ~name:"verified-equality" ~priority:9
    ~descr:"Equality domain whose partition, lattice, kills, assignments, \
            assumptions, scopes and calls are the extracted, Rocq-verified \
            Equality_core; expressions keyed with bit-exact float constants."
    (module Functor)
