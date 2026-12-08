(* verified-symbolic-locs: an Eva abstract domain whose state, lattice
   (join, widen, narrow, inclusion), invalidation (kill by zone, removal by
   base), transfer functions (update, assume, assign, logic assigns, free,
   scopes, recursive calls) and Mem_exec hooks (filter, reuse, overwrite)
   are the extracted SymbolicLocs_core
   (../../../symbolic-locs-verified/rocq/extracted/).

   This file is unverified glue. It mirrors the Frama-C plumbing of the
   native symbolic locations domain (Frama-C 34.0~beta,
   src/plugins/eva/domains/symbolic_locs.ml, LGPL-2.1, CEA): how the
   valuation is read, which valuation entries are kept, how dependency zones
   are computed. It converts Frama-C expressions, values, zones and bases to
   the core's types and back, and makes no decision about the abstract
   state itself. See ./NOTES.md. *)

open Frama_c_kernel
open Eva
module C = Symbolic_locs_core_rocq
module V = Cvalue.V
module Alarmset = Eva__Alarmset
module Deps = Eva__Eva_ast_deps.PreciseDepsOf

let fast_path = Sys.getenv_opt "DROPIN_FAST_PATH" = Some "1"

(* Diagnostic traces on stderr (assign, free, recursive calls); they print
   states and never change them. *)
let debug = Sys.getenv_opt "SYMLOCS_DBG" = Some "1"

let ( let* ) x f = Stdlib.Option.bind x f

(* ------------------------------------------------------------------------ *)
(* Bases                                                                    *)
(* ------------------------------------------------------------------------ *)

(* The core reserves the identifier 0 for the NULL base and requires the
   other bases to have positive identifiers (CvalTypes.wf_base_set,
   wf_cval_entry). [Base.id] does not guarantee it (a varinfo may have
   vid 0, Absolute and logic bases have their own counters), so bases are
   interned here: NULL is 0, every other base gets a fresh positive
   integer, the same for the whole run. The table is a bijection. *)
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

let base_of_bid (z : Z.t) : Base.t option =
  if Z.equal z Z.zero then Some Base.null
  else if Z.fits_int z then Hashtbl.find_opt bid_rev (Z.to_int z)
  else None

let bid_vi (vi : Cil_types.varinfo) : Z.t = bid (Base.of_varinfo vi)
let bids_of_vis (l : Cil_types.varinfo list) : Z.t list = List.map bid_vi l
let bids_of_hptset (s : Base.Hptset.t) : Z.t list =
  Base.Hptset.fold (fun b acc -> bid b :: acc) s []

let pretty_bid fmt (z : Z.t) =
  match base_of_bid z with
  | Some b -> Base.pretty fmt b
  | None -> Format.fprintf fmt "#%s" (Z.to_string z)

(* ------------------------------------------------------------------------ *)
(* Keys: Eva expressions to symbolic expressions                            *)
(* ------------------------------------------------------------------------ *)

(* A key is encoded only when every construct it uses is one whose
   evaluation in the core ([raw_eval]) agrees with C: integer arithmetic
   wrapped at the type width, integer comparisons, bitwise operations,
   integer-to-integer and pointer-to-pointer casts, pointer plus or minus an
   integer, reads of scalar lvalues, constants. Offsets are in bytes, like
   the offsets of pointer values in Cvalue.V: a field adds its byte offset,
   an index or a pointer arithmetic operand is scaled by the element size.
   Everything else (shifts, pointer difference, logical and/or, float
   arithmetic, conversions between integers and floats or pointers, casts
   to _Bool, bit-fields, long double, unknown constants) is not encoded:
   such an expression is never recorded, and a query on it answers top. *)

let i64 = C.TyInt (Z.of_int 64, true)
let zconst n = C.EConstInt (Z.of_int n, Z.of_int 64, true)

let is_int_ty = function C.TyInt _ -> true | _ -> false
let is_ptr_ty = function C.TyPtr -> true | _ -> false

let is_bool_typ (t : Cil_types.typ) =
  match Ast_types.C.unroll_node t with
  | Cil_types.TInt Cil_types.IBool -> true
  | _ -> false

let sty_of_ikind (ik : Cil_types.ikind) : C.scalar_ty =
  match ik with
  | Cil_types.IBool -> C.TyInt (Z.one, false)
  | _ -> C.TyInt (Z.of_int (Cil.bitsSizeOfInt ik), Cil.isSigned ik)

let sty_of_typ (t : Cil_types.typ) : C.scalar_ty option =
  match Ast_types.C.unroll_node t with
  | Cil_types.TInt ik | Cil_types.TEnum { Cil_types.ekind = ik; _ } ->
    Some (sty_of_ikind ik)
  | Cil_types.TFloat (Cil_types.FFloat | Cil_types.FFloat32) -> Some (C.TyFloat false)
  | Cil_types.TFloat (Cil_types.FDouble | Cil_types.FFloat64) -> Some (C.TyFloat true)
  | Cil_types.TPtr _ -> Some C.TyPtr
  | _ -> None

let bytes_size (t : Cil_types.typ) : int option =
  try Some (Cil.bytesSizeOf t) with Cil.SizeOfError _ -> None

let pointee (t : Cil_types.typ) : Cil_types.typ option =
  match Ast_types.C.unroll_node t with
  | Cil_types.TPtr t' -> Some t'
  | _ -> None

let scale (s : C.sym_expr) (n : int) : C.sym_expr =
  C.EBinOp (C.BMul, C.ECast (i64, s), zconst n, i64)

let single_exact (f : float) : bool =
  Int64.equal
    (Int64.bits_of_float (Int32.float_of_bits (Int32.bits_of_float f)))
    (Int64.bits_of_float f)

let enc_const (c : Eva_ast.constant) enc_exp : C.sym_expr option =
  match c with
  | Eva_ast.CInt64 (z, ik, _) ->
    (match sty_of_ikind ik with
     | C.TyInt (bits, signed) -> Some (C.EConstInt (z, bits, signed))
     | _ -> None)
  | Eva_ast.CReal (f, (Cil_types.FDouble | Cil_types.FFloat64), _) ->
    Some (C.EConstFloat (Z.of_int64_unsigned (Int64.bits_of_float f), true))
  | Eva_ast.CReal (f, (Cil_types.FFloat | Cil_types.FFloat32), _) ->
    if single_exact f
    then Some (C.EConstFloat (Z.of_int32_unsigned (Int32.bits_of_float f), false))
    else None
  | Eva_ast.CEnum (_, e) -> enc_exp e
  | Eva_ast.CReal (_, Cil_types.FLongDouble, _)
  | Eva_ast.CChr _ | Eva_ast.CTopInt _ -> None

let enc_binop (op : Eva_ast.binop) : C.binop option =
  match op with
  | Eva_ast.PlusA -> Some C.BAdd
  | Eva_ast.MinusA -> Some C.BSub
  | Eva_ast.Mult -> Some C.BMul
  | Eva_ast.Div -> Some C.BDiv
  | Eva_ast.Mod -> Some C.BMod
  | Eva_ast.BAnd -> Some C.BBitAnd
  | Eva_ast.BOr -> Some C.BBitOr
  | Eva_ast.BXor -> Some C.BBitXor
  | Eva_ast.Lt -> Some C.BLt
  | Eva_ast.Gt -> Some C.BGt
  | Eva_ast.Le -> Some C.BLe
  | Eva_ast.Ge -> Some C.BGe
  | Eva_ast.Eq -> Some C.BEq
  | Eva_ast.Ne -> Some C.BNe
  | Eva_ast.Shiftlt | Eva_ast.Shiftrt | Eva_ast.PlusPI | Eva_ast.MinusPI
  | Eva_ast.MinusPP | Eva_ast.LAnd | Eva_ast.LOr -> None

(* [record] is called on every lvalue read met during the encoding, with
   the symbolic lvalue, the Eva expression that reads it and the Eva
   lvalue: the predicates given to the core's [interesting_exp] look them up
   in the valuation. *)
type recorder = C.sym_expr -> Eva_ast.exp option -> Eva_ast.lval -> unit

let rec enc_exp (record : recorder) (e : Eva_ast.exp) : C.sym_expr option =
  match e.Eva_ast.node with
  | Eva_ast.Const c -> enc_const c (enc_exp record)
  | Eva_ast.Lval lv ->
    let* s = enc_lval record lv in
    record s (Some e) lv;
    Some s
  | Eva_ast.UnOp (op, e1, t) ->
    let* ty = sty_of_typ t in
    let* s1 = enc_exp record e1 in
    if is_int_ty ty && is_int_ty (C.api_expr_ty s1) && not (is_bool_typ t) then
      let op = match op with
        | Eva_ast.Neg -> C.UNeg
        | Eva_ast.BNot -> C.UBitNot
        | Eva_ast.LNot -> C.ULNot
      in
      Some (C.EUnOp (op, s1, ty))
    else None
  | Eva_ast.BinOp ((Eva_ast.PlusPI | Eva_ast.MinusPI) as op, e1, e2, _) ->
    let* s1 = enc_exp record e1 in
    let* s2 = enc_exp record e2 in
    let* elt = pointee e1.Eva_ast.typ in
    let* size = bytes_size elt in
    if is_ptr_ty (C.api_expr_ty s1) && is_int_ty (C.api_expr_ty s2) then
      let op = if op = Eva_ast.PlusPI then C.BAdd else C.BSub in
      Some (C.EBinOp (op, s1, scale s2 size, C.TyPtr))
    else None
  | Eva_ast.BinOp (op, e1, e2, t) ->
    let* op = enc_binop op in
    let* ty = sty_of_typ t in
    let* s1 = enc_exp record e1 in
    let* s2 = enc_exp record e2 in
    if is_int_ty ty && not (is_bool_typ t)
       && is_int_ty (C.api_expr_ty s1) && is_int_ty (C.api_expr_ty s2)
    then Some (C.EBinOp (op, s1, s2, ty))
    else None
  | Eva_ast.CastE (t, e1) ->
    let* ty = sty_of_typ t in
    let* s1 = enc_exp record e1 in
    (match ty, C.api_expr_ty s1 with
     | C.TyInt _, C.TyInt _ when not (is_bool_typ t) -> Some (C.ECast (ty, s1))
     | C.TyFloat d1, C.TyFloat d2 when d1 = d2 -> Some (C.ECast (ty, s1))
     | C.TyPtr, C.TyPtr -> Some (C.ECast (ty, s1))
     | _ -> None)
  | Eva_ast.AddrOf lv | Eva_ast.StartOf lv -> enc_addr record lv
  | Eva_ast.SizeOfArray _ -> None

(* Address of an lvalue, as a pointer expression. *)
and enc_addr (record : recorder) (lv : Eva_ast.lval) : C.sym_expr option =
  let host, off = lv.Eva_ast.node in
  let* base, host_typ =
    match host with
    | Eva_ast.Var vi -> Some (C.EAddrOf (C.ELVar (bid_vi vi, C.TyPtr, false)), vi.Cil_types.vtype)
    | Eva_ast.Mem e ->
      let* s = enc_exp record e in
      let* t = pointee e.Eva_ast.typ in
      if is_ptr_ty (C.api_expr_ty s) then Some (s, t) else None
  in
  enc_offset record base host_typ off

and enc_offset record (base : C.sym_expr) (typ : Cil_types.typ) (off : Eva_ast.offset) =
  match off with
  | Eva_ast.NoOffset -> Some base
  | Eva_ast.Field (f, off') ->
    if f.Cil_types.fbitfield <> None then None
    else
      let* bits =
        try Some (fst (Cil.fieldBitsOffset f)) with Cil.SizeOfError _ -> None
      in
      if bits mod 8 <> 0 then None
      else
        enc_offset record
          (C.EBinOp (C.BAdd, base, zconst (bits / 8), C.TyPtr))
          f.Cil_types.ftype off'
  | Eva_ast.Index (i, off') ->
    let* elt =
      match Ast_types.C.unroll_node typ with
      | Cil_types.TArray (elt, _) -> Some elt
      | _ -> None
    in
    let* size = bytes_size elt in
    let* si = enc_exp record i in
    if is_int_ty (C.api_expr_ty si) then
      enc_offset record (C.EBinOp (C.BAdd, base, scale si size, C.TyPtr)) elt off'
    else None

and enc_lval (record : recorder) (lv : Eva_ast.lval) : C.sym_expr option =
  let* ty = sty_of_typ lv.Eva_ast.typ in
  let host, off = lv.Eva_ast.node in
  let host_vol =
    match host with
    | Eva_ast.Var vi -> Ast_types.C.is_volatile vi.Cil_types.vtype
    | Eva_ast.Mem _ -> false
  in
  let vol = host_vol || Ast_types.C.is_volatile lv.Eva_ast.typ in
  match host, off with
  | Eva_ast.Var vi, Eva_ast.NoOffset -> Some (C.ELVar (bid_vi vi, ty, vol))
  | _ ->
    let* a = enc_addr record lv in
    Some (C.ELMem (a, ty, vol))

let no_record : recorder = fun _ _ _ -> ()

let fkind_of_key (k : C.sym_expr) : bool option =
  match C.api_expr_ty k with
  | C.TyFloat d -> Some d
  | _ -> None

(* ------------------------------------------------------------------------ *)
(* Values: Cvalue.V to the core's cval and back                             *)
(* ------------------------------------------------------------------------ *)

(* The core's small-set cardinal is Frama-C's (-eva-ilevel). *)
let sc () = Z.of_int (Int_set.get_small_cardinal ())

let fval_of (dbl : bool) (f : Fval.t) : C.fval option =
  match Fval.min_and_max f with
  | None, true -> Some C.FNaN
  | None, false -> None
  | Some (lo, hi), nan ->
    let lo = Fval.F.to_float lo and hi = Fval.F.to_float hi in
    if dbl || (single_exact lo && single_exact hi)
    then Some (C.FItv (lo, hi, nan))
    else None

let ival_of (fk : bool option) ~(null : bool) (iv : Ival.t) : C.ival option =
  (* [Ival.is_float] also holds on the integer 0 (the float +0.0 shares its
     representation), so the integer case is tested first. *)
  if Ival.is_bottom iv then Some (C.ISet [])
  else
    match Ival.project_int_val iv with
    | Some _ ->
      (match Ival.project_small_set iv with
       | Some l ->
         let l = List.sort_uniq Z.compare l in
         if Z.leq (Z.of_int (List.length l)) (sc ()) then Some (C.ISet l) else None
       | None ->
         let mn, mx, rem, modu = Ival.min_max_r_mod iv in
         Some (C.ITop { C.min = mn; max = mx; rem; modu }))
    | None ->
      if not null then None
      else
        let* dbl = fk in
        let* fv = fval_of dbl (Ival.project_float iv) in
        Some (if dbl then C.IFloat64 fv else C.IFloat32 fv)

let fval_back (k : Fval.kind) (fv : C.fval) : Ival.t option =
  match fv with
  | C.FNaN -> Some (Ival.inject_float Fval.nan)
  | C.FItv (lo, hi, nan) ->
    if Float.is_nan lo || Float.is_nan hi then None
    else
      let flo = Fval.F.of_float lo and fhi = Fval.F.of_float hi in
      let single_ok = k <> Fval.Single || (single_exact lo && single_exact hi) in
      if Fval.F.compare flo fhi > 0 || not single_ok then None
      else Some (Ival.inject_float (Fval.inject ~nan k flo fhi))

let ival_back (iv : C.ival) : Ival.t option =
  match iv with
  | C.ISet l ->
    Some (List.fold_left (fun acc z -> Ival.join acc (Ival.inject_singleton z)) Ival.bottom l)
  | C.ITop { C.min; max; rem; modu } ->
    if Z.gt modu Z.zero && Z.leq Z.zero rem && Z.lt rem modu
    then Some (Ival.inject_interval ~min ~max ~rem ~modu)
    else None
  | C.IFloat64 fv -> fval_back Fval.Double fv
  | C.IFloat32 fv -> fval_back Fval.Single fv

(* Only maps are ever stored by the core (sl_add_key drops CVTop). *)
let v_back (cv : C.cval) : V.t option =
  match cv with
  | C.CVTop _ -> None
  | C.CVMap m ->
    List.fold_left
      (fun acc (b, iv) ->
         let* acc = acc in
         let* base = base_of_bid b in
         let* ival = ival_back iv in
         Some (if Ival.is_bottom ival then acc else V.add base ival acc))
      (Some V.bottom) m

let sorted_ids l = List.sort_uniq Z.compare (List.filter (fun z -> Z.gt z Z.zero) l)

let cval_of_v_raw (fk : bool option) (v : V.t) : C.cval option =
  match v with
  | V.Top (Base.SetLattice.Top, _) -> Some (C.CVTop (C.BSTop, Z.zero))
  | V.Top (Base.SetLattice.Set s, _) ->
    Some (C.CVTop (C.BSFin (sorted_ids (bids_of_hptset s)), Z.zero))
  | V.Map _ ->
    let entries =
      V.fold_topset_ok
        (fun b iv acc ->
           let* acc = acc in
           let* civ = ival_of fk ~null:(Base.is_null b) iv in
           match civ with
           | C.ISet [] -> Some acc
           | _ -> Some ((bid b, civ) :: acc))
        v (Some [])
    in
    let* entries = entries in
    Some (C.CVMap (List.sort (fun (a, _) (b, _) -> Z.compare a b) entries))

(* Conversion guarded by a round trip: a value whose image in the core does
   not convert back to the same Cvalue.V is not given to the core. *)
let cval_of_v (fk : bool option) (v : V.t) : C.cval option =
  let* cv = cval_of_v_raw fk v in
  match cv with
  | C.CVTop _ -> Some cv
  | C.CVMap _ ->
    (match v_back cv with
     | Some v' when V.equal v v' -> Some cv
     | _ -> None)

(* ------------------------------------------------------------------------ *)
(* Zones: Memory_zone (bits) to the core's zone (bytes)                     *)
(* ------------------------------------------------------------------------ *)

(* Frama-C zones are in bits, while the offsets of the core's cells, of the
   keys and of the pointer values are in bytes. Each bit interval [lo, hi]
   becomes the byte interval [lo / 8, hi / 8] (floor): exact for byte-aligned
   zones, a sound over-approximation (more intersections, so more keys
   killed) for bit-field zones. Zones are built with the core's own
   constructors and join, so they are well formed. *)
let byte_of_bit z = Z.fdiv z (Z.of_int 8)

let zone_of_mz (z : Memory_zone.t) : C.zone =
  match z with
  | Memory_zone.Top (Base.SetLattice.Top, _) -> C.ZTop (C.BSTop, Z.zero)
  | Memory_zone.Top (Base.SetLattice.Set s, _) ->
    Base.Hptset.fold
      (fun b acc -> C.api_zone_join acc (C.api_zone_base (bid b))) s C.api_zone_bottom
  | Memory_zone.Map _ ->
    Memory_zone.fold_i
      (fun b itvs acc ->
         let id = bid b in
         if Int_Intervals.is_top itvs then C.api_zone_join acc (C.api_zone_base id)
         else
           List.fold_left
             (fun acc (lo, hi) ->
                C.api_zone_join acc (C.api_zone_range id (byte_of_bit lo) (byte_of_bit hi)))
             acc (Int_Intervals.project_set itvs))
      z C.api_zone_bottom

(* ------------------------------------------------------------------------ *)
(* Datatype: compare / equal / hash on the core's state                     *)
(* ------------------------------------------------------------------------ *)

(* Floats are compared by their bit patterns (polymorphic compare equates
   +0. and -0.). The reverse indexes (deps, syntactic deps) are caches
   derived from the values and zones and are ignored, as in the native
   [Memory.compare]; association lists are sorted by the core's key order
   before comparing and hashing. *)

let lex c f = if c <> 0 then c else f ()

let rec cmp_list f l1 l2 =
  match l1, l2 with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | a :: r1, b :: r2 -> lex (f a b) (fun () -> cmp_list f r1 r2)

let cmp_opt f a b =
  match a, b with
  | None, None -> 0
  | None, Some _ -> -1
  | Some _, None -> 1
  | Some x, Some y -> f x y

let cmp_flt a b = Int64.compare (Int64.bits_of_float a) (Int64.bits_of_float b)

let cmp_fval (a : C.fval) (b : C.fval) =
  match a, b with
  | C.FNaN, C.FNaN -> 0
  | C.FNaN, C.FItv _ -> -1
  | C.FItv _, C.FNaN -> 1
  | C.FItv (l1, h1, n1), C.FItv (l2, h2, n2) ->
    lex (cmp_flt l1 l2) (fun () -> lex (cmp_flt h1 h2) (fun () -> Bool.compare n1 n2))

let ival_tag = function C.ISet _ -> 0 | C.IFloat32 _ -> 1 | C.IFloat64 _ -> 2 | C.ITop _ -> 3

let cmp_ival (a : C.ival) (b : C.ival) =
  match a, b with
  | C.ISet l1, C.ISet l2 -> cmp_list Z.compare l1 l2
  | C.IFloat32 f1, C.IFloat32 f2 | C.IFloat64 f1, C.IFloat64 f2 -> cmp_fval f1 f2
  | C.ITop i1, C.ITop i2 ->
    lex (cmp_opt Z.compare i1.C.min i2.C.min) (fun () ->
        lex (cmp_opt Z.compare i1.C.max i2.C.max) (fun () ->
            lex (Z.compare i1.C.rem i2.C.rem) (fun () -> Z.compare i1.C.modu i2.C.modu)))
  | _ -> Int.compare (ival_tag a) (ival_tag b)

let cmp_bs (a : C.base_set) (b : C.base_set) =
  match a, b with
  | C.BSTop, C.BSTop -> 0
  | C.BSTop, C.BSFin _ -> -1
  | C.BSFin _, C.BSTop -> 1
  | C.BSFin l1, C.BSFin l2 -> cmp_list Z.compare l1 l2

let cmp_pair f g (a1, b1) (a2, b2) = lex (f a1 a2) (fun () -> g b1 b2)

let cmp_cval (a : C.cval) (b : C.cval) =
  match a, b with
  | C.CVTop (s1, o1), C.CVTop (s2, o2) -> lex (cmp_bs s1 s2) (fun () -> Z.compare o1 o2)
  | C.CVTop _, C.CVMap _ -> -1
  | C.CVMap _, C.CVTop _ -> 1
  | C.CVMap m1, C.CVMap m2 -> cmp_list (cmp_pair Z.compare cmp_ival) m1 m2

let cmp_itvs (a : C.int_intervals) (b : C.int_intervals) =
  match a, b with
  | C.IItvBot, C.IItvBot | C.IItvTop, C.IItvTop -> 0
  | C.IItvBot, _ -> -1
  | _, C.IItvBot -> 1
  | C.IItvTop, _ -> -1
  | _, C.IItvTop -> 1
  | C.IItvList l1, C.IItvList l2 -> cmp_list (cmp_pair Z.compare Z.compare) l1 l2

let cmp_zone (a : C.zone) (b : C.zone) =
  match a, b with
  | C.ZTop (s1, o1), C.ZTop (s2, o2) -> lex (cmp_bs s1 s2) (fun () -> Z.compare o1 o2)
  | C.ZTop _, C.ZMap _ -> -1
  | C.ZMap _, C.ZTop _ -> 1
  | C.ZMap m1, C.ZMap m2 -> cmp_list (cmp_pair Z.compare cmp_itvs) m1 m2

let canon l = List.sort (fun (a, _) (b, _) -> C.api_sym_expr_cmp a b) l

let compare_state (s1 : C.sl_state) (s2 : C.sl_state) =
  lex
    (cmp_list (cmp_pair C.api_sym_expr_cmp cmp_cval) (canon s1.C.sl_values) (canon s2.C.sl_values))
    (fun () ->
       cmp_list (cmp_pair C.api_sym_expr_cmp cmp_zone) (canon s1.C.sl_zones) (canon s2.C.sl_zones))

(* Keys contain only integers, booleans and constructors (float constants
   are stored as bit patterns), so the structural hash of the sorted key
   list is consistent with [compare_state]. *)
let hash_state (s : C.sl_state) = Hashtbl.hash (List.map fst (canon s.C.sl_values))

(* ------------------------------------------------------------------------ *)
(* Printing                                                                 *)
(* ------------------------------------------------------------------------ *)

let pp_ty fmt = function
  | C.TyInt (b, s) -> Format.fprintf fmt "%sint%s" (if s then "" else "u") (Z.to_string b)
  | C.TyFloat d -> Format.pp_print_string fmt (if d then "double" else "float")
  | C.TyPtr -> Format.pp_print_string fmt "ptr"

let binop_str = function
  | C.BAdd -> "+" | C.BSub -> "-" | C.BMul -> "*" | C.BDiv -> "/" | C.BMod -> "%"
  | C.BBitAnd -> "&" | C.BBitOr -> "|" | C.BBitXor -> "^" | C.BShl -> "<<"
  | C.BShr -> ">>" | C.BEq -> "==" | C.BNe -> "!=" | C.BLt -> "<" | C.BLe -> "<="
  | C.BGt -> ">" | C.BGe -> ">="

let rec pp_sym fmt (e : C.sym_expr) =
  match e with
  | C.EConstInt (v, _, _) -> Format.pp_print_string fmt (Z.to_string v)
  | C.EConstFloat (b, d) -> Format.fprintf fmt "0x%s%s" (Z.format "%x" b) (if d then "" else "f")
  | C.ELVar (v, _, _) -> pretty_bid fmt v
  | C.ELMem (p, ty, _) -> Format.fprintf fmt "*(%a)(%a)" pp_ty ty pp_sym p
  | C.EAddrOf lv -> Format.fprintf fmt "&%a" pp_sym lv
  | C.EUnOp (op, e1, _) ->
    let s = match op with C.UNeg -> "-" | C.UBitNot -> "~" | C.ULNot -> "!" in
    Format.fprintf fmt "%s(%a)" s pp_sym e1
  | C.EBinOp (op, e1, e2, _) ->
    Format.fprintf fmt "(%a %s %a)" pp_sym e1 (binop_str op) pp_sym e2
  | C.ECast (ty, e1) -> Format.fprintf fmt "(%a)%a" pp_ty ty pp_sym e1

let pp_cval fmt (cv : C.cval) =
  match v_back cv with
  | Some v -> V.pretty fmt v
  | None -> Format.pp_print_string fmt "<top>"

(* ------------------------------------------------------------------------ *)
(* The domain                                                               *)
(* ------------------------------------------------------------------------ *)

module State = struct
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = C.sl_state
      let name = "Verified_symbolic_locs.State"
      let reprs = [ C.api_top ]
      let compare = compare_state
      let equal a b = compare_state a b = 0
      let hash = hash_state
      let pretty fmt (s : t) =
        Format.fprintf fmt "@[<v>%a@]"
          (Format.pp_print_list (fun fmt (k, v) ->
               Format.fprintf fmt "%a -> %a" pp_sym k pp_cval v))
          (canon s.C.sl_values)
    end)
  let name = "verified-symbolic-locs"
  let top = C.api_top
end

let top_query = `Value (V.top, None), Alarmset.all

(* Entries of the valuation retained by the domain, in the order in which
   the native [update] processes them. The filter on the record (reduced or
   created, initialized, not escaping) is the native one; the choice of the
   interesting expressions is the core's [interesting_exp], given the
   precision of locations and values read from the valuation. *)
let entries (valuation : (V.t, Precise_locs.precise_location, 'o) Abstract_domain.valuation)
  : C.val_entry list =
  let seen = ref [] in
  let record s eo lv = seen := (s, eo, lv) :: !seen in
  let lookup s = List.find_opt (fun (s', _, _) -> C.api_sym_expr_eqb s s') !seen in
  let get_locs lv = valuation.Abstract_domain.find_loc_def lv in
  let imprecise_loc s =
    match lookup s with
    | Some (_, _, lv) -> not (Precise_locs.cardinal_zero_or_one (get_locs lv))
    | None -> false
  in
  let imprecise_val s =
    match lookup s with
    | Some (_, Some e, _) ->
      (match valuation.Abstract_domain.find e with
       | `Top -> true
       | `Value r ->
         (match r.Eval.value.Eval.v with
          | `Bottom -> false
          | `Value v -> not (V.cardinal_zero_or_one v)))
    | _ -> false
  in
  let aux e (r : (V.t, 'o) Eval.record_val) acc =
    match r.Eval.reductness, r.Eval.value.Eval.v,
          r.Eval.value.Eval.initialized, r.Eval.value.Eval.escaping with
    | (Eval.Created | Eval.Reduced), `Value v, true, false ->
      (match enc_exp record e with
       | None -> acc
       | Some k ->
         if not (C.api_interesting_exp imprecise_loc imprecise_val k) then acc
         else
           match cval_of_v (fkind_of_key k) v with
           | None -> acc
           | Some cv ->
             let z = zone_of_mz (Deps.zone_of_exp get_locs e) in
             C.api_entry k cv z :: acc)
    | _ -> acc
  in
  List.rev (valuation.Abstract_domain.fold aux [])

(* Bases involved in a recursive call: both sides of the substitution and
   the withdrawn variables. *)
let rec_bases (r : Eval.recursion) : Z.t list =
  List.concat_map (fun (v, v') -> [ bid_vi v; bid_vi v' ]) r.Eval.substitution
  @ bids_of_vis r.Eval.withdrawal
  @ bids_of_hptset r.Eval.base_withdrawal

module Domain = struct
  include State
  include Domain_builder.Complete (State)

  type nonrec state = State.t
  type value = V.t
  type location = Precise_locs.precise_location
  type origin

  let value_dependencies = Main_values.cval
  let location_dependencies = Main_locations.ploc

  let top = C.api_top
  let is_included a b = (fast_path && a == b) || C.api_is_included a b
  let join a b = if fast_path && a == b then a else C.api_join (sc ()) a b
  let widen _kf _stmt a b = C.api_widen (sc ()) [] a b
  let narrow a b = `Value (C.api_narrow a b)

  let empty () = C.api_empty

  let extract_expr ~oracle:_ _context state expr =
    match enc_exp no_record expr with
    | None -> top_query
    | Some k ->
      match C.api_extract k state with
      | None -> top_query
      | Some cv ->
        (match v_back cv with
         | Some v -> `Value (v, None), Alarmset.none
         | None -> top_query)

  let extract_lval ~oracle:_ _context state lv _locs =
    match enc_lval no_record lv with
    | None -> top_query
    | Some k ->
      match C.api_extract k state with
      | None -> top_query
      | Some cv ->
        (match v_back cv with
         | Some v -> `Value (v, None), Alarmset.none
         | None -> top_query)

  let update valuation state = `Value (C.api_update (entries valuation) state)

  let assume ~pos:_ _expr _positive valuation state =
    `Value (C.api_assume (entries valuation) state)

  let assign ~pos:_ (lv : location Eval.left_value) _expr
      (v : (location, value) Eval.assigned) valuation state =
    let ents = entries valuation in
    let get_locs lv = valuation.Abstract_domain.find_loc_def lv in
    let loc = Precise_locs.imprecise_location lv.Eval.lloc in
    let z_lv = zone_of_mz (Locations.enumerate_valid_bits Locations.Read loc) in
    let volatile = valuation.Abstract_domain.is_volatile (`Lval lv.Eval.lval) in
    let scalar = Ast_types.C.is_scalar lv.Eval.lval.Eva_ast.typ in
    let exact = Locations.cardinal_zero_or_one loc in
    let raw =
      match v with
      | Eval.Assign v -> Some v
      | Eval.Copy (_, fv) ->
        (match fv.Eval.v, fv.Eval.initialized, fv.Eval.escaping with
         | `Value v, true, false -> Some v
         | _ -> None)
    in
    match enc_lval no_record lv.Eval.lval with
    | Some k ->
      let z_ind = zone_of_mz (Deps.indirect_zone_of_lval get_locs lv.Eval.lval) in
      let ov = Stdlib.Option.bind raw (cval_of_v (fkind_of_key k)) in
      let res = C.api_assign ents k z_lv z_ind ov exact volatile scalar state in
      if debug then
        Format.eprintf "DBG assign %a raw=%b ov=%b exact=%b vol=%b inter=%b@.  state=%a@."
          pp_sym k (raw <> None) (ov <> None) exact volatile
          (C.api_zone_intersects z_lv z_ind) State.pretty res;
      `Value res
    | None ->
      (* The written lvalue has no key: only the invalidation is done. *)
      `Value (C.api_store_indeterminate z_lv (C.api_update ents state))

  let dbg_rec what recursion before after =
    if debug then
      Format.eprintf "DBG %s rec=%a@.  before=%a@.  after=%a@." what
        (Format.pp_print_option (Format.pp_print_list pretty_bid))
        (Stdlib.Option.map rec_bases recursion) State.pretty before State.pretty after

  let start_call ~pos:_ _call recursion valuation state =
    let res = C.api_start_call (entries valuation) (Stdlib.Option.map rec_bases recursion) state in
    dbg_rec "start_call" recursion state res;
    `Value res

  let finalize_call ~pos:_ _call recursion ~pre:_ ~post =
    let res = C.api_finalize_call (Stdlib.Option.map rec_bases recursion) post in
    dbg_rec "finalize_call" recursion post res;
    `Value res

  let enter_scope _kind vars state = C.api_enter_scope (bids_of_vis vars) state
  let leave_scope _kf vars state = C.api_leave_scope (bids_of_vis vars) state

  let logic_assign assigns location state =
    let loc = Precise_locs.imprecise_location location in
    match assigns with
    | Some (Eval.Frees _, _) ->
      (match loc.Locations.addr with
       | Addresses.Bits.Top _ -> C.api_top
       | Addresses.Bits.Map _ ->
         let bases = Addresses.Bits.fold_bases (fun b acc -> bid b :: acc) loc.Locations.addr [] in
         let res = C.api_free bases state in
         if debug then
           Format.eprintf "DBG free %a@.  before=%a@.  after=%a@."
             (Format.pp_print_list pretty_bid) bases State.pretty state State.pretty res;
         res)
    | _ -> C.api_logic_assign (zone_of_mz (Locations.enumerate_valid_bits Locations.Read loc)) state

  let initialize_variable _lval _location ~initialized:_ _value state = state
  let initialize_variable_using_type _kind _varinfo state = state

  let relate _bases _state = Base.SetLattice.empty
  let filter bases state = C.api_filter (bids_of_hptset bases) state
  let reuse bases ~current_input ~previous_output =
    C.api_reuse (bids_of_hptset bases) current_input previous_output
  let project _bases _state = C.api_top
  let overwrite bases ~on ~by:_ = C.api_overwrite (bids_of_hptset bases) on
end

let registered =
  Eva.Domain.register ~name:"verified-symbolic-locs"
    ~descr:"Symbolic locations domain whose state, lattice, invalidation, \
            transfer functions and Mem_exec hooks are the extracted, \
            Rocq-verified SymbolicLocs_core."
    ~priority:9 (module Domain)
