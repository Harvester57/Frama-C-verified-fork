(* Native CLI wrapper around the Rocq-extracted CilClightBridge_core
   translation validator, machdep lockstep checker, and CertifiedEvaChecker. *)

module BigZ = Z
open Cil_clight_bridge_core_rocq
module J = Yojson.Safe
module JU = Yojson.Safe.Util
module P = Parse_clight

let z = BigZ.of_int
let zs = BigZ.of_string

(* ========================================================================= *)
(* Shared deterministic symbol tables (positive Z IDs)                       *)
(* ========================================================================= *)

type id_tables = {
  syms : (string, BigZ.t) Hashtbl.t;
  mutable next_sym : int;
  comps : (string, BigZ.t) Hashtbl.t;
  mutable next_comp : int;
  fields : (string, BigZ.t) Hashtbl.t;
  mutable next_field : int;
  cil_temps : (string, BigZ.t) Hashtbl.t;
  mutable next_cil_temp : int;
}

let create_tables () = {
  syms = Hashtbl.create 64;
  next_sym = 1;
  comps = Hashtbl.create 16;
  next_comp = 1;
  fields = Hashtbl.create 32;
  next_field = 1;
  cil_temps = Hashtbl.create 32;
  next_cil_temp = 1;
}

let intern tbl counter name =
  match Hashtbl.find_opt tbl name with
  | Some id -> id
  | None ->
    let id = z !counter in
    incr counter;
    Hashtbl.replace tbl name id;
    id

let sym_id t name =
  match Hashtbl.find_opt t.syms name with
  | Some id -> id
  | None ->
    let id = z t.next_sym in
    t.next_sym <- t.next_sym + 1;
    Hashtbl.replace t.syms name id;
    id

let comp_id t name =
  match Hashtbl.find_opt t.comps name with
  | Some id -> id
  | None ->
    let id = z t.next_comp in
    t.next_comp <- t.next_comp + 1;
    Hashtbl.replace t.comps name id;
    id

let field_id t name =
  match Hashtbl.find_opt t.fields name with
  | Some id -> id
  | None ->
    let id = z t.next_field in
    t.next_field <- t.next_field + 1;
    Hashtbl.replace t.fields name id;
    id

let cil_temp_id t name =
  match Hashtbl.find_opt t.cil_temps name with
  | Some id -> id
  | None ->
    let id = z t.next_cil_temp in
    t.next_cil_temp <- t.next_cil_temp + 1;
    Hashtbl.replace t.cil_temps name id;
    id

let fresh_cil_temp t =
  let id = z t.next_cil_temp in
  t.next_cil_temp <- t.next_cil_temp + 1;
  id

let error_name = function
  | MachdepMismatch _ -> "MachdepMismatch"
  | TypeOrSignednessMismatch _ -> "TypeOrSignednessMismatch"
  | ImplicitCastMismatch _ -> "ImplicitCastMismatch"
  | VolatileMismatch _ -> "VolatileMismatch"
  | BitfieldUnsupported _ -> "BitfieldUnsupported"
  | EvalOrderSideEffectHazard _ -> "EvalOrderSideEffectHazard"
  | FloatLiteralMismatch _ -> "FloatLiteralMismatch"
  | UnsupportedAsmOrGnuExt _ -> "UnsupportedAsmOrGnuExt"
  | ControlFlowMismatch _ -> "ControlFlowMismatch"
  | GlobalInitMismatch _ -> "GlobalInitMismatch"
  | DuplicateStrongSymbol _ -> "DuplicateStrongSymbol"
  | CrossTuInterfaceMismatch _ -> "CrossTuInterfaceMismatch"
  | UnresolvedExtern _ -> "UnresolvedExtern"
  | CrossTuCompositeMismatch _ -> "CrossTuCompositeMismatch"

(* ========================================================================= *)
(* Target configuration                                                      *)
(* ========================================================================= *)

let target_cfg_of_name = function
  | "x86_64-linux" -> (api_x86_64_compcert_cfg, true, true)
  | "aarch64-linux" -> (api_aarch64_compcert_cfg, true, false)
  | "riscv64-linux" -> (api_riscv64_compcert_cfg, true, false)
  | "x86_32-linux" ->
    (Mk_compcert_target_cfg (false, false, true, z 4, z 4), false, true)
  | "powerpc-linux" ->
    (Mk_compcert_target_cfg (false, true, false, z 8, z 8), false, false)
  | other -> failwith ("Unknown target: " ^ other)

(* ========================================================================= *)
(* JSON -> Rocq CIL AST conversion                                           *)
(* ========================================================================= *)

let parse_signed = function
  | "signed" -> BSigned
  | _ -> BUnsigned

let rec btype_of_json tbl (j : J.t) : btype =
  let k = JU.(j |> member "kind" |> to_string) in
  let vol = try JU.(j |> member "volatile" |> to_bool) with _ -> false in
  match k with
  | "void" -> BTvoid
  | "int" ->
    let sz = JU.(j |> member "size" |> to_string) in
    let sg = parse_signed JU.(j |> member "signed" |> to_string) in
    (match sz with
     | "bool" -> BTint (BIBool, BUnsigned, vol)
     | "i8" -> BTint (BI8, sg, vol)
     | "i16" -> BTint (BI16, sg, vol)
     | "i32" -> BTint (BI32, sg, vol)
     | "i64" -> BTlong (sg, vol)
     | _ -> BTint (BI32, sg, vol))
  | "float" ->
    let sz = JU.(j |> member "size" |> to_string) in
    (match sz with
     | "f32" -> BTfloat (BF32, vol)
     | _ -> BTfloat (BF64, vol))
  | "pointer" ->
    BTpointer (btype_of_json tbl JU.(j |> member "elem"), vol)
  | "array" ->
    let et = btype_of_json tbl JU.(j |> member "elem") in
    let len = zs JU.(j |> member "len" |> to_string) in
    BTarray (et, len, vol)
  | "struct" ->
    BTstruct (comp_id tbl JU.(j |> member "name" |> to_string), vol)
  | "union" ->
    BTunion (comp_id tbl JU.(j |> member "name" |> to_string), vol)
  | "function" ->
    let rt = btype_of_json tbl JU.(j |> member "ret") in
    let args = List.map (btype_of_json tbl) JU.(j |> member "args" |> to_list) in
    BTfunction (args, rt)
  | _ -> BTvoid

let machdep_of_json (j : J.t) : cil_machdep =
  let gi k = z JU.(j |> member k |> to_int) in
  let gb k = JU.(j |> member k |> to_bool) in
  Mk_cil_machdep (
    gi "ptr_size", gb "big_endian", gb "char_signed",
    gi "sizeof_short", gi "sizeof_int", gi "sizeof_long", gi "sizeof_longlong",
    gi "sizeof_float", gi "sizeof_double",
    gi "alignof_short", gi "alignof_int", gi "alignof_long", gi "alignof_longlong",
    gi "alignof_float", gi "alignof_double", gi "alignof_ptr"
  )

let comp_of_json tbl (j : J.t) : comp_desc =
  let name = JU.(j |> member "name" |> to_string) in
  let is_s = JU.(j |> member "is_struct" |> to_bool) in
  let packed = JU.(j |> member "packed" |> to_bool) in
  let sz = z JU.(j |> member "sizeof" |> to_int) in
  let al = z JU.(j |> member "alignof" |> to_int) in
  let fields =
    List.map (fun fj ->
      let fn = JU.(fj |> member "name" |> to_string) in
      let ft = btype_of_json tbl JU.(fj |> member "type") in
      let off = z JU.(fj |> member "offset" |> to_int) in
      let bf = JU.(fj |> member "is_bitfield" |> to_bool) in
      Mk_field_desc (field_id tbl fn, ft, off, bf)
    ) JU.(j |> member "fields" |> to_list)
  in
  Mk_comp_desc (comp_id tbl name, is_s, packed, sz, al, fields)

let init_of_json tbl (j : J.t) : init_datum =
  match JU.(j |> member "kind" |> to_string) with
  | "int8" -> IDInt8 (zs JU.(j |> member "value" |> to_string))
  | "int16" -> IDInt16 (zs JU.(j |> member "value" |> to_string))
  | "int32" -> IDInt32 (zs JU.(j |> member "value" |> to_string))
  | "int64" -> IDInt64 (zs JU.(j |> member "value" |> to_string))
  | "float32" -> IDFloat32 (zs JU.(j |> member "bits" |> to_string))
  | "float64" -> IDFloat64 (zs JU.(j |> member "bits" |> to_string))
  | "space" -> IDSpace (z JU.(j |> member "size" |> to_int))
  | "addrof" ->
    IDAddrof (sym_id tbl JU.(j |> member "name" |> to_string), z JU.(j |> member "offset" |> to_int))
  | _ -> IDSpace (z 0)

let global_of_json tbl (j : J.t) : global_var_desc =
  let name = JU.(j |> member "name" |> to_string) in
  let ty = btype_of_json tbl JU.(j |> member "type") in
  let ro = JU.(j |> member "readonly" |> to_bool) in
  let vol = JU.(j |> member "volatile" |> to_bool) in
  let init = List.map (init_of_json tbl) JU.(j |> member "init" |> to_list) in
  Mk_global_var_desc (sym_id tbl name, ty, ro, vol, init)

let unop_of_str = function
  | "notbool" -> BNotbool
  | "notint" -> BNotint
  | "neg" -> BNeg
  | _ -> BAbsfloat

let binop_of_str = function
  | "add" -> BAdd | "sub" -> BSub | "mul" -> BMul | "div" -> BDiv | "mod" -> BMod
  | "and" -> BAnd | "or" -> BOr | "xor" -> BXor | "shl" -> BShl | "shr" -> BShr
  | "eq" -> BEq | "ne" -> BNe | "lt" -> BLt | "gt" -> BGt | "le" -> BLe | _ -> BGe

let cil_expr_type = function
  | CEConstInt (_, t) | CEConstLong (_, t) | CEConstFloat32 (_, t) | CEConstFloat64 (_, t)
  | CEVar (_, t) | CETemp (_, t) | CEDeref (_, t) | CEAddrof (_, t)
  | CEUnop (_, _, t) | CEBinop (_, _, _, t) | CECast (_, t)
  | CEField (_, _, t) | CESizeof (_, t) | CEAlignof (_, t)
  | CECond (_, _, _, t) | CEBitfield (_, _, t) | CESideEffectHazard (_, t) -> t

let rec cil_expr_of_json tbl (hoisted : cil_stmt list ref) (j : J.t) : cil_expr =
  let ty = btype_of_json tbl JU.(j |> member "type") in
  match JU.(j |> member "kind" |> to_string) with
  | "const_int" -> CEConstInt (zs JU.(j |> member "value" |> to_string), ty)
  | "const_long" -> CEConstLong (zs JU.(j |> member "value" |> to_string), ty)
  | "const_float32" -> CEConstFloat32 (zs JU.(j |> member "bits" |> to_string), ty)
  | "const_float64" -> CEConstFloat64 (zs JU.(j |> member "bits" |> to_string), ty)
  | "var" ->
    let nm = JU.(j |> member "name" |> to_string) in
    let e = CEVar (sym_id tbl nm, ty) in
    if btype_volatile ty then begin
      let tid = fresh_cil_temp tbl in
      let addr = CEAddrof (e, BTpointer (ty, false)) in
      hoisted := CSVolatileLoad (tid, addr, ty) :: !hoisted;
      CETemp (tid, ty)
    end else e
  | "temp" ->
    let nm = JU.(j |> member "name" |> to_string) in
    CETemp (cil_temp_id tbl nm, ty)
  | "deref" ->
    let inner = cil_expr_of_json tbl hoisted JU.(j |> member "expr") in
    let e = CEDeref (inner, ty) in
    if btype_volatile ty then begin
      let tid = fresh_cil_temp tbl in
      let addr = CEAddrof (e, BTpointer (ty, false)) in
      hoisted := CSVolatileLoad (tid, addr, ty) :: !hoisted;
      CETemp (tid, ty)
    end else e
  | "addrof" ->
    let inner = cil_lval_expr_raw tbl hoisted JU.(j |> member "expr") in
    (match inner with
     | CEDeref (ptr_e, _) when btype_eqb (cil_expr_type ptr_e) ty -> ptr_e
     | _ -> CEAddrof (inner, ty))
  | "unop" ->
    let op = unop_of_str JU.(j |> member "op" |> to_string) in
    let e1 = cil_expr_of_json tbl hoisted JU.(j |> member "expr") in
    CEUnop (op, e1, ty)
  | "binop" ->
    let op = binop_of_str JU.(j |> member "op" |> to_string) in
    let e1 = cil_expr_of_json tbl hoisted JU.(j |> member "lhs") in
    let e2 = cil_expr_of_json tbl hoisted JU.(j |> member "rhs") in
    CEBinop (op, e1, e2, ty)
  | "cast" ->
    let e1 = cil_expr_of_json tbl hoisted JU.(j |> member "expr") in
    let t1 = cil_expr_type e1 in
    if btype_eqb (btype_strip_volatile t1) (btype_strip_volatile ty) &&
       btype_volatile t1 = btype_volatile ty then
      e1
    else
      (match e1, t1, ty with
       | _, BTarray (et1, _, false), BTpointer (et2, false) when btype_eqb et1 et2 -> e1
       | CEConstInt (v, _), _, BTint (BI8, _, false)
       | CEConstInt (v, _), _, BTint (BI16, _, false)
       | CEConstInt (v, _), _, BTint (BI32, _, false) -> CEConstInt (v, ty)
       | CEConstInt (v, _), _, BTlong (_, false) -> CEConstLong (v, ty)
       | _ -> CECast (e1, ty))
  | "field" ->
    let b = cil_lval_expr_raw tbl hoisted JU.(j |> member "base") in
    let fn = JU.(j |> member "field" |> to_string) in
    let e = CEField (b, field_id tbl fn, ty) in
    if btype_volatile ty then begin
      let tid = fresh_cil_temp tbl in
      let addr = CEAddrof (e, BTpointer (ty, false)) in
      hoisted := CSVolatileLoad (tid, addr, ty) :: !hoisted;
      CETemp (tid, ty)
    end else e
  | "bitfield" ->
    let b = cil_lval_expr_raw tbl hoisted JU.(j |> member "base") in
    let fn = JU.(j |> member "field" |> to_string) in
    CEBitfield (b, field_id tbl fn, ty)
  | "sizeof" ->
    CESizeof (btype_of_json tbl JU.(j |> member "arg_type"), ty)
  | "alignof" ->
    CEAlignof (btype_of_json tbl JU.(j |> member "arg_type"), ty)
  | _ -> CEConstInt (z 0, ty)

(* Non-reading lvalue expression (used inside &lv or base of .f) *)
and cil_lval_expr_raw tbl hoisted (j : J.t) : cil_expr =
  let ty = btype_of_json tbl JU.(j |> member "type") in
  match JU.(j |> member "kind" |> to_string) with
  | "var" -> CEVar (sym_id tbl JU.(j |> member "name" |> to_string), ty)
  | "deref" -> CEDeref (cil_expr_of_json tbl hoisted JU.(j |> member "expr"), ty)
  | "field" ->
    CEField (cil_lval_expr_raw tbl hoisted JU.(j |> member "base"),
             field_id tbl JU.(j |> member "field" |> to_string), ty)
  | "bitfield" ->
    CEBitfield (cil_lval_expr_raw tbl hoisted JU.(j |> member "base"),
                field_id tbl JU.(j |> member "field" |> to_string), ty)
  | _ -> cil_expr_of_json tbl hoisted j

let rec cil_lval_of_json tbl hoisted (j : J.t) : cil_lval =
  let ty = btype_of_json tbl JU.(j |> member "type") in
  match JU.(j |> member "kind" |> to_string) with
  | "var" -> CLVar (sym_id tbl JU.(j |> member "name" |> to_string), ty)
  | "deref" -> CLDeref (cil_expr_of_json tbl hoisted JU.(j |> member "expr"), ty)
  | "field" ->
    CLField (cil_lval_of_json tbl hoisted JU.(j |> member "base"),
             field_id tbl JU.(j |> member "field" |> to_string), ty)
  | "bitfield" ->
    CLBitfield (cil_lval_of_json tbl hoisted JU.(j |> member "base"),
                field_id tbl JU.(j |> member "field" |> to_string), ty)
  | _ -> CLVar (z 0, ty)

let seq_cil stmts =
  match List.filter (fun s -> s <> CSSkip) stmts with
  | [] -> CSSkip
  | [ s ] -> s
  | s :: rest -> List.fold_left (fun a b -> CSSeq (a, b)) s rest

let with_hoisted hoisted s =
  match List.rev !hoisted with
  | [] -> s
  | hs -> seq_cil (hs @ [ s ])

let rec cil_stmt_of_json tbl (j : J.t) : cil_stmt =
  let hoisted = ref [] in
  match JU.(j |> member "kind" |> to_string) with
  | "skip" -> CSSkip
  | "assign" ->
    let lv = cil_lval_of_json tbl hoisted JU.(j |> member "lhs") in
    let rhs = cil_expr_of_json tbl hoisted JU.(j |> member "rhs") in
    with_hoisted hoisted (CSAssign (lv, rhs))
  | "set_temp" ->
    let dst = cil_temp_id tbl JU.(j |> member "dst" |> to_string) in
    let rhs = cil_expr_of_json tbl hoisted JU.(j |> member "rhs") in
    with_hoisted hoisted (CSSetTemp (dst, rhs))
  | "volatile_load" ->
    let dst = cil_temp_id tbl JU.(j |> member "dst" |> to_string) in
    let addr = cil_expr_of_json tbl hoisted JU.(j |> member "addr") in
    let ty = btype_of_json tbl JU.(j |> member "type") in
    with_hoisted hoisted (CSVolatileLoad (dst, addr, ty))
  | "volatile_store" ->
    let addr = cil_expr_of_json tbl hoisted JU.(j |> member "addr") in
    let rhs = cil_expr_of_json tbl hoisted JU.(j |> member "rhs") in
    let ty = btype_of_json tbl JU.(j |> member "type") in
    with_hoisted hoisted (CSVolatileStore (addr, rhs, ty))
  | "call" ->
    let fn_e = cil_lval_expr_raw tbl hoisted JU.(j |> member "fn") in
    let args = List.map (cil_expr_of_json tbl hoisted) JU.(j |> member "args" |> to_list) in
    let ret_j = JU.(j |> member "ret") in
    let stmt =
      match ret_j with
      | `Null -> CSCall (None, fn_e, args)
      | _ ->
        (match JU.(ret_j |> member "lval") with
         | `Null ->
           let nm = JU.(ret_j |> member "name" |> to_string) in
           let is_tmp = JU.(ret_j |> member "temp" |> to_bool) in
           let rty = btype_of_json tbl JU.(ret_j |> member "type") in
           if is_tmp then
             CSCall (Some (cil_temp_id tbl nm), fn_e, args)
           else
             let tid = fresh_cil_temp tbl in
             CSSeq (CSCall (Some tid, fn_e, args),
                    CSAssign (CLVar (sym_id tbl nm, rty), CETemp (tid, rty)))
         | lv_j ->
           let lv = cil_lval_of_json tbl hoisted lv_j in
           let rty = cil_lval_typeof lv in
           let tid = fresh_cil_temp tbl in
           CSSeq (CSCall (Some tid, fn_e, args), CSAssign (lv, CETemp (tid, rty))))
    in
    with_hoisted hoisted stmt
  | "seq" ->
    let items = List.map (cil_stmt_of_json tbl) JU.(j |> member "stmts" |> to_list) in
    seq_cil items
  | "if" ->
    let c = cil_expr_of_json tbl hoisted JU.(j |> member "cond") in
    let t = cil_stmt_of_json tbl JU.(j |> member "then") in
    let e = cil_stmt_of_json tbl JU.(j |> member "else") in
    with_hoisted hoisted (CSIf (c, t, e))
  | "loop" ->
    let b = cil_stmt_of_json tbl JU.(j |> member "body") in
    let inc = cil_stmt_of_json tbl JU.(j |> member "incr") in
    CSLoop (b, inc)
  | "switch" ->
    let e = cil_expr_of_json tbl hoisted JU.(j |> member "expr") in
    let cases =
      List.map (fun cj ->
        let k =
          match JU.(cj |> member "case") with
          | `Null -> None
          | `String s -> Some (zs s)
          | _ -> None
        in
        let b = cil_stmt_of_json tbl JU.(cj |> member "body") in
        (k, b)
      ) JU.(j |> member "cases" |> to_list)
    in
    with_hoisted hoisted (CSSwitch (e, cases))
  | "break" -> CSBreak
  | "continue" -> CSContinue
  | "return" ->
    (match JU.(j |> member "expr") with
     | `Null -> CSReturn None
     | ej ->
       let e = cil_expr_of_json tbl hoisted ej in
       with_hoisted hoisted (CSReturn (Some e)))
  | "asm" -> CSAsm (z JU.(j |> member "id" |> to_int))
  | "goto" -> CSGoto (z JU.(j |> member "id" |> to_int))
  | "gnu_ext" -> CSGnuExt (z JU.(j |> member "id" |> to_int))
  | "side_effect_hazard" ->
    let id = z JU.(j |> member "id" |> to_int) in
    CSAssign (CLVar (z 0, BTint (BI32, BSigned, false)),
              CESideEffectHazard (id, BTint (BI32, BSigned, false)))
  | _ -> CSSkip

let rec find_side_effect_hazard = function
  | CSAssign (_, (CESideEffectHazard _ as hz)) -> Some hz
  | CSSeq (a, b) | CSIf (_, a, b) | CSLoop (a, b) ->
    (match find_side_effect_hazard a with Some _ as r -> r | None -> find_side_effect_hazard b)
  | CSSwitch (_, cs) ->
    List.find_map (fun (_, b) -> find_side_effect_hazard b) cs
  | _ -> None

(* ========================================================================= *)
(* Parse_clight AST -> Rocq Clight AST conversion                            *)
(* ========================================================================= *)

let rec btype_of_cl tbl = function
  | P.TVoid -> BTvoid
  | P.TInt (sz, sg, v) ->
    let bsz = match sz with P.I8 -> BI8 | P.I16 -> BI16 | P.I32 -> BI32 | P.IBool -> BIBool in
    let bsg = match sg with P.Signed -> BSigned | P.Unsigned -> BUnsigned in
    BTint (bsz, bsg, v)
  | P.TLong (sg, v) ->
    BTlong ((match sg with P.Signed -> BSigned | P.Unsigned -> BUnsigned), v)
  | P.TFloat (P.F32, v) -> BTfloat (BF32, v)
  | P.TFloat (P.F64, v) -> BTfloat (BF64, v)
  | P.TPtr (t, v) -> BTpointer (btype_of_cl tbl t, v)
  | P.TArray (t, n, v) -> BTarray (btype_of_cl tbl t, n, v)
  | P.TStruct (nm, v) -> BTstruct (comp_id tbl nm, v)
  | P.TUnion (nm, v) -> BTunion (comp_id tbl nm, v)
  | P.TFunc (args, ret) -> BTfunction (List.map (btype_of_cl tbl) args, btype_of_cl tbl ret)

let comp_of_cl tbl (c : P.cl_comp) : comp_desc =
  let fields =
    List.map (fun f ->
      Mk_field_desc (field_id tbl f.P.cf_name, btype_of_cl tbl f.P.cf_type,
                     z f.P.cf_offset, f.P.cf_is_bitfield)
    ) c.P.cc_fields
  in
  Mk_comp_desc (comp_id tbl c.P.cc_name, c.P.cc_is_struct, c.P.cc_packed,
                z c.P.cc_sizeof, z c.P.cc_alignof, fields)

let init_of_cl tbl = function
  | P.CI_Int8 v -> IDInt8 v
  | P.CI_Int16 v -> IDInt16 v
  | P.CI_Int32 v -> IDInt32 v
  | P.CI_Int64 v -> IDInt64 v
  | P.CI_Float32 b -> IDFloat32 b
  | P.CI_Float64 b -> IDFloat64 b
  | P.CI_Space n -> IDSpace (z n)
  | P.CI_Addrof (nm, off) -> IDAddrof (sym_id tbl nm, z off)

let global_of_cl tbl (g : P.cl_global) : global_var_desc =
  Mk_global_var_desc (sym_id tbl g.P.cg_name, btype_of_cl tbl g.P.cg_type,
                      g.P.cg_readonly, g.P.cg_volatile,
                      List.map (init_of_cl tbl) g.P.cg_init)

let bunop_of_cl = function
  | P.UNotbool -> BNotbool | P.UNotint -> BNotint
  | P.UNeg -> BNeg | P.UAbsfloat -> BAbsfloat

let bbinop_of_cl = function
  | P.BAdd -> BAdd | P.BSub -> BSub | P.BMul -> BMul | P.BDiv -> BDiv | P.BMod -> BMod
  | P.BAnd -> BAnd | P.BOr -> BOr | P.BXor -> BXor | P.BShl -> BShl | P.BShr -> BShr
  | P.BEq -> BEq | P.BNe -> BNe | P.BLt -> BLt | P.BGt -> BGt | P.BLe -> BLe | P.BGe -> BGe

let rec kexpr_of_cl tbl = function
  | P.EConstInt (v, t) -> KEConstInt (v, btype_of_cl tbl t)
  | P.EConstLong (v, t) -> KEConstLong (v, btype_of_cl tbl t)
  | P.EConstFloat32 (b, t) -> KEConstFloat32 (b, btype_of_cl tbl t)
  | P.EConstFloat64 (b, t) -> KEConstFloat64 (b, btype_of_cl tbl t)
  | P.EVar (nm, t) -> KEVar (sym_id tbl nm, btype_of_cl tbl t)
  | P.ETemp (k, t) -> KETemp (z k, btype_of_cl tbl t)
  | P.EDeref (e, t) -> KEDeref (kexpr_of_cl tbl e, btype_of_cl tbl t)
  | P.EAddrof (e, t) -> KEAddrof (kexpr_of_cl tbl e, btype_of_cl tbl t)
  | P.EUnop (op, e, t) -> KEUnop (bunop_of_cl op, kexpr_of_cl tbl e, btype_of_cl tbl t)
  | P.EBinop (op, e1, e2, t) ->
    KEBinop (bbinop_of_cl op, kexpr_of_cl tbl e1, kexpr_of_cl tbl e2, btype_of_cl tbl t)
  | P.ECast (e, t) ->
    let ke = kexpr_of_cl tbl e in
    let kt = btype_of_cl tbl t in
    let kt1 = clight_typeof ke in
    if btype_eqb (btype_strip_volatile kt1) (btype_strip_volatile kt) &&
       btype_volatile kt1 = btype_volatile kt then
      ke
    else
      (match ke, kt with
       | KEConstInt (v, _), BTint (BI8, _, false)
       | KEConstInt (v, _), BTint (BI16, _, false)
       | KEConstInt (v, _), BTint (BI32, _, false) -> KEConstInt (v, kt)
       | KEConstInt (v, _), BTlong (_, false) -> KEConstLong (v, kt)
       | _ -> KECast (ke, kt))
  | P.EField (e, fn, t) -> KEField (kexpr_of_cl tbl e, field_id tbl fn, btype_of_cl tbl t)
  | P.ESizeof (a, t) -> KESizeof (btype_of_cl tbl a, btype_of_cl tbl t)
  | P.EAlignof (a, t) -> KEAlignof (btype_of_cl tbl a, btype_of_cl tbl t)

let rec kstmt_of_cl tbl = function
  | P.SSkip -> KSSkip
  | P.SAssign (l, r) ->
    let kl = kexpr_of_cl tbl l in
    let kr = kexpr_of_cl tbl r in
    let kr' =
      match clight_typeof kl, kr with
      | (BTint (BI8, _, false) as lt), KEConstInt (v, _) -> KEConstInt (v, lt)
      | (BTint (BI16, _, false) as lt), KEConstInt (v, _) -> KEConstInt (v, lt)
      | (BTint (BI32, _, false) as lt), KEConstInt (v, _) -> KEConstInt (v, lt)
      | (BTlong (_, false) as lt), KEConstInt (v, _) -> KEConstLong (v, lt)
      | _ -> kr
    in
    KSAssign (kl, kr')
  | P.SSet (k, r) -> KSSet (z k, kexpr_of_cl tbl r)
  | P.SCall ((tmp_opt, var_opt), fn, args) ->
    let kfn = kexpr_of_cl tbl fn in
    let kargs = List.map (kexpr_of_cl tbl) args in
    (match tmp_opt, var_opt with
     | Some k, _ -> KSCall (Some (z k), kfn, kargs)
     | None, Some vnm ->
       let fresh = z 900001 in
       let vt = BTint (BI32, BSigned, false) in
       KSSeq (KSCall (Some fresh, kfn, kargs), KSAssign (KEVar (sym_id tbl vnm, vt), KETemp (fresh, vt)))
     | None, None -> KSCall (None, kfn, kargs))
  | P.SVolatileLoad (k, a, t) -> KSVolatileLoad (z k, kexpr_of_cl tbl a, btype_of_cl tbl t)
  | P.SVolatileStore (a, r, t) -> KSVolatileStore (kexpr_of_cl tbl a, kexpr_of_cl tbl r, btype_of_cl tbl t)
  | P.SSeq (a, b) -> KSSeq (kstmt_of_cl tbl a, kstmt_of_cl tbl b)
  | P.SIf (c, t, e) -> KSIf (kexpr_of_cl tbl c, kstmt_of_cl tbl t, kstmt_of_cl tbl e)
  | P.SLoop (b, inc) -> KSLoop (kstmt_of_cl tbl b, kstmt_of_cl tbl inc)
  | P.SSwitch (e, cs) ->
    KSSwitch (kexpr_of_cl tbl e, List.map (fun (k, b) -> (k, kstmt_of_cl tbl b)) cs)
  | P.SBreak -> KSBreak
  | P.SContinue -> KSContinue
  | P.SReturn None -> KSReturn None
  | P.SReturn (Some e) -> KSReturn (Some (kexpr_of_cl tbl e))
  | P.SAsm id -> KSAsm (z id)
  | P.SGoto id -> KSGoto (z id)

(* ========================================================================= *)
(* CertifiedEvaChecker CFG extraction & interprocedural DAG verification     *)
(* ========================================================================= *)

(* Disjoint positive CFG temp namespace:
   - named variables (KEVar):  2 * sym_id + 1  (odd >= 3)
   - Clight temps (KETemp):    2 * tid         (even >= 2)
   - fresh hoisted load temps: 1_000_000 + k   (>= 1_000_000) *)
let var_cfg_id (vid : BigZ.t) : BigZ.t =
  BigZ.add (BigZ.mul (z 2) vid) (z 1)

let tmp_cfg_id (tid : BigZ.t) : BigZ.t =
  BigZ.mul (z 2) tid

let rec z_gcd (a : BigZ.t) (b : BigZ.t) : BigZ.t =
  let a = BigZ.abs a and b = BigZ.abs b in
  if BigZ.equal b BigZ.zero then a else z_gcd b (BigZ.erem a b)

let av_join (v1 : abs_val) (v2 : abs_val) : abs_val =
  match v1, v2 with
  | AVBot, v | v, AVBot -> v
  | AVTop, _ | _, AVTop -> AVTop
  | AVInt (l1, h1), AVInt (l2, h2) ->
    AVInt (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVUInt (l1, h1), AVUInt (l2, h2) ->
    AVUInt (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVI64 (l1, h1), AVI64 (l2, h2) ->
    AVI64 (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVU64 (l1, h1), AVU64 (l2, h2) ->
    AVU64 (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVPtr (b1, l1, h1, s1), AVPtr (b2, l2, h2, s2) ->
    if BigZ.equal b1 b2 && BigZ.equal s1 s2 then
      AVPtr (b1, BigZ.min l1 l2, BigZ.max h1 h2, s1)
    else
      let r1 = BigZ.sub s1 h1 and r2 = BigZ.sub s2 h2 in
      let rem = BigZ.min r1 r2 in
      if BigZ.geq rem BigZ.zero then
        AVPtrBound (BigZ.min l1 l2, BigZ.max h1 h2, rem, z 1)
      else AVTop
  | AVPtr (_, l1, h1, s1), AVPtrBound (l2, h2, r2, _)
  | AVPtrBound (l2, h2, r2, _), AVPtr (_, l1, h1, s1) ->
    let r1 = BigZ.sub s1 h1 in
    let rem = BigZ.min r1 r2 in
    if BigZ.geq rem BigZ.zero then
      AVPtrBound (BigZ.min l1 l2, BigZ.max h1 h2, rem, z 1)
    else AVTop
  | AVPtrBound (l1, h1, r1, a1), AVPtrBound (l2, h2, r2, a2) ->
    let rem = BigZ.min r1 r2 in
    let al = z_gcd a1 a2 in
    if BigZ.geq rem BigZ.zero && BigZ.gt al BigZ.zero then
      AVPtrBound (BigZ.min l1 l2, BigZ.max h1 h2, rem, al)
    else AVTop
  | _, _ -> AVTop

let av_widen (eva_hint : abs_val option) (thresholds : BigZ.t list)
    (old_v : abs_val) (new_v : abs_val) : abs_val =
  let j = av_join old_v new_v in
  if av_le j old_v then old_v
  else
    match eva_hint with
    | Some hv when av_le j hv -> hv
    | _ ->
      let widen_bounds lo hi old_lo old_hi =
        let lo' =
          if BigZ.lt lo old_lo then
            let cands = List.filter (fun t -> BigZ.leq t lo) thresholds in
            match cands with
            | [] -> lo
            | _ -> List.fold_left BigZ.max (List.hd cands) cands
          else lo
        in
        let hi' =
          if BigZ.gt hi old_hi then
            let cands = List.filter (fun t -> BigZ.geq t hi) thresholds in
            match cands with
            | [] -> hi
            | _ -> List.fold_left BigZ.min (List.hd cands) cands
          else hi
        in
        (lo', hi')
      in
      (match old_v, j with
       | AVInt (ol, oh), AVInt (l, h) ->
         let (l', h') = widen_bounds l h ol oh in AVInt (l', h')
       | AVUInt (ol, oh), AVUInt (l, h) ->
         let (l', h') = widen_bounds l h ol oh in AVUInt (l', h')
       | AVI64 (ol, oh), AVI64 (l, h) ->
         let (l', h') = widen_bounds l h ol oh in AVI64 (l', h')
       | AVU64 (ol, oh), AVU64 (l, h) ->
         let (l', h') = widen_bounds l h ol oh in AVU64 (l', h')
       | _ -> j)

let ae_keys (ae : abs_env) : BigZ.t list =
  let seen = Hashtbl.create 16 in
  List.filter_map (fun (k, _) ->
    let ks = BigZ.to_string k in
    if Hashtbl.mem seen ks then None
    else (Hashtbl.replace seen ks (); Some k)
  ) ae

let ae_canonical (ae : abs_env) : abs_env =
  List.map (fun k -> (k, ae_get ae k)) (ae_keys ae)

let ae_join_map (widen_hints : ((string, abs_val) Hashtbl.t * (string, BigZ.t list) Hashtbl.t) option)
    (ae1 : abs_env) (ae2 : abs_env) : abs_env =
  let keys = ae_keys (ae1 @ ae2) in
  List.filter_map (fun k ->
    let v1 = ae_get ae1 k in
    let v2 = ae_get ae2 k in
    let v =
      match widen_hints with
      | None -> av_join v1 v2
      | Some (ht, th_tbl) ->
        let ks = BigZ.to_string k in
        let ths = match Hashtbl.find_opt th_tbl ks with Some ts -> ts | None -> [] in
        av_widen (Hashtbl.find_opt ht ks) ths v1 v2
    in
    match v with AVTop -> None | _ -> Some (k, v)
  ) keys

let av_of_eva_bound_json (base_ids : (string, BigZ.t) Hashtbl.t)
    (next_base : int ref) (slot_bases : (string, unit) Hashtbl.t)
    (bj : J.t) : (string * abs_val) option =
  let vname = JU.(bj |> member "var" |> to_string) in
  let kind = try JU.(bj |> member "kind" |> to_string) with _ -> "int" in
  let get_base_id bn =
    match Hashtbl.find_opt base_ids bn with
    | Some id -> id
    | None ->
      let id = z !next_base in
      incr next_base;
      Hashtbl.replace base_ids bn id;
      id
  in
  match kind with
  | "int" ->
    let mn = zs JU.(bj |> member "min" |> to_string) in
    let mx = zs JU.(bj |> member "max" |> to_string) in
    let sg = try JU.(bj |> member "signed" |> to_bool) with _ -> true in
    let bits = try JU.(bj |> member "bits" |> to_int) with _ -> 32 in
    let av =
      if bits = 64 then (if sg then AVI64 (mn, mx) else AVU64 (mn, mx))
      else (if sg then AVInt (mn, mx) else AVUInt (mn, mx))
    in
    Some (vname, av)
  | "ptr" ->
    let bname = JU.(bj |> member "base" |> to_string) in
    let mn = zs JU.(bj |> member "min_off" |> to_string) in
    let mx = zs JU.(bj |> member "max_off" |> to_string) in
    let bsz = zs JU.(bj |> member "buf_size" |> to_string) in
    let al = try zs JU.(bj |> member "align" |> to_string) with _ -> z 1 in
    if Hashtbl.mem slot_bases bname then
      Some (vname, AVPtr (get_base_id bname, mn, mx, bsz))
    else
      let rem = BigZ.sub bsz mx in
      if BigZ.geq rem BigZ.zero && BigZ.gt al BigZ.zero then
        Some (vname, AVPtrBound (mn, mx, rem, al))
      else
        Some (vname, AVPtr (get_base_id bname, mn, mx, bsz))
  | "ptr_bound" ->
    let mn = zs JU.(bj |> member "min_off" |> to_string) in
    let mx = zs JU.(bj |> member "max_off" |> to_string) in
    let rem = zs JU.(bj |> member "min_rem" |> to_string) in
    let al = zs JU.(bj |> member "align" |> to_string) in
    Some (vname, AVPtrBound (mn, mx, rem, al))
  | _ -> None

let find_comp_field (comps : comp_desc list) (cid : BigZ.t) (fid : BigZ.t)
    : (BigZ.t * btype) option =
  match List.find_opt (fun c -> BigZ.equal (cd_id c) cid) comps with
  | None -> None
  | Some c ->
    match List.find_opt (fun f -> BigZ.equal (fd_id f) fid) (cd_fields c) with
    | None -> None
    | Some f -> Some (fd_offset f, fd_type f)

let is_scalar_int_btype = function
  | BTint (_, _, false) | BTlong (_, false) -> true
  | _ -> false

let is_cmp_op = function
  | BEq | BNe | BLt | BGt | BLe | BGe -> true
  | _ -> false

let rec collect_callees_expr (acc : (string, unit) Hashtbl.t) = function
  | KEVar _ | KETemp _ | KEConstInt _ | KEConstLong _ | KEConstFloat32 _ | KEConstFloat64 _
  | KESizeof _ | KEAlignof _ -> ()
  | KEDeref (e, _) | KEAddrof (e, _) | KEUnop (_, e, _) | KECast (e, _) | KEField (e, _, _) ->
    collect_callees_expr acc e
  | KEBinop (_, a, b, _) -> collect_callees_expr acc a; collect_callees_expr acc b

let rec collect_callees_stmt (id_to_name : (string, string) Hashtbl.t)
    (acc : (string, unit) Hashtbl.t) = function
  | KSSkip | KSBreak | KSContinue | KSAsm _ | KSGoto _ | KSReturn None -> ()
  | KSReturn (Some e) | KSSet (_, e) -> collect_callees_expr acc e
  | KSAssign (l, r) -> collect_callees_expr acc l; collect_callees_expr acc r
  | KSVolatileLoad (_, a, _) -> collect_callees_expr acc a
  | KSVolatileStore (a, r, _) -> collect_callees_expr acc a; collect_callees_expr acc r
  | KSSeq (a, b) | KSLoop (a, b) ->
    collect_callees_stmt id_to_name acc a; collect_callees_stmt id_to_name acc b
  | KSIf (_, t, e) ->
    collect_callees_stmt id_to_name acc t; collect_callees_stmt id_to_name acc e
  | KSSwitch (_, cs) ->
    List.iter (fun (_, b) -> collect_callees_stmt id_to_name acc b) cs
  | KSCall (_, KEVar (fid, _), _) ->
    (match Hashtbl.find_opt id_to_name (BigZ.to_string fid) with
     | Some nm -> Hashtbl.replace acc nm ()
     | None -> ())
  | KSCall _ -> ()

let topo_sort_fns (id_to_name : (string, string) Hashtbl.t)
    (fn_list : (string * clight_function) list) : (string * clight_function) list =
  let fn_tbl = Hashtbl.create 16 in
  List.iter (fun (nm, kf) -> Hashtbl.replace fn_tbl nm kf) fn_list;
  let state = Hashtbl.create 16 in (* 1 = visiting, 2 = done *)
  let order = ref [] in
  let rec visit nm =
    match Hashtbl.find_opt state nm with
    | Some _ -> ()
    | None ->
      Hashtbl.replace state nm 1;
      (match Hashtbl.find_opt fn_tbl nm with
       | Some kf ->
         let deps = Hashtbl.create 8 in
         collect_callees_stmt id_to_name deps (kf_body kf);
         Hashtbl.iter (fun dep () ->
           if Hashtbl.mem fn_tbl dep then visit dep
         ) deps;
         order := (nm, kf) :: !order
       | None -> ());
      Hashtbl.replace state nm 2
  in
  List.iter (fun (nm, _) -> visit nm) fn_list;
  List.rev !order

type cfg_build_ctx = {
  tbl : id_tables;
  cil_md : cil_machdep;
  cil_comps : comp_desc list;
  global_arrays : (string, BigZ.t * BigZ.t) Hashtbl.t;
  addr_taken_vars : (string, btype) Hashtbl.t;
  verified_callees : (string, callee_summary) Hashtbl.t;
  id_to_name : (string, string) Hashtbl.t;
  mutable next_pc : int;
  mutable next_fresh_tmp : int;
  mutable nodes : cfg_node list;
  mutable unsupported : string option;
}

let alloc_pc (ctx : cfg_build_ctx) : BigZ.t =
  let p = ctx.next_pc in
  ctx.next_pc <- p + 1;
  z p

let alloc_fresh_tmp (ctx : cfg_build_ctx) : BigZ.t =
  let t = ctx.next_fresh_tmp in
  ctx.next_fresh_tmp <- t + 1;
  z t

let emit_node (ctx : cfg_build_ctx) (pc : BigZ.t) (ins : cfg_instr) : unit =
  ctx.nodes <- Mk_cfg_node (pc, ins) :: ctx.nodes

let fail_cfg (ctx : cfg_build_ctx) (msg : string) : unit =
  if ctx.unsupported = None then ctx.unsupported <- Some msg

let ptr_to_u8p (e : clight_expr) : clight_expr =
  let u8p = BTpointer (BTint (BI8, BUnsigned, false), false) in
  match e with
  | KETemp (id, BTpointer (_, false)) -> KETemp (id, u8p)
  | _ -> e

let retype_ptr (e : clight_expr) (target_elem : btype) : clight_expr =
  let pt = BTpointer (target_elem, false) in
  match e with
  | KETemp (id, BTpointer (_, false)) -> KETemp (id, pt)
  | _ -> e

let add_byte_offset (base_ptr : clight_expr) (off : BigZ.t) (elem_ty : btype) : clight_expr =
  if BigZ.equal off BigZ.zero then base_ptr
  else
    let i32s = BTint (BI32, BSigned, false) in
    let esz = btype_elem_size elem_ty in
    if BigZ.gt esz BigZ.one && BigZ.equal (BigZ.erem off esz) BigZ.zero then
      let idx = BigZ.div off esz in
      KEBinop (BAdd, retype_ptr base_ptr elem_ty, KEConstInt (idx, i32s), BTpointer (elem_ty, false))
    else
      let u8p = BTpointer (BTint (BI8, BUnsigned, false), false) in
      KEBinop (BAdd, ptr_to_u8p base_ptr, KEConstInt (off, i32s), u8p)

(* Lower a Clight expression into a pure CFG expression + list of hoisted
   (dst_tmp, ptr_expr, elem_ty) CILoad operations to execute beforehand. *)
let rec lower_expr (ctx : cfg_build_ctx) (loads : (BigZ.t * clight_expr * btype) list ref)
    (e : clight_expr) : clight_expr =
  match e with
  | KEConstInt _ | KEConstLong _ -> e
  | KEConstFloat32 _ | KEConstFloat64 _ ->
    fail_cfg ctx "floating-point constant outside integer/pointer CertifiedEvaChecker fragment";
    e
  | KETemp (tid, ty) ->
    KETemp (tmp_cfg_id tid, ty)
  | KEVar (vid, ty) ->
    let ks = BigZ.to_string vid in
    (match ty with
     | BTarray (et, _, false) ->
       if Hashtbl.mem ctx.addr_taken_vars ks || Hashtbl.mem ctx.global_arrays ks then
         KETemp (var_cfg_id vid, BTpointer (et, false))
       else begin
         fail_cfg ctx "unknown array variable";
         e
       end
     | BTstruct _ | BTunion _ ->
       if Hashtbl.mem ctx.addr_taken_vars ks then
         KETemp (var_cfg_id vid, BTpointer (BTint (BI8, BUnsigned, false), false))
       else begin
         fail_cfg ctx "non-local aggregate value";
         e
       end
     | _ when Hashtbl.mem ctx.addr_taken_vars ks && is_supported_mem_btype ty ->
       let ptr = KETemp (var_cfg_id vid, BTpointer (ty, false)) in
       let t = alloc_fresh_tmp ctx in
       loads := (t, ptr, ty) :: !loads;
       KETemp (t, ty)
     | _ ->
       KETemp (var_cfg_id vid, ty))
  | KEAddrof (inner, ptr_ty) ->
    (match lower_lval_addr ctx loads inner with
     | Some (addr_e, _) ->
       (match ptr_ty with
        | BTpointer (et, false) -> retype_ptr addr_e et
        | _ -> addr_e)
     | None ->
       fail_cfg ctx "unsupported address-of expression";
       e)
  | KEDeref (pe, elem_ty) ->
    if not (is_supported_mem_btype elem_ty) then begin
      fail_cfg ctx "unsupported memory load element type";
      e
    end else begin
      let kptr = lower_expr ctx loads pe in
      let t = alloc_fresh_tmp ctx in
      loads := (t, kptr, elem_ty) :: !loads;
      KETemp (t, elem_ty)
    end
  | KEField _ as fe ->
    (match lower_lval_addr ctx loads fe with
     | Some (addr_e, BTarray (et, _, false)) ->
       retype_ptr addr_e et
     | Some (addr_e, fty) when is_supported_mem_btype fty ->
       let t = alloc_fresh_tmp ctx in
       loads := (t, addr_e, fty) :: !loads;
       KETemp (t, fty)
     | _ ->
       fail_cfg ctx "unsupported struct field load";
       e)
  | KEUnop (op, a, ty) ->
    (match op with
     | BAbsfloat ->
       fail_cfg ctx "floating-point unary op";
       e
     | _ -> KEUnop (op, lower_expr ctx loads a, ty))
  | KEBinop (op, a, b, ty) ->
    let ka = lower_expr ctx loads a in
    let kb = lower_expr ctx loads b in
    (match ty with
     | BTfloat _ ->
       fail_cfg ctx "floating-point binary op";
       KEBinop (op, ka, kb, ty)
     | _ -> KEBinop (op, ka, kb, ty))
  | KECast (a, ty) ->
    let ka = lower_expr ctx loads a in
    let src_ty = clight_typeof ka in
    if btype_eqb src_ty ty then ka
    else
      (match src_ty, ty with
       | BTpointer (_, false), BTpointer (et, false) -> retype_ptr ka et
       | BTfloat _, _ | _, BTfloat _ ->
         fail_cfg ctx "floating-point cast";
         KECast (ka, ty)
       | _ ->
         (match ka, ty with
          | KEConstInt (v, _), BTint (_, _, false) -> KEConstInt (v, ty)
          | KEConstInt (v, _), BTlong (_, false) -> KEConstLong (v, ty)
          | _ -> KECast (ka, ty)))
  | KESizeof (at, ty) ->
    let sz = api_cil_sizeof ctx.cil_md ctx.cil_comps at in
    (match ty with
     | BTlong (_, false) -> KEConstLong (sz, ty)
     | _ -> KEConstInt (sz, ty))
  | KEAlignof (at, ty) ->
    let al = api_cil_alignof ctx.cil_md ctx.cil_comps at in
    (match ty with
     | BTlong (_, false) -> KEConstLong (al, ty)
     | _ -> KEConstInt (al, ty))

and lower_lval_addr (ctx : cfg_build_ctx)
    (loads : (BigZ.t * clight_expr * btype) list ref)
    (lv : clight_expr) : (clight_expr * btype) option =
  match lv with
  | KEDeref (pe, ty) ->
    let kptr = lower_expr ctx loads pe in
    Some (kptr, ty)
  | KEVar (vid, ty) ->
    let ks = BigZ.to_string vid in
    if Hashtbl.mem ctx.addr_taken_vars ks || Hashtbl.mem ctx.global_arrays ks then
      let elem_ty =
        match ty with
        | BTarray (et, _, false) -> et
        | _ -> ty
      in
      let pt =
        match ty with
        | BTstruct _ | BTunion _ -> BTpointer (BTint (BI8, BUnsigned, false), false)
        | _ -> BTpointer (elem_ty, false)
      in
      Some (KETemp (var_cfg_id vid, pt), ty)
    else None
  | KEField (base_lv, fid, fty) ->
    (match lower_lval_addr ctx loads base_lv with
     | Some (base_ptr, BTstruct (cid, false)) ->
       (match find_comp_field ctx.cil_comps cid fid with
        | Some (foff, fty_decl) ->
          let target_elem =
            match fty_decl with
            | BTarray (et, _, false) -> et
            | _ -> fty
          in
          let p' = add_byte_offset base_ptr foff target_elem in
          let p'' =
            if BigZ.equal foff BigZ.zero then retype_ptr p' target_elem
            else p'
          in
          Some (p'', fty_decl)
        | None -> None)
     | _ -> None)
  | _ -> None

let emit_loads (ctx : cfg_build_ctx) (start_pc : BigZ.t)
    (loads : (BigZ.t * clight_expr * btype) list) : BigZ.t =
  List.fold_left (fun cur_pc (dst, ptr_e, elem_ty) ->
    let nxt = alloc_pc ctx in
    emit_node ctx cur_pc (CILoad (dst, ptr_e, elem_ty, nxt));
    nxt
  ) start_pc (List.rev loads)

let cast_if_needed (e : clight_expr) (dst_ty : btype) : clight_expr =
  let st = clight_typeof e in
  if btype_eqb st dst_ty then e
  else if is_scalar_int_btype st && is_scalar_int_btype dst_ty then
    match e, dst_ty with
    | KEConstInt (v, _), BTint (_, _, false) -> KEConstInt (v, dst_ty)
    | KEConstInt (v, _), BTlong (_, false) -> KEConstLong (v, dst_ty)
    | _ -> KECast (e, dst_ty)
  else e

let rec lower_stmt (ctx : cfg_build_ctx) (entry_pc : BigZ.t) (next_pc : BigZ.t)
    (break_pc : BigZ.t option) (cont_pc : BigZ.t option) (s : clight_stmt) : unit =
  if ctx.unsupported <> None then ()
  else
    match s with
    | KSSkip ->
      emit_node ctx entry_pc (CISkip next_pc)
    | KSSeq (a, b) ->
      let mid = alloc_pc ctx in
      lower_stmt ctx entry_pc mid break_pc cont_pc a;
      lower_stmt ctx mid next_pc break_pc cont_pc b
    | KSSet (tid, rhs) ->
      let loads = ref [] in
      let kr = lower_expr ctx loads rhs in
      let after_loads = emit_loads ctx entry_pc !loads in
      emit_node ctx after_loads (CISet (tmp_cfg_id tid, kr, next_pc))
    | KSAssign (KEVar (vid, ty), rhs)
      when not (Hashtbl.mem ctx.addr_taken_vars (BigZ.to_string vid)) ->
      let loads = ref [] in
      let kr = cast_if_needed (lower_expr ctx loads rhs) ty in
      let after_loads = emit_loads ctx entry_pc !loads in
      emit_node ctx after_loads (CISet (var_cfg_id vid, kr, next_pc))
    | KSAssign (lhs, rhs) ->
      let loads = ref [] in
      (match lower_lval_addr ctx loads lhs with
       | Some (addr_e, elem_ty) when is_supported_mem_btype elem_ty ->
         let kr = cast_if_needed (lower_expr ctx loads rhs) elem_ty in
         let after_loads = emit_loads ctx entry_pc !loads in
         emit_node ctx after_loads (CIStore (addr_e, kr, elem_ty, next_pc))
       | _ -> fail_cfg ctx "unsupported memory store target")
    | KSIf (cond, t_br, e_br) ->
      let loads = ref [] in
      let kc = lower_expr ctx loads cond in
      let br_pc = emit_loads ctx entry_pc !loads in
      let t_pc = alloc_pc ctx in
      let f_pc = alloc_pc ctx in
      emit_branch ctx br_pc kc t_pc f_pc;
      lower_stmt ctx t_pc next_pc break_pc cont_pc t_br;
      lower_stmt ctx f_pc next_pc break_pc cont_pc e_br
    | KSLoop (body, inc) ->
      let hdr_pc = alloc_pc ctx in
      emit_node ctx entry_pc (CISkip hdr_pc);
      (match inc with
       | KSSkip ->
         lower_stmt ctx hdr_pc hdr_pc (Some next_pc) (Some hdr_pc) body
       | _ ->
         let inc_pc = alloc_pc ctx in
         lower_stmt ctx hdr_pc inc_pc (Some next_pc) (Some inc_pc) body;
         lower_stmt ctx inc_pc hdr_pc (Some next_pc) (Some hdr_pc) inc)
    | KSBreak ->
      (match break_pc with
       | Some bp -> emit_node ctx entry_pc (CISkip bp)
       | None -> fail_cfg ctx "break outside loop")
    | KSContinue ->
      (match cont_pc with
       | Some cp -> emit_node ctx entry_pc (CISkip cp)
       | None -> fail_cfg ctx "continue outside loop")
    | KSReturn None ->
      emit_node ctx entry_pc CIReturnVoid
    | KSReturn (Some e) ->
      let loads = ref [] in
      let ke = lower_expr ctx loads e in
      let after_loads = emit_loads ctx entry_pc !loads in
      emit_node ctx after_loads (CIReturn ke)
    | KSCall (ret_opt, KEVar (fid, _), args) ->
      let callee_name =
        match Hashtbl.find_opt ctx.id_to_name (BigZ.to_string fid) with
        | Some nm -> nm
        | None -> ""
      in
      let loads = ref [] in
      let kargs = List.map (lower_expr ctx loads) args in
      let after_loads = emit_loads ctx entry_pc !loads in
      if callee_name = "putchar" && ret_opt = None then
        emit_node ctx after_loads (CIExternPure (kargs, next_pc))
      else if Hashtbl.mem ctx.verified_callees callee_name then begin
        let dst_opt = Option.map tmp_cfg_id ret_opt in
        emit_node ctx after_loads (CICall (dst_opt, fid, kargs, next_pc))
      end else
        fail_cfg ctx ("unverified callee: " ^ callee_name)
    | KSCall _ ->
      fail_cfg ctx "indirect function call"
    | KSSwitch _ ->
      fail_cfg ctx "switch statement"
    | KSVolatileLoad _ | KSVolatileStore _ ->
      fail_cfg ctx "volatile access"
    | KSAsm _ | KSGoto _ ->
      fail_cfg ctx "asm or goto statement"

and emit_branch (ctx : cfg_build_ctx) (br_pc : BigZ.t) (kc : clight_expr)
    (t_pc : BigZ.t) (f_pc : BigZ.t) : unit =
  let is_cmp_ty = function
    | BTint (BI32, _, false) | BTlong (_, false) -> true
    | _ -> false
  in
  match kc with
  | KEUnop (BNotbool, inner, _) ->
    emit_branch ctx br_pc inner f_pc t_pc
  | KEBinop (op, e1, e2, _)
    when is_cmp_op op && btype_eqb (clight_typeof e1) (clight_typeof e2)
         && is_cmp_ty (clight_typeof e1) ->
    emit_node ctx br_pc (CIBranchCmp (op, e1, e2, t_pc, f_pc))
  | _ ->
    emit_node ctx br_pc (CIBranchBool (kc, t_pc, f_pc))

(* Untrusted worklist fixpoint solver to generate inv_map for Rocq checker *)
let compute_inv_map (entry_pc : BigZ.t) (entry_env : abs_env)
    (nodes : cfg_node list) (slots : mem_slot_inv list)
    (callees : callee_summary list) (eva_hints : (string, abs_val) Hashtbl.t)
    : inv_map =
  let node_tbl = Hashtbl.create 32 in
  let pred_cnt = Hashtbl.create 32 in
  let add_edge dst =
    let k = BigZ.to_string dst in
    let c = match Hashtbl.find_opt pred_cnt k with Some n -> n | None -> 0 in
    Hashtbl.replace pred_cnt k (c + 1)
  in
  List.iter (fun nd ->
    Hashtbl.replace node_tbl (BigZ.to_string (cn_pc nd)) nd;
    match cn_instr nd with
    | CISkip n | CISet (_, _, n) | CIBoundsCheck (_, _, n) | CILoad (_, _, _, n)
    | CIStore (_, _, _, n) | CIAlloc (_, _, _, _, n) | CIExternPure (_, n)
    | CICall (_, _, _, n) -> add_edge n
    | CIBranchLt (_, _, t, f) | CIBranchCmp (_, _, _, t, f) | CIBranchBool (_, t, f) ->
      add_edge t; add_edge f
    | CIReturn _ | CIReturnVoid -> ()
  ) nodes;
  let inv_tbl : (string, BigZ.t * abs_env) Hashtbl.t = Hashtbl.create 32 in
  let visit_cnt : (string, int) Hashtbl.t = Hashtbl.create 32 in
  let th_tbl : (string, BigZ.t list) Hashtbl.t = Hashtbl.create 16 in
  let add_th (vid : BigZ.t) (v : BigZ.t) =
    let k = BigZ.to_string vid in
    let cur = match Hashtbl.find_opt th_tbl k with Some ts -> ts | None -> [] in
    if not (List.exists (BigZ.equal v) cur) then
      Hashtbl.replace th_tbl k (v :: cur)
  in
  let add_th_from_av (vid : BigZ.t) = function
    | AVInt (l, h) | AVUInt (l, h) | AVI64 (l, h) | AVU64 (l, h) ->
      add_th vid l; add_th vid h;
      add_th vid (BigZ.sub l BigZ.one); add_th vid (BigZ.add h BigZ.one)
    | _ -> ()
  in
  let q = Queue.create () in
  let in_q = Hashtbl.create 32 in
  let push_env dst ae =
    let k = BigZ.to_string dst in
    let ae = ae_canonical ae in
    match Hashtbl.find_opt inv_tbl k with
    | None ->
      Hashtbl.replace inv_tbl k (dst, ae);
      if not (Hashtbl.mem in_q k) then (Hashtbl.replace in_q k (); Queue.add dst q)
    | Some (_, old_ae) ->
      if not (ae_le ae old_ae) then begin
        let vc = match Hashtbl.find_opt visit_cnt k with Some n -> n | None -> 0 in
        Hashtbl.replace visit_cnt k (vc + 1);
        let is_join = (match Hashtbl.find_opt pred_cnt k with Some n -> n >= 2 | None -> false) in
        let hints = if is_join && vc >= 2 then Some (eva_hints, th_tbl) else None in
        let merged = ae_join_map hints old_ae ae in
        let merged =
          if vc >= 12 then
            (* Final fallback: drop non-converging entries to AVTop so solver terminates *)
            List.filter (fun (vk, vv) -> av_le vv (ae_get old_ae vk)) merged
          else merged
        in
        if not (ae_le merged old_ae) then begin
          Hashtbl.replace inv_tbl k (dst, merged);
          if not (Hashtbl.mem in_q k) then (Hashtbl.replace in_q k (); Queue.add dst q)
        end
      end
  in
  push_env entry_pc entry_env;
  let steps = ref 0 in
  while not (Queue.is_empty q) && !steps < 5000 do
    incr steps;
    let pc = Queue.take q in
    let k = BigZ.to_string pc in
    Hashtbl.remove in_q k;
    match Hashtbl.find_opt inv_tbl k, Hashtbl.find_opt node_tbl k with
    | Some (_, ae), Some nd ->
      (match cn_instr nd with
       | CISkip next -> push_env next ae
       | CISet (dst, rhs, next) ->
         let av = api_abs_eval_expr ae rhs in
         push_env next (ae_set ae dst av)
       | CIBranchLt (vid, bound, t_next, f_next) ->
         let v = ae_get ae vid in
         let vt = refine_lt_true v bound in
         let vf = refine_lt_false v bound in
         push_env t_next (ae_set ae vid vt);
         push_env f_next (ae_set ae vid vf)
       | CIBranchCmp (op, lhs, rhs, t_next, f_next) ->
         (match lhs with KETemp (vid, _) -> add_th_from_av vid (api_abs_eval_expr ae rhs) | _ -> ());
         (match rhs with KETemp (vid, _) -> add_th_from_av vid (api_abs_eval_expr ae lhs) | _ -> ());
         let ae_t = refine_env_cmp ae op lhs rhs in
         let ae_f = refine_env_cmp ae (negate_cmp_op op) lhs rhs in
         push_env t_next ae_t;
         push_env f_next ae_f
       | CIBranchBool (cond, t_next, f_next) ->
         let ae_t =
           match cond with
           | KETemp (tid, BTint (_, BSigned, false)) ->
             ae_set ae tid (refine_av_cmp BNe (ae_get ae tid) (AVInt (z 0, z 0)))
           | KETemp (tid, BTint (_, BUnsigned, false)) ->
             ae_set ae tid (refine_av_cmp BNe (ae_get ae tid) (AVUInt (z 0, z 0)))
           | _ -> ae
         in
         let ae_f =
           match cond with
           | KETemp (tid, BTint (_, BSigned, false)) ->
             ae_set ae tid (refine_av_cmp BEq (ae_get ae tid) (AVInt (z 0, z 0)))
           | KETemp (tid, BTint (_, BUnsigned, false)) ->
             ae_set ae tid (refine_av_cmp BEq (ae_get ae tid) (AVUInt (z 0, z 0)))
           | _ -> ae
         in
         push_env t_next ae_t;
         push_env f_next ae_f
       | CIBoundsCheck (_, _, next) -> push_env next ae
       | CILoad (dst, ptr, elem_ty, next) ->
         let res_av = abs_load_result_av slots (api_abs_eval_expr ae ptr) elem_ty in
         push_env next (ae_set ae dst res_av)
       | CIStore (_, _, _, next) -> push_env next ae
       | CIAlloc (vid, bid, bsz, al, next) ->
         let av =
           if BigZ.gt bid BigZ.zero then AVPtr (bid, z 0, z 0, bsz)
           else AVPtrBound (z 0, z 0, bsz, al)
         in
         push_env next (ae_set ae vid av)
       | CIExternPure (_, next) -> push_env next ae
       | CICall (ret_opt, cid, _, next) ->
         (match lookup_callee_summary callees cid with
          | Some cs ->
            (match ret_opt, cs_ret_av cs with
             | Some d, Some rav -> push_env next (ae_set ae d rav)
             | _ -> push_env next ae)
          | None -> push_env next ae)
       | CIReturn _ | CIReturnVoid -> ())
    | _ -> ()
  done;
  (* Ensure unreachable nodes still have a valid AVBot entry so check_cfg_node_ext
     never fails with missing-PC error 500 on dead branches (e.g. constant-folded tests). *)
  let all_keys = ae_keys entry_env in
  let bot_env = List.map (fun k -> (k, AVBot)) all_keys in
  List.iter (fun nd ->
    let pc = cn_pc nd in
    let k = BigZ.to_string pc in
    if not (Hashtbl.mem inv_tbl k) then
      Hashtbl.replace inv_tbl k (pc, bot_env)
  ) nodes;
  Hashtbl.fold (fun _ (pc, ae) acc -> (pc, ae) :: acc) inv_tbl []

let rec collect_addr_taken_expr (acc : (string, unit) Hashtbl.t) = function
  | KEAddrof (KEVar (vid, _), _) ->
    Hashtbl.replace acc (BigZ.to_string vid) ()
  | KEAddrof (KEField (base, _, _), _) ->
    collect_addr_taken_lval acc base
  | KEAddrof (e, _) | KEDeref (e, _) | KEUnop (_, e, _) | KECast (e, _) | KEField (e, _, _) ->
    collect_addr_taken_expr acc e
  | KEBinop (_, a, b, _) ->
    collect_addr_taken_expr acc a; collect_addr_taken_expr acc b
  | KEVar _ | KETemp _ | KEConstInt _ | KEConstLong _ | KEConstFloat32 _ | KEConstFloat64 _
  | KESizeof _ | KEAlignof _ -> ()

and collect_addr_taken_lval (acc : (string, unit) Hashtbl.t) = function
  | KEVar (vid, _) -> Hashtbl.replace acc (BigZ.to_string vid) ()
  | KEField (base, _, _) -> collect_addr_taken_lval acc base
  | e -> collect_addr_taken_expr acc e

let rec collect_addr_taken_stmt (acc : (string, unit) Hashtbl.t) = function
  | KSSkip | KSBreak | KSContinue | KSAsm _ | KSGoto _ | KSReturn None -> ()
  | KSReturn (Some e) | KSSet (_, e) -> collect_addr_taken_expr acc e
  | KSAssign (l, r) -> collect_addr_taken_expr acc l; collect_addr_taken_expr acc r
  | KSVolatileLoad (_, a, _) -> collect_addr_taken_expr acc a
  | KSVolatileStore (a, r, _) -> collect_addr_taken_expr acc a; collect_addr_taken_expr acc r
  | KSSeq (a, b) | KSLoop (a, b) ->
    collect_addr_taken_stmt acc a; collect_addr_taken_stmt acc b
  | KSIf (c, t, e) ->
    collect_addr_taken_expr acc c;
    collect_addr_taken_stmt acc t; collect_addr_taken_stmt acc e
  | KSSwitch (e, cs) ->
    collect_addr_taken_expr acc e;
    List.iter (fun (_, b) -> collect_addr_taken_stmt acc b) cs
  | KSCall (_, f, args) ->
    collect_addr_taken_expr acc f;
    List.iter (collect_addr_taken_expr acc) args

let run_certified_eva_module tbl (cil_md : cil_machdep) (cil_comps : comp_desc list)
    (cil_globals : global_var_desc list) (eva_invs : J.t list)
    (cl_fn_map : (string, clight_function) Hashtbl.t) : J.t list =
  let inv_by_fn = Hashtbl.create 16 in
  List.iter (fun inv_j ->
    let fn_name = JU.(inv_j |> member "function" |> to_string) in
    Hashtbl.replace inv_by_fn fn_name inv_j
  ) eva_invs;
  let id_to_name = Hashtbl.create 64 in
  Hashtbl.iter (fun nm id -> Hashtbl.replace id_to_name (BigZ.to_string id) nm) tbl.syms;
  let global_arrays = Hashtbl.create 16 in
  List.iter (fun g ->
    match gv_type g with
    | BTarray (_, _, false) as ty ->
      let bsz = api_cil_sizeof cil_md cil_comps ty in
      let al = api_cil_alignof cil_md cil_comps ty in
      if BigZ.gt bsz BigZ.zero && BigZ.gt al BigZ.zero then
        Hashtbl.replace global_arrays (BigZ.to_string (gv_id g)) (bsz, al)
    | _ -> ()
  ) cil_globals;
  let fn_pairs =
    List.filter_map (fun inv_j ->
      let fn_name = JU.(inv_j |> member "function" |> to_string) in
      match Hashtbl.find_opt cl_fn_map fn_name with
      | Some kf -> Some (fn_name, kf)
      | None -> None
    ) eva_invs
  in
  let sorted_fns = topo_sort_fns id_to_name fn_pairs in
  let verified_callees : (string, callee_summary) Hashtbl.t = Hashtbl.create 16 in
  let verified_summaries_rev : callee_summary list ref = ref [] in
  let verified_mod_entries_rev : cfg_module_entry list ref = ref [] in
  let results_by_fn : (string, J.t) Hashtbl.t = Hashtbl.create 16 in
  List.iter (fun (fn_name, kfn) ->
    let inv_j = Hashtbl.find inv_by_fn fn_name in
    let base_ids = Hashtbl.create 16 in
    let next_base = ref 1 in
    let slot_bases = Hashtbl.create 8 in
    let raw_slots =
      try JU.(inv_j |> member "entry_slots" |> to_list) with _ -> []
    in
    List.iter (fun sj ->
      let bn = JU.(sj |> member "base" |> to_string) in
      Hashtbl.replace slot_bases bn ()
    ) raw_slots;
    let get_base_id bn =
      match Hashtbl.find_opt base_ids bn with
      | Some id -> id
      | None ->
        let id = z !next_base in
        incr next_base;
        Hashtbl.replace base_ids bn id;
        id
    in
    let slots : mem_slot_inv list =
      List.filter_map (fun sj ->
        let bn = JU.(sj |> member "base" |> to_string) in
        let off = z JU.(sj |> member "offset" |> to_int) in
        let ty = btype_of_json tbl JU.(sj |> member "type") in
        let sg = JU.(sj |> member "signed" |> to_bool) in
        let bits = JU.(sj |> member "bits" |> to_int) in
        let mn = zs JU.(sj |> member "min" |> to_string) in
        let mx = zs JU.(sj |> member "max" |> to_string) in
        let av =
          if bits = 64 then (if sg then AVI64 (mn, mx) else AVU64 (mn, mx))
          else (if sg then AVInt (mn, mx) else AVUInt (mn, mx))
        in
        if is_supported_mem_btype ty then
          Some (Mk_mem_slot (get_base_id bn, off, ty, av))
        else None
      ) raw_slots
    in
    let entry_bounds_raw =
      List.filter_map (av_of_eva_bound_json base_ids next_base slot_bases)
        (try JU.(inv_j |> member "entry_bounds" |> to_list) with _ -> [])
    in
    let eva_hints : (string, abs_val) Hashtbl.t = Hashtbl.create 32 in
    let add_hint vname av =
      let cid = var_cfg_id (sym_id tbl vname) in
      let k = BigZ.to_string cid in
      match Hashtbl.find_opt eva_hints k with
      | None -> Hashtbl.replace eva_hints k av
      | Some old_av -> Hashtbl.replace eva_hints k (av_join old_av av)
    in
    List.iter (fun (vn, av) -> add_hint vn av) entry_bounds_raw;
    List.iter (fun sb ->
      List.iter (fun bj ->
        match av_of_eva_bound_json base_ids next_base slot_bases bj with
        | Some (vn, av) -> add_hint vn av
        | None -> ()
      ) (try JU.(sb |> member "bounds" |> to_list) with _ -> [])
    ) (try JU.(inv_j |> member "stmt_bounds" |> to_list) with _ -> []);
    let eva_vars_exported = Hashtbl.length eva_hints in
    let entry_env_params : abs_env =
      let param_tys = Hashtbl.create 8 in
      List.iter (fun (pid, pty) -> Hashtbl.replace param_tys (BigZ.to_string pid) pty) (kf_params kfn);
      List.map (fun (vn, av) ->
        let pid = sym_id tbl vn in
        let av' =
          match av, Hashtbl.find_opt param_tys (BigZ.to_string pid) with
          | AVPtrBound (mn, mx, rem, al), Some (BTpointer (et, false)) ->
            let eal = api_cil_alignof cil_md cil_comps et in
            let al' = if BigZ.gt eal BigZ.zero then z_gcd al eal else al in
            AVPtrBound (mn, mx, rem, al')
          | _ -> av
        in
        (var_cfg_id pid, av')
      ) entry_bounds_raw
    in
    let entry_env_globals : abs_env =
      Hashtbl.fold (fun ks (bsz, al) acc ->
        let gid = zs ks in
        (var_cfg_id gid, AVPtrBound (z 0, z 0, bsz, al)) :: acc
      ) global_arrays []
    in
    let entry_env = entry_env_params @ entry_env_globals in
    let taken_set = Hashtbl.create 16 in
    collect_addr_taken_stmt taken_set (kf_body kfn);
    let addr_taken_vars = Hashtbl.create 16 in
    let alloc_vars = ref [] in
    List.iter (fun (vid, ty) ->
      let ks = BigZ.to_string vid in
      let needs_mem =
        match ty with
        | BTarray _ | BTstruct _ | BTunion _ -> true
        | _ -> Hashtbl.mem taken_set ks
      in
      if needs_mem then begin
        Hashtbl.replace addr_taken_vars ks ty;
        alloc_vars := (vid, ty) :: !alloc_vars
      end
    ) (kf_vars kfn);
    let alloc_vars = List.rev !alloc_vars in
    let ctx = {
      tbl;
      cil_md;
      cil_comps;
      global_arrays;
      addr_taken_vars;
      verified_callees;
      id_to_name;
      next_pc = 0;
      next_fresh_tmp = 1000000;
      nodes = [];
      unsupported = None;
    } in
    let entry_pc = alloc_pc ctx in
    (* Emit CIAlloc for every aggregate or address-taken stack local in kf_vars *)
    let body_start_pc =
      List.fold_left (fun cur_pc (vid, ty) ->
        let bsz = api_cil_sizeof cil_md cil_comps ty in
        let al = api_cil_alignof cil_md cil_comps ty in
        if BigZ.gt bsz BigZ.zero && BigZ.gt al BigZ.zero then begin
          let nxt = alloc_pc ctx in
          let bid =
            match ty with
            | BTstruct _ | BTunion _ ->
              let b = z !next_base in incr next_base; b
            | _ -> z 0
          in
          emit_node ctx cur_pc (CIAlloc (var_cfg_id vid, bid, bsz, al, nxt));
          nxt
        end else begin
          fail_cfg ctx "zero-size stack local";
          cur_pc
        end
      ) entry_pc alloc_vars
    in
    let exit_pc = alloc_pc ctx in
    let norm_body = api_norm_clight_body (kf_body kfn) in
    lower_stmt ctx body_start_pc exit_pc None None norm_body;
    (match kf_return kfn with
     | BTvoid -> emit_node ctx exit_pc CIReturnVoid
     | _ ->
       (* Unreachable fallthrough return node only needed if exit_pc is referenced *)
       emit_node ctx exit_pc CIReturnVoid);
    let nodes = List.rev ctx.nodes in
    match ctx.unsupported with
    | Some reason ->
      Hashtbl.replace results_by_fn fn_name (`Assoc [
        ("function", `String fn_name);
        ("status", `String "outside_fragment");
        ("reason", `String reason);
        ("eva_vars_exported", `Int eva_vars_exported);
      ])
    | None ->
      let cfg = Mk_cfg_func (entry_pc, entry_env, nodes) in
      let callees_list = !verified_summaries_rev in
      let inv_map = compute_inv_map entry_pc entry_env nodes slots callees_list eva_hints in
      match api_check_cfg_fixpoint_ext cfg slots callees_list inv_map with
      | VOk () ->
        let ret_av_opt =
          List.fold_left (fun acc nd ->
            match cn_instr nd with
            | CIReturn expr ->
              (match inv_lookup inv_map (cn_pc nd) with
               | Some ae ->
                 let v = api_abs_eval_expr ae expr in
                 (match acc with None -> Some v | Some v0 -> Some (av_join v0 v))
               | None -> acc)
            | _ -> acc
          ) None nodes
        in
        let param_cfg_ids = List.map (fun (pid, _) -> var_cfg_id pid) (kf_params kfn) in
        let param_reqs = List.map (fun pcid -> ae_get entry_env pcid) param_cfg_ids in
        let pres = cfg_is_slot_preserving callees_list nodes in
        let fid = sym_id tbl fn_name in
        let summary = Mk_callee_summary (fid, param_reqs, ret_av_opt, pres) in
        let mod_entry = Mk_cfg_mod_entry (fid, param_cfg_ids, cfg, slots, inv_map, summary) in
        (* Only register summary if function's entry params are all present and module check stays valid *)
        let candidate_entries = List.rev (mod_entry :: !verified_mod_entries_rev) in
        let mod_ok =
          match api_check_cfg_module candidate_entries with
          | VOk () -> true
          | VErr _ -> false
        in
        if mod_ok then begin
          Hashtbl.replace verified_callees fn_name summary;
          verified_summaries_rev := summary :: !verified_summaries_rev;
          verified_mod_entries_rev := mod_entry :: !verified_mod_entries_rev
        end;
        Hashtbl.replace results_by_fn fn_name (`Assoc [
          ("function", `String fn_name);
          ("status", `String "certified");
          ("cfg_nodes", `Int (List.length nodes));
          ("mem_slots", `Int (List.length slots));
          ("module_dag_verified", `Bool mod_ok);
          ("eva_vars_exported", `Int eva_vars_exported);
        ])
      | VErr err ->
        (* Function could not be certified within the non-relational interval/pointer
           fragment (e.g. relational buffer bounds or flow-sensitive field reload) *)
        Hashtbl.replace results_by_fn fn_name (`Assoc [
          ("function", `String fn_name);
          ("status", `String "outside_fragment");
          ("reason", `String (Printf.sprintf "non-relational CertifiedEvaChecker check declined (%s code=%d detail=%d)"
            (error_name err) (BigZ.to_int (api_error_code err)) (BigZ.to_int (api_error_detail err))));
          ("cfg_nodes", `Int (List.length nodes));
          ("eva_vars_exported", `Int eva_vars_exported);
        ])
  ) sorted_fns;
  (* Preserve original eva_invariants function order in JSON output *)
  List.filter_map (fun inv_j ->
    let fn_name = JU.(inv_j |> member "function" |> to_string) in
    Hashtbl.find_opt results_by_fn fn_name
  ) eva_invs

(* ========================================================================= *)
(* Main CLI driver                                                           *)
(* ========================================================================= *)

let read_all path =
  let ic = open_in_bin path in
  let len = in_channel_length ic in
  let s = really_input_string ic len in
  close_in ic;
  s

let sym_sig_of_json tbl (j : J.t) : sym_sig =
  let name = JU.(j |> member "name" |> to_string) in
  let is_fn = JU.(j |> member "is_func" |> to_bool) in
  let ty = btype_of_json tbl JU.(j |> member "type") in
  let ro = try JU.(j |> member "readonly" |> to_bool) with _ -> false in
  let vol = try JU.(j |> member "volatile" |> to_bool) with _ -> false in
  Mk_sym_sig (sym_id tbl name, is_fn, ty, ro, vol)

let sym_sig_of_cl_extern tbl (ex : P.cl_extern) : sym_sig =
  Mk_sym_sig (sym_id tbl ex.P.ce_name, ex.P.ce_is_func,
              btype_of_cl tbl ex.P.ce_type, ex.P.ce_readonly, ex.P.ce_volatile)

let align_vars cil_vs cl_vs =
  let tbl_v = Hashtbl.create 16 in
  List.iter (fun (id, ty) -> Hashtbl.replace tbl_v id ty) cl_vs;
  let matched =
    List.filter_map (fun (id, _) ->
      match Hashtbl.find_opt tbl_v id with
      | Some ty -> Hashtbl.remove tbl_v id; Some (id, ty)
      | None -> None
    ) cil_vs
  in
  let extras = Hashtbl.fold (fun id ty acc -> (id, ty) :: acc) tbl_v [] in
  matched @ extras

type prepared_tu = {
  pt_cil_md : cil_machdep;
  pt_cil_comps : comp_desc list;
  pt_cl_comps_aligned : comp_desc list;
  pt_cil_globals : global_var_desc list;
  pt_cil_fn_pairs : (string * cil_function) list;
  pt_cl_fn_map : (string, clight_function) Hashtbl.t;
  pt_extra_cl_fn_names : string list;
  pt_cil_prog : cil_program;
  pt_cl_prog : clight_program;
  pt_exports : sym_sig list;
  pt_imports : sym_sig list;
  pt_hazard_opt : cil_expr option;
}

let prepare_tu tbl target_cfg ptr64 char_signed (cil_json : J.t) (clight_src : string) : prepared_tu =
  let cil_md = machdep_of_json JU.(cil_json |> member "machdep") in
  let cl_prog_raw = P.parse_file ~ptr64 ~char_signed clight_src in
  let is_cil_anon nm =
    String.starts_with ~prefix:"__anonstruct_" nm || String.starts_with ~prefix:"__anonunion_" nm
  in
  let is_cl_anon nm =
    String.length nm >= 2 && nm.[0] = '_' &&
    (let ok = ref true in
     for k = 1 to String.length nm - 1 do
       if nm.[k] < '0' || nm.[k] > '9' then ok := false
     done;
     !ok)
  in
  let cil_comp_jsons = JU.(cil_json |> member "composites" |> to_list) in
  let cil_comps = List.map (comp_of_json tbl) cil_comp_jsons in
  let cil_anon_sigs =
    List.filter_map (fun cj ->
      let nm = JU.(cj |> member "name" |> to_string) in
      if not (is_cil_anon nm) then None
      else
        let is_s = JU.(cj |> member "is_struct" |> to_bool) in
        let sz = JU.(cj |> member "sizeof" |> to_int) in
        let al = JU.(cj |> member "alignof" |> to_int) in
        let flds =
          List.map (fun fj ->
            (JU.(fj |> member "name" |> to_string), JU.(fj |> member "offset" |> to_int))
          ) JU.(cj |> member "fields" |> to_list)
        in
        Some (nm, (is_s, sz, al, flds))
    ) cil_comp_jsons
  in
  let used_cil_anons = Hashtbl.create 8 in
  List.iter (fun (c : P.cl_comp) ->
    if is_cl_anon c.P.cc_name then begin
      let cl_sig =
        (c.P.cc_is_struct, c.P.cc_sizeof, c.P.cc_alignof,
         List.map (fun f -> (f.P.cf_name, f.P.cf_offset)) c.P.cc_fields)
      in
      let matches =
        List.filter (fun (cnm, csig) ->
          csig = cl_sig && not (Hashtbl.mem used_cil_anons cnm)
        ) cil_anon_sigs
      in
      match matches with
      | [ (cnm, _) ] ->
        Hashtbl.replace used_cil_anons cnm true;
        Hashtbl.replace tbl.comps c.P.cc_name (comp_id tbl cnm)
      | _ -> ()
    end
  ) cl_prog_raw.P.pr_composites;
  let cl_comps = List.map (comp_of_cl tbl) cl_prog_raw.P.pr_composites in
  let cl_comp_map = Hashtbl.create 16 in
  List.iter (fun c -> Hashtbl.replace cl_comp_map (cd_id c) c) cl_comps;
  let matched_comps =
    List.filter_map (fun c ->
      let cid = cd_id c in
      match Hashtbl.find_opt cl_comp_map cid with
      | Some cc -> Hashtbl.remove cl_comp_map cid; Some cc
      | None -> None
    ) cil_comps
  in
  let extra_comps =
    List.filter (fun c -> Hashtbl.mem cl_comp_map (cd_id c)) cl_comps
  in
  let cl_comps_aligned = matched_comps @ extra_comps in
  let cil_globals = List.map (global_of_json tbl) JU.(cil_json |> member "globals" |> to_list) in
  let cl_globals = List.map (global_of_cl tbl) cl_prog_raw.P.pr_globals in
  let cil_fn_pairs =
    List.map (fun fj ->
      let name = JU.(fj |> member "name" |> to_string) in
      let ret = btype_of_json tbl JU.(fj |> member "return_type") in
      let params =
        List.map (fun pj ->
          (sym_id tbl JU.(pj |> member "name" |> to_string),
           btype_of_json tbl JU.(pj |> member "type"))
        ) JU.(fj |> member "params" |> to_list)
      in
      let locals_all = JU.(fj |> member "locals" |> to_list) in
      let user_locals =
        List.filter_map (fun lj ->
          let nm = JU.(lj |> member "name" |> to_string) in
          let is_tmp = JU.(lj |> member "temp" |> to_bool) in
          if is_tmp || nm = "__retres" then None
          else Some (sym_id tbl nm, btype_of_json tbl JU.(lj |> member "type"))
        ) locals_all
      in
      let body = cil_stmt_of_json tbl JU.(fj |> member "body") in
      (name, Mk_cil_function (sym_id tbl name, ret, params, user_locals, body))
    ) JU.(cil_json |> member "functions" |> to_list)
  in
  let cl_fn_map = Hashtbl.create 16 in
  let cl_fn_order = ref [] in
  List.iter (fun f ->
    let params = List.map (fun (nm, ty) -> (sym_id tbl nm, btype_of_cl tbl ty)) f.P.fn_params in
    let vars = List.map (fun (nm, ty) -> (sym_id tbl nm, btype_of_cl tbl ty)) f.P.fn_vars in
    let temps = List.map (fun (k, ty) -> (z k, btype_of_cl tbl ty)) f.P.fn_temps in
    let body = kstmt_of_cl tbl f.P.fn_body in
    let kf = Mk_clight_function (sym_id tbl f.P.fn_name, btype_of_cl tbl f.P.fn_return,
                                 params, vars, temps, body) in
    Hashtbl.replace cl_fn_map f.P.fn_name kf;
    cl_fn_order := f.P.fn_name :: !cl_fn_order
  ) cl_prog_raw.P.pr_functions;
  let cl_fn_names = List.rev !cl_fn_order in
  let matched_fn_names = Hashtbl.create 16 in
  let cl_fns_matched =
    List.filter_map (fun (nm, cf) ->
      match Hashtbl.find_opt cl_fn_map nm with
      | None -> None
      | Some kf ->
        Hashtbl.replace matched_fn_names nm true;
        let aligned_vs = align_vars (cf_vars cf) (kf_vars kf) in
        let kf' =
          match kf with
          | Mk_clight_function (id, ret, ps, _vs, ts, body) ->
            Mk_clight_function (id, ret, ps, aligned_vs, ts, body)
        in
        Hashtbl.replace cl_fn_map nm kf';
        Some kf'
    ) cil_fn_pairs
  in
  let extra_cl_fn_names =
    List.filter (fun nm -> not (Hashtbl.mem matched_fn_names nm)) cl_fn_names
  in
  let extra_cl_fns =
    List.filter_map (fun nm -> Hashtbl.find_opt cl_fn_map nm) extra_cl_fn_names
  in
  let cl_fns_aligned = cl_fns_matched @ extra_cl_fns in
  let cil_fns = List.map Stdlib.snd cil_fn_pairs in
  let cl_glob_map = Hashtbl.create 16 in
  List.iter (fun g -> Hashtbl.replace cl_glob_map (gv_id g) g) cl_globals;
  let cl_globals_matched =
    List.filter_map (fun g ->
      let gid = gv_id g in
      match Hashtbl.find_opt cl_glob_map gid with
      | Some cg -> Hashtbl.remove cl_glob_map gid; Some cg
      | None -> None
    ) cil_globals
  in
  let cl_globals_extra =
    List.filter (fun g -> Hashtbl.mem cl_glob_map (gv_id g)) cl_globals
  in
  let cl_globals_aligned = cl_globals_matched @ cl_globals_extra in
  let main_id = sym_id tbl "main" in
  let cil_prog = Mk_cil_program (cil_md, cil_comps, cil_globals, cil_fns, main_id) in
  let cl_prog = Mk_clight_program (target_cfg, cl_comps_aligned, cl_globals_aligned, cl_fns_aligned, main_id) in
  let cil_exports =
    match JU.(cil_json |> member "exports") with
    | `List xs -> List.map (sym_sig_of_json tbl) xs
    | _ -> []
  in
  let cil_imports =
    match JU.(cil_json |> member "imports") with
    | `List xs -> List.map (sym_sig_of_json tbl) xs
    | _ -> []
  in
  let defined_ids = Hashtbl.create 32 in
  List.iter (fun (_, cf) -> Hashtbl.replace defined_ids (BigZ.to_string (cf_id cf)) ()) cil_fn_pairs;
  List.iter (fun g -> Hashtbl.replace defined_ids (BigZ.to_string (gv_id g)) ()) cil_globals;
  let cil_imp_ids = Hashtbl.create 16 in
  List.iter (fun s -> Hashtbl.replace cil_imp_ids (BigZ.to_string (ss_id s)) ()) cil_imports;
  let cl_extra_imports =
    List.filter_map (fun ex ->
      let s = sym_sig_of_cl_extern tbl ex in
      let ks = BigZ.to_string (ss_id s) in
      if Hashtbl.mem defined_ids ks || Hashtbl.mem cil_imp_ids ks then None
      else Some s
    ) cl_prog_raw.P.pr_externs
  in
  let hazard_opt =
    List.find_map (fun (_, cf) -> find_side_effect_hazard (cf_body cf)) cil_fn_pairs
  in
  {
    pt_cil_md = cil_md;
    pt_cil_comps = cil_comps;
    pt_cl_comps_aligned = cl_comps_aligned;
    pt_cil_globals = cil_globals;
    pt_cil_fn_pairs = cil_fn_pairs;
    pt_cl_fn_map = cl_fn_map;
    pt_extra_cl_fn_names = extra_cl_fn_names;
    pt_cil_prog = cil_prog;
    pt_cl_prog = cl_prog;
    pt_exports = cil_exports;
    pt_imports = cil_imports @ cl_extra_imports;
    pt_hazard_opt = hazard_opt;
  }

let build_fn_verdicts ?(tu_prefix = "") (pt : prepared_tu) : J.t list =
  let label nm = if tu_prefix = "" then nm else tu_prefix ^ "::" ^ nm in
  (List.map (fun (nm, cf) ->
    match Hashtbl.find_opt pt.pt_cl_fn_map nm with
    | None ->
      `Assoc [
        ("function", `String (label nm));
        ("status", `String "error");
        ("error_kind", `String "ControlFlowMismatch");
      ]
    | Some kf ->
      (match api_validate_function cf kf with
       | VOk () ->
         `Assoc [ ("function", `String (label nm)); ("status", `String "ok") ]
       | VErr err ->
         `Assoc [
           ("function", `String (label nm));
           ("status", `String "error");
           ("error_kind", `String (error_name err));
           ("error_code", `Int (BigZ.to_int (api_error_code err)));
           ("error_detail", `Int (BigZ.to_int (api_error_detail err)));
         ])
  ) pt.pt_cil_fn_pairs)
  @
  (List.map (fun nm ->
    `Assoc [
      ("function", `String (label nm));
      ("status", `String "error");
      ("error_kind", `String "ControlFlowMismatch");
    ]
  ) pt.pt_extra_cl_fn_names)

let split_tu_pair (spec : string) : string * string =
  match String.index_opt spec ':' with
  | None -> failwith ("--tu expects <cil.json>:<file.light.c>, got: " ^ spec)
  | Some idx ->
    (String.sub spec 0 idx, String.sub spec (idx + 1) (String.length spec - idx - 1))

let () =
  let cil_path = ref "" in
  let clight_path = ref "" in
  let multi_tu = ref false in
  let tu_specs_rev = ref [] in
  let combined_cil_path = ref "" in
  let target = ref "x86_64-linux" in
  let out_path = ref "" in
  let cert_eva = ref false in
  let args = Sys.argv in
  let i = ref 1 in
  while !i < Array.length args do
    (match args.(!i) with
     | "--cil" -> incr i; cil_path := args.(!i)
     | "--clight" -> incr i; clight_path := args.(!i)
     | "--multi-tu" -> multi_tu := true
     | "--tu" -> incr i; tu_specs_rev := args.(!i) :: !tu_specs_rev
     | "--combined-cil" -> incr i; combined_cil_path := args.(!i)
     | "--target" -> incr i; target := args.(!i)
     | "--out" -> incr i; out_path := args.(!i)
     | "--cert-eva" -> cert_eva := true
     | other -> failwith ("Unknown argument: " ^ other));
    incr i
  done;
  let tbl = create_tables () in
  let (target_cfg, ptr64, char_signed) = target_cfg_of_name !target in
  let emit_verdict verdict status_s =
    let out_str = J.pretty_to_string verdict ^ "\n" in
    if !out_path <> "" then begin
      let oc = open_out_bin !out_path in
      output_string oc out_str;
      close_out oc
    end else
      print_string out_str;
    if status_s = "ok" then exit 0 else exit 1
  in
  if !multi_tu then begin
    let tu_specs = List.rev !tu_specs_rev in
    if tu_specs = [] then begin
      prerr_endline "Usage: cil_clight_validator --multi-tu --tu <cil1.json>:<tu1.light.c> ... [--combined-cil <all.json>] [--target ...] [--cert-eva] [--out verdict.json]";
      exit 2
    end;
    let prepared =
      List.mapi (fun idx spec ->
        let (cpath, kpath) = split_tu_pair spec in
        let cjson = J.from_file cpath in
        let ksrc = read_all kpath in
        let pt = prepare_tu tbl target_cfg ptr64 char_signed cjson ksrc in
        let tid = z (idx + 1) in
        let tu_name = Filename.basename kpath in
        let unit = Mk_tu_unit (tid, pt.pt_cil_prog, pt.pt_cl_prog, pt.pt_exports, pt.pt_imports) in
        (idx + 1, tu_name, pt, unit)
      ) tu_specs
    in
    let t_i32s = BTint (BI32, BSigned, false) in
    let whitelist = [
      Mk_sym_sig (sym_id tbl "putchar", true, BTfunction ([t_i32s], t_i32s), false, false);
    ] in
    let tu_units = List.map (fun (_, _, _, u) -> u) prepared in
    let hazard_opt =
      List.find_map (fun (_, _, pt, _) -> pt.pt_hazard_opt) prepared
    in
    let md_ok =
      List.for_all (fun (_, _, pt, _) ->
        match api_check_machdep pt.pt_cil_md target_cfg with VOk () -> true | VErr _ -> false
      ) prepared
    in
    let comp_ok =
      List.for_all (fun (_, _, pt, _) ->
        match api_check_composite_env pt.pt_cil_comps pt.pt_cl_comps_aligned with VOk () -> true | VErr _ -> false
      ) prepared
    in
    let multi_res =
      match hazard_opt with
      | Some hz ->
        let dummy_ke = KEConstInt (z 0, t_i32s) in
        api_validate_expr [] hz dummy_ke
      | None -> api_validate_multi_tu whitelist tu_units
    in
    let per_tu_json =
      List.map (fun (idx, tu_name, pt, _) ->
        let tu_prog_ok =
          match api_validate_program pt.pt_cil_prog pt.pt_cl_prog with
          | VOk () -> "ok"
          | VErr _ -> "error"
        in
        `Assoc [
          ("tu_index", `Int idx);
          ("tu_name", `String tu_name);
          ("per_tu_status", `String tu_prog_ok);
          ("composites_checked", `Int (List.length pt.pt_cil_comps));
          ("globals_checked", `Int (List.length pt.pt_cil_globals));
          ("functions_checked", `Int (List.length pt.pt_cil_fn_pairs));
          ("exports_count", `Int (List.length pt.pt_exports));
          ("imports_count", `Int (List.length pt.pt_imports));
        ]
      ) prepared
    in
    let per_fn_verdicts =
      List.concat_map (fun (_, _, pt, _) -> build_fn_verdicts pt) prepared
    in
    let total_comps = List.fold_left (fun a (_, _, pt, _) -> a + List.length pt.pt_cil_comps) 0 prepared in
    let total_globs = List.fold_left (fun a (_, _, pt, _) -> a + List.length pt.pt_cil_globals) 0 prepared in
    let total_fns = List.fold_left (fun a (_, _, pt, _) -> a + List.length pt.pt_cil_fn_pairs) 0 prepared in
    let cert_eva_results =
      if not !cert_eva || !combined_cil_path = "" then []
      else
        let comb_json = J.from_file !combined_cil_path in
        let comb_md = machdep_of_json JU.(comb_json |> member "machdep") in
        let comb_comps = List.map (comp_of_json tbl) JU.(comb_json |> member "composites" |> to_list) in
        let comb_globals = List.map (global_of_json tbl) JU.(comb_json |> member "globals" |> to_list) in
        let merged_cl_fn_map = Hashtbl.create 32 in
        List.iter (fun (_, _, pt, _) ->
          Hashtbl.iter (fun nm kf -> Hashtbl.replace merged_cl_fn_map nm kf) pt.pt_cl_fn_map
        ) prepared;
        let eva_invs = JU.(comb_json |> member "eva_invariants" |> to_list) in
        run_certified_eva_module tbl comb_md comb_comps comb_globals eva_invs merged_cl_fn_map
    in
    let certified_fn_count =
      List.length (List.filter (fun j -> JU.(j |> member "status" |> to_string) = "certified") cert_eva_results)
    in
    let (status_s, err_fields) =
      match multi_res with
      | VOk () -> ("ok", [])
      | VErr err ->
        ("error", [
          ("error_kind", `String (error_name err));
          ("error_code", `Int (BigZ.to_int (api_error_code err)));
          ("error_detail", `Int (BigZ.to_int (api_error_detail err)));
        ])
    in
    let comp_final_ok =
      comp_ok &&
      (match multi_res with VErr (CrossTuCompositeMismatch _) -> false | _ -> true)
    in
    let verdict =
      `Assoc ([
        ("status", `String status_s);
        ("mode", `String "multi_tu");
        ("target", `String !target);
        ("machdep_check", `String (if md_ok then "ok" else "error"));
        ("composite_env_check", `String (if comp_final_ok then "ok" else "error"));
        ("program_validation", `String status_s);
        ("multi_tu_link_validation", `String status_s);
        ("tu_count", `Int (List.length prepared));
        ("tus", `List per_tu_json);
        ("whitelisted_externs", `List [ `String "putchar(int) -> int" ]);
        ("composites_checked", `Int total_comps);
        ("globals_checked", `Int total_globs);
        ("functions_checked", `Int total_fns);
        ("functions", `List per_fn_verdicts);
        ("certified_eva_enabled", `Bool !cert_eva);
        ("certified_eva_functions", `Int certified_fn_count);
        ("certified_eva_results", `List cert_eva_results);
      ] @ err_fields)
    in
    emit_verdict verdict status_s
  end else begin
    if !cil_path = "" || !clight_path = "" then begin
      prerr_endline "Usage: cil_clight_validator --cil <cil.json> --clight <file.light.c> [--target x86_64-linux] [--cert-eva] [--out verdict.json]";
      exit 2
    end;
    let cil_json = J.from_file !cil_path in
    let pt = prepare_tu tbl target_cfg ptr64 char_signed cil_json (read_all !clight_path) in
    let md_res = api_check_machdep pt.pt_cil_md target_cfg in
    let comp_res = api_check_composite_env pt.pt_cil_comps pt.pt_cl_comps_aligned in
    let prog_res =
      match pt.pt_hazard_opt with
      | Some hz ->
        let dummy_ke = KEConstInt (z 0, BTint (BI32, BSigned, false)) in
        api_validate_expr [] hz dummy_ke
      | None -> api_validate_program pt.pt_cil_prog pt.pt_cl_prog
    in
    let per_fn_verdicts = build_fn_verdicts pt in
    let cert_eva_results =
      if not !cert_eva then []
      else
        let eva_invs = JU.(cil_json |> member "eva_invariants" |> to_list) in
        run_certified_eva_module tbl pt.pt_cil_md pt.pt_cil_comps pt.pt_cil_globals eva_invs pt.pt_cl_fn_map
    in
    let certified_fn_count =
      List.length (List.filter (fun j -> JU.(j |> member "status" |> to_string) = "certified") cert_eva_results)
    in
    let (status_s, err_fields) =
      match prog_res with
      | VOk () -> ("ok", [])
      | VErr err ->
        ("error", [
          ("error_kind", `String (error_name err));
          ("error_code", `Int (BigZ.to_int (api_error_code err)));
          ("error_detail", `Int (BigZ.to_int (api_error_detail err)));
        ])
    in
    let md_status = match md_res with VOk () -> "ok" | VErr _ -> "error" in
    let comp_status = match comp_res with VOk () -> "ok" | VErr _ -> "error" in
    let verdict =
      `Assoc ([
        ("status", `String status_s);
        ("mode", `String "single_tu");
        ("target", `String !target);
        ("machdep_check", `String md_status);
        ("composite_env_check", `String comp_status);
        ("program_validation", `String status_s);
        ("composites_checked", `Int (List.length pt.pt_cil_comps));
        ("globals_checked", `Int (List.length pt.pt_cil_globals));
        ("functions_checked", `Int (List.length pt.pt_cil_fn_pairs));
        ("functions", `List per_fn_verdicts);
        ("certified_eva_enabled", `Bool !cert_eva);
        ("certified_eva_functions", `Int certified_fn_count);
        ("certified_eva_results", `List cert_eva_results);
      ] @ err_fields)
    in
    emit_verdict verdict status_s
  end
