(* Native CLI wrapper around the Rocq-extracted CilClightBridge_core v3
   translation validator, machdep lockstep checker, checked Multi-TU linker
   (ID bijection + audited extern-spec table), and CertifiedEvaChecker. *)

module BigZ = Z
open Cil_clight_bridge_core_rocq
module J = Yojson.Safe
module JU = Yojson.Safe.Util
module P = Parse_clight

let z = BigZ.of_int
let zs = BigZ.of_string

let name_to_zlist (s : string) : BigZ.t list =
  List.init (String.length s) (fun i -> z (Char.code s.[i]))

(* ========================================================================= *)
(* Shared deterministic symbol tables (positive Z IDs)                       *)
(* ========================================================================= *)

type id_tables = {
  syms : (string, BigZ.t) Hashtbl.t;
  next_sym : int ref;
  comps : (string, BigZ.t) Hashtbl.t;
  canonical_comps : (string, BigZ.t) Hashtbl.t;
  next_comp : int ref;
  fields : (string, BigZ.t) Hashtbl.t;
  next_field : int ref;
  cil_temps : (string, BigZ.t) Hashtbl.t;
  next_cil_temp : int ref;
}

let create_tables () = {
  syms = Hashtbl.create 64;
  next_sym = ref 1;
  comps = Hashtbl.create 16;
  canonical_comps = Hashtbl.create 16;
  next_comp = ref 1;
  fields = Hashtbl.create 32;
  next_field = ref 1;
  cil_temps = Hashtbl.create 32;
  next_cil_temp = ref 1;
}

let intern tbl counter name =
  match Hashtbl.find_opt tbl name with
  | Some id -> id
  | None ->
    let id = z !counter in
    incr counter;
    Hashtbl.replace tbl name id;
    id

let sym_id t name = intern t.syms t.next_sym name
let field_id t name = intern t.fields t.next_field name
let cil_temp_id t name = intern t.cil_temps t.next_cil_temp name

let comp_id t name =
  match Hashtbl.find_opt t.comps name with
  | Some id -> id
  | None ->
    let id = z !(t.next_comp) in
    incr t.next_comp;
    Hashtbl.replace t.comps name id;
    Hashtbl.replace t.canonical_comps name id;
    id

let fresh_cil_temp t =
  let id = z !(t.next_cil_temp) in
  incr t.next_cil_temp;
  id

let bindings_of_hashtbl (ht : (string, BigZ.t) Hashtbl.t) : id_binding list =
  Hashtbl.fold (fun nm id acc -> Mk_id_binding (name_to_zlist nm, id) :: acc) ht []
  |> List.sort (fun a b -> BigZ.compare (ib_id a) (ib_id b))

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
(* Target configuration & audited Stage 48 libc extern-spec catalogue        *)
(* ========================================================================= *)

let target_cfg_of_name = function
  | "x86_64-linux" -> (api_x86_64_compcert_cfg, true, true)
  | "aarch64-linux" -> (api_aarch64_compcert_cfg, true, false)
  | "riscv64-linux" -> (api_riscv64_compcert_cfg, true, false)
  | "x86_32-linux" -> (Mk_compcert_target_cfg (false, false, true, z 4, z 4), false, true)
  | "powerpc-linux" -> (Mk_compcert_target_cfg (false, true, false, z 8, z 8), false, false)
  | other -> failwith ("Unknown target: " ^ other)

let audited_extern_catalogue (ptr64 : bool) (char_signed : bool)
    : (string * btype * extern_effect_class * string) list =
  let t_i32s = BTint (BI32, BSigned, false) in
  let t_long_s = if ptr64 then BTlong (BSigned, false) else t_i32s in
  let t_size = if ptr64 then BTlong (BUnsigned, false) else BTint (BI32, BUnsigned, false) in
  let t_char = BTint (BI8, (if char_signed then BSigned else BUnsigned), false) in
  let t_void_p = BTpointer (BTvoid, false) in
  let t_char_p = BTpointer (t_char, false) in
  [
    ("putchar", BTfunction ([ t_i32s ], t_i32s), ExtIoPure, "putchar(int) -> int");
    ("abs", BTfunction ([ t_i32s ], t_i32s), ExtPure, "abs(int) -> int");
    ("labs", BTfunction ([ t_long_s ], t_long_s), ExtPure, "labs(long) -> long");
    ("memcmp", BTfunction ([ t_void_p; t_void_p; t_size ], t_i32s), ExtReadOnlyMem, "memcmp(const void*, const void*, size_t) -> int");
    ("strcmp", BTfunction ([ t_char_p; t_char_p ], t_i32s), ExtReadOnlyMem, "strcmp(const char*, const char*) -> int");
    ("strncmp", BTfunction ([ t_char_p; t_char_p; t_size ], t_i32s), ExtReadOnlyMem, "strncmp(const char*, const char*, size_t) -> int");
    ("strlen", BTfunction ([ t_char_p ], t_size), ExtReadOnlyMem, "strlen(const char*) -> size_t");
    ("strnlen", BTfunction ([ t_char_p; t_size ], t_size), ExtReadOnlyMem, "strnlen(const char*, size_t) -> size_t");
    ("memcpy", BTfunction ([ t_void_p; t_void_p; t_size ], t_void_p), ExtBoundedWriteDst, "memcpy(void*, const void*, size_t) -> void*");
    ("memmove", BTfunction ([ t_void_p; t_void_p; t_size ], t_void_p), ExtBoundedWriteDst, "memmove(void*, const void*, size_t) -> void*");
    ("memset", BTfunction ([ t_void_p; t_i32s; t_size ], t_void_p), ExtBoundedWriteDst, "memset(void*, int, size_t) -> void*");
  ]

(* ========================================================================= *)
(* JSON -> Rocq CIL AST conversion                                           *)
(* ========================================================================= *)

let parse_signed = function "signed" -> BSigned | _ -> BUnsigned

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
    BTfloat ((if JU.(j |> member "size" |> to_string) = "f32" then BF32 else BF64), vol)
  | "pointer" -> BTpointer (btype_of_json tbl JU.(j |> member "elem"), vol)
  | "array" -> BTarray (btype_of_json tbl JU.(j |> member "elem"), zs JU.(j |> member "len" |> to_string), vol)
  | "struct" -> BTstruct (comp_id tbl JU.(j |> member "name" |> to_string), vol)
  | "union" -> BTunion (comp_id tbl JU.(j |> member "name" |> to_string), vol)
  | "function" ->
    BTfunction (List.map (btype_of_json tbl) JU.(j |> member "args" |> to_list),
                btype_of_json tbl JU.(j |> member "ret"))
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
  let fields =
    List.map (fun fj ->
      Mk_field_desc (
        field_id tbl JU.(fj |> member "name" |> to_string),
        btype_of_json tbl JU.(fj |> member "type"),
        z JU.(fj |> member "offset" |> to_int),
        JU.(fj |> member "is_bitfield" |> to_bool)
      )
    ) JU.(j |> member "fields" |> to_list)
  in
  Mk_comp_desc (
    comp_id tbl JU.(j |> member "name" |> to_string),
    JU.(j |> member "is_struct" |> to_bool),
    JU.(j |> member "packed" |> to_bool),
    z JU.(j |> member "sizeof" |> to_int),
    z JU.(j |> member "alignof" |> to_int),
    fields
  )

let init_of_json tbl (j : J.t) : init_datum =
  match JU.(j |> member "kind" |> to_string) with
  | "int8" -> IDInt8 (zs JU.(j |> member "value" |> to_string))
  | "int16" -> IDInt16 (zs JU.(j |> member "value" |> to_string))
  | "int32" -> IDInt32 (zs JU.(j |> member "value" |> to_string))
  | "int64" -> IDInt64 (zs JU.(j |> member "value" |> to_string))
  | "float32" -> IDFloat32 (zs JU.(j |> member "bits" |> to_string))
  | "float64" -> IDFloat64 (zs JU.(j |> member "bits" |> to_string))
  | "space" -> IDSpace (z JU.(j |> member "size" |> to_int))
  | "addrof" -> IDAddrof (sym_id tbl JU.(j |> member "name" |> to_string), z JU.(j |> member "offset" |> to_int))
  | _ -> IDSpace (z 0)

let global_of_json tbl (j : J.t) : global_var_desc =
  Mk_global_var_desc (
    sym_id tbl JU.(j |> member "name" |> to_string),
    btype_of_json tbl JU.(j |> member "type"),
    JU.(j |> member "readonly" |> to_bool),
    JU.(j |> member "volatile" |> to_bool),
    List.map (init_of_json tbl) JU.(j |> member "init" |> to_list)
  )

let unop_of_str = function
  | "notbool" -> BNotbool | "notint" -> BNotint | "neg" -> BNeg | _ -> BAbsfloat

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

let hoist_volatile_read tbl hoisted e ty =
  if not (btype_volatile ty) then e
  else begin
    let tid = fresh_cil_temp tbl in
    hoisted := CSVolatileLoad (tid, CEAddrof (e, BTpointer (ty, false)), ty) :: !hoisted;
    CETemp (tid, ty)
  end

let rec cil_expr_of_json tbl (hoisted : cil_stmt list ref) (j : J.t) : cil_expr =
  let ty = btype_of_json tbl JU.(j |> member "type") in
  match JU.(j |> member "kind" |> to_string) with
  | "const_int" -> CEConstInt (zs JU.(j |> member "value" |> to_string), ty)
  | "const_long" -> CEConstLong (zs JU.(j |> member "value" |> to_string), ty)
  | "const_float32" -> CEConstFloat32 (zs JU.(j |> member "bits" |> to_string), ty)
  | "const_float64" -> CEConstFloat64 (zs JU.(j |> member "bits" |> to_string), ty)
  | "var" -> hoist_volatile_read tbl hoisted (CEVar (sym_id tbl JU.(j |> member "name" |> to_string), ty)) ty
  | "temp" -> CETemp (cil_temp_id tbl JU.(j |> member "name" |> to_string), ty)
  | "deref" -> hoist_volatile_read tbl hoisted (CEDeref (cil_expr_of_json tbl hoisted JU.(j |> member "expr"), ty)) ty
  | "addrof" ->
    let inner = cil_lval_expr_raw tbl hoisted JU.(j |> member "expr") in
    (match inner with
     | CEDeref (ptr_e, _) when btype_eqb (cil_expr_type ptr_e) ty -> ptr_e
     | _ -> CEAddrof (inner, ty))
  | "unop" -> CEUnop (unop_of_str JU.(j |> member "op" |> to_string), cil_expr_of_json tbl hoisted JU.(j |> member "expr"), ty)
  | "binop" ->
    CEBinop (binop_of_str JU.(j |> member "op" |> to_string),
             cil_expr_of_json tbl hoisted JU.(j |> member "lhs"),
             cil_expr_of_json tbl hoisted JU.(j |> member "rhs"), ty)
  | "cast" ->
    let e1 = cil_expr_of_json tbl hoisted JU.(j |> member "expr") in
    let t1 = cil_expr_type e1 in
    if btype_eqb (btype_strip_volatile t1) (btype_strip_volatile ty) && btype_volatile t1 = btype_volatile ty then e1
    else
      (match e1, t1, ty with
       | _, BTarray (et1, _, false), BTpointer (et2, false) when btype_eqb et1 et2 -> e1
       | CEConstInt (v, _), _, BTint ((BI8 | BI16 | BI32), _, false) -> CEConstInt (v, ty)
       | CEConstInt (v, _), _, BTlong (_, false) -> CEConstLong (v, ty)
       | _ -> CECast (e1, ty))
  | "field" ->
    let b = cil_lval_expr_raw tbl hoisted JU.(j |> member "base") in
    hoist_volatile_read tbl hoisted (CEField (b, field_id tbl JU.(j |> member "field" |> to_string), ty)) ty
  | "bitfield" ->
    CEBitfield (cil_lval_expr_raw tbl hoisted JU.(j |> member "base"),
                field_id tbl JU.(j |> member "field" |> to_string), ty)
  | "sizeof" -> CESizeof (btype_of_json tbl JU.(j |> member "arg_type"), ty)
  | "alignof" -> CEAlignof (btype_of_json tbl JU.(j |> member "arg_type"), ty)
  | _ -> CEConstInt (z 0, ty)

and cil_lval_expr_raw tbl hoisted (j : J.t) : cil_expr =
  let ty = btype_of_json tbl JU.(j |> member "type") in
  match JU.(j |> member "kind" |> to_string) with
  | "var" -> CEVar (sym_id tbl JU.(j |> member "name" |> to_string), ty)
  | "deref" -> CEDeref (cil_expr_of_json tbl hoisted JU.(j |> member "expr"), ty)
  | "field" -> CEField (cil_lval_expr_raw tbl hoisted JU.(j |> member "base"), field_id tbl JU.(j |> member "field" |> to_string), ty)
  | "bitfield" -> CEBitfield (cil_lval_expr_raw tbl hoisted JU.(j |> member "base"), field_id tbl JU.(j |> member "field" |> to_string), ty)
  | _ -> cil_expr_of_json tbl hoisted j

let rec cil_lval_of_json tbl hoisted (j : J.t) : cil_lval =
  let ty = btype_of_json tbl JU.(j |> member "type") in
  match JU.(j |> member "kind" |> to_string) with
  | "var" -> CLVar (sym_id tbl JU.(j |> member "name" |> to_string), ty)
  | "deref" -> CLDeref (cil_expr_of_json tbl hoisted JU.(j |> member "expr"), ty)
  | "field" -> CLField (cil_lval_of_json tbl hoisted JU.(j |> member "base"), field_id tbl JU.(j |> member "field" |> to_string), ty)
  | "bitfield" -> CLBitfield (cil_lval_of_json tbl hoisted JU.(j |> member "base"), field_id tbl JU.(j |> member "field" |> to_string), ty)
  | _ -> CLVar (z 0, ty)

let seq_cil stmts =
  match List.filter (fun s -> s <> CSSkip) stmts with
  | [] -> CSSkip
  | [ s ] -> s
  | s :: rest -> List.fold_left (fun a b -> CSSeq (a, b)) s rest

let with_hoisted hoisted s =
  match List.rev !hoisted with [] -> s | hs -> seq_cil (hs @ [ s ])

let rec cil_stmt_of_json tbl (j : J.t) : cil_stmt =
  let hoisted = ref [] in
  match JU.(j |> member "kind" |> to_string) with
  | "skip" -> CSSkip
  | "assign" ->
    let lv = cil_lval_of_json tbl hoisted JU.(j |> member "lhs") in
    with_hoisted hoisted (CSAssign (lv, cil_expr_of_json tbl hoisted JU.(j |> member "rhs")))
  | "set_temp" ->
    with_hoisted hoisted (CSSetTemp (cil_temp_id tbl JU.(j |> member "dst" |> to_string),
                                     cil_expr_of_json tbl hoisted JU.(j |> member "rhs")))
  | "volatile_load" ->
    with_hoisted hoisted (CSVolatileLoad (cil_temp_id tbl JU.(j |> member "dst" |> to_string),
                                          cil_expr_of_json tbl hoisted JU.(j |> member "addr"),
                                          btype_of_json tbl JU.(j |> member "type")))
  | "volatile_store" ->
    with_hoisted hoisted (CSVolatileStore (cil_expr_of_json tbl hoisted JU.(j |> member "addr"),
                                           cil_expr_of_json tbl hoisted JU.(j |> member "rhs"),
                                           btype_of_json tbl JU.(j |> member "type")))
  | "call" ->
    let fn_e = cil_lval_expr_raw tbl hoisted JU.(j |> member "fn") in
    let args = List.map (cil_expr_of_json tbl hoisted) JU.(j |> member "args" |> to_list) in
    let stmt =
      match JU.(j |> member "ret") with
      | `Null -> CSCall (None, fn_e, args)
      | ret_j ->
        (match JU.(ret_j |> member "lval") with
         | `Null ->
           let nm = JU.(ret_j |> member "name" |> to_string) in
           let rty = btype_of_json tbl JU.(ret_j |> member "type") in
           if JU.(ret_j |> member "temp" |> to_bool) then CSCall (Some (cil_temp_id tbl nm), fn_e, args)
           else
             let tid = fresh_cil_temp tbl in
             CSSeq (CSCall (Some tid, fn_e, args), CSAssign (CLVar (sym_id tbl nm, rty), CETemp (tid, rty)))
         | lv_j ->
           let lv = cil_lval_of_json tbl hoisted lv_j in
           let tid = fresh_cil_temp tbl in
           CSSeq (CSCall (Some tid, fn_e, args), CSAssign (lv, CETemp (tid, cil_lval_typeof lv))))
    in
    with_hoisted hoisted stmt
  | "seq" -> seq_cil (List.map (cil_stmt_of_json tbl) JU.(j |> member "stmts" |> to_list))
  | "if" ->
    let c = cil_expr_of_json tbl hoisted JU.(j |> member "cond") in
    with_hoisted hoisted (CSIf (c, cil_stmt_of_json tbl JU.(j |> member "then"), cil_stmt_of_json tbl JU.(j |> member "else")))
  | "loop" -> CSLoop (cil_stmt_of_json tbl JU.(j |> member "body"), cil_stmt_of_json tbl JU.(j |> member "incr"))
  | "switch" ->
    let e = cil_expr_of_json tbl hoisted JU.(j |> member "expr") in
    let cases =
      List.map (fun cj ->
        let k = match JU.(cj |> member "case") with `String s -> Some (zs s) | _ -> None in
        (k, cil_stmt_of_json tbl JU.(cj |> member "body"))
      ) JU.(j |> member "cases" |> to_list)
    in
    with_hoisted hoisted (CSSwitch (e, cases))
  | "break" -> CSBreak
  | "continue" -> CSContinue
  | "return" ->
    (match JU.(j |> member "expr") with
     | `Null -> CSReturn None
     | ej -> with_hoisted hoisted (CSReturn (Some (cil_expr_of_json tbl hoisted ej))))
  | "asm" -> CSAsm (z JU.(j |> member "id" |> to_int))
  | "goto" -> CSGoto (z JU.(j |> member "id" |> to_int))
  | "gnu_ext" -> CSGnuExt (z JU.(j |> member "id" |> to_int))
  | "side_effect_hazard" ->
    let t = BTint (BI32, BSigned, false) in
    CSAssign (CLVar (z 0, t), CESideEffectHazard (z JU.(j |> member "id" |> to_int), t))
  | _ -> CSSkip

let rec find_side_effect_hazard = function
  | CSAssign (_, (CESideEffectHazard _ as hz)) -> Some hz
  | CSSeq (a, b) | CSIf (_, a, b) | CSLoop (a, b) ->
    (match find_side_effect_hazard a with Some _ as r -> r | None -> find_side_effect_hazard b)
  | CSSwitch (_, cs) -> List.find_map (fun (_, b) -> find_side_effect_hazard b) cs
  | _ -> None

(* ========================================================================= *)
(* Parse_clight AST -> Rocq Clight AST conversion                            *)
(* ========================================================================= *)

let rec btype_of_cl tbl = function
  | P.TVoid -> BTvoid
  | P.TInt (sz, sg, v) ->
    let bsz = match sz with P.I8 -> BI8 | P.I16 -> BI16 | P.I32 -> BI32 | P.IBool -> BIBool in
    BTint (bsz, (if sg = P.Signed then BSigned else BUnsigned), v)
  | P.TLong (sg, v) -> BTlong ((if sg = P.Signed then BSigned else BUnsigned), v)
  | P.TFloat (P.F32, v) -> BTfloat (BF32, v)
  | P.TFloat (P.F64, v) -> BTfloat (BF64, v)
  | P.TPtr (t, v) -> BTpointer (btype_of_cl tbl t, v)
  | P.TArray (t, n, v) -> BTarray (btype_of_cl tbl t, n, v)
  | P.TStruct (nm, v) -> BTstruct (comp_id tbl nm, v)
  | P.TUnion (nm, v) -> BTunion (comp_id tbl nm, v)
  | P.TFunc (args, ret) -> BTfunction (List.map (btype_of_cl tbl) args, btype_of_cl tbl ret)

let comp_of_cl tbl (c : P.cl_comp) : comp_desc =
  Mk_comp_desc (
    comp_id tbl c.P.cc_name, c.P.cc_is_struct, c.P.cc_packed, z c.P.cc_sizeof, z c.P.cc_alignof,
    List.map (fun f ->
      Mk_field_desc (field_id tbl f.P.cf_name, btype_of_cl tbl f.P.cf_type, z f.P.cf_offset, f.P.cf_is_bitfield)
    ) c.P.cc_fields
  )

let init_of_cl tbl = function
  | P.CI_Int8 v -> IDInt8 v | P.CI_Int16 v -> IDInt16 v
  | P.CI_Int32 v -> IDInt32 v | P.CI_Int64 v -> IDInt64 v
  | P.CI_Float32 b -> IDFloat32 b | P.CI_Float64 b -> IDFloat64 b
  | P.CI_Space n -> IDSpace (z n) | P.CI_Addrof (nm, off) -> IDAddrof (sym_id tbl nm, z off)

let global_of_cl tbl (g : P.cl_global) : global_var_desc =
  Mk_global_var_desc (sym_id tbl g.P.cg_name, btype_of_cl tbl g.P.cg_type,
                      g.P.cg_readonly, g.P.cg_volatile, List.map (init_of_cl tbl) g.P.cg_init)

let bunop_of_cl = function
  | P.UNotbool -> BNotbool | P.UNotint -> BNotint | P.UNeg -> BNeg | P.UAbsfloat -> BAbsfloat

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
  | P.EBinop (op, e1, e2, t) -> KEBinop (bbinop_of_cl op, kexpr_of_cl tbl e1, kexpr_of_cl tbl e2, btype_of_cl tbl t)
  | P.ECast (e, t) ->
    let ke = kexpr_of_cl tbl e and kt = btype_of_cl tbl t in
    let kt1 = clight_typeof ke in
    if btype_eqb (btype_strip_volatile kt1) (btype_strip_volatile kt) && btype_volatile kt1 = btype_volatile kt then ke
    else
      (match ke, kt with
       | KEConstInt (v, _), BTint ((BI8 | BI16 | BI32), _, false) -> KEConstInt (v, kt)
       | KEConstInt (v, _), BTlong (_, false) -> KEConstLong (v, kt)
       | _ -> KECast (ke, kt))
  | P.EField (e, fn, t) -> KEField (kexpr_of_cl tbl e, field_id tbl fn, btype_of_cl tbl t)
  | P.ESizeof (a, t) -> KESizeof (btype_of_cl tbl a, btype_of_cl tbl t)
  | P.EAlignof (a, t) -> KEAlignof (btype_of_cl tbl a, btype_of_cl tbl t)

let rec kstmt_of_cl tbl = function
  | P.SSkip -> KSSkip
  | P.SAssign (l, r) ->
    let kl = kexpr_of_cl tbl l and kr = kexpr_of_cl tbl r in
    let kr' =
      match clight_typeof kl, kr with
      | (BTint ((BI8 | BI16 | BI32), _, false) as lt), KEConstInt (v, _) -> KEConstInt (v, lt)
      | (BTlong (_, false) as lt), KEConstInt (v, _) -> KEConstLong (v, lt)
      | _ -> kr
    in
    KSAssign (kl, kr')
  | P.SSet (k, r) -> KSSet (z k, kexpr_of_cl tbl r)
  | P.SCall ((tmp_opt, var_opt), fn, args) ->
    let kfn = kexpr_of_cl tbl fn and kargs = List.map (kexpr_of_cl tbl) args in
    (match tmp_opt, var_opt with
     | Some k, _ -> KSCall (Some (z k), kfn, kargs)
     | None, Some vnm ->
       let fresh = z 900001 and vt = BTint (BI32, BSigned, false) in
       KSSeq (KSCall (Some fresh, kfn, kargs), KSAssign (KEVar (sym_id tbl vnm, vt), KETemp (fresh, vt)))
     | None, None -> KSCall (None, kfn, kargs))
  | P.SVolatileLoad (k, a, t) -> KSVolatileLoad (z k, kexpr_of_cl tbl a, btype_of_cl tbl t)
  | P.SVolatileStore (a, r, t) -> KSVolatileStore (kexpr_of_cl tbl a, kexpr_of_cl tbl r, btype_of_cl tbl t)
  | P.SSeq (a, b) -> KSSeq (kstmt_of_cl tbl a, kstmt_of_cl tbl b)
  | P.SIf (c, t, e) -> KSIf (kexpr_of_cl tbl c, kstmt_of_cl tbl t, kstmt_of_cl tbl e)
  | P.SLoop (b, inc) -> KSLoop (kstmt_of_cl tbl b, kstmt_of_cl tbl inc)
  | P.SSwitch (e, cs) -> KSSwitch (kexpr_of_cl tbl e, List.map (fun (k, b) -> (k, kstmt_of_cl tbl b)) cs)
  | P.SBreak -> KSBreak
  | P.SContinue -> KSContinue
  | P.SReturn None -> KSReturn None
  | P.SReturn (Some e) -> KSReturn (Some (kexpr_of_cl tbl e))
  | P.SAsm id -> KSAsm (z id)
  | P.SGoto id -> KSGoto (z id)

(* ========================================================================= *)
(* CertifiedEvaChecker CFG extraction & interprocedural DAG verification     *)
(* ========================================================================= *)

let var_cfg_id (vid : BigZ.t) : BigZ.t = BigZ.add (BigZ.mul (z 2) vid) (z 1)
let tmp_cfg_id (tid : BigZ.t) : BigZ.t = BigZ.mul (z 2) tid

let rec z_gcd (a : BigZ.t) (b : BigZ.t) : BigZ.t =
  let a = BigZ.abs a and b = BigZ.abs b in
  if BigZ.equal b BigZ.zero then a else z_gcd b (BigZ.erem a b)

let av_join (v1 : abs_val) (v2 : abs_val) : abs_val =
  match v1, v2 with
  | AVBot, v | v, AVBot -> v
  | AVTop, _ | _, AVTop -> AVTop
  | AVFloat64, AVFloat64 -> AVFloat64
  | AVInt (l1, h1), AVInt (l2, h2) -> AVInt (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVUInt (l1, h1), AVUInt (l2, h2) -> AVUInt (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVI64 (l1, h1), AVI64 (l2, h2) -> AVI64 (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVU64 (l1, h1), AVU64 (l2, h2) -> AVU64 (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVPtr (b1, l1, h1, s1), AVPtr (b2, l2, h2, s2) ->
    if BigZ.equal b1 b2 && BigZ.equal s1 s2 then AVPtr (b1, BigZ.min l1 l2, BigZ.max h1 h2, s1)
    else
      let rem = BigZ.min (BigZ.sub s1 h1) (BigZ.sub s2 h2) in
      if BigZ.geq rem BigZ.zero then AVPtrBound (BigZ.min l1 l2, BigZ.max h1 h2, rem, z 1) else AVTop
  | AVPtr (_, l1, h1, s1), AVPtrBound (l2, h2, r2, _)
  | AVPtrBound (l2, h2, r2, _), AVPtr (_, l1, h1, s1) ->
    let rem = BigZ.min (BigZ.sub s1 h1) r2 in
    if BigZ.geq rem BigZ.zero then AVPtrBound (BigZ.min l1 l2, BigZ.max h1 h2, rem, z 1) else AVTop
  | AVPtrBound (l1, h1, r1, a1), AVPtrBound (l2, h2, r2, a2) ->
    let rem = BigZ.min r1 r2 and al = z_gcd a1 a2 in
    if BigZ.geq rem BigZ.zero && BigZ.gt al BigZ.zero then AVPtrBound (BigZ.min l1 l2, BigZ.max h1 h2, rem, al)
    else AVTop
  | _, _ -> AVTop

let av_widen (eva_hint : abs_val option) (thresholds : BigZ.t list) (old_v : abs_val) (new_v : abs_val) : abs_val =
  let j = av_join old_v new_v in
  if av_le j old_v then old_v
  else
    match eva_hint with
    | Some hv when av_le j hv -> hv
    | _ ->
      let wb lo hi old_lo old_hi =
        let lo' =
          if BigZ.lt lo old_lo then
            match List.filter (fun t -> BigZ.leq t lo) thresholds with
            | [] -> lo | h :: tl -> List.fold_left BigZ.max h tl
          else lo
        and hi' =
          if BigZ.gt hi old_hi then
            match List.filter (fun t -> BigZ.geq t hi) thresholds with
            | [] -> hi | h :: tl -> List.fold_left BigZ.min h tl
          else hi
        in
        (lo', hi')
      in
      (match old_v, j with
       | AVInt (ol, oh), AVInt (l, h) -> let (l', h') = wb l h ol oh in AVInt (l', h')
       | AVUInt (ol, oh), AVUInt (l, h) -> let (l', h') = wb l h ol oh in AVUInt (l', h')
       | AVI64 (ol, oh), AVI64 (l, h) -> let (l', h') = wb l h ol oh in AVI64 (l', h')
       | AVU64 (ol, oh), AVU64 (l, h) -> let (l', h') = wb l h ol oh in AVU64 (l', h')
       | _ -> j)

let ae_keys (ae : abs_env) : BigZ.t list =
  let seen = Hashtbl.create 16 in
  List.filter_map (fun (k, _) ->
    let ks = BigZ.to_string k in
    if Hashtbl.mem seen ks then None else (Hashtbl.replace seen ks (); Some k)
  ) ae

let ae_canonical (ae : abs_env) : abs_env = List.map (fun k -> (k, ae_get ae k)) (ae_keys ae)

let ae_join_map widen_hints (ae1 : abs_env) (ae2 : abs_env) : abs_env =
  List.filter_map (fun k ->
    let v1 = ae_get ae1 k and v2 = ae_get ae2 k in
    let v =
      match widen_hints with
      | None -> av_join v1 v2
      | Some (ht, th_tbl) ->
        let ks = BigZ.to_string k in
        let ths = Option.value ~default:[] (Hashtbl.find_opt th_tbl ks) in
        av_widen (Hashtbl.find_opt ht ks) ths v1 v2
    in
    match v with AVTop -> None | _ -> Some (k, v)
  ) (ae_keys (ae1 @ ae2))

let av_of_eva_bound_json ?(prefer_ptr = false) base_ids next_base slot_bases (bj : J.t) : (string * abs_val) option =
  let vname = JU.(bj |> member "var" |> to_string) in
  let kind = try JU.(bj |> member "kind" |> to_string) with _ -> "int" in
  let get_base_id bn =
    match Hashtbl.find_opt base_ids bn with
    | Some id -> id
    | None -> let id = z !next_base in incr next_base; Hashtbl.replace base_ids bn id; id
  in
  match kind with
  | "int" ->
    let mn = zs JU.(bj |> member "min" |> to_string) and mx = zs JU.(bj |> member "max" |> to_string) in
    let sg = try JU.(bj |> member "signed" |> to_bool) with _ -> true in
    let bits = try JU.(bj |> member "bits" |> to_int) with _ -> 32 in
    let av = if bits = 64 then (if sg then AVI64 (mn, mx) else AVU64 (mn, mx)) else (if sg then AVInt (mn, mx) else AVUInt (mn, mx)) in
    Some (vname, av)
  | "ptr" ->
    let bname = JU.(bj |> member "base" |> to_string) in
    let mn = zs JU.(bj |> member "min_off" |> to_string) and mx = zs JU.(bj |> member "max_off" |> to_string) in
    let bsz = zs JU.(bj |> member "buf_size" |> to_string) in
    let al = try zs JU.(bj |> member "align" |> to_string) with _ -> z 1 in
    if Hashtbl.mem slot_bases bname || (prefer_ptr && BigZ.equal mn mx) then
      Some (vname, AVPtr (get_base_id bname, mn, mx, bsz))
    else
      let rem = BigZ.sub bsz mx in
      if BigZ.geq rem BigZ.zero && BigZ.gt al BigZ.zero then Some (vname, AVPtrBound (mn, mx, rem, al))
      else Some (vname, AVPtr (get_base_id bname, mn, mx, bsz))
  | "ptr_bound" ->
    Some (vname, AVPtrBound (zs JU.(bj |> member "min_off" |> to_string),
                             zs JU.(bj |> member "max_off" |> to_string),
                             zs JU.(bj |> member "min_rem" |> to_string),
                             zs JU.(bj |> member "align" |> to_string)))
  | _ -> None

let find_comp_field (comps : comp_desc list) (cid : BigZ.t) (fid : BigZ.t) : (BigZ.t * btype) option =
  match List.find_opt (fun c -> BigZ.equal (cd_id c) cid) comps with
  | None -> None
  | Some c ->
    match List.find_opt (fun f -> BigZ.equal (fd_id f) fid) (cd_fields c) with
    | None -> None
    | Some f -> Some (fd_offset f, fd_type f)

let is_scalar_int_btype = function BTint (_, _, false) | BTlong (_, false) -> true | _ -> false
let is_cmp_op = function BEq | BNe | BLt | BGt | BLe | BGe -> true | _ -> false

let rec collect_callees_stmt id_to_name acc = function
  | KSSkip | KSBreak | KSContinue | KSAsm _ | KSGoto _ | KSReturn _ | KSSet _
  | KSAssign _ | KSVolatileLoad _ | KSVolatileStore _ -> ()
  | KSSeq (a, b) | KSLoop (a, b) | KSIf (_, a, b) ->
    collect_callees_stmt id_to_name acc a; collect_callees_stmt id_to_name acc b
  | KSSwitch (_, cs) -> List.iter (fun (_, b) -> collect_callees_stmt id_to_name acc b) cs
  | KSCall (_, KEVar (fid, _), _) ->
    Option.iter (fun nm -> Hashtbl.replace acc nm ()) (Hashtbl.find_opt id_to_name (BigZ.to_string fid))
  | KSCall _ -> ()

let topo_sort_fns id_to_name fn_list =
  let fn_tbl = Hashtbl.create 16 and state = Hashtbl.create 16 and order = ref [] in
  List.iter (fun (nm, kf) -> Hashtbl.replace fn_tbl nm kf) fn_list;
  let rec visit nm =
    if not (Hashtbl.mem state nm) then begin
      Hashtbl.replace state nm 1;
      Option.iter (fun kf ->
        let deps = Hashtbl.create 8 in
        collect_callees_stmt id_to_name deps (kf_body kf);
        Hashtbl.iter (fun dep () -> if Hashtbl.mem fn_tbl dep then visit dep) deps;
        order := (nm, kf) :: !order
      ) (Hashtbl.find_opt fn_tbl nm);
      Hashtbl.replace state nm 2
    end
  in
  List.iter (fun (nm, _) -> visit nm) fn_list;
  List.rev !order

type cfg_build_ctx = {
  tbl : id_tables;
  cil_md : cil_machdep;
  cil_comps : comp_desc list;
  global_mem : (string, BigZ.t * BigZ.t) Hashtbl.t;
  addr_taken_vars : (string, btype) Hashtbl.t;
  verified_callees : (string, callee_summary) Hashtbl.t;
  id_to_name : (string, string) Hashtbl.t;
  mutable next_pc : int;
  mutable next_fresh_tmp : int;
  mutable nodes : cfg_node list;
  loop_headers : (string, unit) Hashtbl.t;
  mutable unsupported : string option;
}

let alloc_pc ctx = let p = ctx.next_pc in ctx.next_pc <- p + 1; z p
let alloc_fresh_tmp ctx = let t = ctx.next_fresh_tmp in ctx.next_fresh_tmp <- t + 1; z t
let emit_node ctx pc ins = ctx.nodes <- Mk_cfg_node (pc, ins) :: ctx.nodes
let fail_cfg ctx msg = if ctx.unsupported = None then ctx.unsupported <- Some msg

let retype_ptr (e : clight_expr) (target_elem : btype) : clight_expr =
  let pt = BTpointer (target_elem, false) in
  match e with
  | KETemp (id, BTpointer (_, false)) -> KETemp (id, pt)
  | _ when btype_eqb (clight_typeof e) pt -> e
  | _ -> KECast (e, pt)

let ptr_to_u8p (e : clight_expr) : clight_expr = retype_ptr e (BTint (BI8, BUnsigned, false))

let add_byte_offset (base_ptr : clight_expr) (off : BigZ.t) (elem_ty : btype) : clight_expr =
  if BigZ.equal off BigZ.zero then retype_ptr base_ptr elem_ty
  else
    let i32s = BTint (BI32, BSigned, false) in
    let (step_ty, step_sz) =
      if BigZ.equal (BigZ.erem off (z 8)) BigZ.zero then (BTlong (BUnsigned, false), z 8)
      else if BigZ.equal (BigZ.erem off (z 4)) BigZ.zero then (BTint (BI32, BUnsigned, false), z 4)
      else if BigZ.equal (BigZ.erem off (z 2)) BigZ.zero then (BTint (BI16, BUnsigned, false), z 2)
      else (BTint (BI8, BUnsigned, false), z 1)
    in
    let advanced =
      KEBinop (BAdd, retype_ptr base_ptr step_ty, KEConstInt (BigZ.div off step_sz, i32s), BTpointer (step_ty, false))
    in
    retype_ptr advanced elem_ty

let rec lower_expr (ctx : cfg_build_ctx) (loads : (BigZ.t * clight_expr * btype) list ref) (e : clight_expr) : clight_expr =
  match e with
  | KEConstInt _ | KEConstLong _ | KEConstFloat64 (_, BTfloat (BF64, false)) -> e
  | KEConstFloat32 _ | KEConstFloat64 _ ->
    fail_cfg ctx "floating-point constant outside integer/pointer/float64 CertifiedEvaChecker fragment"; e
  | KETemp (tid, ty) -> KETemp (tmp_cfg_id tid, ty)
  | KEVar (vid, ty) ->
    let ks = BigZ.to_string vid in
    let in_mem = Hashtbl.mem ctx.addr_taken_vars ks || Hashtbl.mem ctx.global_mem ks in
    (match ty with
     | BTarray (et, _, false) ->
       if in_mem then KETemp (var_cfg_id vid, BTpointer (et, false))
       else (fail_cfg ctx "unknown array variable"; e)
     | BTstruct _ | BTunion _ ->
       if in_mem then KETemp (var_cfg_id vid, BTpointer (BTint (BI8, BUnsigned, false), false))
       else (fail_cfg ctx "non-local aggregate value"; e)
     | _ when in_mem && is_supported_mem_btype ty ->
       let t = alloc_fresh_tmp ctx in
       loads := (t, KETemp (var_cfg_id vid, BTpointer (ty, false)), ty) :: !loads;
       KETemp (t, ty)
     | _ -> KETemp (var_cfg_id vid, ty))
  | KEAddrof (inner, ptr_ty) ->
    (match lower_lval_addr ctx loads inner with
     | Some (addr_e, _) ->
       (match ptr_ty with BTpointer (et, false) -> retype_ptr addr_e et | _ -> addr_e)
     | None -> fail_cfg ctx "unsupported address-of expression"; e)
  | KEDeref (pe, elem_ty) ->
    if not (is_supported_mem_btype elem_ty) then (fail_cfg ctx "unsupported memory load element type"; e)
    else
      let kptr = lower_expr ctx loads pe and t = alloc_fresh_tmp ctx in
      loads := (t, kptr, elem_ty) :: !loads;
      KETemp (t, elem_ty)
  | KEField _ as fe ->
    (match lower_lval_addr ctx loads fe with
     | Some (addr_e, BTarray (et, _, false)) -> retype_ptr addr_e et
     | Some (addr_e, fty) when is_supported_mem_btype fty ->
       let t = alloc_fresh_tmp ctx in
       loads := (t, addr_e, fty) :: !loads;
       KETemp (t, fty)
     | _ -> fail_cfg ctx "unsupported struct field load"; e)
  | KEUnop (BAbsfloat, _, _) -> fail_cfg ctx "floating-point unary op"; e
  | KEUnop (op, a, ty) ->
    let ka = lower_expr ctx loads a in
    (match clight_typeof ka with
     | BTfloat (BF32, _) | BTfloat (_, true) -> fail_cfg ctx "floating-point unary op"
     | _ -> ());
    KEUnop (op, ka, ty)
  | KEBinop (op, a, b, ty) ->
    let ka = lower_expr ctx loads a and kb = lower_expr ctx loads b in
    let f64_op_ok = match op with
      | BAdd | BSub | BMul | BDiv | BEq | BNe | BLt | BLe | BGt | BGe -> true
      | _ -> false
    in
    (match clight_typeof ka, clight_typeof kb, ty with
     | BTfloat (BF64, false), BTfloat (BF64, false), (BTfloat (BF64, false) | BTint (BI32, BSigned, false)) when f64_op_ok -> ()
     | BTfloat _, _, _ | _, BTfloat _, _ | _, _, BTfloat _ -> fail_cfg ctx "floating-point binary op"
     | _ -> ());
    KEBinop (op, ka, kb, ty)
  | KECast (a, ty) ->
    let ka = lower_expr ctx loads a in
    let src_ty = clight_typeof ka in
    if btype_eqb src_ty ty then ka
    else
      (match src_ty, ty with
       | BTpointer (_, false), BTpointer (et, false) -> retype_ptr ka et
       | (BTfloat (BF64, false) | BTint (_, _, false) | BTlong (_, false)), BTfloat (BF64, false) -> KECast (ka, ty)
       | BTfloat _, _ | _, BTfloat _ -> fail_cfg ctx "floating-point cast"; KECast (ka, ty)
       | _, BTpointer (_, false) ->
         (match ka with
          | KEConstInt (v, _) | KEConstLong (v, _) when BigZ.equal v BigZ.zero -> KECast (ka, ty)
          | _ -> KECast (ka, ty))
       | _ ->
         (match ka, ty with
          | KEConstInt (v, _), BTint (_, _, false) -> KEConstInt (v, ty)
          | KEConstInt (v, _), BTlong (_, false) -> KEConstLong (v, ty)
          | _ -> KECast (ka, ty)))
  | KESizeof (at, ty) ->
    let sz = api_cil_sizeof ctx.cil_md ctx.cil_comps at in
    (match ty with BTlong (_, false) -> KEConstLong (sz, ty) | _ -> KEConstInt (sz, ty))
  | KEAlignof (at, ty) ->
    let al = api_cil_alignof ctx.cil_md ctx.cil_comps at in
    (match ty with BTlong (_, false) -> KEConstLong (al, ty) | _ -> KEConstInt (al, ty))

and lower_lval_addr ctx loads lv : (clight_expr * btype) option =
  match lv with
  | KEDeref (pe, ty) -> Some (lower_expr ctx loads pe, ty)
  | KEVar (vid, ty) ->
    let ks = BigZ.to_string vid in
    if Hashtbl.mem ctx.addr_taken_vars ks || Hashtbl.mem ctx.global_mem ks then
      let pt =
        match ty with
        | BTarray (et, _, false) -> BTpointer (et, false)
        | BTstruct _ | BTunion _ -> BTpointer (BTint (BI8, BUnsigned, false), false)
        | _ -> BTpointer (ty, false)
      in
      Some (KETemp (var_cfg_id vid, pt), ty)
    else None
  | KEField (base_lv, fid, fty) ->
    (match lower_lval_addr ctx loads base_lv with
     | Some (base_ptr, BTstruct (cid, false)) ->
       (match find_comp_field ctx.cil_comps cid fid with
        | Some (foff, fty_decl) ->
          let target_elem = match fty_decl with BTarray (et, _, false) -> et | _ -> fty in
          Some (add_byte_offset base_ptr foff target_elem, fty_decl)
        | None -> None)
     | _ -> None)
  | _ -> None

let emit_loads ctx start_pc loads =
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
  else
    match st, dst_ty with
    | BTpointer (_, false), BTpointer (et, false) -> retype_ptr e et
    | _, BTpointer (_, false) ->
      (match e with
       | KEConstInt (v, _) | KEConstLong (v, _) when BigZ.equal v BigZ.zero -> KECast (e, dst_ty)
       | _ -> e)
    | _ -> e

let rec lower_stmt ctx entry_pc next_pc break_pc cont_pc s : unit =
  if ctx.unsupported <> None then ()
  else
    match s with
    | KSSkip -> emit_node ctx entry_pc (CISkip next_pc)
    | KSSeq (a, b) ->
      let mid = alloc_pc ctx in
      lower_stmt ctx entry_pc mid break_pc cont_pc a;
      lower_stmt ctx mid next_pc break_pc cont_pc b
    | KSSet (tid, rhs) ->
      let loads = ref [] in
      let kr = lower_expr ctx loads rhs in
      let after = emit_loads ctx entry_pc !loads in
      emit_node ctx after (CISet (tmp_cfg_id tid, kr, next_pc))
    | KSAssign (KEVar (vid, ty), rhs)
      when not (Hashtbl.mem ctx.addr_taken_vars (BigZ.to_string vid))
        && not (Hashtbl.mem ctx.global_mem (BigZ.to_string vid)) ->
      let loads = ref [] in
      let kr = cast_if_needed (lower_expr ctx loads rhs) ty in
      let after = emit_loads ctx entry_pc !loads in
      emit_node ctx after (CISet (var_cfg_id vid, kr, next_pc))
    | KSAssign (lhs, rhs) ->
      let loads = ref [] in
      (match lower_lval_addr ctx loads lhs with
       | Some (addr_e, elem_ty) when is_supported_mem_btype elem_ty ->
         let kr = cast_if_needed (lower_expr ctx loads rhs) elem_ty in
         let after = emit_loads ctx entry_pc !loads in
         emit_node ctx after (CIStore (addr_e, kr, elem_ty, next_pc))
       | _ -> fail_cfg ctx "unsupported memory store target")
    | KSIf (cond, t_br, e_br) ->
      let loads = ref [] in
      let kc = lower_expr ctx loads cond in
      let br_pc = emit_loads ctx entry_pc !loads in
      let t_pc = alloc_pc ctx and f_pc = alloc_pc ctx in
      emit_branch ctx br_pc kc t_pc f_pc;
      lower_stmt ctx t_pc next_pc break_pc cont_pc t_br;
      lower_stmt ctx f_pc next_pc break_pc cont_pc e_br
    | KSLoop (body, inc) ->
      let hdr_pc = alloc_pc ctx in
      Hashtbl.replace ctx.loop_headers (BigZ.to_string hdr_pc) ();
      emit_node ctx entry_pc (CISkip hdr_pc);
      (match inc with
       | KSSkip -> lower_stmt ctx hdr_pc hdr_pc (Some next_pc) (Some hdr_pc) body
       | _ ->
         let inc_pc = alloc_pc ctx in
         lower_stmt ctx hdr_pc inc_pc (Some next_pc) (Some inc_pc) body;
         lower_stmt ctx inc_pc hdr_pc (Some next_pc) (Some hdr_pc) inc)
    | KSSwitch (scrut, raw_cases) ->
      let loads = ref [] in
      let kscrut = lower_expr ctx loads scrut in
      let sw_pc = emit_loads ctx entry_pc !loads in
      let case_arr = Array.of_list (List.map (fun (k_opt, body) -> (k_opt, body, alloc_pc ctx)) raw_cases) in
      let n = Array.length case_arr in
      let case_targets = ref [] and def_pc = ref next_pc in
      for i = 0 to n - 1 do
        let (k_opt, _, cpc) = case_arr.(i) in
        match k_opt with
        | Some k -> case_targets := (k, cpc) :: !case_targets
        | None -> def_pc := cpc
      done;
      emit_node ctx sw_pc (CISwitch (kscrut, List.rev !case_targets, !def_pc));
      for i = 0 to n - 1 do
        let (_, body, cpc) = case_arr.(i) in
        let fall_pc = if i + 1 < n then (let (_, _, npc) = case_arr.(i + 1) in npc) else next_pc in
        lower_stmt ctx cpc fall_pc (Some next_pc) cont_pc body
      done
    | KSBreak ->
      (match break_pc with Some bp -> emit_node ctx entry_pc (CISkip bp) | None -> fail_cfg ctx "break outside loop/switch")
    | KSContinue ->
      (match cont_pc with Some cp -> emit_node ctx entry_pc (CISkip cp) | None -> fail_cfg ctx "continue outside loop")
    | KSReturn None -> emit_node ctx entry_pc CIReturnVoid
    | KSReturn (Some e) ->
      let loads = ref [] in
      let ke = lower_expr ctx loads e in
      emit_node ctx (emit_loads ctx entry_pc !loads) (CIReturn ke)
    | KSCall (ret_opt, KEVar (fid, _), args) ->
      let callee_name = Option.value ~default:"" (Hashtbl.find_opt ctx.id_to_name (BigZ.to_string fid)) in
      let loads = ref [] in
      let kargs = List.map (lower_expr ctx loads) args in
      let after = emit_loads ctx entry_pc !loads in
      if callee_name = "putchar" && ret_opt = None then
        emit_node ctx after (CIExternPure (kargs, next_pc))
      else if Hashtbl.mem ctx.verified_callees callee_name then
        emit_node ctx after (CICall (Option.map tmp_cfg_id ret_opt, fid, kargs, next_pc))
      else
        fail_cfg ctx ("unverified callee: " ^ callee_name)
    | KSCall _ -> fail_cfg ctx "indirect function call"
    | KSVolatileLoad _ | KSVolatileStore _ -> fail_cfg ctx "volatile access"
    | KSAsm _ | KSGoto _ -> fail_cfg ctx "asm or goto statement"

and emit_branch ctx br_pc kc t_pc f_pc : unit =
  let is_branch_cmp_ty = function
    | BTint (_, _, false) | BTlong (_, false) | BTpointer (_, false) | BTfloat (BF64, false) -> true
    | _ -> false
  in
  match kc with
  | KEUnop (BNotbool, inner, _) -> emit_branch ctx br_pc inner f_pc t_pc
  | KEBinop (op, e1, e2, _)
    when is_cmp_op op && is_branch_cmp_ty (clight_typeof e1) && is_branch_cmp_ty (clight_typeof e2)
         && (match clight_typeof e1, clight_typeof e2 with
             | BTpointer _, _ | _, BTpointer _ -> op = BEq || op = BNe
             | _ -> true) ->
    emit_node ctx br_pc (CIBranchCmp (op, e1, e2, t_pc, f_pc))
  | _ -> emit_node ctx br_pc (CIBranchBool (kc, t_pc, f_pc))

let widen_int_av = function
  | AVUInt _ -> AVUInt (z 0, u32_max)
  | AVU64 _ -> AVU64 (z 0, u64_max)
  | AVInt (l, _) -> if BigZ.geq l BigZ.zero then AVInt (z 0, i32_max) else AVInt (i32_min, i32_max)
  | AVI64 (l, _) -> if BigZ.geq l BigZ.zero then AVI64 (z 0, i64_max) else AVI64 (i64_min, i64_max)
  | v -> v

let flow_slots_join ~(widen_mode : int) (old_fs : flow_slot list) (new_fs : flow_slot list) : flow_slot list =
  List.filter_map (fun s1 ->
    match lookup_flow_slot new_fs (fs_base s1) (fs_off s1) (fs_ty s1) with
    | None -> None
    | Some s2 ->
      let av_j = av_join (fs_av s1) (fs_av s2) in
      let alias = if fs_alias s1 = fs_alias s2 then fs_alias s1 else None in
      if widen_mode >= 2 && not (av_le av_j (fs_av s1)) then None
      else
        let av' = if widen_mode = 1 && not (av_le av_j (fs_av s1)) then widen_int_av av_j else av_j in
        Some (Mk_flow_slot (fs_base s1, fs_off s1, fs_ty s1, av', alias))
  ) old_fs

let can_refine_branch_cmp ae lhs rhs =
  let t1 = clight_typeof lhs and t2 = clight_typeof rhs in
  btype_eqb t1 t2 && is_int_btype t1 &&
  match t1 with
  | BTint ((BI8 | BI16 | BIBool), _, false) ->
    (match api_abs_eval_expr ae lhs with AVUInt (_, h1) -> BigZ.leq h1 i32_max | _ -> true) &&
    (match api_abs_eval_expr ae rhs with AVUInt (_, h2) -> BigZ.leq h2 i32_max | _ -> true)
  | _ -> true

let refine_bool_env ae cond op =
  match cond with
  | KETemp (tid, BTint (_, BSigned, false)) when BigZ.gt tid BigZ.zero ->
    ae_set ae tid (refine_av_cmp op (ae_get ae tid) (AVInt (z 0, z 0)))
  | KETemp (tid, BTint (_, BUnsigned, false)) when BigZ.gt tid BigZ.zero ->
    ae_set ae tid (refine_av_cmp op (ae_get ae tid) (AVUInt (z 0, z 0)))
  | KETemp (tid, BTlong (BSigned, false)) when BigZ.gt tid BigZ.zero ->
    ae_set ae tid (refine_av_cmp op (ae_get ae tid) (AVI64 (z 0, z 0)))
  | KETemp (tid, BTlong (BUnsigned, false)) when BigZ.gt tid BigZ.zero ->
    ae_set ae tid (refine_av_cmp op (ae_get ae tid) (AVU64 (z 0, z 0)))
  | _ -> ae

(* Untrusted worklist fixpoint solver to generate inv_map for Rocq checker *)
let compute_inv_map (entry_pc : BigZ.t) (entry_env : abs_env)
    (nodes : cfg_node list) (loop_headers : (string, unit) Hashtbl.t) (slots : mem_slot_inv list)
    (callees : callee_summary list) (eva_hints : (string, abs_val) Hashtbl.t) : inv_map =
  let node_tbl = Hashtbl.create 32 in
  List.iter (fun nd -> Hashtbl.replace node_tbl (BigZ.to_string (cn_pc nd)) nd) nodes;
  let inv_tbl : (string, BigZ.t * abs_env) Hashtbl.t = Hashtbl.create 32 in
  let visit_cnt : (string, int) Hashtbl.t = Hashtbl.create 32 in
  let th_tbl : (string, BigZ.t list) Hashtbl.t = Hashtbl.create 16 in
  let add_th vid v =
    let k = BigZ.to_string vid in
    let cur = Option.value ~default:[] (Hashtbl.find_opt th_tbl k) in
    if not (List.exists (BigZ.equal v) cur) then Hashtbl.replace th_tbl k (v :: cur)
  in
  let add_th_from_av vid = function
    | AVInt (l, h) | AVUInt (l, h) | AVI64 (l, h) | AVU64 (l, h) ->
      add_th vid l; add_th vid h; add_th vid (BigZ.sub l BigZ.one); add_th vid (BigZ.add h BigZ.one)
    | _ -> ()
  in
  let q = Queue.create () and in_q = Hashtbl.create 32 in
  let push_env dst ae =
    let k = BigZ.to_string dst and ae = ae_canonical ae in
    match Hashtbl.find_opt inv_tbl k with
    | None ->
      Hashtbl.replace inv_tbl k (dst, ae);
      if not (Hashtbl.mem in_q k) then (Hashtbl.replace in_q k (); Queue.add dst q)
    | Some (_, old_ae) ->
      if not (ae_le ae old_ae) then begin
        let vc = Option.value ~default:0 (Hashtbl.find_opt visit_cnt k) in
        Hashtbl.replace visit_cnt k (vc + 1);
        let is_hdr = Hashtbl.mem loop_headers k in
        let hints = if is_hdr && vc >= 2 then Some (eva_hints, th_tbl) else None in
        let merged = ae_join_map hints old_ae ae in
        let merged =
          if is_hdr && vc >= 16 then
            List.filter (fun (vk, vv) -> av_le vv (ae_get old_ae vk)) merged
          else if is_hdr && vc >= 8 then
            List.map (fun (vk, vv) ->
              if av_le vv (ae_get old_ae vk) then (vk, vv) else (vk, widen_int_av vv)
            ) merged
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
       | CISkip next | CIBoundsCheck (_, _, next) | CIStore (_, _, _, next) | CIExternPure (_, next) ->
         push_env next ae
       | CISet (dst, rhs, next) ->
         push_env next (ae_set ae dst (api_abs_eval_expr ae rhs))
       | CIBranchLt (vid, bound, t_next, f_next) ->
         let v = ae_get ae vid in
         push_env t_next (ae_set ae vid (refine_lt_true v bound));
         push_env f_next (ae_set ae vid (refine_lt_false v bound))
       | CIBranchCmp (op, lhs, rhs, t_next, f_next) ->
         (match lhs with KETemp (vid, _) -> add_th_from_av vid (api_abs_eval_expr ae rhs) | _ -> ());
         (match rhs with KETemp (vid, _) -> add_th_from_av vid (api_abs_eval_expr ae lhs) | _ -> ());
         let cr = can_refine_branch_cmp ae lhs rhs in
         push_env t_next (if cr then refine_env_cmp ae op lhs rhs else ae);
         push_env f_next (if cr then refine_env_cmp ae (negate_cmp_op op) lhs rhs else ae)
       | CIBranchBool (cond, t_next, f_next) ->
         push_env t_next (refine_bool_env ae cond BNe);
         push_env f_next (refine_bool_env ae cond BEq)
       | CISwitch (scrut, cases, def_pc) ->
         List.iter (fun (ck, t_pc) -> push_env t_pc (refine_switch_case ae scrut ck)) cases;
         push_env def_pc (refine_switch_default ae scrut cases)
       | CILoad (dst, ptr, elem_ty, next) ->
         push_env next (ae_set ae dst (abs_load_result_av slots (api_abs_eval_expr ae ptr) elem_ty))
       | CIAlloc (vid, bid, bsz, al, next) ->
         let av = if BigZ.gt bid BigZ.zero then AVPtr (bid, z 0, z 0, bsz) else AVPtrBound (z 0, z 0, bsz, al) in
         push_env next (ae_set ae vid av)
       | CICall (ret_opt, cid, _, next) ->
         (match lookup_callee_summary callees cid, ret_opt with
          | Some cs, Some d ->
            (match cs_ret_av cs with Some rav -> push_env next (ae_set ae d rav) | None -> push_env next ae)
          | _ -> push_env next ae)
       | CIReturn _ | CIReturnVoid -> ())
    | _ -> ()
  done;
  let bot_env = List.map (fun k -> (k, AVBot)) (ae_keys entry_env) in
  List.iter (fun nd ->
    let pc = cn_pc nd in
    let k = BigZ.to_string pc in
    if not (Hashtbl.mem inv_tbl k) then Hashtbl.replace inv_tbl k (pc, bot_env)
  ) nodes;
  Hashtbl.fold (fun _ (pc, ae) acc -> (pc, ae) :: acc) inv_tbl []

(* Flow-sensitive worklist solver matching CertifiedEvaFlowChecker transfer rules *)
let compute_flow_inv_map (entry_pc : BigZ.t) (entry_env : abs_env) (init_fslots : flow_slot list)
    (nodes : cfg_node list) (loop_headers : (string, unit) Hashtbl.t)
    (callees : callee_summary list) (eva_hints : (string, abs_val) Hashtbl.t) : flow_inv_map =
  let node_tbl = Hashtbl.create 32 in
  List.iter (fun nd -> Hashtbl.replace node_tbl (BigZ.to_string (cn_pc nd)) nd) nodes;
  let inv_tbl : (string, BigZ.t * abs_env * flow_slot list) Hashtbl.t = Hashtbl.create 32 in
  let visit_cnt : (string, int) Hashtbl.t = Hashtbl.create 32 in
  let th_tbl : (string, BigZ.t list) Hashtbl.t = Hashtbl.create 16 in
  let add_th vid v =
    let k = BigZ.to_string vid in
    let cur = Option.value ~default:[] (Hashtbl.find_opt th_tbl k) in
    if not (List.exists (BigZ.equal v) cur) then Hashtbl.replace th_tbl k (v :: cur)
  in
  let add_th_from_av vid = function
    | AVInt (l, h) | AVUInt (l, h) | AVI64 (l, h) | AVU64 (l, h) ->
      add_th vid l; add_th vid h; add_th vid (BigZ.sub l BigZ.one); add_th vid (BigZ.add h BigZ.one)
    | _ -> ()
  in
  let q = Queue.create () and in_q = Hashtbl.create 32 in
  let push_state dst ae fs =
    let k = BigZ.to_string dst and ae = ae_canonical ae in
    match Hashtbl.find_opt inv_tbl k with
    | None ->
      Hashtbl.replace inv_tbl k (dst, ae, fs);
      if not (Hashtbl.mem in_q k) then (Hashtbl.replace in_q k (); Queue.add dst q)
    | Some (_, old_ae, old_fs) ->
      if not (ae_le ae old_ae && flow_slots_le fs old_fs) then begin
        let vc = Option.value ~default:0 (Hashtbl.find_opt visit_cnt k) in
        Hashtbl.replace visit_cnt k (vc + 1);
        let is_hdr = Hashtbl.mem loop_headers k in
        let hints = if is_hdr && vc >= 2 then Some (eva_hints, th_tbl) else None in
        let merged_ae = ae_join_map hints old_ae ae in
        let merged_ae =
          if is_hdr && vc >= 16 then
            List.filter (fun (vk, vv) -> av_le vv (ae_get old_ae vk)) merged_ae
          else if is_hdr && vc >= 8 then
            List.map (fun (vk, vv) ->
              if av_le vv (ae_get old_ae vk) then (vk, vv) else (vk, widen_int_av vv)
            ) merged_ae
          else merged_ae
        in
        let widen_mode = if is_hdr && vc >= 16 then 2 else if is_hdr && vc >= 8 then 1 else 0 in
        let merged_fs = flow_slots_join ~widen_mode old_fs fs in
        if not (ae_le merged_ae old_ae && flow_slots_le merged_fs old_fs) then begin
          Hashtbl.replace inv_tbl k (dst, merged_ae, merged_fs);
          if not (Hashtbl.mem in_q k) then (Hashtbl.replace in_q k (); Queue.add dst q)
        end
      end
  in
  push_state entry_pc entry_env init_fslots;
  let steps = ref 0 in
  while not (Queue.is_empty q) && !steps < 5000 do
    incr steps;
    let pc = Queue.take q in
    let k = BigZ.to_string pc in
    Hashtbl.remove in_q k;
    match Hashtbl.find_opt inv_tbl k, Hashtbl.find_opt node_tbl k with
    | Some (_, ae, fs), Some nd ->
      (match cn_instr nd with
       | CISkip next | CIBoundsCheck (_, _, next) | CIExternPure (_, next) -> push_state next ae fs
       | CISet (dst, rhs, next) ->
         push_state next (ae_set ae dst (api_abs_eval_expr ae rhs)) (clear_flow_alias dst fs)
       | CIBranchLt (vid, bound, t_next, f_next) ->
         let v = ae_get ae vid in
         let ae_t = ae_set ae vid (refine_lt_true v bound) and ae_f = ae_set ae vid (refine_lt_false v bound) in
         push_state t_next ae_t (refine_flow_slots_from_env ae_t fs);
         push_state f_next ae_f (refine_flow_slots_from_env ae_f fs)
       | CIBranchCmp (op, lhs, rhs, t_next, f_next) ->
         (match lhs with KETemp (vid, _) -> add_th_from_av vid (api_abs_eval_expr ae rhs) | _ -> ());
         (match rhs with KETemp (vid, _) -> add_th_from_av vid (api_abs_eval_expr ae lhs) | _ -> ());
         let cr = can_refine_branch_cmp ae lhs rhs in
         let ae_t = if cr then refine_env_cmp ae op lhs rhs else ae in
         let ae_f = if cr then refine_env_cmp ae (negate_cmp_op op) lhs rhs else ae in
         push_state t_next ae_t (refine_flow_slots_from_env ae_t fs);
         push_state f_next ae_f (refine_flow_slots_from_env ae_f fs)
       | CIBranchBool (cond, t_next, f_next) ->
         let ae_t = refine_bool_env ae cond BNe and ae_f = refine_bool_env ae cond BEq in
         push_state t_next ae_t (refine_flow_slots_from_env ae_t fs);
         push_state f_next ae_f (refine_flow_slots_from_env ae_f fs)
       | CISwitch (scrut, cases, def_pc) ->
         List.iter (fun (ck, t_pc) ->
           let ae_k = refine_switch_case ae scrut ck in
           push_state t_pc ae_k (refine_flow_slots_from_env ae_k fs)
         ) cases;
         let ae_d = refine_switch_default ae scrut cases in
         push_state def_pc ae_d (refine_flow_slots_from_env ae_d fs)
       | CILoad (dst, ptr, elem_ty, next) ->
         let pav = api_abs_eval_expr ae ptr in
         push_state next (ae_set ae dst (flow_load_result_av fs pav elem_ty)) (record_flow_load_alias dst pav elem_ty fs)
       | CIStore (ptr, rhs, elem_ty, next) ->
         push_state next ae (update_flow_slots_by_store fs (api_abs_eval_expr ae ptr) (api_abs_eval_expr ae rhs) elem_ty)
       | CIAlloc (vid, bid, bsz, al, next) ->
         let av = if BigZ.gt bid BigZ.zero then AVPtr (bid, z 0, z 0, bsz) else AVPtrBound (z 0, z 0, bsz, al) in
         push_state next (ae_set ae vid av) (clear_flow_alias vid fs)
       | CICall (ret_opt, cid, _, next) ->
         (match lookup_callee_summary callees cid with
          | Some cs ->
            let fs_base = if cs_preserves_slots cs then fs else [] in
            (match ret_opt, cs_ret_av cs with
             | Some d, Some rav -> push_state next (ae_set ae d rav) (clear_flow_alias d fs_base)
             | _ -> push_state next ae fs_base)
          | None -> push_state next ae [])
       | CIReturn _ | CIReturnVoid -> ())
    | _ -> ()
  done;
  let bot_env = List.map (fun k -> (k, AVBot)) (ae_keys entry_env) in
  List.iter (fun nd ->
    let pc = cn_pc nd in
    let k = BigZ.to_string pc in
    if not (Hashtbl.mem inv_tbl k) then Hashtbl.replace inv_tbl k (pc, bot_env, [])
  ) nodes;
  Hashtbl.fold (fun _ (pc, ae, fs) acc -> (pc, (ae, fs)) :: acc) inv_tbl []

let rec collect_addr_taken_expr acc = function
  | KEAddrof (KEVar (vid, _), _) -> Hashtbl.replace acc (BigZ.to_string vid) ()
  | KEAddrof (KEField (base, _, _), _) -> collect_addr_taken_lval acc base
  | KEAddrof (e, _) | KEDeref (e, _) | KEUnop (_, e, _) | KECast (e, _) | KEField (e, _, _) ->
    collect_addr_taken_expr acc e
  | KEBinop (_, a, b, _) -> collect_addr_taken_expr acc a; collect_addr_taken_expr acc b
  | KEVar _ | KETemp _ | KEConstInt _ | KEConstLong _ | KEConstFloat32 _ | KEConstFloat64 _
  | KESizeof _ | KEAlignof _ -> ()

and collect_addr_taken_lval acc = function
  | KEVar (vid, _) -> Hashtbl.replace acc (BigZ.to_string vid) ()
  | KEField (base, _, _) -> collect_addr_taken_lval acc base
  | e -> collect_addr_taken_expr acc e

let rec collect_addr_taken_stmt acc = function
  | KSSkip | KSBreak | KSContinue | KSAsm _ | KSGoto _ | KSReturn None -> ()
  | KSReturn (Some e) | KSSet (_, e) -> collect_addr_taken_expr acc e
  | KSAssign (l, r) | KSVolatileStore (l, r, _) -> collect_addr_taken_expr acc l; collect_addr_taken_expr acc r
  | KSVolatileLoad (_, a, _) -> collect_addr_taken_expr acc a
  | KSSeq (a, b) | KSLoop (a, b) -> collect_addr_taken_stmt acc a; collect_addr_taken_stmt acc b
  | KSIf (c, t, e) -> collect_addr_taken_expr acc c; collect_addr_taken_stmt acc t; collect_addr_taken_stmt acc e
  | KSSwitch (e, cs) -> collect_addr_taken_expr acc e; List.iter (fun (_, b) -> collect_addr_taken_stmt acc b) cs
  | KSCall (_, f, args) -> collect_addr_taken_expr acc f; List.iter (collect_addr_taken_expr acc) args

let param_widening_candidates (slots_empty : bool) (pty : btype) (cur_av : abs_val) : abs_val list =
  let cands =
    match pty, cur_av with
    | BTint (BIBool, _, false), _ -> [ AVUInt (z 0, z 1) ]
    | BTint (BI8, BSigned, false), _ -> [ AVInt (i8_min, i8_max) ]
    | BTint (BI8, BUnsigned, false), _ -> [ AVUInt (z 0, u8_max) ]
    | BTint (BI16, BSigned, false), _ -> [ AVInt (i16_min, i16_max) ]
    | BTint (BI16, BUnsigned, false), _ -> [ AVUInt (z 0, u16_max) ]
    | BTint (BI32, BSigned, false), _ ->
      [ AVInt (i32_min, i32_max); AVInt (z 0, i32_max); AVInt (z 1, z 31); AVInt (z 0, z 31) ]
    | BTint (BI32, BUnsigned, false), _ ->
      [ AVUInt (z 0, u32_max); AVUInt (z 1, z 31); AVUInt (z 0, z 31) ]
    | BTlong (BSigned, false), _ ->
      [ AVI64 (i64_min, i64_max); AVI64 (z 0, i64_max); AVI64 (z 1, z 63); AVI64 (z 0, z 63) ]
    | BTlong (BUnsigned, false), _ ->
      [ AVU64 (z 0, u64_max); AVU64 (z 1, z 63); AVU64 (z 0, z 63) ]
    | BTpointer (et, false), AVPtrBound (_, _, rem, al) when slots_empty ->
      let eal = btype_elem_align et in
      let als =
        List.filter (fun a -> BigZ.gt a BigZ.zero && BigZ.equal (BigZ.erem al a) BigZ.zero) [ z 1; z 2; eal; z 4; al ]
      in
      let rems = List.filter (fun r -> BigZ.leq r rem) [ z 1; z 4; z 8; z 16; z 32; z 40; z 48; z 64; rem ] in
      List.concat_map (fun a -> List.map (fun r -> AVPtrBound (z 0, i32_max, r, a)) rems) als
    | BTpointer (et, false), AVPtr (_, l, h, sz) when slots_empty && BigZ.equal l h ->
      let rem = BigZ.sub sz h in
      let eal = btype_elem_align et in
      let als =
        List.filter (fun a -> BigZ.gt a BigZ.zero && BigZ.equal (BigZ.erem l a) BigZ.zero) [ z 1; z 2; eal; z 4; z 8 ]
      in
      let rems = List.filter (fun r -> BigZ.leq r rem) [ z 1; z 4; z 8; z 16; z 32; z 40; z 48; z 64; rem ] in
      List.concat_map (fun a -> List.map (fun r -> AVPtrBound (z 0, i32_max, r, a)) rems) als
    | _ -> []
  in
  List.filter (fun c -> av_le cur_av c && not (av_le c cur_av)) cands

let widen_entry_params (kfn : clight_function) (slots_empty : bool)
    (try_check : abs_env -> 'inv option) (entry_env0 : abs_env) (inv0 : 'inv) : abs_env * 'inv =
  List.fold_left (fun (cur_env, cur_inv) (pid, pty) ->
    let pcid = var_cfg_id pid in
    let cands = param_widening_candidates slots_empty pty (ae_get cur_env pcid) in
    let rec try_cands = function
      | [] -> (cur_env, cur_inv)
      | cand :: rest ->
        let env' = ae_set cur_env pcid cand in
        (match try_check env' with Some inv' -> (env', inv') | None -> try_cands rest)
    in
    try_cands cands
  ) (entry_env0, inv0) (kf_params kfn)

let refine_or_prune_slots (widen_full : bool) (nodes : cfg_node list) (inv : inv_map) (slots : mem_slot_inv list) : mem_slot_inv list =
  let widen_slot_av = function
    | AVInt (l, _) when BigZ.geq l BigZ.zero -> AVInt (z 0, i32_max)
    | AVUInt _ -> AVUInt (z 0, u32_max)
    | AVI64 (l, _) when BigZ.geq l BigZ.zero -> AVI64 (z 0, i64_max)
    | AVU64 _ -> AVU64 (z 0, u64_max)
    | v -> v
  in
  let adjust_slot s =
    List.fold_left (fun cur_opt nd ->
      match cur_opt, cn_instr nd, inv_lookup inv (cn_pc nd) with
      | Some (Mk_mem_slot (sb, soff, sty, sav) as cur), CIStore (ptr, rhs, et, _), Some ae ->
        let pav = api_abs_eval_expr ae ptr and rav = api_abs_eval_expr ae rhs in
        if slot_preserved_by_store pav rav et cur then Some cur
        else
          (match pav with
           | AVPtr (pb, pl, ph, _) when BigZ.equal pb sb && BigZ.equal pl soff && BigZ.equal ph soff && btype_eqb et sty ->
             let joined = av_join sav rav in
             let target = if widen_full then widen_slot_av joined else joined in
             if av_le target (av_of_loaded_btype sty) && not (av_le target sav) then
               Some (Mk_mem_slot (sb, soff, sty, target))
             else None
           | _ -> None)
      | _ -> cur_opt
    ) (Some s) nodes
  in
  List.filter_map adjust_slot slots

let run_certified_eva_module tbl (cil_md : cil_machdep) (cil_comps : comp_desc list)
    (cil_globals : global_var_desc list) (eva_invs : J.t list)
    (cl_fn_map : (string, clight_function) Hashtbl.t) : J.t list =
  let inv_by_fn = Hashtbl.create 16 in
  List.iter (fun inv_j -> Hashtbl.replace inv_by_fn JU.(inv_j |> member "function" |> to_string) inv_j) eva_invs;
  let id_to_name = Hashtbl.create 64 in
  Hashtbl.iter (fun nm id -> Hashtbl.replace id_to_name (BigZ.to_string id) nm) tbl.syms;
  let global_mem = Hashtbl.create 16 in
  List.iter (fun g ->
    let ty = gv_type g in
    let track =
      match ty with
      | BTarray (_, _, false) | BTstruct (_, false) | BTunion (_, false) -> true
      | _ -> is_supported_mem_btype ty
    in
    if track then begin
      let bsz = api_cil_sizeof cil_md cil_comps ty and al = api_cil_alignof cil_md cil_comps ty in
      if BigZ.gt bsz BigZ.zero && BigZ.gt al BigZ.zero then
        Hashtbl.replace global_mem (BigZ.to_string (gv_id g)) (bsz, al)
    end
  ) cil_globals;
  let fn_pairs =
    List.filter_map (fun inv_j ->
      let fn_name = JU.(inv_j |> member "function" |> to_string) in
      Option.map (fun kf -> (fn_name, kf)) (Hashtbl.find_opt cl_fn_map fn_name)
    ) eva_invs
  in
  let sorted_fns = topo_sort_fns id_to_name fn_pairs in
  let verified_callees : (string, callee_summary) Hashtbl.t = Hashtbl.create 16 in
  let verified_summaries_rev : callee_summary list ref = ref [] in
  let verified_flow_entries_rev : cfg_flow_module_entry list ref = ref [] in
  let results_by_fn : (string, J.t) Hashtbl.t = Hashtbl.create 16 in
  List.iter (fun (fn_name, kfn) ->
    let inv_j = Hashtbl.find inv_by_fn fn_name in
    let base_ids = Hashtbl.create 16 and next_base = ref 1 and slot_bases = Hashtbl.create 8 in
    let raw_slots = try JU.(inv_j |> member "entry_slots" |> to_list) with _ -> [] in
    List.iter (fun sj -> Hashtbl.replace slot_bases JU.(sj |> member "base" |> to_string) ()) raw_slots;
    let get_base_id bn =
      match Hashtbl.find_opt base_ids bn with
      | Some id -> id
      | None -> let id = z !next_base in incr next_base; Hashtbl.replace base_ids bn id; id
    in
    let slots : mem_slot_inv list =
      List.filter_map (fun sj ->
        let ty = btype_of_json tbl JU.(sj |> member "type") in
        let sg = JU.(sj |> member "signed" |> to_bool) and bits = JU.(sj |> member "bits" |> to_int) in
        let mn = zs JU.(sj |> member "min" |> to_string) and mx = zs JU.(sj |> member "max" |> to_string) in
        let av = if bits = 64 then (if sg then AVI64 (mn, mx) else AVU64 (mn, mx)) else (if sg then AVInt (mn, mx) else AVUInt (mn, mx)) in
        if is_supported_mem_btype ty then
          Some (Mk_mem_slot (get_base_id JU.(sj |> member "base" |> to_string), z JU.(sj |> member "offset" |> to_int), ty, av))
        else None
      ) raw_slots
    in
    let entry_bounds_raw =
      List.filter_map (av_of_eva_bound_json base_ids next_base slot_bases)
        (try JU.(inv_j |> member "entry_bounds" |> to_list) with _ -> [])
    in
    let eva_hints : (string, abs_val) Hashtbl.t = Hashtbl.create 32 in
    let add_hint vname av =
      let k = BigZ.to_string (var_cfg_id (sym_id tbl vname)) in
      match Hashtbl.find_opt eva_hints k with
      | None -> Hashtbl.replace eva_hints k av
      | Some old_av -> Hashtbl.replace eva_hints k (av_join old_av av)
    in
    List.iter (fun (vn, av) -> add_hint vn av) entry_bounds_raw;
    List.iter (fun sb ->
      List.iter (fun bj ->
        Option.iter (fun (vn, av) -> add_hint vn av) (av_of_eva_bound_json base_ids next_base slot_bases bj)
      ) (try JU.(sb |> member "bounds" |> to_list) with _ -> [])
    ) (try JU.(inv_j |> member "stmt_bounds" |> to_list) with _ -> []);
    let eva_vars_exported = Hashtbl.length eva_hints in
    let param_tys = Hashtbl.create 8 in
    List.iter (fun (pid, pty) -> Hashtbl.replace param_tys (BigZ.to_string pid) pty) (kf_params kfn);
    let float64_param_env : abs_env =
      List.filter_map (fun (pid, pty) ->
        match pty with BTfloat (BF64, false) -> Some (var_cfg_id pid, AVFloat64) | _ -> None
      ) (kf_params kfn)
    in
    let map_entry_bounds e_raw : abs_env =
      List.map (fun (vn, av) ->
        let pid = sym_id tbl vn in
        let av' =
          match av, Hashtbl.find_opt param_tys (BigZ.to_string pid) with
          | AVPtrBound (mn, mx, rem, al), Some (BTpointer (et, false)) ->
            let eal = api_cil_alignof cil_md cil_comps et in
            AVPtrBound (mn, mx, rem, if BigZ.gt eal BigZ.zero then z_gcd al eal else al)
          | _ -> av
        in
        (var_cfg_id pid, av')
      ) e_raw
    in
    let entry_env_globals : abs_env =
      Hashtbl.fold (fun ks (bsz, al) acc -> (var_cfg_id (zs ks), AVPtrBound (z 0, z 0, bsz, al)) :: acc) global_mem []
    in
    let entry_env = map_entry_bounds entry_bounds_raw @ float64_param_env @ entry_env_globals in
    let taken_set = Hashtbl.create 16 and addr_taken_vars = Hashtbl.create 16 and alloc_vars = ref [] in
    collect_addr_taken_stmt taken_set (kf_body kfn);
    List.iter (fun (vid, ty) ->
      let ks = BigZ.to_string vid in
      let needs_mem = match ty with BTarray _ | BTstruct _ | BTunion _ -> true | _ -> Hashtbl.mem taken_set ks in
      if needs_mem then (Hashtbl.replace addr_taken_vars ks ty; alloc_vars := (vid, ty) :: !alloc_vars)
    ) (kf_vars kfn);
    let ctx = {
      tbl; cil_md; cil_comps; global_mem; addr_taken_vars; verified_callees; id_to_name;
      next_pc = 0; next_fresh_tmp = 1000000; nodes = []; loop_headers = Hashtbl.create 16; unsupported = None;
    } in
    let entry_pc = alloc_pc ctx in
    let body_start_pc =
      List.fold_left (fun cur_pc (vid, ty) ->
        let bsz = api_cil_sizeof cil_md cil_comps ty and al = api_cil_alignof cil_md cil_comps ty in
        if BigZ.gt bsz BigZ.zero && BigZ.gt al BigZ.zero then begin
          let nxt = alloc_pc ctx in
          let bid = match ty with BTstruct _ | BTunion _ -> let b = z !next_base in incr next_base; b | _ -> z 0 in
          emit_node ctx cur_pc (CIAlloc (var_cfg_id vid, bid, bsz, al, nxt));
          nxt
        end else (fail_cfg ctx "zero-size stack local"; cur_pc)
      ) entry_pc (List.rev !alloc_vars)
    in
    let exit_pc = alloc_pc ctx in
    lower_stmt ctx body_start_pc exit_pc None None (api_norm_clight_body (kf_body kfn));
    emit_node ctx exit_pc CIReturnVoid;
    let nodes = List.rev ctx.nodes in
    match ctx.unsupported with
    | Some reason ->
      Hashtbl.replace results_by_fn fn_name (`Assoc [
        ("function", `String fn_name); ("status", `String "outside_fragment");
        ("reason", `String reason); ("eva_vars_exported", `Int eva_vars_exported);
      ])
    | None ->
      let callees_list = !verified_summaries_rev in
      let build_entry_env_for_slots ?(prefer_ptr = false) active_slot_bases =
        let b_ids = Hashtbl.create 16 and nb = ref 1 in
        let e_raw =
          List.filter_map (av_of_eva_bound_json ~prefer_ptr b_ids nb active_slot_bases)
            (try JU.(inv_j |> member "entry_bounds" |> to_list) with _ -> [])
        in
        map_entry_bounds e_raw @ float64_param_env @ entry_env_globals
      in
      let fslots_of_mem ms = List.map (fun (Mk_mem_slot (b, o, ty, av)) -> Mk_flow_slot (b, o, ty, av, None)) ms in
      let rec try_with_slots rounds cur_env cur_slots =
        let cfg_c = Mk_cfg_func (entry_pc, cur_env, nodes) in
        let inv_c = compute_inv_map entry_pc cur_env nodes ctx.loop_headers cur_slots callees_list eva_hints in
        match api_check_cfg_fixpoint_ext cfg_c cur_slots callees_list inv_c with
        | VOk () -> Ok (cur_env, cur_slots, inv_c)
        | VErr err ->
          if rounds > 0 && cur_slots <> [] then
            let next_slots = refine_or_prune_slots (rounds <= 2) nodes inv_c cur_slots in
            if next_slots <> cur_slots then try_with_slots (rounds - 1) cur_env next_slots
            else Error err
          else Error err
      in
      let try_flow cur_env cur_fslots =
        let cfg_c = Mk_cfg_func (entry_pc, cur_env, nodes) in
        let finv = compute_flow_inv_map entry_pc cur_env cur_fslots nodes ctx.loop_headers callees_list eva_hints in
        match api_check_cfg_fixpoint_flow cfg_c cur_fslots callees_list finv with
        | VOk () -> Ok (cur_env, cur_fslots, finv)
        | VErr err -> Error err
      in
      let widen_static cur_slots cur_env cur_inv =
        widen_entry_params kfn (cur_slots = []) (fun env' ->
          let inv' = compute_inv_map entry_pc env' nodes ctx.loop_headers cur_slots callees_list eva_hints in
          match api_check_cfg_fixpoint_ext (Mk_cfg_func (entry_pc, env', nodes)) cur_slots callees_list inv' with
          | VOk () -> Some inv' | VErr _ -> None
        ) cur_env cur_inv
      in
      let widen_flow cur_fslots cur_env cur_finv =
        widen_entry_params kfn (cur_fslots = []) (fun env' ->
          let finv' = compute_flow_inv_map entry_pc env' cur_fslots nodes ctx.loop_headers callees_list eva_hints in
          match api_check_cfg_fixpoint_flow (Mk_cfg_func (entry_pc, env', nodes)) cur_fslots callees_list finv' with
          | VOk () -> Some finv' | VErr _ -> None
        ) cur_env cur_finv
      in
      let check_res =
        match try_with_slots 4 entry_env slots with
        | Ok (ok_env, ok_slots, ok_inv) ->
          let (w_env, w_inv) = widen_static ok_slots ok_env ok_inv in
          let fslots = fslots_of_mem ok_slots in
          let finv = List.map (fun (pc, ae) -> (pc, (ae, fslots))) w_inv in
          (match api_check_cfg_fixpoint_flow (Mk_cfg_func (entry_pc, w_env, nodes)) fslots callees_list finv with
           | VOk () -> Ok (w_env, fslots, finv, false)
           | VErr _ ->
             (match try_flow w_env fslots with
              | Ok (e, fs, fi) -> Ok (e, fs, fi, true)
              | Error _ -> Ok (w_env, fslots, finv, false)))
        | Error first_err ->
          let empty_sb = Hashtbl.create 1 in
          let try_noslots prefer_ptr =
            let env_ns = build_entry_env_for_slots ~prefer_ptr empty_sb in
            match try_with_slots 0 env_ns [] with
            | Ok (ok_env, _, ok_inv) ->
              let (w_env, w_inv) = widen_static [] ok_env ok_inv in
              Some (w_env, [], List.map (fun (pc, ae) -> (pc, (ae, []))) w_inv, false)
            | Error _ -> None
          in
          (match (if slots <> [] then try_noslots false else None) with
           | Some r -> Ok r
           | None ->
             (match try_noslots true with
              | Some r -> Ok r
              | None ->
                let init_fslots = fslots_of_mem slots in
                (match (if init_fslots <> [] then try_flow entry_env init_fslots else Error first_err) with
                 | Ok (ok_env, ok_fslots, ok_finv) ->
                   let (w_env, w_finv) = widen_flow ok_fslots ok_env ok_finv in
                   Ok (w_env, ok_fslots, w_finv, true)
                 | Error _ -> Error first_err)))
      in
      match check_res with
      | Ok (final_env, final_fslots, final_finv, used_flow) ->
        let final_cfg = Mk_cfg_func (entry_pc, final_env, nodes) in
        let ret_av_opt =
          List.fold_left (fun acc nd ->
            match cn_instr nd with
            | CIReturn expr ->
              (match flow_inv_lookup final_finv (cn_pc nd) with
               | Some (ae, _) ->
                 let v = api_abs_eval_expr ae expr in
                 (match acc with None -> Some v | Some v0 -> Some (av_join v0 v))
               | None -> acc)
            | _ -> acc
          ) None nodes
        in
        let param_cfg_ids = List.map (fun (pid, _) -> var_cfg_id pid) (kf_params kfn) in
        let param_reqs = List.map (fun pcid -> ae_get final_env pcid) param_cfg_ids in
        let pres = cfg_is_slot_preserving callees_list nodes in
        let fid = sym_id tbl fn_name in
        let summary = Mk_callee_summary (fid, param_reqs, ret_av_opt, pres) in
        let flow_entry = Mk_cfg_flow_mod_entry (fid, param_cfg_ids, final_cfg, final_fslots, final_finv, summary) in
        let mod_ok =
          match api_check_cfg_module_flow (List.rev (flow_entry :: !verified_flow_entries_rev)) with
          | VOk () -> true | VErr _ -> false
        in
        if mod_ok then begin
          Hashtbl.replace verified_callees fn_name summary;
          verified_summaries_rev := summary :: !verified_summaries_rev;
          verified_flow_entries_rev := flow_entry :: !verified_flow_entries_rev
        end;
        Hashtbl.replace results_by_fn fn_name (`Assoc [
          ("function", `String fn_name); ("status", `String "certified");
          ("cfg_nodes", `Int (List.length nodes)); ("mem_slots", `Int (List.length final_fslots));
          ("flow_sensitive_slots", `Bool used_flow);
          ("module_dag_verified", `Bool mod_ok); ("eva_vars_exported", `Int eva_vars_exported);
        ])
      | Error err ->
        Hashtbl.replace results_by_fn fn_name (`Assoc [
          ("function", `String fn_name); ("status", `String "outside_fragment");
          ("reason", `String (Printf.sprintf "non-relational CertifiedEvaChecker check declined (%s code=%d detail=%d)"
            (error_name err) (BigZ.to_int (api_error_code err)) (BigZ.to_int (api_error_detail err))));
          ("cfg_nodes", `Int (List.length nodes)); ("eva_vars_exported", `Int eva_vars_exported);
        ])
  ) sorted_fns;
  List.filter_map (fun inv_j -> Hashtbl.find_opt results_by_fn JU.(inv_j |> member "function" |> to_string)) eva_invs

(* ========================================================================= *)
(* Main CLI driver                                                           *)
(* ========================================================================= *)

let read_all path =
  let ic = open_in_bin path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic;
  s

let sym_sig_of_json tbl (j : J.t) : sym_sig =
  Mk_sym_sig (
    sym_id tbl JU.(j |> member "name" |> to_string),
    JU.(j |> member "is_func" |> to_bool),
    btype_of_json tbl JU.(j |> member "type"),
    (try JU.(j |> member "readonly" |> to_bool) with _ -> false),
    (try JU.(j |> member "volatile" |> to_bool) with _ -> false)
  )

let sym_sig_of_cl_extern tbl (ex : P.cl_extern) : sym_sig =
  Mk_sym_sig (sym_id tbl ex.P.ce_name, ex.P.ce_is_func, btype_of_cl tbl ex.P.ce_type, ex.P.ce_readonly, ex.P.ce_volatile)

let align_vars cil_vs cl_vs =
  let tbl_v = Hashtbl.create 16 in
  List.iter (fun (id, ty) -> Hashtbl.replace tbl_v id ty) cl_vs;
  let matched =
    List.filter_map (fun (id, _) ->
      match Hashtbl.find_opt tbl_v id with Some ty -> Hashtbl.remove tbl_v id; Some (id, ty) | None -> None
    ) cil_vs
  in
  matched @ Hashtbl.fold (fun id ty acc -> (id, ty) :: acc) tbl_v []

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
    String.for_all (fun c -> c >= '0' && c <= '9') (String.sub nm 1 (String.length nm - 1))
  in
  let cil_comp_jsons = JU.(cil_json |> member "composites" |> to_list) in
  let cil_comps = List.map (comp_of_json tbl) cil_comp_jsons in
  let cil_anon_sigs =
    List.filter_map (fun cj ->
      let nm = JU.(cj |> member "name" |> to_string) in
      if not (is_cil_anon nm) then None
      else
        let flds = List.map (fun fj -> (JU.(fj |> member "name" |> to_string), JU.(fj |> member "offset" |> to_int))) JU.(cj |> member "fields" |> to_list) in
        Some (nm, (JU.(cj |> member "is_struct" |> to_bool), JU.(cj |> member "sizeof" |> to_int), JU.(cj |> member "alignof" |> to_int), flds))
    ) cil_comp_jsons
  in
  let used_cil_anons = Hashtbl.create 8 in
  List.iter (fun (c : P.cl_comp) ->
    if is_cl_anon c.P.cc_name then begin
      let cl_sig = (c.P.cc_is_struct, c.P.cc_sizeof, c.P.cc_alignof, List.map (fun f -> (f.P.cf_name, f.P.cf_offset)) c.P.cc_fields) in
      match List.filter (fun (cnm, csig) -> csig = cl_sig && not (Hashtbl.mem used_cil_anons cnm)) cil_anon_sigs with
      | [ (cnm, _) ] ->
        Hashtbl.replace used_cil_anons cnm true;
        (* Alias Clight anonymous tag to canonical CIL comp_id without polluting canonical_comps bijection. *)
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
      match Hashtbl.find_opt cl_comp_map cid with Some cc -> Hashtbl.remove cl_comp_map cid; Some cc | None -> None
    ) cil_comps
  in
  let cl_comps_aligned = matched_comps @ List.filter (fun c -> Hashtbl.mem cl_comp_map (cd_id c)) cl_comps in
  let cil_globals = List.map (global_of_json tbl) JU.(cil_json |> member "globals" |> to_list) in
  let cl_globals = List.map (global_of_cl tbl) cl_prog_raw.P.pr_globals in
  let cil_fn_pairs =
    List.map (fun fj ->
      let name = JU.(fj |> member "name" |> to_string) in
      let ret = btype_of_json tbl JU.(fj |> member "return_type") in
      let params = List.map (fun pj -> (sym_id tbl JU.(pj |> member "name" |> to_string), btype_of_json tbl JU.(pj |> member "type"))) JU.(fj |> member "params" |> to_list) in
      let user_locals =
        List.filter_map (fun lj ->
          let nm = JU.(lj |> member "name" |> to_string) in
          if JU.(lj |> member "temp" |> to_bool) || nm = "__retres" then None
          else Some (sym_id tbl nm, btype_of_json tbl JU.(lj |> member "type"))
        ) JU.(fj |> member "locals" |> to_list)
      in
      (name, Mk_cil_function (sym_id tbl name, ret, params, user_locals, cil_stmt_of_json tbl JU.(fj |> member "body")))
    ) JU.(cil_json |> member "functions" |> to_list)
  in
  let cl_fn_map = Hashtbl.create 16 and cl_fn_order = ref [] in
  List.iter (fun f ->
    let kf = Mk_clight_function (
      sym_id tbl f.P.fn_name, btype_of_cl tbl f.P.fn_return,
      List.map (fun (nm, ty) -> (sym_id tbl nm, btype_of_cl tbl ty)) f.P.fn_params,
      List.map (fun (nm, ty) -> (sym_id tbl nm, btype_of_cl tbl ty)) f.P.fn_vars,
      List.map (fun (k, ty) -> (z k, btype_of_cl tbl ty)) f.P.fn_temps,
      kstmt_of_cl tbl f.P.fn_body
    ) in
    Hashtbl.replace cl_fn_map f.P.fn_name kf;
    cl_fn_order := f.P.fn_name :: !cl_fn_order
  ) cl_prog_raw.P.pr_functions;
  let matched_fn_names = Hashtbl.create 16 in
  let cl_fns_matched =
    List.filter_map (fun (nm, cf) ->
      match Hashtbl.find_opt cl_fn_map nm with
      | None -> None
      | Some (Mk_clight_function (id, ret, ps, vs, ts, body)) ->
        Hashtbl.replace matched_fn_names nm true;
        let kf' = Mk_clight_function (id, ret, ps, align_vars (cf_vars cf) vs, ts, body) in
        Hashtbl.replace cl_fn_map nm kf';
        Some kf'
    ) cil_fn_pairs
  in
  let extra_cl_fn_names = List.filter (fun nm -> not (Hashtbl.mem matched_fn_names nm)) (List.rev !cl_fn_order) in
  let cl_fns_aligned = cl_fns_matched @ List.filter_map (Hashtbl.find_opt cl_fn_map) extra_cl_fn_names in
  let cl_glob_map = Hashtbl.create 16 in
  List.iter (fun g -> Hashtbl.replace cl_glob_map (gv_id g) g) cl_globals;
  let cl_globals_matched =
    List.filter_map (fun g ->
      let gid = gv_id g in
      match Hashtbl.find_opt cl_glob_map gid with Some cg -> Hashtbl.remove cl_glob_map gid; Some cg | None -> None
    ) cil_globals
  in
  let cl_globals_aligned = cl_globals_matched @ List.filter (fun g -> Hashtbl.mem cl_glob_map (gv_id g)) cl_globals in
  let main_id = sym_id tbl "main" in
  let cil_prog = Mk_cil_program (cil_md, cil_comps, cil_globals, List.map Stdlib.snd cil_fn_pairs, main_id) in
  let cl_prog = Mk_clight_program (target_cfg, cl_comps_aligned, cl_globals_aligned, cl_fns_aligned, main_id) in
  let cil_exports = match JU.(cil_json |> member "exports") with `List xs -> List.map (sym_sig_of_json tbl) xs | _ -> [] in
  let cil_imports = match JU.(cil_json |> member "imports") with `List xs -> List.map (sym_sig_of_json tbl) xs | _ -> [] in
  let defined_ids = Hashtbl.create 32 and cil_imp_ids = Hashtbl.create 16 in
  List.iter (fun (_, cf) -> Hashtbl.replace defined_ids (BigZ.to_string (cf_id cf)) ()) cil_fn_pairs;
  List.iter (fun g -> Hashtbl.replace defined_ids (BigZ.to_string (gv_id g)) ()) cil_globals;
  List.iter (fun s -> Hashtbl.replace cil_imp_ids (BigZ.to_string (ss_id s)) ()) cil_imports;
  let cl_extra_imports =
    List.filter_map (fun ex ->
      let s = sym_sig_of_cl_extern tbl ex in
      let ks = BigZ.to_string (ss_id s) in
      if Hashtbl.mem defined_ids ks || Hashtbl.mem cil_imp_ids ks then None else Some s
    ) cl_prog_raw.P.pr_externs
  in
  {
    pt_cil_md = cil_md; pt_cil_comps = cil_comps; pt_cl_comps_aligned = cl_comps_aligned;
    pt_cil_globals = cil_globals; pt_cil_fn_pairs = cil_fn_pairs; pt_cl_fn_map = cl_fn_map;
    pt_extra_cl_fn_names = extra_cl_fn_names; pt_cil_prog = cil_prog; pt_cl_prog = cl_prog;
    pt_exports = cil_exports; pt_imports = cil_imports @ cl_extra_imports;
    pt_hazard_opt = List.find_map (fun (_, cf) -> find_side_effect_hazard (cf_body cf)) cil_fn_pairs;
  }

let tu_id_tables_of_unit (sym_id_to_name : (string, string) Hashtbl.t)
    (comp_id_to_name : (string, string) Hashtbl.t) (u : tu_unit) : id_binding list * id_binding list =
  let collect_bindings id_map ids =
    let seen = Hashtbl.create 16 in
    List.filter_map (fun id ->
      let ks = BigZ.to_string id in
      if Hashtbl.mem seen ks then None
      else begin
        Hashtbl.replace seen ks ();
        Option.map (fun nm -> Mk_id_binding (name_to_zlist nm, id)) (Hashtbl.find_opt id_map ks)
      end
    ) ids
    |> List.sort (fun a b -> BigZ.compare (ib_id a) (ib_id b))
  in
  let sym_ids =
    List.map ss_id (tu_exports u) @ List.map ss_id (tu_imports u) @
    List.map cf_id (cp_functions (tu_cil u)) @ List.map kf_id (kp_functions (tu_clight u)) @
    List.map gv_id (cp_globals (tu_cil u)) @ List.map gv_id (kp_globals (tu_clight u)) @
    [ cp_main (tu_cil u); kp_main (tu_clight u) ]
  in
  let comp_ids =
    List.map cd_id (cp_composites (tu_cil u)) @ List.map cd_id (kp_composites (tu_clight u))
  in
  (collect_bindings sym_id_to_name sym_ids, collect_bindings comp_id_to_name comp_ids)

let parse_id_bindings_json (j : J.t) : id_binding list =
  List.map (fun entry ->
    let nm = JU.(entry |> member "name" |> to_string) in
    let id = z JU.(entry |> member "id" |> to_int) in
    Mk_id_binding (name_to_zlist nm, id)
  ) (JU.to_list j)

let build_fn_verdicts ?(tu_prefix = "") (pt : prepared_tu) : J.t list =
  let label nm = if tu_prefix = "" then nm else tu_prefix ^ "::" ^ nm in
  (List.map (fun (nm, cf) ->
    match Hashtbl.find_opt pt.pt_cl_fn_map nm with
    | None -> `Assoc [ ("function", `String (label nm)); ("status", `String "error"); ("error_kind", `String "ControlFlowMismatch") ]
    | Some kf ->
      (match api_validate_function cf kf with
       | VOk () -> `Assoc [ ("function", `String (label nm)); ("status", `String "ok") ]
       | VErr err ->
         `Assoc [
           ("function", `String (label nm)); ("status", `String "error");
           ("error_kind", `String (error_name err));
           ("error_code", `Int (BigZ.to_int (api_error_code err)));
           ("error_detail", `Int (BigZ.to_int (api_error_detail err)));
         ])
  ) pt.pt_cil_fn_pairs)
  @ List.map (fun nm ->
    `Assoc [ ("function", `String (label nm)); ("status", `String "error"); ("error_kind", `String "ControlFlowMismatch") ]
  ) pt.pt_extra_cl_fn_names

let split_tu_pair (spec : string) : string * string =
  match String.index_opt spec ':' with
  | None -> failwith ("--tu expects <cil.json>:<file.light.c>, got: " ^ spec)
  | Some idx -> (String.sub spec 0 idx, String.sub spec (idx + 1) (String.length spec - idx - 1))

let () =
  let cil_path = ref "" and clight_path = ref "" and multi_tu = ref false in
  let tu_specs_rev = ref [] and combined_cil_path = ref "" and sym_table_path = ref "" in
  let target = ref "x86_64-linux" and out_path = ref "" and cert_eva = ref false in
  let args = Sys.argv and i = ref 1 in
  while !i < Array.length args do
    (match args.(!i) with
     | "--cil" -> incr i; cil_path := args.(!i)
     | "--clight" -> incr i; clight_path := args.(!i)
     | "--multi-tu" -> multi_tu := true
     | "--tu" -> incr i; tu_specs_rev := args.(!i) :: !tu_specs_rev
     | "--combined-cil" -> incr i; combined_cil_path := args.(!i)
     | "--symbol-table" -> incr i; sym_table_path := args.(!i)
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
    if !out_path <> "" then (let oc = open_out_bin !out_path in output_string oc out_str; close_out oc)
    else print_string out_str;
    if status_s = "ok" then exit 0 else exit 1
  in
  let emit_parse_error mode msg =
    emit_verdict (`Assoc [
      ("status", `String "error"); ("mode", `String mode); ("target", `String !target);
      ("machdep_check", `String "error"); ("composite_env_check", `String "error");
      ("program_validation", `String "error"); ("error_kind", `String "ParseClightError");
      ("parser_error", `String msg);
    ]) "error"
  in
  if !multi_tu then begin
    let tu_specs = List.rev !tu_specs_rev in
    if tu_specs = [] then (prerr_endline "Usage: cil_clight_validator --multi-tu --tu <cil.json>:<tu.light.c> ... [--symbol-table <tbl.json>] [--combined-cil <all.json>] [--target ...] [--cert-eva] [--out verdict.json]"; exit 2);
    let prepared =
      try
        List.mapi (fun idx spec ->
          let (cpath, kpath) = split_tu_pair spec in
          let pt = prepare_tu tbl target_cfg ptr64 char_signed (J.from_file cpath) (read_all kpath) in
          let u = Mk_tu_unit (z (idx + 1), pt.pt_cil_prog, pt.pt_cl_prog, pt.pt_exports, pt.pt_imports) in
          (idx + 1, Filename.basename kpath, pt, u)
        ) tu_specs
      with Failure msg when String.starts_with ~prefix:"parse_clight:" msg -> emit_parse_error "multi_tu" msg
    in
    let tu_units = List.map (fun (_, _, _, u) -> u) prepared in
    let sym_id_to_name = Hashtbl.create 64 and comp_id_to_name = Hashtbl.create 16 in
    Hashtbl.iter (fun nm id -> Hashtbl.replace sym_id_to_name (BigZ.to_string id) nm) tbl.syms;
    Hashtbl.iter (fun nm id -> Hashtbl.replace comp_id_to_name (BigZ.to_string id) nm) tbl.canonical_comps;
    let exported_ids = Hashtbl.create 32 in
    List.iter (fun (_, _, pt, _) ->
      List.iter (fun s -> Hashtbl.replace exported_ids (BigZ.to_string (ss_id s)) ()) pt.pt_exports
    ) prepared;
    let (global_syms, global_comps) =
      if !sym_table_path <> "" then
        let sj = J.from_file !sym_table_path in
        let gs =
          match JU.(sj |> member "global_syms") with
          | `Null -> bindings_of_hashtbl tbl.syms
          | j -> parse_id_bindings_json j
        in
        let gc =
          match JU.(sj |> member "global_comps") with
          | `Null -> bindings_of_hashtbl tbl.canonical_comps
          | j -> parse_id_bindings_json j
        in
        (gs, gc)
      else
        (bindings_of_hashtbl tbl.syms, bindings_of_hashtbl tbl.canonical_comps)
    in
    let tu_tbl_pairs = List.map (tu_id_tables_of_unit sym_id_to_name comp_id_to_name) tu_units in
    let tu_sym_tbls = List.map Stdlib.fst tu_tbl_pairs and tu_comp_tbls = List.map Stdlib.snd tu_tbl_pairs in
    let active_extern_specs, active_extern_labels =
      List.filter_map (fun (nm, ty, eff, desc) ->
        match Hashtbl.find_opt tbl.syms nm with
        | Some sid when not (Hashtbl.mem exported_ids (BigZ.to_string sid)) ->
          Some (Mk_extern_spec (name_to_zlist nm, Mk_sym_sig (sid, true, ty, false, false), eff, true), desc)
        | _ -> None
      ) (audited_extern_catalogue ptr64 char_signed)
      |> List.split
    in
    let hazard_opt = List.find_map (fun (_, _, pt, _) -> pt.pt_hazard_opt) prepared in
    let md_ok = List.for_all (fun (_, _, pt, _) -> match api_check_machdep pt.pt_cil_md target_cfg with VOk () -> true | VErr _ -> false) prepared in
    let comp_ok = List.for_all (fun (_, _, pt, _) -> match api_check_composite_env pt.pt_cil_comps pt.pt_cl_comps_aligned with VOk () -> true | VErr _ -> false) prepared in
    let multi_res =
      match hazard_opt with
      | Some hz -> api_validate_expr [] hz (KEConstInt (z 0, BTint (BI32, BSigned, false)))
      | None -> api_validate_multi_tu_checked global_syms global_comps tu_sym_tbls tu_comp_tbls active_extern_specs tu_units
    in
    let per_tu_json =
      List.map (fun (idx, tu_name, pt, _) ->
        let tu_prog_ok = match api_validate_program pt.pt_cil_prog pt.pt_cl_prog with VOk () -> "ok" | VErr _ -> "error" in
        `Assoc [
          ("tu_index", `Int idx); ("tu_name", `String tu_name); ("per_tu_status", `String tu_prog_ok);
          ("composites_checked", `Int (List.length pt.pt_cil_comps));
          ("globals_checked", `Int (List.length pt.pt_cil_globals));
          ("functions_checked", `Int (List.length pt.pt_cil_fn_pairs));
          ("exports_count", `Int (List.length pt.pt_exports));
          ("imports_count", `Int (List.length pt.pt_imports));
        ]
      ) prepared
    in
    let cert_eva_results =
      if not !cert_eva || !combined_cil_path = "" then []
      else
        let comb_json = J.from_file !combined_cil_path in
        let comb_md = machdep_of_json JU.(comb_json |> member "machdep") in
        let comb_comps = List.map (comp_of_json tbl) JU.(comb_json |> member "composites" |> to_list) in
        let comb_globals = List.map (global_of_json tbl) JU.(comb_json |> member "globals" |> to_list) in
        let merged_cl_fn_map = Hashtbl.create 32 in
        List.iter (fun (_, _, pt, _) -> Hashtbl.iter (Hashtbl.replace merged_cl_fn_map) pt.pt_cl_fn_map) prepared;
        run_certified_eva_module tbl comb_md comb_comps comb_globals JU.(comb_json |> member "eva_invariants" |> to_list) merged_cl_fn_map
    in
    let certified_fn_count = List.length (List.filter (fun j -> JU.(j |> member "status" |> to_string) = "certified") cert_eva_results) in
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
    let comp_final_ok = comp_ok && (match multi_res with VErr (CrossTuCompositeMismatch _) -> false | _ -> true) in
    let verdict =
      `Assoc ([
        ("status", `String status_s); ("mode", `String "multi_tu"); ("target", `String !target);
        ("machdep_check", `String (if md_ok then "ok" else "error"));
        ("composite_env_check", `String (if comp_final_ok then "ok" else "error"));
        ("program_validation", `String status_s); ("multi_tu_link_validation", `String status_s);
        ("id_bijection_checked", `Bool true); ("extern_spec_table_checked", `Bool true);
        ("tu_count", `Int (List.length prepared)); ("tus", `List per_tu_json);
        ("whitelisted_externs", `List (List.map (fun s -> `String s) active_extern_labels));
        ("composites_checked", `Int (List.fold_left (fun a (_, _, pt, _) -> a + List.length pt.pt_cil_comps) 0 prepared));
        ("globals_checked", `Int (List.fold_left (fun a (_, _, pt, _) -> a + List.length pt.pt_cil_globals) 0 prepared));
        ("functions_checked", `Int (List.fold_left (fun a (_, _, pt, _) -> a + List.length pt.pt_cil_fn_pairs) 0 prepared));
        ("functions", `List (List.concat_map (fun (_, _, pt, _) -> build_fn_verdicts pt) prepared));
        ("certified_eva_enabled", `Bool !cert_eva); ("certified_eva_functions", `Int certified_fn_count);
        ("certified_eva_results", `List cert_eva_results);
      ] @ err_fields)
    in
    emit_verdict verdict status_s
  end else begin
    if !cil_path = "" || !clight_path = "" then (prerr_endline "Usage: cil_clight_validator --cil <cil.json> --clight <file.light.c> [--target x86_64-linux] [--cert-eva] [--out verdict.json]"; exit 2);
    let cil_json = J.from_file !cil_path in
    let pt =
      try prepare_tu tbl target_cfg ptr64 char_signed cil_json (read_all !clight_path)
      with Failure msg when String.starts_with ~prefix:"parse_clight:" msg -> emit_parse_error "single_tu" msg
    in
    let md_res = api_check_machdep pt.pt_cil_md target_cfg in
    let comp_res = api_check_composite_env pt.pt_cil_comps pt.pt_cl_comps_aligned in
    let prog_res =
      match pt.pt_hazard_opt with
      | Some hz -> api_validate_expr [] hz (KEConstInt (z 0, BTint (BI32, BSigned, false)))
      | None -> api_validate_program pt.pt_cil_prog pt.pt_cl_prog
    in
    let cert_eva_results =
      if not !cert_eva then []
      else run_certified_eva_module tbl pt.pt_cil_md pt.pt_cil_comps pt.pt_cil_globals JU.(cil_json |> member "eva_invariants" |> to_list) pt.pt_cl_fn_map
    in
    let certified_fn_count = List.length (List.filter (fun j -> JU.(j |> member "status" |> to_string) = "certified") cert_eva_results) in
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
    let verdict =
      `Assoc ([
        ("status", `String status_s); ("mode", `String "single_tu"); ("target", `String !target);
        ("machdep_check", `String (match md_res with VOk () -> "ok" | VErr _ -> "error"));
        ("composite_env_check", `String (match comp_res with VOk () -> "ok" | VErr _ -> "error"));
        ("program_validation", `String status_s);
        ("composites_checked", `Int (List.length pt.pt_cil_comps));
        ("globals_checked", `Int (List.length pt.pt_cil_globals));
        ("functions_checked", `Int (List.length pt.pt_cil_fn_pairs));
        ("functions", `List (build_fn_verdicts pt));
        ("certified_eva_enabled", `Bool !cert_eva); ("certified_eva_functions", `Int certified_fn_count);
        ("certified_eva_results", `List cert_eva_results);
      ] @ err_fields)
    in
    emit_verdict verdict status_s
  end
