(* Audited Frama-C 35.0 plugin: exports post-CIL AST, machdep parameters,
   composite layouts, consolidated RTE/Eva/WP/KernelSpec property statuses,
   and converged Eva post-fixpoint invariants to JSON (FC_CERTC_EXPORT_JSON). *)

open Frama_c_kernel
open Cil_types

module J = Yojson.Safe

let str s = `String s
let int_j i = `Int i
let z_j z = `String (Z.to_string z)
let bool_j b = `Bool b

let f32_ubits f =
  Z.logand (Z.of_int32 (Int32.bits_of_float f)) (Z.of_string "4294967295")

let f64_ubits f =
  Z.logand (Z.of_int64 (Int64.bits_of_float f)) (Z.sub (Z.shift_left Z.one 64) Z.one)

let is_aggregate_type (t : typ) : bool =
  match (Ast_types.C.unroll t).tnode with
  | TComp _ | TArray _ -> true
  | _ -> false

let is_cil_temp (vi : varinfo) : bool =
  if String.starts_with ~prefix:"__constr_expr_" vi.vname && is_aggregate_type vi.vtype then
    false
  else
    vi.vtemp || vi.vdescr <> None || vi.vname = "__retres" ||
    String.starts_with ~prefix:"__constr_expr_" vi.vname

let is_volatile_attrs attrs = Ast_attributes.contains "volatile" attrs
let is_const_attrs attrs = Ast_attributes.contains "const" attrs
let is_packed_attrs attrs = Ast_attributes.contains "packed" attrs
let is_ghost_param (at : typ) (pattrs : attributes) : bool =
  Ast_attributes.contains "ghost" at.tattr || Ast_attributes.contains "ghost" pattrs

let extract_alignas_attrs (attrs : attributes) : int option =
  let check_nm nm =
    if not (Ast_attributes.contains nm attrs) then None
    else
      match Ast_attributes.find_params nm attrs with
      | [ AInt z ] when Z.gt z Z.zero && Z.fits_int z -> Some (Z.to_int z)
      | [] -> Some (if Machine.Sizeof.ptr () = 8 then 16 else 8)
      | _ -> None
  in
  match check_nm "aligned" with
  | Some _ as a -> a
  | None -> check_nm "__aligned__"

(* ABI/layout/calling-convention/aliasing-unsafe attributes rejected fail-closed.
   Note: "packed" is tracked into composite metadata so Rocq validates/rejects it. *)
let forbidden_abi_attrs : string list = [
  "mode"; "vector_size"; "transparent_union"; "section"; "weak"; "alias";
  "visibility"; "regparm"; "stdcall"; "fastcall"; "ms_abi"; "sysv_abi";
  "cleanup"; "constructor"; "destructor"; "interrupt"; "naked";
  "dllexport"; "dllimport"; "common"; "nocommon"; "tls_model"; "may_alias";
]

let check_no_abi_attrs (ctx : string) (attrs : attributes) : unit =
  List.iter (fun nm ->
    if Ast_attributes.contains nm attrs || Ast_attributes.contains ("__" ^ nm ^ "__") attrs then
      failwith (Printf.sprintf "export_cil: unsupported ABI attribute '%s' on %s" nm ctx)
  ) forbidden_abi_attrs

(* Per-TU canonicalization map for Frama-C 35.0 hoisted narrow & wide string literals
   (__fc_lit_string* -> __fc_strlit_<md5>, __fc_lit_wstring* -> __fc_wstrlit_<md5>)
   so they align deterministically with CompCert's deduplicated __stringlit_* arrays. *)
let fc_lit_canon : (string, string) Hashtbl.t = Hashtbl.create 32
let emitted_strlit_canons : (string, unit) Hashtbl.t = Hashtbl.create 32
let fc_strlit_payload : (int, string) Hashtbl.t = Hashtbl.create 32
let fc_wstrlit_payload : (int, int64 list) Hashtbl.t = Hashtbl.create 32

let reset_strlits () =
  Hashtbl.clear fc_lit_canon;
  Hashtbl.clear emitted_strlit_canons;
  Hashtbl.clear fc_strlit_payload;
  Hashtbl.clear fc_wstrlit_payload

let is_fc_strlit_name (nm : string) : bool =
  String.starts_with ~prefix:"__fc_lit_string" nm

let is_fc_wstrlit_name (nm : string) : bool =
  String.starts_with ~prefix:"__fc_lit_wstring" nm

let wstrlit_canon_name (ws : int64 list) : string =
  let payload = String.concat "," (List.map (fun w -> Z.to_string (Z.of_int64 w)) ws) in
  "__fc_wstrlit_" ^ Digest.to_hex (Digest.string payload)

let canonical_var_name (nm : string) : string =
  Option.value ~default:nm (Hashtbl.find_opt fc_lit_canon nm)

let char_byte_z (signed_char : bool) (c : int) : Z.t =
  Z.of_int (if signed_char && c >= 128 then c - 256 else c)

let check_wstr_elem_type (ctx : string) (et : typ) : unit =
  match (Ast_types.C.unroll et).tnode with
  | TInt (IInt | IUInt) -> ()
  | _ ->
    failwith (Printf.sprintf "export_cil: wide string literal on non-32-bit-int array element type for %s" ctx)

let export_hoisted_wstrlit_init (ctx : string) (ty : typ) (ws : int64 list) : J.t list =
  let (len, et) =
    match (Ast_types.C.unroll ty).tnode with
    | TArray (et, Some len_e) ->
      (match Cil.constFoldToInt len_e with
       | Some n when Z.geq n Z.zero && Z.fits_int n -> (Z.to_int n, et)
       | Some n ->
         failwith (Printf.sprintf "export_cil: invalid wide string literal array length %s on %s" (Z.to_string n) ctx)
       | None ->
         failwith (Printf.sprintf "export_cil: non-constant array length on wide string literal %s" ctx))
    | _ ->
      failwith (Printf.sprintf "export_cil: wide string literal on non-sized-array %s" ctx)
  in
  let slen = List.length ws in
  if len < slen + 1 then
    failwith (Printf.sprintf "export_cil: wide string literal length %d + NUL exceeds array length %d on %s" slen len ctx);
  check_wstr_elem_type ctx et;
  let elems =
    List.map (fun w ->
      `Assoc [ ("kind", str "int32"); ("value", z_j (Z.of_int64 w)) ]
    ) ws
    @ [ `Assoc [ ("kind", str "int32"); ("value", z_j Z.zero) ] ]
  in
  if len > slen + 1 then elems @ [ `Assoc [ ("kind", str "space"); ("size", int_j ((len - slen - 1) * 4)) ] ] else elems

let export_hoisted_strlit_init (ctx : string) (ty : typ) (s : string) : J.t list =
  let (len, et) =
    match (Ast_types.C.unroll ty).tnode with
    | TArray (et, Some len_e) ->
      (match Cil.constFoldToInt len_e with
       | Some n when Z.geq n Z.zero && Z.fits_int n -> (Z.to_int n, et)
       | Some n ->
         failwith (Printf.sprintf "export_cil: invalid string literal array length %s on %s" (Z.to_string n) ctx)
       | None ->
         failwith (Printf.sprintf "export_cil: non-constant array length on string literal %s" ctx))
    | _ ->
      failwith (Printf.sprintf "export_cil: string literal on non-sized-array %s" ctx)
  in
  let slen = String.length s in
  if len < slen + 1 then
    failwith (Printf.sprintf "export_cil: string literal length %d + NUL exceeds array length %d on %s" slen len ctx);
  let signed_char =
    match (Ast_types.C.unroll et).tnode with
    | TInt ISChar -> true
    | TInt IUChar -> false
    | TInt IChar -> not (Machine.char_is_unsigned ())
    | _ ->
      failwith (Printf.sprintf "export_cil: string literal on non-character array element type for %s" ctx)
  in
  let bytes =
    List.init slen (fun i ->
      `Assoc [ ("kind", str "int8"); ("value", z_j (char_byte_z signed_char (Char.code s.[i]))) ]
    )
    @ [ `Assoc [ ("kind", str "int8"); ("value", z_j Z.zero) ] ]
  in
  if len > slen + 1 then bytes @ [ `Assoc [ ("kind", str "space"); ("size", int_j (len - slen - 1)) ] ] else bytes

let mk_typ tnode : typ = { tnode; tattr = [] }

let rec is_type_volatile (t : typ) : bool =
  is_volatile_attrs t.tattr ||
  match t.tnode with TNamed ti -> is_type_volatile ti.ttype | _ -> false

let rec is_type_const (t : typ) : bool =
  is_const_attrs t.tattr ||
  match t.tnode with
  | TNamed ti -> is_type_const ti.ttype
  | TArray (et, _) -> is_type_const et
  | _ -> false

(* Single source of truth for CIL ikind -> (type_size, is_signed, bits, init_kind). *)
let ikind_meta (ik : ikind) : string * bool * int * string =
  let long_sz = Machine.Sizeof.long () in
  let long64 =
    if long_sz = 8 then true
    else if long_sz = 4 then false
    else failwith (Printf.sprintf "export_cil: unsupported sizeof(long) = %d" long_sz)
  in
  match ik with
  | IBool -> ("bool", false, 8, "int8")
  | IChar -> ("i8", not (Machine.char_is_unsigned ()), 8, "int8")
  | ISChar -> ("i8", true, 8, "int8")
  | IUChar -> ("i8", false, 8, "int8")
  | IShort -> ("i16", true, 16, "int16")
  | IUShort -> ("i16", false, 16, "int16")
  | IInt -> ("i32", true, 32, "int32")
  | IUInt -> ("i32", false, 32, "int32")
  | ILong -> if long64 then ("i64", true, 64, "int64") else ("i32", true, 32, "int32")
  | IULong -> if long64 then ("i64", false, 64, "int64") else ("i32", false, 32, "int32")
  | ILongLong -> ("i64", true, 64, "int64")
  | IULongLong -> ("i64", false, 64, "int64")
  | IInt128 -> failwith "export_cil: unsupported integer kind IInt128"
  | IUInt128 -> failwith "export_cil: unsupported integer kind IUInt128"

let rec export_type ?(vol = false) ?(allow_incomplete_array = false) (t : typ) : J.t =
  let v = vol || is_volatile_attrs t.tattr in
  match t.tnode with
  | TVoid -> `Assoc [ ("kind", str "void") ]
  | TInt ik ->
    let (sz, sg, _, _) = ikind_meta ik in
    `Assoc [
      ("kind", str "int"); ("size", str sz);
      ("signed", str (if sg then "signed" else "unsigned")); ("volatile", bool_j v);
    ]
  | TFloat fk ->
    let sz =
      match fk with
      | FFloat | FFloat32 -> "f32"
      | FDouble | FFloat64 -> "f64"
      | FLongDouble -> failwith "export_cil: unsupported float kind FLongDouble"
    in
    `Assoc [ ("kind", str "float"); ("size", str sz); ("volatile", bool_j v) ]
  | TPtr pt ->
    `Assoc [ ("kind", str "pointer"); ("elem", export_type ~allow_incomplete_array:true pt); ("volatile", bool_j v) ]
  | TArray (et, len_opt) ->
    let len_z =
      match len_opt with
      | Some e ->
        (match Cil.constFoldToInt e with
         | Some n when Z.geq n Z.zero -> n
         | Some n -> failwith (Printf.sprintf "export_cil: negative array length %s" (Z.to_string n))
         | None -> failwith "export_cil: non-constant array length")
      | None ->
        if allow_incomplete_array then Z.zero
        else failwith "export_cil: incomplete array type without constant length"
    in
    `Assoc [ ("kind", str "array"); ("elem", export_type et); ("len", z_j len_z); ("volatile", bool_j v) ]
  | TComp ci ->
    `Assoc [
      ("kind", str (if ci.cstruct then "struct" else "union"));
      ("name", str ci.cname); ("volatile", bool_j v);
    ]
  | TEnum ei -> export_type ~vol:v ~allow_incomplete_array (mk_typ (TInt ei.ekind))
  | TNamed ti -> export_type ~vol:v ~allow_incomplete_array ti.ttype
  | TFun (ret, args_opt, is_va) ->
    let args =
      match args_opt with
      | None -> []
      | Some lst ->
        List.filter_map (fun (_, at, pattrs) ->
          if is_ghost_param at pattrs then None else Some (export_type at)
        ) lst
    in
    `Assoc [
      ("kind", str "function"); ("ret", export_type ret);
      ("args", `List args); ("vararg", bool_j is_va);
    ]
  | TBuiltin_va_list ->
    failwith "export_cil: unsupported type TBuiltin_va_list"

let is_user_loc (loc : Fclib.Fileloc.t) : bool =
  let path = Format.asprintf "%a" Fclib.Fileloc.pretty loc in
  not (
    path = "" ||
    String.starts_with ~prefix:"FRAMAC_SHARE" path ||
    String.starts_with ~prefix:"/usr/" path ||
    String.contains path '<'
  )

let unop_name = function Neg -> "neg" | BNot -> "notint" | LNot -> "notbool"

let binop_name = function
  | PlusA | PlusPI -> "add" | MinusA | MinusPI | MinusPP -> "sub"
  | Mult -> "mul" | Div -> "div" | Mod -> "mod"
  | Shiftlt -> "shl" | Shiftrt -> "shr"
  | Lt -> "lt" | Gt -> "gt" | Le -> "le" | Ge -> "ge" | Eq -> "eq" | Ne -> "ne"
  | BAnd | LAnd -> "and" | BXor -> "xor" | BOr | LOr -> "or"

let mk_var_json vi =
  `Assoc [
    ("name", str vi.vname); ("vid", int_j vi.vid);
    ("temp", bool_j (is_cil_temp vi)); ("type", export_type vi.vtype);
  ]

let mk_float_const_json fk f ty =
  match fk with
  | FFloat | FFloat32 ->
    `Assoc [ ("kind", str "const_float32"); ("bits", z_j (f32_ubits f)); ("type", export_type ty) ]
  | FDouble | FFloat64 ->
    `Assoc [ ("kind", str "const_float64"); ("bits", z_j (f64_ubits f)); ("type", export_type ty) ]
  | FLongDouble ->
    failwith "export_cil: unsupported float constant kind FLongDouble"

let is_flex_array_field (fi : fieldinfo) : bool =
  fi.fcomp.cstruct &&
  match fi.fcomp.cfields with
  | Some fs when List.length fs >= 2 ->
    let last = List.nth fs (List.length fs - 1) in
    last.fname = fi.fname &&
    (match (Ast_types.C.unroll fi.ftype).tnode with TArray (_, None) -> true | _ -> false)
  | _ -> false

let rec export_offset_expr ?(vol = false) base_expr base_ty = function
  | NoOffset -> base_expr
  | Field (fi, rest) ->
    (match (Ast_types.C.unroll base_ty).tnode with
     | TComp _ -> ()
     | _ -> failwith (Printf.sprintf "export_cil: Field offset %s on non-composite base type" fi.fname));
    (* C99 6.5.2.3p3: accessing a member of a volatile struct/union is volatile. *)
    let f_vol = vol || is_type_volatile fi.ftype in
    let kind = if fi.fbitfield <> None then "bitfield" else "field" in
    let expr = `Assoc [
      ("kind", str kind); ("base", base_expr);
      ("field", str fi.fname);
      ("type", export_type ~vol:f_vol ~allow_incomplete_array:(is_flex_array_field fi) fi.ftype);
    ] in
    export_offset_expr ~vol:f_vol expr fi.ftype rest
  | Index (idx_e, rest) ->
    let elem_ty, e_vol =
      match (Ast_types.C.unroll base_ty).tnode with
      | TArray (et, _) -> (et, vol || is_type_volatile et)
      | TPtr et -> (et, is_type_volatile et)
      | _ -> failwith "export_cil: Index offset on non-pointer/non-array base type"
    in
    let ptr_ty_j = `Assoc [
      ("kind", str "pointer"); ("elem", export_type ~vol:e_vol elem_ty); ("volatile", bool_j false);
    ] in
    let add_e = `Assoc [
      ("kind", str "binop"); ("op", str "add");
      ("lhs", base_expr); ("rhs", export_exp idx_e);
      ("type", ptr_ty_j);
    ] in
    let deref_e = `Assoc [ ("kind", str "deref"); ("expr", add_e); ("type", export_type ~vol:e_vol elem_ty) ] in
    export_offset_expr ~vol:e_vol deref_e elem_ty rest

and export_lval_as_expr (host, off) =
  let base_ty, base_expr =
    match host with
    | Var vi ->
      (vi.vtype, `Assoc [
        ("kind", str (if is_cil_temp vi then "temp" else "var"));
        ("name", str (canonical_var_name vi.vname)); ("vid", int_j vi.vid);
        ("type", export_type ~allow_incomplete_array:(vi.vstorage = Extern) vi.vtype);
      ])
    | Mem e ->
      let bty =
        match (Ast_types.C.unroll (Cil.typeOf e)).tnode with
        | TPtr pt -> pt
        | TArray (et, _) -> et
        | _ -> failwith "export_cil: Mem host on non-pointer/non-array expression"
      in
      (bty, `Assoc [ ("kind", str "deref"); ("expr", export_exp e); ("type", export_type bty) ])
  in
  export_offset_expr ~vol:(is_type_volatile base_ty) base_expr base_ty off

and export_exp (e : exp) : J.t =
  let ety = Cil.typeOf e in
  match e.enode with
  | Const (CInt64 (i, ik, _)) ->
    let (sz, _, _, _) = ikind_meta ik in
    let kind = if sz = "i64" then "const_long" else "const_int" in
    `Assoc [ ("kind", str kind); ("value", z_j i); ("type", export_type ety) ]
  | Const (CChr c) ->
    `Assoc [ ("kind", str "const_int"); ("value", z_j (Z.of_int (Char.code c))); ("type", export_type ety) ]
  | Const (CReal (f, fk, _)) -> mk_float_const_json fk f ety
  | Const (CEnum ei) ->
    (match Cil.constFoldToInt ei.eival with
     | Some i ->
       let val_ty = Cil.typeOf ei.eival in
       let kind =
         match (Ast_types.C.unroll val_ty).tnode with
         | TInt ik -> let (sz, _, _, _) = ikind_meta ik in if sz = "i64" then "const_long" else "const_int"
         | TEnum eh -> let (sz, _, _, _) = ikind_meta eh.ekind in if sz = "i64" then "const_long" else "const_int"
         | _ -> "const_int"
       in
       `Assoc [ ("kind", str kind); ("value", z_j i); ("type", export_type val_ty) ]
     | None -> export_exp ei.eival)
  | Lval lv | StartOf lv -> export_lval_as_expr lv
  | AddrOf lv ->
    `Assoc [ ("kind", str "addrof"); ("expr", export_lval_as_expr lv); ("type", export_type ety) ]
  | UnOp (Neg, { enode = Const (CReal (f, fk, _)); _ }, t) ->
    mk_float_const_json fk (-. f) t
  | UnOp (Neg, { enode = CastE (tc, { enode = Const (CReal (f, FLongDouble, _)); _ }); _ }, t) ->
    (match (Ast_types.C.unroll tc).tnode with
     | TFloat ((FFloat | FFloat32 | FDouble | FFloat64) as fk) ->
       mk_float_const_json fk (-. f) t
     | _ ->
       failwith "export_cil: unsupported float constant kind FLongDouble")
  | UnOp (op, e1, t) ->
    `Assoc [ ("kind", str "unop"); ("op", str (unop_name op)); ("expr", export_exp e1); ("type", export_type t) ]
  | BinOp (op, e1, e2, t) ->
    `Assoc [
      ("kind", str "binop"); ("op", str (binop_name op));
      ("lhs", export_exp e1); ("rhs", export_exp e2); ("type", export_type t);
    ]
  | CastE (t, ({ enode = Const (CReal (f, FLongDouble, _)); _ } as e1)) ->
    (match (Ast_types.C.unroll t).tnode with
     | TFloat ((FFloat | FFloat32 | FDouble | FFloat64) as fk) ->
       mk_float_const_json fk f t
     | _ ->
       `Assoc [ ("kind", str "cast"); ("expr", export_exp e1); ("type", export_type t) ])
  | CastE (t, e1) ->
    `Assoc [ ("kind", str "cast"); ("expr", export_exp e1); ("type", export_type t) ]
  | SizeOf t ->
    `Assoc [ ("kind", str "sizeof"); ("arg_type", export_type t); ("type", export_type ety) ]
  | SizeOfE e1 ->
    `Assoc [ ("kind", str "sizeof"); ("arg_type", export_type (Cil.typeOf e1)); ("type", export_type ety) ]
  | AlignOf (t, _) ->
    `Assoc [ ("kind", str "alignof"); ("arg_type", export_type t); ("type", export_type ety) ]
  | AlignOfE (e1, _) ->
    `Assoc [ ("kind", str "alignof"); ("arg_type", export_type (Cil.typeOf e1)); ("type", export_type ety) ]

let lval_is_volatile ((host, off) : lval) : bool =
  let base_ty =
    match host with
    | Var vi -> vi.vtype
    | Mem e ->
      (match (Ast_types.C.unroll (Cil.typeOf e)).tnode with
       | TPtr pt | TArray (pt, _) -> pt
       | _ -> Cil.typeOfLval (host, NoOffset))
  in
  let rec walk vol ty = function
    | NoOffset -> vol
    | Field (fi, rest) -> walk (vol || is_type_volatile fi.ftype) fi.ftype rest
    | Index (_, rest) ->
      (match (Ast_types.C.unroll ty).tnode with
       | TArray (et, _) -> walk (vol || is_type_volatile et) et rest
       | TPtr et -> walk (is_type_volatile et) et rest
       | _ -> vol)
  in
  walk (is_type_volatile base_ty) base_ty off

let mk_addrof_json ?(vol = false) expr ty =
  let ptr_ty_j = `Assoc [
    ("kind", str "pointer"); ("elem", export_type ~vol ty); ("volatile", bool_j false);
  ] in
  `Assoc [ ("kind", str "addrof"); ("expr", expr); ("type", ptr_ty_j) ]

let export_assign_or_vstore (lv : lval) (rhs_j : J.t) : J.t list =
  let lval_j = export_lval_as_expr lv in
  let lv_ty = Cil.typeOfLval lv in
  if lval_is_volatile lv then
    [ `Assoc [
        ("kind", str "volatile_store"); ("addr", mk_addrof_json ~vol:true lval_j lv_ty);
        ("rhs", rhs_j); ("type", export_type ~vol:true lv_ty);
      ] ]
  else
    match lv with
    | (Var vi, NoOffset) when is_cil_temp vi ->
      [ `Assoc [ ("kind", str "set_temp"); ("dst", str vi.vname); ("dst_vid", int_j vi.vid); ("rhs", rhs_j) ] ]
    | _ ->
      [ `Assoc [ ("kind", str "assign"); ("lhs", lval_j); ("rhs", rhs_j) ] ]

let export_set_lval (lv : lval) (e : exp) : J.t list =
  if lval_is_volatile lv then export_assign_or_vstore lv (export_exp e)
  else
    match lv with
    | (Var vi, NoOffset) when is_cil_temp vi ->
      (match e.enode with
       | Lval rlv when lval_is_volatile rlv ->
         let rty = Cil.typeOfLval rlv in
         [ `Assoc [
             ("kind", str "volatile_load"); ("dst", str vi.vname); ("dst_vid", int_j vi.vid);
             ("addr", mk_addrof_json ~vol:true (export_lval_as_expr rlv) rty); ("type", export_type ~vol:true rty);
           ] ]
       | _ ->
         [ `Assoc [ ("kind", str "set_temp"); ("dst", str vi.vname); ("dst_vid", int_j vi.vid); ("rhs", export_exp e) ] ])
    | _ -> export_assign_or_vstore lv (export_exp e)

let mk_call_json ret_j fn_j args =
  [ `Assoc [ ("kind", str "call"); ("ret", ret_j); ("fn", fn_j); ("args", `List (List.map export_exp args)) ] ]

let zero_expr_of_scalar_type (ty : typ) : J.t option =
  match (Ast_types.C.unroll ty).tnode with
  | TInt ik ->
    let (sz, _, _, _) = ikind_meta ik in
    let kind = if sz = "i64" then "const_long" else "const_int" in
    Some (`Assoc [ ("kind", str kind); ("value", z_j Z.zero); ("type", export_type ty) ])
  | TEnum ei ->
    let (sz, _, _, _) = ikind_meta ei.ekind in
    let kind = if sz = "i64" then "const_long" else "const_int" in
    Some (`Assoc [ ("kind", str kind); ("value", z_j Z.zero); ("type", export_type ty) ])
  | TFloat (FFloat | FFloat32) ->
    Some (`Assoc [ ("kind", str "const_float32"); ("bits", z_j Z.zero); ("type", export_type ty) ])
  | TFloat (FDouble | FFloat64) ->
    Some (`Assoc [ ("kind", str "const_float64"); ("bits", z_j Z.zero); ("type", export_type ty) ])
  | TPtr _ ->
    Some (`Assoc [
      ("kind", str "cast");
      ("expr", `Assoc [ ("kind", str "const_int"); ("value", z_j Z.zero); ("type", export_type (mk_typ (TInt IInt))) ]);
      ("type", export_type ty);
    ])
  | _ -> None

let local_char_array_str_init (arr_ty : typ) (init : init) : (int * typ * string) option =
  let rec unwrap_str_exp (e : exp) : exp =
    match e.enode with
    | CastE (_, inner) -> unwrap_str_exp inner
    | _ -> e
  in
  match (Ast_types.C.unroll arr_ty).tnode, init with
  | TArray (et, Some len_e), SingleInit e ->
    let is_char =
      match (Ast_types.C.unroll et).tnode with
      | TInt (IChar | ISChar | IUChar) -> true
      | _ -> false
    in
    if not is_char then None
    else
      let str_opt =
        match (unwrap_str_exp e).enode with
        | Lval (Var lit_vi, NoOffset) | StartOf (Var lit_vi, NoOffset) | AddrOf (Var lit_vi, NoOffset) ->
          Hashtbl.find_opt fc_strlit_payload lit_vi.vid
        | _ -> None
      in
      (match str_opt, Cil.constFoldToInt len_e with
       | Some s, Some n when Z.gt n Z.zero && Z.leq n (Z.of_int 1024) && Z.fits_int n ->
         let len = Z.to_int n in
         if len >= String.length s then Some (len, et, s) else None
       | _ -> None)
  | _ -> None

let local_wchar_array_str_init (arr_ty : typ) (init : init) : (int * typ * int64 list) option =
  let rec unwrap_str_exp (e : exp) : exp =
    match e.enode with
    | CastE (_, inner) -> unwrap_str_exp inner
    | _ -> e
  in
  match (Ast_types.C.unroll arr_ty).tnode, init with
  | TArray (et, Some len_e), SingleInit e ->
    let is_wchar =
      match (Ast_types.C.unroll et).tnode with
      | TInt (IInt | IUInt) -> true
      | _ -> false
    in
    if not is_wchar then None
    else
      let wstr_opt =
        match (unwrap_str_exp e).enode with
        | Lval (Var lit_vi, NoOffset) | StartOf (Var lit_vi, NoOffset) | AddrOf (Var lit_vi, NoOffset) ->
          Hashtbl.find_opt fc_wstrlit_payload lit_vi.vid
        | _ -> None
      in
      (match wstr_opt, Cil.constFoldToInt len_e with
       | Some ws, Some n when Z.gt n Z.zero && Z.leq n (Z.of_int 1024) && Z.fits_int n ->
         let len = Z.to_int n in
         if len >= List.length ws then Some (len, et, ws) else None
       | _ -> None)
  | _ -> None

let rec export_local_init (vi : varinfo) (off : offset) (init : init) =
  match local_char_array_str_init (Cil.typeOfLval (Var vi, off)) init with
  | Some (len, et, s) ->
    let signed_char =
      match (Ast_types.C.unroll et).tnode with
      | TInt ISChar -> true
      | TInt IUChar -> false
      | TInt IChar -> not (Machine.char_is_unsigned ())
      | _ -> false
    in
    let slen = String.length s in
    List.init len (fun i ->
      let b = if i < slen then Char.code s.[i] else 0 in
      let rhs_j = `Assoc [
        ("kind", str "const_int"); ("value", z_j (char_byte_z signed_char b));
        ("type", export_type et);
      ] in
      let idx_e = Cil.dummy_exp (Const (CInt64 (Z.of_int i, IInt, None))) in
      export_assign_or_vstore (Var vi, Cil.addOffset (Index (idx_e, NoOffset)) off) rhs_j
    ) |> List.concat
  | None ->
    match local_wchar_array_str_init (Cil.typeOfLval (Var vi, off)) init with
    | Some (len, et, ws) ->
      let signed_wchar =
        match (Ast_types.C.unroll et).tnode with
        | TInt IInt -> true
        | TInt IUInt -> false
        | _ -> false
      in
      let arr = Array.of_list ws in
      let slen = Array.length arr in
      List.init len (fun i ->
        let raw = if i < slen then Int64.logand arr.(i) 0xffffffffL else 0L in
        let w =
          if signed_wchar && Int64.compare raw 0x80000000L >= 0 then
            Z.sub (Z.of_int64 raw) (Z.of_int64 0x100000000L)
          else Z.of_int64 raw
        in
        let rhs_j = `Assoc [
          ("kind", str "const_int"); ("value", z_j w);
          ("type", export_type et);
        ] in
        let idx_e = Cil.dummy_exp (Const (CInt64 (Z.of_int i, IInt, None))) in
        export_assign_or_vstore (Var vi, Cil.addOffset (Index (idx_e, NoOffset)) off) rhs_j
      ) |> List.concat
    | None ->
    match init with
    | SingleInit e -> export_set_lval (Var vi, off) e
    | CompoundInit (cty, items) ->
      (match (Ast_types.C.unroll cty).tnode with
       | TArray (et, Some len_e) ->
         (match Cil.constFoldToInt len_e, zero_expr_of_scalar_type et with
          | Some n, Some z_j when Z.gt n Z.zero && Z.leq n (Z.of_int 64) ->
            let len = Z.to_int n in
            let tbl = Array.make len None in
            let all_simple = ref true in
            List.iter (fun (sub_off, sub_init) ->
              match sub_off with
              | Index (ie, NoOffset) ->
                (match Cil.constFoldToInt ie with
                 | Some idx when Z.geq idx Z.zero && Z.fits_int idx && Z.to_int idx < len ->
                   tbl.(Z.to_int idx) <- Some (sub_off, sub_init)
                 | _ -> all_simple := false)
              | _ -> all_simple := false
            ) items;
            if !all_simple then
              List.init len (fun i ->
                match tbl.(i) with
                | Some (sub_off, sub_init) -> export_local_init vi (Cil.addOffset sub_off off) sub_init
                | None ->
                  let idx_e = Cil.dummy_exp (Const (CInt64 (Z.of_int i, IInt, None))) in
                  export_assign_or_vstore (Var vi, Cil.addOffset (Index (idx_e, NoOffset)) off) z_j
              ) |> List.concat
            else
              List.concat_map (fun (sub_off, sub_init) ->
                export_local_init vi (Cil.addOffset sub_off off) sub_init
              ) items
          | _ ->
            List.concat_map (fun (sub_off, sub_init) ->
              export_local_init vi (Cil.addOffset sub_off off) sub_init
            ) items)
       | _ ->
         List.concat_map (fun (sub_off, sub_init) ->
           export_local_init vi (Cil.addOffset sub_off off) sub_init
         ) items)

let strip_ghost_call_args (fn_host : lhost) (args : exp list) : exp list =
  let fn_ty =
    let raw = Cil.typeOfLval (fn_host, NoOffset) in
    match (Ast_types.C.unroll raw).tnode with
    | TPtr pt -> Ast_types.C.unroll pt
    | _ -> Ast_types.C.unroll raw
  in
  match fn_ty.tnode with
  | TFun (_, Some fparams, _) ->
    let rec filter_args ps xs =
      match ps, xs with
      | (_, pt, pattrs) :: pr, x :: xr ->
        if is_ghost_param pt pattrs then filter_args pr xr
        else x :: filter_args pr xr
      | [], rest -> rest
      | _, [] -> []
    in
    filter_args fparams args
  | _ -> args

let export_instr = function
  | Set ((Var vi, _), _, _) when vi.vghost -> []
  | Set (lv, e, _) -> export_set_lval lv e
  | Call (_, Var fn_vi, _, _) when fn_vi.vghost -> []
  | Call (ret_opt, fn_host, args, _) ->
    let ret_j =
      match ret_opt with
      | None -> `Null
      | Some (Var vi, NoOffset) -> mk_var_json vi
      | Some lv -> `Assoc [ ("lval", export_lval_as_expr lv) ]
    in
    mk_call_json ret_j (export_lval_as_expr (fn_host, NoOffset)) (strip_ghost_call_args fn_host args)
  | Local_init (vi, _, _) when vi.vghost -> []
  | Local_init (vi, AssignInit init, _) -> export_local_init vi NoOffset init
  | Local_init (vi, ConsInit (fn_vi, args, _), _) ->
    mk_call_json (mk_var_json vi) (export_lval_as_expr (Var fn_vi, NoOffset)) (strip_ghost_call_args (Var fn_vi) args)
  | Asm (_, _, _, loc) -> [ `Assoc [ ("kind", str "asm"); ("id", int_j (Fclib.Fileloc.line loc)) ] ]
  | Skip _ | Code_annot _ -> []

let pure_fns : (string, unit) Hashtbl.t = Hashtbl.create 64
let readonly_mem_fns : (string, unit) Hashtbl.t = Hashtbl.create 16

let stmt_is_effectful_call ?(allow_ro_mem = false) (s : stmt) : bool =
  let is_ok_fn nm =
    Hashtbl.mem pure_fns nm || (allow_ro_mem && Hashtbl.mem readonly_mem_fns nm)
  in
  match s.skind with
  | Instr (Call (_, Var fn_vi, _, _)) -> not (is_ok_fn fn_vi.vname)
  | Instr (Call (_, Mem _, _, _)) -> true
  | Instr (Local_init (_, ConsInit (fn_vi, _, _), _)) -> not (is_ok_fn fn_vi.vname)
  | _ -> false

type off_seg =
  | FStruct of int * string
  | FUnion of int
  | IConst of Z.t
  | IAny

type lval_tag =
  | LVVar of int * off_seg list
  | LVMem of lval option * off_seg list

let rec offset_struct_eq (a : offset) (b : offset) : bool =
  match a, b with
  | NoOffset, NoOffset -> true
  | Field (f1, r1), Field (f2, r2) ->
    f1.fcomp.ckey = f2.fcomp.ckey && f1.fname = f2.fname && offset_struct_eq r1 r2
  | Index (e1, r1), Index (e2, r2) ->
    (match Cil.constFoldToInt e1, Cil.constFoldToInt e2 with
     | Some z1, Some z2 -> Z.equal z1 z2 && offset_struct_eq r1 r2
     | _ -> false)
  | _ -> false

and lval_struct_eq ((h1, o1) : lval) ((h2, o2) : lval) : bool =
  let host_eq =
    match h1, h2 with
    | Var v1, Var v2 -> v1.vid = v2.vid
    | Mem { enode = Lval lv1; _ }, Mem { enode = Lval lv2; _ } -> lval_struct_eq lv1 lv2
    | _ -> false
  in
  host_eq && offset_struct_eq o1 o2

let rec offset_segs = function
  | NoOffset -> []
  | Field (fi, rest) ->
    let seg = if fi.fcomp.cstruct then FStruct (fi.fcomp.ckey, fi.fname) else FUnion fi.fcomp.ckey in
    seg :: offset_segs rest
  | Index (e, rest) ->
    let seg = match Cil.constFoldToInt e with Some k -> IConst k | None -> IAny in
    seg :: offset_segs rest

let rec segs_disjoint (a : off_seg list) (b : off_seg list) : bool =
  match a, b with
  | FStruct (c1, f1) :: _, FStruct (c2, f2) :: _ when c1 = c2 && f1 <> f2 -> true
  | IConst k1 :: _, IConst k2 :: _ when not (Z.equal k1 k2) -> true
  | x :: xs, y :: ys when x = y -> segs_disjoint xs ys
  | _ -> false

let non_temp_lvals ?(skip_array_addr = false) (lvs : lval list) : lval_tag list =
  List.filter_map (fun lv ->
    if skip_array_addr &&
       (match (Ast_types.C.unroll (Cil.typeOfLval lv)).tnode with TArray _ -> true | _ -> false)
    then None
    else
      match lv with
      | (Var vi, off) when not (is_cil_temp vi) -> Some (LVVar (vi.vid, offset_segs off))
      | (Mem e, off) ->
        let base_lv =
          match e.enode with
          | Lval lv0 -> Some lv0
          | _ -> None
        in
        Some (LVMem (base_lv, offset_segs off))
      | _ -> None
  ) lvs

let lval_tag_conflicts (a : lval_tag) (b : lval_tag) : bool =
  match a, b with
  | LVVar (v1, p1), LVVar (v2, p2) -> v1 = v2 && not (segs_disjoint p1 p2)
  | LVMem (Some b1, p1), LVMem (Some b2, p2) when lval_struct_eq b1 b2 -> not (segs_disjoint p1 p2)
  | LVMem _, LVMem _ -> true
  | LVVar _, LVMem _ | LVMem _, LVVar _ -> false

let rec exp_temp_names (e : exp) : string list =
  match e.enode with
  | Lval (Var vi, NoOffset) when is_cil_temp vi -> [ vi.vname ]
  | Lval (Mem e1, _) | StartOf (Mem e1, _) | AddrOf (Mem e1, _)
  | UnOp (_, e1, _) | CastE (_, e1) -> exp_temp_names e1
  | BinOp (_, e1, e2, _) -> exp_temp_names e1 @ exp_temp_names e2
  | _ -> []

let rec stmt_produced_temps (s : stmt) : string list =
  match s.skind with
  | Instr (Set ((Var vi, NoOffset), _, _)
         | Call (Some (Var vi, NoOffset), _, _, _)
         | Local_init (vi, ConsInit _, _)) when is_cil_temp vi -> [ vi.vname ]
  | If (_, tb, fb, _) ->
    List.concat_map stmt_produced_temps tb.bstmts @ List.concat_map stmt_produced_temps fb.bstmts
  | Block b -> List.concat_map stmt_produced_temps b.bstmts
  | _ -> []

let stmt_read_temps (s : stmt) : string list =
  match s.skind with
  | Instr (Set (lv, e, _)) ->
    (match lv with (Mem e1, _) -> exp_temp_names e1 | _ -> []) @ exp_temp_names e
  | Instr (Local_init (_, AssignInit (SingleInit e), _)) -> exp_temp_names e
  | Instr (Call (ret_opt, fn_host, args, _)) ->
    let ret_ts = match ret_opt with Some (Mem e1, _) -> exp_temp_names e1 | _ -> [] in
    let fn_ts = match fn_host with Mem e1 -> exp_temp_names e1 | Var _ -> [] in
    ret_ts @ fn_ts @ List.concat_map exp_temp_names args
  | _ -> []

let is_pure_temp_snapshot (s : stmt) : bool =
  match s.skind with
  | Instr (Set ((Var vi, NoOffset),
                ({ enode = Lval _; _ }
                | { enode = CastE (_, { enode = Lval _; _ }); _ }), _))
    when is_cil_temp vi -> true
  | _ -> false

let rec offset_has_volatile (off : offset) : bool =
  match off with
  | NoOffset -> false
  | Field (_, r) -> offset_has_volatile r
  | Index (e, r) -> exp_has_volatile e || offset_has_volatile r

and lval_has_volatile_deep ((h, off) as lv : lval) : bool =
  lval_is_volatile lv || offset_has_volatile off ||
  (match h with Mem e1 -> exp_has_volatile e1 | Var _ -> false)

and exp_has_volatile (e : exp) : bool =
  match e.enode with
  | Lval lv -> lval_has_volatile_deep lv
  | AddrOf (Mem e1, off) | StartOf (Mem e1, off) -> exp_has_volatile e1 || offset_has_volatile off
  | AddrOf (Var _, off) | StartOf (Var _, off) -> offset_has_volatile off
  | UnOp (_, e1, _) | CastE (_, e1) -> exp_has_volatile e1
  | BinOp (_, e1, e2, _) -> exp_has_volatile e1 || exp_has_volatile e2
  | _ -> false

let typ_unrolled_eq (t1 : typ) (t2 : typ) : bool =
  Cil_datatype.Typ.equal (Ast_types.C.unroll t1) (Ast_types.C.unroll t2)

let rec exp_struct_eq (e1 : exp) (e2 : exp) : bool =
  match e1.enode, e2.enode with
  | Const _, Const _ ->
    (match Cil.constFoldToInt e1, Cil.constFoldToInt e2 with
     | Some z1, Some z2 -> Z.equal z1 z2 && typ_unrolled_eq (Cil.typeOf e1) (Cil.typeOf e2)
     | _ -> false)
  | Lval lv1, Lval lv2 -> lval_struct_eq_idx lv1 lv2
  | CastE (t1, a1), CastE (t2, a2) -> typ_unrolled_eq t1 t2 && exp_struct_eq a1 a2
  | UnOp (op1, a1, t1), UnOp (op2, a2, t2) -> op1 = op2 && typ_unrolled_eq t1 t2 && exp_struct_eq a1 a2
  | BinOp (op1, a1, b1, t1), BinOp (op2, a2, b2, t2) ->
    op1 = op2 && typ_unrolled_eq t1 t2 && exp_struct_eq a1 a2 && exp_struct_eq b1 b2
  | _ -> false

and offset_struct_eq_idx (a : offset) (b : offset) : bool =
  match a, b with
  | NoOffset, NoOffset -> true
  | Field (f1, r1), Field (f2, r2) ->
    f1.fcomp.ckey = f2.fcomp.ckey && f1.fname = f2.fname && offset_struct_eq_idx r1 r2
  | Index (e1, r1), Index (e2, r2) -> exp_struct_eq e1 e2 && offset_struct_eq_idx r1 r2
  | _ -> false

and lval_struct_eq_idx ((h1, o1) : lval) ((h2, o2) : lval) : bool =
  let host_eq =
    match h1, h2 with
    | Var v1, Var v2 -> v1.vid = v2.vid
    | Mem e1, Mem e2 -> exp_struct_eq e1 e2
    | _ -> false
  in
  host_eq && offset_struct_eq_idx o1 o2

let rec offset_mentions_lval (target : lval) (off : offset) : bool =
  match off with
  | NoOffset -> false
  | Field (_, r) -> offset_mentions_lval target r
  | Index (e, r) -> exp_mentions_lval target e || offset_mentions_lval target r

and lval_addr_mentions (target : lval) ((h, off) : lval) : bool =
  offset_mentions_lval target off ||
  (match h with Mem e1 -> exp_mentions_lval target e1 | Var _ -> false)

and exp_mentions_lval (target : lval) (e : exp) : bool =
  match e.enode with
  | Lval lv -> lval_struct_eq_idx target lv || lval_addr_mentions target lv
  | AddrOf lv | StartOf lv -> lval_addr_mentions target lv
  | UnOp (_, e1, _) | CastE (_, e1) -> exp_mentions_lval target e1
  | BinOp (_, e1, e2, _) -> exp_mentions_lval target e1 || exp_mentions_lval target e2
  | _ -> false

(* Provably disjoint non-aliasing lvalues without TBAA assumptions:
   CompCert C has no strict TBAA, and ISO C99 permits distinct struct types
   to overlap inside a union. Two lvalues are treated as provably disjoint
   only when they are:
   (a) distinct Var IDs (or same Var with provably disjoint constant/struct offsets),
   (b) a non-global, non-address-taken Var vs any Mem dereference, or
   (c) two Mem dereferences with identical unrolled base pointer types,
       structurally identical base pointers, and provably disjoint
       constant/struct offsets. *)
let provably_disjoint_lvals ((h1, o1) as lv1 : lval) ((h2, o2) as lv2 : lval) : bool =
  if lval_struct_eq_idx lv1 lv2 then false
  else
    match h1, h2 with
    | Var v1, Var v2 -> v1.vid <> v2.vid || segs_disjoint (offset_segs o1) (offset_segs o2)
    | Var v1, Mem _ -> (not v1.vglob) && (not v1.vaddrof)
    | Mem _, Var v2 -> (not v2.vglob) && (not v2.vaddrof)
    | Mem e1, Mem e2 ->
      typ_unrolled_eq (Cil.typeOf e1) (Cil.typeOf e2)
      && exp_struct_eq e1 e2
      && segs_disjoint (offset_segs o1) (offset_segs o2)

let rec offset_disjoint_from_lv (lv : lval) = function
  | NoOffset -> true
  | Field (_, rest) -> offset_disjoint_from_lv lv rest
  | Index (idx_e, rest) -> exp_disjoint_from_lv lv idx_e && offset_disjoint_from_lv lv rest

and exp_disjoint_from_lv (lv : lval) (e : exp) : bool =
  match e.enode with
  | Const _ | SizeOf _ | SizeOfE _ | AlignOf _ | AlignOfE _ -> true
  | Lval ((h, off) as lv_e) ->
    not (lval_has_volatile_deep lv_e)
    && not (lval_struct_eq_idx lv lv_e)
    && provably_disjoint_lvals lv lv_e
    && offset_disjoint_from_lv lv off
    && (match h with
        | Var _ -> true
        | Mem base ->
          (match fst lv with
           | Mem lv_base when typ_unrolled_eq (Cil.typeOf base) (Cil.typeOf lv_base) && exp_struct_eq base lv_base -> true
           | _ -> exp_disjoint_from_lv lv base))
  | AddrOf (h, off) | StartOf (h, off) ->
    offset_disjoint_from_lv lv off
    && (match h with Var _ -> true | Mem base -> exp_disjoint_from_lv lv base)
  | UnOp (_, e1, _) | CastE (_, e1) -> exp_disjoint_from_lv lv e1
  | BinOp (_, e1, e2, _) -> exp_disjoint_from_lv lv e1 && exp_disjoint_from_lv lv e2

(* Safe single non-volatile post-increment idiom:
   [0] tmp = lv;
   [1] lv = lv +/- const;
   [optional pure local-only ternary if (cond) tmp_t = e1; else tmp_t = e2;
    reading neither lv nor dst, with tmp_t read by [2]]
   [2] dst = rhs (using tmp, provably disjoint from lv in both dst and rhs,
    non-volatile, no calls)
   [optional 3] tmp2 = const;
   Strictly rejects dual volatile reads, effectful calls, self-writes (i = i++),
   index dependence (a[i] = i++), potentially aliasing Mem dst/rhs (`*q = ( *p )++`),
   multiple increments (i++ + i++), any Mem/global/address-taken/volatile access
   or reference to lv/dst inside an intervening ternary. Sequential agreement is
   verified by Rocq. *)
let pure_local_temp_if_var (lv0 : lval) (dst_opt : lval option) (s : stmt) : varinfo option =
  let rec exp_pure_local_only (e : exp) : bool =
    match e.enode with
    | Const _ | SizeOf _ | SizeOfE _ | AlignOf _ | AlignOfE _ -> true
    | Lval ((Var vi, NoOffset) as lv) ->
      (not vi.vglob) && (not vi.vaddrof) && not (is_type_volatile vi.vtype)
      && not (lval_struct_eq_idx lv0 lv)
      && (match dst_opt with None -> true | Some dst -> not (lval_struct_eq_idx dst lv))
    | Lval _ | AddrOf _ | StartOf _ -> false
    | UnOp (_, e1, _) | CastE (_, e1) -> exp_pure_local_only e1
    | BinOp (_, e1, e2, _) -> exp_pure_local_only e1 && exp_pure_local_only e2
  in
  let rec unwrap_single_block (st : stmt) : stmt =
    match st.skind with
    | Block { bstmts = [ inner ]; _ } when st.labels = [] && not st.ghost -> unwrap_single_block inner
    | _ -> st
  in
  let branch_temp_var (blk : block) : varinfo option =
    match blk.bstmts with
    | [ st ] ->
      let u = unwrap_single_block st in
      (match u.skind with
       | Instr (Set ((Var vi, NoOffset), rhs, _))
         when st.labels = [] && not st.ghost && u.labels = [] && not u.ghost
              && is_cil_temp vi
              && not (is_type_volatile vi.vtype) && exp_pure_local_only rhs ->
         Some vi
       | _ -> None)
    | _ -> None
  in
  let us = unwrap_single_block s in
  match us.skind with
  | If (cond, tb, eb, _) when s.labels = [] && not s.ghost && us.labels = [] && not us.ghost && exp_pure_local_only cond ->
    (match branch_temp_var tb, branch_temp_var eb with
     | Some v1, Some v2 when v1.vid = v2.vid -> Some v1
     | _ -> None)
  | _ -> None

let is_safe_single_postinc_seq items : bool =
  let check3 ?(extra_tmp = None) s0 s1 s2 =
    match s0.skind, s1.skind with
    | Instr (Set ((Var tmp, NoOffset), { enode = Lval lv0; _ }, _)),
      Instr (Set (lv1, { enode = BinOp ((PlusPI | MinusPI | PlusA | MinusA), { enode = Lval lv2; _ }, { enode = Const _; _ }, _); _ }, _))
      when is_cil_temp tmp && not (lval_struct_eq_idx lv0 (Var tmp, NoOffset))
           && not (lval_has_volatile_deep lv0) && not (lval_has_volatile_deep lv1)
           && lval_struct_eq_idx lv0 lv1 && lval_struct_eq_idx lv1 lv2
           && (match extra_tmp with None -> true | Some tv -> tv.vid <> tmp.vid) ->
      let read_temps = stmt_read_temps s2 in
      let uses_tmp = List.mem tmp.vname read_temps in
      let uses_extra = match extra_tmp with None -> true | Some tv -> List.mem tv.vname read_temps in
      if not (uses_tmp && uses_extra) then false
      else
        (match s2.skind with
         | Instr (Set (dst, rhs, _)) ->
           let dst_ok =
             not (lval_has_volatile_deep dst)
             && not (lval_struct_eq_idx lv0 dst)
             && not (lval_addr_mentions lv0 dst)
             && offset_disjoint_from_lv lv0 (snd dst)
             && (match fst dst with
                 | Var _ -> true
                 | Mem base ->
                   (match fst lv0 with
                    | Mem lv0_base when typ_unrolled_eq (Cil.typeOf base) (Cil.typeOf lv0_base) && exp_struct_eq base lv0_base -> true
                    | _ -> exp_disjoint_from_lv lv0 base))
             && provably_disjoint_lvals lv0 dst
           in
           dst_ok && not (exp_has_volatile rhs) && exp_disjoint_from_lv lv0 rhs
         | Instr (Local_init (dst, AssignInit (SingleInit rhs), _)) ->
           not (is_type_volatile dst.vtype)
           && provably_disjoint_lvals lv0 (Var dst, NoOffset)
           && not (exp_has_volatile rhs)
           && exp_disjoint_from_lv lv0 rhs
         | _ -> false)
    | _ -> false
  in
  match items with
  | [ (s0, _, _, _, _); (s1, _, _, _, _); (s2, _, _, _, _) ] -> check3 s0 s1 s2
  | [ (s0, _, _, _, _); (s1, _, _, _, _); (s2, _, _, _, _); (s3, _, _, _, _) ] ->
    let s3_const_tmp =
      match s3.skind with
      | Instr (Set ((Var vi, NoOffset), { enode = Const _; _ }, _)) when is_cil_temp vi -> true
      | _ -> false
    in
    if s3_const_tmp && check3 s0 s1 s2 then true
    else
      (match s0.skind with
       | Instr (Set ((Var tmp, NoOffset), { enode = Lval lv0; _ }, _)) when is_cil_temp tmp ->
         let dst_opt =
           match s3.skind with
           | Instr (Set (dst, _, _)) -> Some dst
           | Instr (Local_init (dst, AssignInit (SingleInit _), _)) -> Some (Var dst, NoOffset)
           | _ -> None
         in
         (match pure_local_temp_if_var lv0 dst_opt s2 with
          | Some tv -> check3 ~extra_tmp:(Some tv) s0 s1 s3
          | None -> false)
       | _ -> false)
  | _ -> false

(* C99 6.5.3.1: pre-increment/decrement deref of --p or ++p (optionally selecting
   a non-volatile member/const offset of *p) into:
   (1) a provably-disjoint non-volatile destination (non-address-taken local Var,
       or a provably-disjoint Mem struct field on the same base pointer with zero
       TBAA assumptions, e.g. `parser->state = *(--parser->states.top)`),
   (2) a discarded `(void)` deref into a CIL temp, or
   (3) a function call argument (`yaml_free(POP(parser, parser->aliases).anchor)`)
       where the decrement completes strictly before the call sequence point and
       no other argument or return lval touches `lv`.
   Strictly rejects volatile accesses, potentially aliasing destinations (e.g.
   `*q = *(--p)` or union-overlapping fields), and multi-read unsequenced
   expressions (e.g. `(++i) + i`). *)
let is_sequenced_preincdec_deref (sti : stmt) (stj : stmt) (stj_writes : lval list) (stj_reads : lval list) : bool =
  let rec strip_casts (e : exp) = match e.enode with CastE (_, inner) -> strip_casts inner | _ -> e in
  let rec is_const_field_or_index_offset = function
    | NoOffset -> true
    | Field (_, rest) -> is_const_field_or_index_offset rest
    | Index (idx_e, rest) -> Cil.constFoldToInt idx_e <> None && is_const_field_or_index_offset rest
  in
  let is_deref_lval_of_lv (lv : lval) ((h, off) as deref_lv : lval) : bool =
    match h with
    | Mem { enode = Lval lv3; _ } ->
      not (lval_has_volatile_deep deref_lv)
      && is_const_field_or_index_offset off
      && not (offset_mentions_lval lv off)
      && lval_struct_eq lv lv3
    | _ -> false
  in
  let is_deref_of_lv (lv : lval) (e : exp) : bool =
    match (strip_casts e).enode with
    | Lval deref_lv -> is_deref_lval_of_lv lv deref_lv
    | _ -> false
  in
  let dst_safe_for_lv (lv : lval) (dst : lval) : bool =
    match dst with
    | (Var vi, NoOffset) when is_cil_temp vi -> not (is_type_volatile vi.vtype)
    | (h, off) ->
      not (lval_has_volatile_deep dst)
      && not (lval_addr_mentions lv dst)
      && not (lval_addr_mentions dst lv)
      && offset_disjoint_from_lv lv off
      && (match h with
          | Var _ -> true
          | Mem base ->
            (match fst lv with
             | Mem lv_base when typ_unrolled_eq (Cil.typeOf base) (Cil.typeOf lv_base) && exp_struct_eq base lv_base -> true
             | _ -> exp_disjoint_from_lv lv base))
      && provably_disjoint_lvals lv dst
  in
  match sti.skind with
  | Instr (Set (lv, { enode = BinOp ((PlusPI | MinusPI), { enode = Lval lv2; _ }, { enode = Const _; _ }, _); _ }, _))
    when not (lval_has_volatile_deep lv) && lval_struct_eq lv lv2 ->
    (match stj.skind with
     | Instr (Set (dst, rhs, _)) ->
       dst_safe_for_lv lv dst && is_deref_of_lv lv rhs
     | Instr (Local_init (dst, AssignInit (SingleInit rhs), _)) ->
       dst_safe_for_lv lv (Var dst, NoOffset) && is_deref_of_lv lv rhs
     | Instr (Call (ret_opt, Var _, args, _)) ->
       let ret_ok =
         match ret_opt with
         | None -> true
         | Some dst -> dst_safe_for_lv lv dst
       in
       let deref_cnt = ref 0 in
       let args_ok =
         List.for_all (fun a ->
           if exp_has_volatile a then false
           else if is_deref_of_lv lv a then (incr deref_cnt; true)
           else exp_disjoint_from_lv lv a
         ) args
       in
       ret_ok && args_ok && !deref_cnt = 1
     | Instr (Local_init (dst, ConsInit (_, args, _), _)) ->
       let ret_ok = dst_safe_for_lv lv (Var dst, NoOffset) in
       let deref_cnt = ref 0 in
       let args_ok =
         List.for_all (fun a ->
           if exp_has_volatile a then false
           else if is_deref_of_lv lv a then (incr deref_cnt; true)
           else exp_disjoint_from_lv lv a
         ) args
       in
       ret_ok && args_ok && !deref_cnt = 1
     | Instr (Skip _) ->
       stj_writes = [] &&
       List.for_all (fun r ->
         not (lval_has_volatile_deep r) &&
         (is_deref_lval_of_lv lv r ||
          (not (lval_struct_eq_idx lv r)
           && provably_disjoint_lvals lv r
           && offset_disjoint_from_lv lv (snd r)
           && (match fst r with
               | Var _ -> true
               | Mem base ->
                 (match fst lv with
                  | Mem lv_base when typ_unrolled_eq (Cil.typeOf base) (Cil.typeOf lv_base) && exp_struct_eq base lv_base -> true
                  | _ -> exp_disjoint_from_lv lv base))))
       ) stj_reads
     | _ -> false)
  | _ -> false

(* Safe single non-volatile pre-increment assignment idiom (`dst = ++lv`):
   [0] lv = lv +/- const;
   [1] dst = lv (or cast of lv)
   Strictly rejects volatile accesses, self-writes (`i = ++i`), address dependence
   (`a[i] = ++i`), union-overlapping struct fields (`q->b.y = ++(p->a.x)`), and
   potentially aliasing memory destinations (`p[0] = ++q[0]`). *)
let is_safe_single_preinc_assign items : bool =
  let rec strip_casts (e : exp) = match e.enode with CastE (_, inner) -> strip_casts inner | _ -> e in
  match items with
  | [ (s0, _, _, _, _); (s1, _, _, _, _) ] ->
    (match s0.skind, s1.skind with
     | Instr (Set (lv0, { enode = BinOp ((PlusPI | MinusPI | PlusA | MinusA), { enode = Lval lv1; _ }, { enode = Const _; _ }, _); _ }, _)),
       Instr (Set (dst, rhs, _))
       when not (lval_has_volatile_deep lv0) && not (lval_has_volatile_deep dst)
            && not (exp_has_volatile rhs) && lval_struct_eq_idx lv0 lv1 ->
       (match (strip_casts rhs).enode with
        | Lval lv2 when lval_struct_eq_idx lv0 lv2 ->
          not (lval_addr_mentions lv0 dst) && not (lval_addr_mentions dst lv0)
          && provably_disjoint_lvals lv0 dst
        | _ -> false)
     | _ -> false)
  | _ -> false

(* Safe chained assignment of the EXACT same compile-time constant (e.g. NULL or 0)
   to provably pairwise disjoint non-volatile destinations whose address/index
   expressions do not depend on one another (e.g. `a = b = 0` or
   `s->end = s->top = s->start = NULL`).
   Strictly rejects volatile accesses, calls, non-constant RHS, distinct values,
   and arbitrary/potentially overlapping memory pointers (`*p = ( *q = 1 )`). *)
let is_safe_chained_const_assign items : bool =
  let rec flatten_stmt (s : stmt) : stmt list =
    match s.skind with
    | Block b -> List.concat_map flatten_stmt b.bstmts
    | UnspecifiedSequence sub -> List.concat_map (fun (st, _, _, _, _) -> flatten_stmt st) sub
    | _ -> [ s ]
  in
  let flat_stmts = List.concat_map (fun (st, _, _, _, _) -> flatten_stmt st) items in
  let temp_vals : (int, Z.t) Hashtbl.t = Hashtbl.create 8 in
  let const_of_exp (e : exp) : Z.t option =
    let rec unwrap ex = match ex.enode with CastE (_, inner) -> unwrap inner | _ -> ex in
    match (unwrap e).enode with
    | Lval (Var vi, NoOffset) when is_cil_temp vi -> Hashtbl.find_opt temp_vals vi.vid
    | _ -> Cil.constFoldToInt e
  in
  let target_val = ref None in
  let mem_dsts = ref [] in
  let all_ok =
    List.for_all (fun st ->
      match st.skind with
      | Instr (Set ((Var vi, NoOffset), rhs, _)) when is_cil_temp vi && not (exp_has_volatile rhs) ->
        (match const_of_exp rhs with
         | Some z ->
           Hashtbl.replace temp_vals vi.vid z;
           (match !target_val with
            | None -> target_val := Some z; true
            | Some z0 -> Z.equal z z0)
         | None -> false)
      | Instr (Set (dst, rhs, _)) when not (lval_has_volatile_deep dst) && not (exp_has_volatile rhs) ->
        (match const_of_exp rhs with
         | Some z ->
           let v_ok =
             match !target_val with
             | None -> target_val := Some z; true
             | Some z0 -> Z.equal z z0
           in
           if v_ok then (mem_dsts := dst :: !mem_dsts; true) else false
         | None -> false)
      | _ -> false
    ) flat_stmts
  in
  if not all_ok || !mem_dsts = [] then false
  else
    let rec pairwise_disjoint = function
      | [] -> true
      | d1 :: rest ->
        List.for_all (fun d2 ->
          provably_disjoint_lvals d1 d2
          && not (lval_addr_mentions d1 d2)
          && not (lval_addr_mentions d2 d1)
        ) rest && pairwise_disjoint rest
    in
    pairwise_disjoint !mem_dsts

let is_cil_compound_var (vi : varinfo) : bool =
  String.starts_with ~prefix:"__constr_expr_" vi.vname && not (is_type_volatile vi.vtype)

let stmt_compound_init_vid (s : stmt) : int option =
  match s.skind with
  | Instr (Set ((Var vi, _), rhs, _)) when is_cil_compound_var vi && not (exp_has_volatile rhs) ->
    Some vi.vid
  | Instr (Local_init (vi, AssignInit (SingleInit rhs), _))
    when is_cil_compound_var vi && not (exp_has_volatile rhs) ->
    Some vi.vid
  | Instr (Local_init (vi, AssignInit (CompoundInit _), _)) when is_cil_compound_var vi ->
    Some vi.vid
  | _ -> None

(* Safe dual non-volatile post-increment copy idiom (`*(a++) = *(b++)`) strictly
   on distinct non-global, non-address-taken, non-volatile local pointer variables
   (closing C99 `unsigned char *` aliasing of struct-member pointers with zero
   TBAA assumptions):
   [0] ta = a; [1] a = a +/- c1;
   [2] tb = b; [3] b = b +/- c2;
   [4] *ta = *tb (or with [2][3] preceding [0][1]).
   Strictly rejects volatile accesses, Mem/struct/global/address-taken pointers,
   identical pointers (`*p++ = *p++`), and calls. *)
let is_safe_dual_disjoint_postinc_copy items : bool =
  let is_distinct_local_var = function
    | (Var v, NoOffset) -> (not v.vglob) && (not v.vaddrof) && not (is_type_volatile v.vtype)
    | _ -> false
  in
  let match_postinc s_snap s_inc =
    match s_snap.skind, s_inc.skind with
    | Instr (Set ((Var tmp, NoOffset), { enode = Lval lv0; _ }, _)),
      Instr (Set (lv1, { enode = BinOp ((PlusPI | MinusPI), { enode = Lval lv2; _ }, { enode = Const _; _ }, _); _ }, _))
      when is_cil_temp tmp && is_distinct_local_var lv0 && is_distinct_local_var lv1
           && lval_struct_eq_idx lv0 lv1 && lval_struct_eq_idx lv1 lv2 ->
      Some (tmp, lv0)
    | _ -> None
  in
  let rec strip_casts (e : exp) = match e.enode with CastE (_, inner) -> strip_casts inner | _ -> e in
  let check5 s0 s1 s2 s3 s4 =
    match match_postinc s0 s1, match_postinc s2 s3, s4.skind with
    | Some (ta, (Var va, NoOffset as lva)), Some (tb, (Var vb, NoOffset as lvb)),
      Instr (Set ((Mem dst_e, NoOffset) as dst, rhs, _))
      when ta.vid <> tb.vid && va.vid <> vb.vid
           && not (lval_has_volatile_deep dst) && not (exp_has_volatile rhs)
           && not (exp_mentions_lval lva dst_e) && not (exp_mentions_lval lvb dst_e)
           && not (exp_mentions_lval lva rhs) && not (exp_mentions_lval lvb rhs) ->
      (match (strip_casts dst_e).enode, (strip_casts rhs).enode with
       | Lval (Var dt, NoOffset), Lval (Mem src_e, NoOffset) ->
         (match (strip_casts src_e).enode with
          | Lval (Var st, NoOffset) ->
            (dt.vid = ta.vid && st.vid = tb.vid) || (dt.vid = tb.vid && st.vid = ta.vid)
          | _ -> false)
       | _ -> false)
    | _ -> false
  in
  match items with
  | [ (s0, _, _, _, _); (s1, _, _, _, _); (s2, _, _, _, _); (s3, _, _, _, _); (s4, _, _, _, _) ] ->
    check5 s0 s1 s2 s3 s4
  | _ -> false

let has_unsequenced_conflict items : bool =
  let has_any_volatile =
    List.exists (fun (st, _, _, _, _) ->
      match st.skind with
      | Instr (Set (lv, e, _)) -> lval_has_volatile_deep lv || exp_has_volatile e
      | Instr (Call (ret_opt, h, args, _)) ->
        (match ret_opt with Some lv -> lval_has_volatile_deep lv | None -> false) ||
        (match h with Mem e -> exp_has_volatile e | Var _ -> false) ||
        List.exists exp_has_volatile args
      | Instr (Local_init (vi, AssignInit (SingleInit e), _)) -> is_type_volatile vi.vtype || exp_has_volatile e
      | Instr (Local_init (vi, ConsInit (_, args, _), _)) -> is_type_volatile vi.vtype || List.exists exp_has_volatile args
      | _ -> false
    ) items
  in
  let has_non_temp_write =
    List.exists (fun (st, _, writes, _, _) ->
      non_temp_lvals writes <> [] || stmt_is_effectful_call ~allow_ro_mem:true st
    ) items
  in
  let allow_ro_mem = (not has_any_volatile) && (not has_non_temp_write) in
  if List.length (List.filter (fun (st, _, _, _, _) -> stmt_is_effectful_call ~allow_ro_mem st) items) >= 2 then true
  else if is_safe_single_postinc_seq items then false
  else if is_safe_dual_disjoint_postinc_copy items then false
  else if is_safe_single_preinc_assign items then false
  else if is_safe_chained_const_assign items then false
  else
    (* C99 6.5p2 / CIL UnspecifiedSequence conflict check (write-write or non-dependent write-read). *)
    let indexed = List.mapi (fun idx (st, _, writes, reads, _) ->
      (idx, st, writes, reads, non_temp_lvals writes, non_temp_lvals ~skip_array_addr:true reads,
       stmt_produced_temps st, stmt_read_temps st)
    ) items in
    List.exists (fun (i, sti, _, _, wi, _, _, tri) ->
      List.exists (fun (j, stj, raw_wj, raw_rj, wj, rj, tpj, _) ->
        i <> j &&
        let ww = List.exists (fun a -> List.exists (lval_tag_conflicts a) wj) wi in
        let wr = List.exists (fun a -> List.exists (lval_tag_conflicts a) rj) wi in
        let i_dep_j = List.exists (fun t -> List.mem t tpj) tri in
        let seq_pre = i < j && is_sequenced_preincdec_deref sti stj raw_wj raw_rj in
        let seq_compound =
          i < j && not has_any_volatile &&
          match stmt_compound_init_vid sti with
          | Some cvid ->
            List.for_all (function LVVar (v, _) -> v = cvid | LVMem _ -> false) wi
          | None -> false
        in
        let ww_eff = ww && not seq_pre in
        ww_eff || (wr && not i_dep_j && not (is_pure_temp_snapshot stj) && not seq_pre && not seq_compound)
      ) indexed
    ) indexed

let seq_json = function
  | [] -> `Assoc [ ("kind", str "skip") ]
  | [ x ] -> x
  | xs -> `Assoc [ ("kind", str "seq"); ("stmts", `List xs) ]

let is_synth_sc_label = function
  | Label (nm, _, false) ->
    String.starts_with ~prefix:"_LOR" nm || String.starts_with ~prefix:"_LAND" nm
  | _ -> false

let is_synth_cont_label = function
  | Label (nm, _, false) -> String.starts_with ~prefix:"__Cont" nm
  | _ -> false

let rec stmt_has_user_label (s : stmt) : bool =
  List.exists (function Label (_, _, true) -> true | _ -> false) s.labels ||
  match s.skind with
  | If (_, tb, eb, _) ->
    List.exists stmt_has_user_label tb.bstmts || List.exists stmt_has_user_label eb.bstmts
  | Switch (_, blk, _, _) | Loop (_, blk, _, _, _) | Block blk ->
    List.exists stmt_has_user_label blk.bstmts
  | UnspecifiedSequence items ->
    List.exists (fun (st, _, _, _, _) -> stmt_has_user_label st) items
  | _ -> false

let rec stmt_has_goto_sid (target_sid : int) (s : stmt) : bool =
  match s.skind with
  | Goto (r, _) -> (!r).sid = target_sid
  | If (_, tb, eb, _) ->
    List.exists (stmt_has_goto_sid target_sid) tb.bstmts ||
    List.exists (stmt_has_goto_sid target_sid) eb.bstmts
  | Switch (_, blk, _, _) | Block blk ->
    List.exists (stmt_has_goto_sid target_sid) blk.bstmts
  | UnspecifiedSequence items ->
    List.exists (fun (st, _, _, _, _) -> stmt_has_goto_sid target_sid st) items
  | _ -> false

let split_loop_cont (stmts : stmt list) : (int * stmt list * stmt list) option =
  let rec go rev_pre = function
    | [] -> None
    | s :: rest when List.exists is_synth_cont_label s.labels
                     && not (List.exists (function Label (_, _, true) -> true | _ -> false) s.labels) ->
      let pre = List.rev rev_pre in
      if List.exists (stmt_has_goto_sid s.sid) pre then Some (s.sid, pre, s :: rest)
      else None
    | s :: rest -> go (s :: rev_pre) rest
  in
  go [] stmts

let rec stmt_node_count (s : stmt) : int =
  match s.skind with
  | If (_, tb, eb, _) -> 1 + stmt_list_node_count tb.bstmts + stmt_list_node_count eb.bstmts
  | Switch (_, blk, _, _) | Loop (_, blk, _, _, _) | Block blk -> 1 + stmt_list_node_count blk.bstmts
  | UnspecifiedSequence items ->
    1 + List.fold_left (fun acc (st, _, _, _, _) -> acc + stmt_node_count st) 0 items
  | _ -> 1

and stmt_list_node_count (stmts : stmt list) : int =
  List.fold_left (fun acc st -> acc + stmt_node_count st) 0 stmts

let rec first_synth_sc_sid (s : stmt) : int option =
  if List.exists is_synth_sc_label s.labels then Some s.sid
  else
    match s.skind with
    | UnspecifiedSequence ((s0, _, _, _, _) :: _) -> first_synth_sc_sid s0
    | Block { bstmts = s0 :: _; _ } -> first_synth_sc_sid s0
    | _ -> None

let rec stmt_always_exits (s : stmt) : bool =
  match s.skind with
  | Return _ | Break _ | Continue _ | Goto _ -> true
  | If (_, tb, eb, _) -> stmts_always_exit tb.bstmts && stmts_always_exit eb.bstmts
  | Block blk -> stmts_always_exit blk.bstmts
  | UnspecifiedSequence items -> List.exists (fun (st, _, _, _, _) -> stmt_always_exits st) items
  | _ -> false

and stmts_always_exit (stmts : stmt list) : bool =
  List.exists stmt_always_exits stmts

let collect_synth_sc_targets (stmts : stmt list) : (int, stmt list * int) Hashtbl.t =
  let tbl = Hashtbl.create 8 in
  let register_if_eligible ~allow_fallthrough bs =
    match bs with
    | [] -> ()
    | s :: _ ->
      (match first_synth_sc_sid s with
       | Some target_sid
         when not (List.exists stmt_has_user_label bs)
              && (allow_fallthrough || stmts_always_exit bs) ->
         if not (Hashtbl.mem tbl target_sid) then
           Hashtbl.replace tbl target_sid (bs, stmt_list_node_count bs)
       | _ -> ())
  in
  let rec check_seq ~is_if_branch_head = function
    | [] -> ()
    | (_ :: rest) as bs ->
      register_if_eligible ~allow_fallthrough:is_if_branch_head bs;
      check_seq ~is_if_branch_head:false rest
  in
  let rec visit (s : stmt) =
    match s.skind with
    | If (_, tb, eb, _) ->
      check_seq ~is_if_branch_head:true tb.bstmts;
      check_seq ~is_if_branch_head:true eb.bstmts;
      List.iter visit tb.bstmts;
      List.iter visit eb.bstmts
    | Switch (_, blk, _, _) | Loop (_, blk, _, _, _) | Block blk ->
      check_seq ~is_if_branch_head:false blk.bstmts;
      List.iter visit blk.bstmts
    | UnspecifiedSequence items ->
      List.iter (fun (st, _, _, _, _) -> visit st) items
    | _ -> ()
  in
  check_seq ~is_if_branch_head:false stmts;
  List.iter visit stmts;
  tbl

let max_sc_inline_depth = 6
let max_sc_per_target = 12
let default_sc_inline_budget = 96
let default_sc_node_budget = 3072

let synth_sc_label_name (sid : int) : string =
  Printf.sprintf "__fc_sc_lbl_%d" sid

let rec export_stmt_list ?(sc_targets = Hashtbl.create 1)
    ?(sc_target_uses = Hashtbl.create 1)
    ?(sc_inline_budget = ref default_sc_inline_budget)
    ?(sc_node_budget = ref default_sc_node_budget)
    ?(used_synth_labels = Hashtbl.create 1)
    ?(emit_synth_labels = Hashtbl.create 1)
    ?(emitted_synth_labels = Hashtbl.create 1)
    ?(cont_sids = []) ?(inlining = []) (stmts : stmt list) : J.t =
  seq_json
    (List.concat_map
       (export_stmt ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
          ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids ~inlining)
       stmts)

and export_stmt ?(sc_targets = Hashtbl.create 1)
    ?(sc_target_uses = Hashtbl.create 1)
    ?(sc_inline_budget = ref default_sc_inline_budget)
    ?(sc_node_budget = ref default_sc_node_budget)
    ?(used_synth_labels = Hashtbl.create 1)
    ?(emit_synth_labels = Hashtbl.create 1)
    ?(emitted_synth_labels = Hashtbl.create 1)
    ?(cont_sids = []) ?(inlining = []) (s : stmt) : J.t list =
  if s.ghost then []
  else begin
  let user_labels =
    List.filter_map (function Label (nm, _, true) -> Some nm | _ -> None) s.labels
  in
  let synth_labels =
    if inlining = [] && Hashtbl.mem emit_synth_labels s.sid && not (Hashtbl.mem emitted_synth_labels s.sid) then begin
      Hashtbl.replace emitted_synth_labels s.sid ();
      [ synth_sc_label_name s.sid ]
    end else []
  in
  let all_labels = user_labels @ synth_labels in
  let inner =
    match s.skind with
    | Instr i -> export_instr i
    | Return (e_opt, _) ->
      [ `Assoc [ ("kind", str "return"); ("expr", Option.fold ~none:`Null ~some:export_exp e_opt) ] ]
    | Goto (target_ref, loc) ->
      let target = !target_ref in
      let is_synth = List.exists (function Label (_, _, false) -> true | _ -> false) target.labels in
      if List.mem target.sid cont_sids then
        [ `Assoc [ ("kind", str "continue") ] ]
      else
        (match target.skind with
         | Return (e_opt, _) when is_synth ->
           [ `Assoc [ ("kind", str "return"); ("expr", Option.fold ~none:`Null ~some:export_exp e_opt) ] ]
         | _ ->
           let used = Option.value ~default:0 (Hashtbl.find_opt sc_target_uses target.sid) in
           let has_synth_target = is_synth && List.exists is_synth_sc_label target.labels in
           (match Hashtbl.find_opt sc_targets target.sid with
            | Some (sc_stmts, sz)
              when not (List.mem target.sid inlining)
                   && not (Hashtbl.mem emit_synth_labels target.sid)
                   && List.length inlining < max_sc_inline_depth
                   && used < max_sc_per_target
                   && !sc_inline_budget > 0
                   && !sc_node_budget >= sz ->
              Hashtbl.replace sc_target_uses target.sid (used + 1);
              decr sc_inline_budget;
              sc_node_budget := !sc_node_budget - sz;
              List.concat_map
                (export_stmt ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
                   ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids
                   ~inlining:(target.sid :: inlining))
                sc_stmts
            | _ ->
              (match List.find_map (function Label (nm, _, true) -> Some nm | _ -> None) target.labels with
               | Some nm -> [ `Assoc [ ("kind", str "goto"); ("label", str nm) ] ]
               | None ->
                 if has_synth_target then begin
                   let snm = synth_sc_label_name target.sid in
                   Hashtbl.replace used_synth_labels target.sid ();
                   [ `Assoc [ ("kind", str "goto"); ("label", str snm) ] ]
                 end else
                   [ `Assoc [ ("kind", str "goto"); ("id", int_j (Fclib.Fileloc.line loc)) ] ])))
    | Break _ -> [ `Assoc [ ("kind", str "break") ] ]
    | Continue _ -> [ `Assoc [ ("kind", str "continue") ] ]
    | If (cond, tb, eb, _) ->
      [ `Assoc [
          ("kind", str "if"); ("cond", export_exp cond);
          ("then", export_stmt_list ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
                     ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids ~inlining tb.bstmts);
          ("else", export_stmt_list ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
                     ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids ~inlining eb.bstmts);
        ] ]
    | Switch (e, blk, _, _) ->
      let has_switch_label st =
        List.exists (function Case _ | Default _ -> true | Label _ -> false) st.labels
      in
      let rec flatten_switch_stmts stmts =
        List.concat_map (fun st ->
          match st.labels, st.skind with
          | [], Block b when List.exists has_switch_label b.bstmts ->
            flatten_switch_stmts b.bstmts
          | _ -> [ st ]
        ) stmts
      in
      let cases =
        List.fold_left (fun acc st ->
          let lbl_vals =
            List.filter_map (function
              | Case (ce, _) ->
                (match Cil.constFoldToInt ce with
                 | Some i -> Some (`String (Z.to_string i))
                 | None -> failwith "export_cil: non-constant switch case label")
              | Default _ -> Some `Null
              | Label _ -> None
            ) st.labels
          in
          match lbl_vals with
          | [] ->
            (match acc with
             | (k, body) :: rest ->
               (k, body @ export_stmt ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
                            ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids ~inlining st) :: rest
             | [] ->
               let st_j = export_stmt ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
                            ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids ~inlining st in
               if st_j <> [] then
                 failwith "export_cil: non-empty statement before first case/default label in switch"
               else acc)
          | [ k ] ->
            (k, export_stmt ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
                  ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids ~inlining st) :: acc
          | ks ->
            let b = export_stmt ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
                      ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids ~inlining st in
            let rec add_ks a = function
              | [] -> a
              | [ k ] -> (k, b) :: a
              | k :: rest -> add_ks ((k, []) :: a) rest
            in
            add_ks acc ks
        ) [] (flatten_switch_stmts blk.bstmts)
        |> List.rev
      in
      let cases_j = List.map (fun (k, body) -> `Assoc [ ("case", k); ("body", seq_json body) ]) cases in
      [ `Assoc [ ("kind", str "switch"); ("expr", export_exp e); ("cases", `List cases_j) ] ]
    | Loop (_, blk, _, _, _) ->
      (match split_loop_cont blk.bstmts with
       | Some (csid, body_stmts, incr_stmts) ->
         [ `Assoc [
             ("kind", str "loop");
             ("body", export_stmt_list ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
                        ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids:(csid :: cont_sids) ~inlining body_stmts);
             ("incr", export_stmt_list ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
                        ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids ~inlining incr_stmts);
           ] ]
       | None ->
         [ `Assoc [
             ("kind", str "loop");
             ("body", export_stmt_list ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
                        ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids ~inlining blk.bstmts);
             ("incr", `Assoc [ ("kind", str "skip") ]);
           ] ])
    | Block blk ->
      List.concat_map
        (export_stmt ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
           ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids ~inlining)
        blk.bstmts
    | UnspecifiedSequence items ->
      if has_unsequenced_conflict items then
        [ `Assoc [ ("kind", str "side_effect_hazard"); ("id", int_j s.sid) ] ]
      else
        List.concat_map
          (fun (st, _, _, _, _) ->
            export_stmt ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
              ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels ~cont_sids ~inlining st)
          items
    | Throw _ | TryCatch _ | TryFinally _ | TryExcept _ ->
      [ `Assoc [ ("kind", str "gnu_ext"); ("id", int_j s.sid) ] ]
  in
  match all_labels with
  | [] -> inner
  | _ ->
    let wrapped =
      List.fold_right
        (fun nm acc -> `Assoc [ ("kind", str "label"); ("label", str nm); ("stmt", acc) ])
        all_labels
        (seq_json inner)
    in
    [ wrapped ]
  end

let require_bytes_sizeof (ctx : string) (ty : typ) : int =
  let sz =
    try Cil.bytesSizeOf ty
    with exn ->
      failwith (Printf.sprintf "export_cil: bytesSizeOf failed in %s (%s)" ctx (Printexc.to_string exn))
  in
  if sz <= 0 then
    failwith (Printf.sprintf "export_cil: non-positive bytesSizeOf %d in %s" sz ctx)
  else sz

let rec unwrap_ptr_cast (e : exp) : exp =
  match e.enode with
  | CastE (ct, inner) ->
    (match (Ast_types.C.unroll ct).tnode with
     | TPtr _ -> unwrap_ptr_cast inner
     | _ -> e)
  | _ -> e

let rec check_exp_supported_kinds (e : exp) : unit =
  match e.enode with
  | Const (CInt64 (_, ik, _)) -> ignore (ikind_meta ik)
  | Const (CReal (_, FLongDouble, _)) ->
    failwith "export_cil: unsupported float literal kind FLongDouble in global initializer"
  | UnOp (_, e1, _) | CastE (_, e1) -> check_exp_supported_kinds e1
  | BinOp (_, e1, e2, _) -> check_exp_supported_kinds e1; check_exp_supported_kinds e2
  | _ -> ()

let max_ptr_offset_z () : Z.t =
  let psz = Machine.Sizeof.ptr () in
  Z.sub (Z.shift_left Z.one (psz * 8)) Z.one

let rec resolve_const_ptr_addrof (e : exp) : (string * Z.t) option =
  match e.enode with
  | CastE (ct, inner) ->
    (match (Ast_types.C.unroll ct).tnode with
     | TPtr _ -> resolve_const_ptr_addrof inner
     | _ -> None)
  | AddrOf (Var vi, off) | StartOf (Var vi, off) ->
    let bit_off =
      if off = NoOffset then 0
      else
        try fst (Cil.bitsOffset vi.vtype off)
        with exn ->
          failwith (Printf.sprintf "export_cil: bitsOffset failed in pointer global initializer (%s)"
                      (Printexc.to_string exn))
    in
    if bit_off < 0 || bit_off mod 8 <> 0 then
      failwith (Printf.sprintf "export_cil: invalid bit offset %d in pointer global initializer" bit_off);
    Some (canonical_var_name vi.vname, Z.of_int (bit_off / 8))
  | Lval (Var vi, NoOffset) ->
    (match (Ast_types.C.unroll vi.vtype).tnode with
     | TFun _ -> Some (canonical_var_name vi.vname, Z.zero)
     | _ -> None)
  | BinOp ((PlusPI | MinusPI as op), base_e, idx_e, _) ->
    (match resolve_const_ptr_addrof base_e, Cil.constFoldToInt idx_e with
     | Some (nm, base_ofs), Some idx_z ->
       let elem_ty =
         match (Ast_types.C.unroll (Cil.typeOf base_e)).tnode with
         | TPtr et | TArray (et, _) -> et
         | _ -> failwith "export_cil: pointer arithmetic on non-pointer in global initializer"
       in
       let esz = Z.of_int (require_bytes_sizeof "pointer global initializer offset" elem_ty) in
       let delta = Z.mul idx_z esz in
       let total = if op = PlusPI then Z.add base_ofs delta else Z.sub base_ofs delta in
       Some (nm, total)
     | _ -> None)
  | _ -> None

let space_json (n : int) : J.t =
  `Assoc [ ("kind", str "space"); ("size", int_j n) ]

let coalesce_spaces (xs : J.t list) : J.t list =
  let get_space = function
    | `Assoc fs ->
      (match List.assoc_opt "kind" fs, List.assoc_opt "size" fs with
       | Some (`String "space"), Some (`Int n) -> Some n
       | _ -> None)
    | _ -> None
  in
  let rec go acc = function
    | [] -> List.rev acc
    | x :: tl ->
      (match get_space x, acc with
       | Some 0, _ -> go acc tl
       | Some n2, prev :: rest ->
         (match get_space prev with
          | Some n1 -> go (space_json (n1 + n2) :: rest) tl
          | None -> go (x :: acc) tl)
       | _ -> go (x :: acc) tl)
  in
  go [] xs

let coalesce_trailing_zeros_j (raw : J.t list) : J.t list =
  let zero_item_bytes = function
    | `Assoc fs ->
      (match List.assoc_opt "kind" fs, List.assoc_opt "value" fs, List.assoc_opt "size" fs with
       | Some (`String "space"), _, Some (`Int n) -> Some n
       | Some (`String "int8"), Some (`String "0"), _ -> Some 1
       | Some (`String "int16"), Some (`String "0"), _ -> Some 2
       | Some (`String "int32"), Some (`String "0"), _ -> Some 4
       | Some (`String "int64"), Some (`String "0"), _ -> Some 8
       | _ -> None)
    | _ -> None
  in
  let rec strip_rev acc = function
    | x :: tl -> (match zero_item_bytes x with Some k -> strip_rev (acc + k) tl | None -> (List.rev (x :: tl), acc))
    | [] -> ([], acc)
  in
  let (p2, tz) = strip_rev 0 (List.rev raw) in
  if tz > 0 then coalesce_spaces (p2 @ [ space_json tz ]) else coalesce_spaces p2

let export_str_array_init (ctx : string) (ty : typ) (s : string) : J.t list =
  let (len, et) =
    match (Ast_types.C.unroll ty).tnode with
    | TArray (et, Some len_e) ->
      (match Cil.constFoldToInt len_e with
       | Some n when Z.geq n Z.zero && Z.fits_int n -> (Z.to_int n, et)
       | Some n ->
         failwith (Printf.sprintf "export_cil: invalid string-initialized array length %s on %s" (Z.to_string n) ctx)
       | None ->
         failwith (Printf.sprintf "export_cil: non-constant array length in StrInit on %s" ctx))
    | _ ->
      failwith (Printf.sprintf "export_cil: StrInit on non-sized-array %s" ctx)
  in
  let slen = String.length s in
  if len < slen then
    failwith (Printf.sprintf "export_cil: string initializer length %d exceeds array length %d on %s" slen len ctx);
  let signed_char =
    match (Ast_types.C.unroll et).tnode with
    | TInt ISChar -> true
    | TInt IUChar -> false
    | TInt IChar -> not (Machine.char_is_unsigned ())
    | _ ->
      failwith (Printf.sprintf "export_cil: StrInit on non-character array element type for %s" ctx)
  in
  let chars =
    List.init slen (fun i ->
      `Assoc [ ("kind", str "int8"); ("value", z_j (char_byte_z signed_char (Char.code s.[i]))) ]
    )
  in
  let raw = if len > slen then chars @ [ space_json (len - slen) ] else chars in
  coalesce_trailing_zeros_j raw

let export_wstr_array_init (ctx : string) (ty : typ) (ws : int64 list) : J.t list =
  let (len, et) =
    match (Ast_types.C.unroll ty).tnode with
    | TArray (et, Some len_e) ->
      (match Cil.constFoldToInt len_e with
       | Some n when Z.geq n Z.zero && Z.fits_int n -> (Z.to_int n, et)
       | Some n ->
         failwith (Printf.sprintf "export_cil: invalid wide string-initialized array length %s on %s" (Z.to_string n) ctx)
       | None ->
         failwith (Printf.sprintf "export_cil: non-constant array length in Wstr StrInit on %s" ctx))
    | _ ->
      failwith (Printf.sprintf "export_cil: Wstr StrInit on non-sized-array %s" ctx)
  in
  let slen = List.length ws in
  if len < slen then
    failwith (Printf.sprintf "export_cil: wide string initializer length %d exceeds array length %d on %s" slen len ctx);
  check_wstr_elem_type ctx et;
  let elems =
    List.map (fun w ->
      `Assoc [ ("kind", str "int32"); ("value", z_j (Z.of_int64 w)) ]
    ) ws
  in
  let raw = if len > slen then elems @ [ space_json ((len - slen) * 4) ] else elems in
  coalesce_trailing_zeros_j raw

let rec export_global_init (ty : typ) (init_opt : init option) : J.t list =
  let zero_bytes () =
    let sz = require_bytes_sizeof "global zero initializer" ty in
    [ space_json sz ]
  in
  match init_opt with
  | None -> zero_bytes ()
  | Some (SingleInit e) ->
    check_exp_supported_kinds e;
    let e_fold = Cil.constFold true e in
    (match (Ast_types.C.unroll ty).tnode, e_fold.enode with
     | TInt ik, _ ->
       let (_, _, _, k) = ikind_meta ik in
       (match e_fold.enode with
        | Const (CInt64 (i, ik_c, _)) ->
          ignore (ikind_meta ik_c);
          [ `Assoc [ ("kind", str k); ("value", z_j i) ] ]
        | Const (CChr c) ->
          [ `Assoc [ ("kind", str k); ("value", z_j (Z.of_int (Char.code c))) ] ]
        | _ ->
          (match Cil.constFoldToInt e_fold with
           | Some i -> [ `Assoc [ ("kind", str k); ("value", z_j i) ] ]
           | None -> failwith "export_cil: unsupported global SingleInit expression"))
     | TEnum ei, _ ->
       let (_, _, _, k) = ikind_meta ei.ekind in
       (match Cil.constFoldToInt e_fold with
        | Some i -> [ `Assoc [ ("kind", str k); ("value", z_j i) ] ]
        | None -> failwith "export_cil: unsupported global SingleInit expression")
     | TFloat (FFloat | FFloat32), Const (CReal (f, fk, _)) ->
       if fk = FLongDouble then
         failwith "export_cil: unsupported float literal kind FLongDouble in global initializer";
       [ `Assoc [ ("kind", str "float32"); ("bits", z_j (f32_ubits f)) ] ]
     | TFloat (FFloat | FFloat32), UnOp (Neg, { enode = Const (CReal (f, fk, _)); _ }, _) ->
       if fk = FLongDouble then
         failwith "export_cil: unsupported float literal kind FLongDouble in global initializer";
       [ `Assoc [ ("kind", str "float32"); ("bits", z_j (f32_ubits (-. f))) ] ]
     | TFloat (FFloat | FFloat32), CastE (tc, { enode = Const (CReal (f, FLongDouble, _)); _ })
       when (match (Ast_types.C.unroll tc).tnode with TFloat (FFloat | FFloat32) -> true | _ -> false) ->
       [ `Assoc [ ("kind", str "float32"); ("bits", z_j (f32_ubits f)) ] ]
     | TFloat (FFloat | FFloat32), UnOp (Neg, { enode = CastE (tc, { enode = Const (CReal (f, FLongDouble, _)); _ }); _ }, _)
       when (match (Ast_types.C.unroll tc).tnode with TFloat (FFloat | FFloat32) -> true | _ -> false) ->
       [ `Assoc [ ("kind", str "float32"); ("bits", z_j (f32_ubits (-. f))) ] ]
     | TFloat (FDouble | FFloat64), Const (CReal (f, fk, _)) ->
       if fk = FLongDouble then
         failwith "export_cil: unsupported float literal kind FLongDouble in global initializer";
       [ `Assoc [ ("kind", str "float64"); ("bits", z_j (f64_ubits f)) ] ]
     | TFloat (FDouble | FFloat64), UnOp (Neg, { enode = Const (CReal (f, fk, _)); _ }, _) ->
       if fk = FLongDouble then
         failwith "export_cil: unsupported float literal kind FLongDouble in global initializer";
       [ `Assoc [ ("kind", str "float64"); ("bits", z_j (f64_ubits (-. f))) ] ]
     | TFloat (FDouble | FFloat64), CastE (tc, { enode = Const (CReal (f, FLongDouble, _)); _ })
       when (match (Ast_types.C.unroll tc).tnode with TFloat (FDouble | FFloat64) -> true | _ -> false) ->
       [ `Assoc [ ("kind", str "float64"); ("bits", z_j (f64_ubits f)) ] ]
     | TFloat (FDouble | FFloat64), UnOp (Neg, { enode = CastE (tc, { enode = Const (CReal (f, FLongDouble, _)); _ }); _ }, _)
       when (match (Ast_types.C.unroll tc).tnode with TFloat (FDouble | FFloat64) -> true | _ -> false) ->
       [ `Assoc [ ("kind", str "float64"); ("bits", z_j (f64_ubits (-. f))) ] ]
     | TFloat ((FFloat | FFloat32 | FDouble | FFloat64) as fk), _ ->
       (match Cil.constFoldToInt e_fold with
        | Some i when Z.fits_int64 i ->
          let f = Int64.to_float (Z.to_int64 i) in
          (match fk with
           | FFloat | FFloat32 -> [ `Assoc [ ("kind", str "float32"); ("bits", z_j (f32_ubits f)) ] ]
           | FDouble | FFloat64 -> [ `Assoc [ ("kind", str "float64"); ("bits", z_j (f64_ubits f)) ] ]
           | FLongDouble -> failwith "export_cil: unsupported global initializer float kind FLongDouble")
        | _ -> failwith "export_cil: unsupported global SingleInit expression")
     | TFloat FLongDouble, _ ->
       failwith "export_cil: unsupported global initializer float kind FLongDouble"
     | TPtr _, _ ->
       (match resolve_const_ptr_addrof e_fold with
        | Some (nm, ofs) ->
          if Z.lt ofs Z.zero || Z.gt ofs (max_ptr_offset_z ()) || not (Z.fits_int ofs) then
            failwith (Printf.sprintf "export_cil: out-of-range pointer offset %s in global initializer" (Z.to_string ofs));
          [ `Assoc [ ("kind", str "addrof"); ("name", str nm); ("offset", int_j (Z.to_int ofs)) ] ]
        | None ->
          (match (unwrap_ptr_cast e_fold).enode with
           | Const (CInt64 (i, ik_c, _)) when Z.equal i Z.zero ->
             ignore (ikind_meta ik_c);
             zero_bytes ()
           | _ ->
             failwith "export_cil: unsupported pointer global SingleInit expression"))
     | _ ->
       failwith "export_cil: unsupported global SingleInit expression")
  | Some (CompoundInit (cty, items)) ->
    (match (Ast_types.C.unroll cty).tnode with
     | TArray (et, Some len_e) ->
       let len =
         match Cil.constFoldToInt len_e with
         | Some n when Z.geq n Z.zero && Z.fits_int n -> Z.to_int n
         | Some n -> failwith (Printf.sprintf "export_cil: invalid array length %s in CompoundInit" (Z.to_string n))
         | None -> failwith "export_cil: non-constant array length in CompoundInit"
       in
       let tbl = Array.make len None in
       List.iter (fun (off, sub_i) ->
         match off with
         | Index (ie, NoOffset) ->
           (match Cil.constFoldToInt ie with
            | Some idx when Z.geq idx Z.zero && Z.fits_int idx && Z.to_int idx < len ->
              tbl.(Z.to_int idx) <- Some sub_i
            | Some idx ->
              failwith (Printf.sprintf "export_cil: out-of-bounds array index %s in CompoundInit (len=%d)" (Z.to_string idx) len)
            | None ->
              failwith "export_cil: non-constant array index in CompoundInit")
         | _ ->
           failwith "export_cil: unsupported offset in array CompoundInit"
       ) items;
       let rec trim_none i = if i < 0 || tbl.(i) <> None then i else trim_none (i - 1) in
       let last_some = trim_none (len - 1) in
       let prefix = List.init (last_some + 1) (fun i -> export_global_init et tbl.(i)) |> List.concat in
       let trailing = len - (last_some + 1) in
       let raw =
         if trailing > 0 then
           let elem_sz = require_bytes_sizeof "array CompoundInit trailing space" et in
           prefix @ [ space_json (trailing * elem_sz) ]
         else prefix
       in
       coalesce_trailing_zeros_j raw
     | TComp ci when ci.cstruct ->
       let fields =
         match ci.cfields with
         | Some fs -> fs
         | None -> failwith (Printf.sprintf "export_cil: incomplete struct %s in CompoundInit" ci.cname)
       in
       List.iter (fun (off, _) ->
         match off with
         | Field (f2, NoOffset) ->
           if not (List.exists (fun fi -> fi.fname = f2.fname) fields) then
             failwith (Printf.sprintf "export_cil: unknown field %s in struct %s CompoundInit" f2.fname ci.cname)
         | _ ->
           failwith (Printf.sprintf "export_cil: unsupported offset in struct %s CompoundInit" ci.cname)
       ) items;
       let struct_sz = require_bytes_sizeof ("struct " ^ ci.cname ^ " CompoundInit") cty in
       let cur_off = ref 0 in
       let active_bf : (int * int * string * Z.t) option ref = ref None in
       let parts_rev : J.t list ref = ref [] in
       let emit_item j = parts_rev := j :: !parts_rev in
       let flush_bf () =
         match !active_bf with
         | None -> ()
         | Some (u_off, u_bits, u_kind, acc_z) ->
           active_bf := None;
           if u_off < !cur_off then
             failwith (Printf.sprintf "export_cil: overlapping bitfield unit offset %d < %d in struct %s CompoundInit" u_off !cur_off ci.cname);
           if u_off > !cur_off then emit_item (space_json (u_off - !cur_off));
           let u_mask = Z.pred (Z.shift_left Z.one u_bits) in
           let norm_v = Z.logand acc_z u_mask in
           emit_item (`Assoc [ ("kind", str u_kind); ("value", z_j norm_v) ]);
           cur_off := u_off + (u_bits / 8)
       in
       let bf_unit_info (fty : typ) (ctx : string) : int * string =
         match (Ast_types.C.unroll fty).tnode with
         | TInt ik ->
           let (_, _, bits, k) = ikind_meta ik in
           if bits > 32 then failwith (Printf.sprintf "export_cil: unsupported %d-bit bitfield in %s" bits ctx);
           (bits, k)
         | TEnum ei ->
           let (_, _, bits, k) = ikind_meta ei.ekind in
           if bits > 32 then failwith (Printf.sprintf "export_cil: unsupported %d-bit enum bitfield in %s" bits ctx);
           (bits, k)
         | _ -> failwith (Printf.sprintf "export_cil: non-integer bitfield type in %s" ctx)
       in
       let rec eval_const_int_exp (e : exp) : Z.t option =
         match Cil.constFoldToInt e with
         | Some z -> Some z
         | None ->
           let ef = Cil.constFold true e in
           (match Cil.constFoldToInt ef with
            | Some z -> Some z
            | None ->
              match ef.enode with
              | Const (CInt64 (i, _, _)) -> Some i
              | Const (CChr c) -> Some (Z.of_int (Char.code c))
              | Const (CEnum ei) -> eval_const_int_exp ei.eival
              | CastE (ct, inner) ->
                (match eval_const_int_exp inner with
                 | None -> None
                 | Some v ->
                   match (Ast_types.C.unroll ct).tnode with
                   | TInt ik ->
                     let (_, sg, bits, _) = ikind_meta ik in
                     let mask = Z.pred (Z.shift_left Z.one bits) in
                     let m = Z.logand v mask in
                     if sg && Z.geq m (Z.shift_left Z.one (bits - 1)) then
                       Some (Z.sub m (Z.shift_left Z.one bits))
                     else Some m
                   | _ -> Some v)
              | UnOp (Neg, e1, _) -> Option.map Z.neg (eval_const_int_exp e1)
              | UnOp (BNot, e1, _) -> Option.map Z.lognot (eval_const_int_exp e1)
              | BinOp (op, e1, e2, _) ->
                (match eval_const_int_exp e1, eval_const_int_exp e2 with
                 | Some a, Some b ->
                   (match op with
                    | PlusA -> Some (Z.add a b)
                    | MinusA -> Some (Z.sub a b)
                    | Mult -> Some (Z.mul a b)
                    | Div when not (Z.equal b Z.zero) -> Some (Z.div a b)
                    | Mod when not (Z.equal b Z.zero) -> Some (Z.rem a b)
                    | BAnd -> Some (Z.logand a b)
                    | BOr -> Some (Z.logor a b)
                    | BXor -> Some (Z.logxor a b)
                    | Shiftlt when Z.geq b Z.zero && Z.fits_int b -> Some (Z.shift_left a (Z.to_int b))
                    | Shiftrt when Z.geq b Z.zero && Z.fits_int b -> Some (Z.shift_right a (Z.to_int b))
                    | _ -> None)
                 | _ -> None)
              | SizeOf t -> (try Some (Z.of_int (Cil.bytesSizeOf t)) with _ -> None)
              | SizeOfE e1 -> (try Some (Z.of_int (Cil.bytesSizeOf (Cil.typeOf e1))) with _ -> None)
              | _ -> None)
       in
       List.iter (fun fi ->
         let bit_off =
           try fst (Cil.bitsOffset cty (Field (fi, NoOffset)))
           with exn ->
             failwith (Printf.sprintf "export_cil: bitsOffset failed in struct %s.%s CompoundInit (%s)"
                         ci.cname fi.fname (Printexc.to_string exn))
         in
         if bit_off < 0 then
           failwith (Printf.sprintf "export_cil: negative bitsOffset %d in struct %s.%s CompoundInit" bit_off ci.cname fi.fname);
         match fi.fbitfield with
         | Some 0 ->
           flush_bf ()
         | Some w ->
           if is_packed_attrs ci.cattr then
             failwith (Printf.sprintf "export_cil: unsupported packed bitfield %s.%s in CompoundInit" ci.cname fi.fname);
           let (u_bits, u_kind) = bf_unit_info fi.ftype (ci.cname ^ "." ^ fi.fname) in
           let u_bytes = u_bits / 8 in
           let u_off = (bit_off / u_bits) * u_bytes in
           let bit_in_unit =
             let rem = bit_off mod u_bits in
             if Machine.little_endian () then rem else u_bits - rem - w
           in
           let acc0 =
             match !active_bf with
             | Some (ao, ab, ak, az) when ao = u_off && ab = u_bits && ak = u_kind -> az
             | Some _ -> flush_bf (); Z.zero
             | None -> Z.zero
           in
           let v_bits =
             if fi.fname = "" then Z.zero
             else
               match List.find_opt (function (Field (f2, NoOffset), _) -> f2.fname = fi.fname | _ -> false) items with
               | None -> Z.zero
               | Some (_, SingleInit e) ->
                 check_exp_supported_kinds e;
                 (match eval_const_int_exp e with
                  | Some v -> Z.logand v (Z.pred (Z.shift_left Z.one w))
                  | None -> failwith (Printf.sprintf "export_cil: non-constant bitfield initializer for %s.%s" ci.cname fi.fname))
               | Some (_, CompoundInit _) ->
                 failwith (Printf.sprintf "export_cil: unsupported CompoundInit for bitfield %s.%s" ci.cname fi.fname)
           in
           let acc1 = Z.logor acc0 (Z.shift_left v_bits bit_in_unit) in
           active_bf := Some (u_off, u_bits, u_kind, acc1)
         | None ->
           flush_bf ();
           if bit_off mod 8 <> 0 then
             failwith (Printf.sprintf "export_cil: unaligned plain field %s.%s in CompoundInit" ci.cname fi.fname);
           let foff = bit_off / 8 in
           if foff < !cur_off then
             failwith (Printf.sprintf "export_cil: overlapping field offset %d < %d in struct %s CompoundInit" foff !cur_off ci.cname);
           if foff > !cur_off then emit_item (space_json (foff - !cur_off));
           let found = List.find_opt (function (Field (f2, NoOffset), _) -> f2.fname = fi.fname | _ -> false) items in
           let fitems = export_global_init fi.ftype (Option.map snd found) in
           List.iter emit_item fitems;
           let fsz = require_bytes_sizeof ("field " ^ ci.cname ^ "." ^ fi.fname) fi.ftype in
           cur_off := foff + fsz
       ) fields;
       flush_bf ();
       let parts = List.rev !parts_rev in
       let tail_pad =
         if struct_sz < !cur_off then
           failwith (Printf.sprintf "export_cil: struct %s CompoundInit overflow (%d > %d)" ci.cname !cur_off struct_sz)
         else if struct_sz > !cur_off then
           [ space_json (struct_sz - !cur_off) ]
         else []
       in
       coalesce_spaces (parts @ tail_pad)
     | TArray (_, None) ->
       failwith "export_cil: incomplete array type in CompoundInit"
     | TComp ci ->
       let fields =
         match ci.cfields with
         | Some fs -> fs
         | None -> failwith (Printf.sprintf "export_cil: incomplete union %s in CompoundInit" ci.cname)
       in
       let union_sz = require_bytes_sizeof ("union " ^ ci.cname ^ " CompoundInit") cty in
       (match items with
        | [] -> [ space_json union_sz ]
        | [ (Field (f2, NoOffset), sub_init) ] ->
          if not (List.exists (fun fi -> fi.fname = f2.fname) fields) then
            failwith (Printf.sprintf "export_cil: unknown field %s in union %s CompoundInit" f2.fname ci.cname);
          if f2.fbitfield <> None then
            failwith (Printf.sprintf "export_cil: unsupported bitfield %s.%s in union CompoundInit" ci.cname f2.fname);
          let fsz = require_bytes_sizeof ("union field " ^ ci.cname ^ "." ^ f2.fname) f2.ftype in
          if fsz > union_sz then
            failwith (Printf.sprintf "export_cil: union field %s.%s size %d exceeds union size %d" ci.cname f2.fname fsz union_sz);
          let fitems = export_global_init f2.ftype (Some sub_init) in
          let tail_pad = if union_sz > fsz then [ space_json (union_sz - fsz) ] else [] in
          coalesce_trailing_zeros_j (coalesce_spaces (fitems @ tail_pad))
        | _ ->
          failwith (Printf.sprintf "export_cil: unsupported union %s CompoundInit (expected single field)" ci.cname))
     | _ ->
       failwith "export_cil: unsupported type in CompoundInit")

let feedback_to_string = function
  | Property_status.Feedback.Never_tried -> "never_tried"
  | Considered_valid -> "considered_valid" | Valid -> "valid"
  | Valid_under_hyp -> "valid_under_hyp" | Unknown -> "unknown"
  | Invalid -> "invalid" | Invalid_under_hyp -> "invalid_under_hyp"
  | Invalid_but_dead -> "invalid_but_dead" | Valid_but_dead -> "valid_but_dead"
  | Unknown_but_dead -> "unknown_but_dead" | Inconsistent -> "inconsistent"

let property_kind = function
  | Property.IPCodeAnnot { ica_ca; _ } ->
    if Alarms.find ica_ca <> None then "alarm" else "acsl_assert"
  | Property.IPPredicate { ip_kind; _ } ->
    (match ip_kind with
     | Property.PKRequires _ -> "acsl_requires" | Property.PKEnsures _ -> "acsl_ensures"
     | Property.PKAssumes _ -> "acsl_assumes" | Property.PKTerminates -> "acsl_terminates")
  | Property.IPAssigns _ -> "acsl_assigns" | Property.IPFrom _ -> "acsl_from"
  | Property.IPDecrease _ -> "acsl_variant"
  | Property.IPBehavior _ | Property.IPComplete _ | Property.IPDisjoint _ -> "acsl_behavior"
  | Property.IPAllocation _ -> "acsl_allocates" | Property.IPReachable _ -> "reachable"
  | _ -> "other"

let export_properties () : J.t =
  let eva_ok =
    Eva.Analysis.is_computed () &&
    (try
       let main_kf = Globals.Functions.find_by_name (Kernel.MainFunction.get ()) in
       Eva.Results.is_called main_kf
     with Not_found -> false)
  in
  let props = ref [] in
  Property_status.iter (fun p ->
    let loc = Property.location p in
    let kf_opt = Property.get_kf p in
    let kf_name = Option.fold ~none:"<global>" ~some:Kernel_function.get_name kf_opt in
    let eva_unreached_fn =
      eva_ok &&
      (match kf_opt with
       | Some kf -> not (Eva.Results.is_called kf)
       | None -> false)
    in
    props :=
      (`Assoc [
        ("kind", str (property_kind p));
        ("status", str (feedback_to_string (Property_status.Feedback.get p)));
        ("function", str kf_name);
        ("eva_unreached_fn", bool_j eva_unreached_fn);
        ("file", str (Format.asprintf "%a" Fclib.Fileloc.pretty loc));
        ("line", int_j (Fclib.Fileloc.line loc));
        ("user_loc", bool_j (is_user_loc loc));
        ("description", str (Format.asprintf "%a" Property.pretty p));
      ]) :: !props
  );
  `List (List.rev !props)

let pow2_align (z : Z.t) : Z.t =
  if Z.equal (Z.erem z (Z.of_int 8)) Z.zero then Z.of_int 8
  else if Z.equal (Z.erem z (Z.of_int 4)) Z.zero then Z.of_int 4
  else if Z.equal (Z.erem z (Z.of_int 2)) Z.zero then Z.of_int 2
  else Z.one

let ival_align (ival : Ival.t) (mn : Z.t) (mx : Z.t) : Z.t =
  if Z.equal mn mx then pow2_align mn
  else
    let (_, _, rem, modu) = Ival.min_max_r_mod ival in
    if Z.gt modu Z.zero then pow2_align (Z.gcd rem modu) else Z.one

let base_byte_size_opt (b : Base.t) : Z.t option =
  if Base.is_null b then None
  else
    try
      let bits = Z_or_top.project (Base.bits_sizeof b) in
      if Z.gt bits Z.zero && Z.equal (Z.erem bits (Z.of_int 8)) Z.zero then
        Some (Z.div bits (Z.of_int 8))
      else None
    with _ -> None

let int_bounds_fields (ik : ikind) (mn : Z.t) (mx : Z.t) =
  let (_, sg, bits, _) = ikind_meta ik in
  [ ("signed", bool_j sg); ("bits", int_j bits); ("min", z_j mn); ("max", z_j mx) ]

let fval_scaled_bounds (fv : Fval.t) : (Z.t * Z.t) option =
  match Fval.min_and_max fv with
  | Some (fl, fh), false when Fval.F.is_finite fl && Fval.F.is_finite fh ->
    let lo_f = Fval.F.to_float fl and hi_f = Fval.F.to_float fh in
    let lo_s = floor (lo_f *. 1024.0) and hi_s = ceil (hi_f *. 1024.0) in
    if Float.is_finite lo_s && Float.is_finite hi_s
       && lo_s >= -1e15 && hi_s <= 1e15 then
      Some (Z.of_float lo_s, Z.of_float hi_s)
    else None
  | _ -> None

let fkind_bits = function
  | FFloat | FFloat32 -> 32
  | FDouble | FFloat64 -> 64
  | FLongDouble -> failwith "export_cil: unsupported float kind FLongDouble"

let export_eva_ptr_for_var req vi : J.t option =
  try
    let cv = Eva.Results.(req |> eval_var vi |> as_cvalue) in
    if Cvalue.V.is_bottom cv || Cvalue.V.is_topint cv then None
    else if Cvalue.V.is_zero cv then
      Some (`Assoc [ ("var", str vi.vname); ("vid", int_j vi.vid); ("kind", str "null") ])
    else
      let has_null = Cvalue.V.contains_zero cv in
      let entries = ref [] and valid = ref true in
      (try
         Cvalue.V.fold_i (fun b ival () ->
           if Base.is_null b then begin
             match Ival.min_and_max ival with
             | Some mn, Some mx when Z.equal mn Z.zero && Z.equal mx Z.zero -> ()
             | _ -> valid := false
           end else
             match base_byte_size_opt b, Ival.min_and_max ival with
             | Some bsz, (Some mn, Some mx) when Z.geq mn Z.zero && Z.leq mx bsz ->
               entries := (Format.asprintf "%a" Base.pretty b, mn, mx, bsz, ival_align ival mn mx) :: !entries
             | _ -> valid := false
         ) cv ()
       with _ -> valid := false);
      if not !valid then None
      else
        match !entries with
        | [] -> None
        | [ (bname, mn, mx, bsz, al) ] when not has_null ->
          Some (`Assoc [
            ("var", str vi.vname); ("vid", int_j vi.vid); ("kind", str "ptr");
            ("base", str bname); ("min_off", z_j mn); ("max_off", z_j mx);
            ("buf_size", z_j bsz); ("align", z_j al);
          ])
        | (_, mn0, mx0, bsz0, al0) :: tl ->
          let (mn, mx, min_rem, al) =
            List.fold_left (fun (amn, amx, arem, aal) (_, mn1, mx1, bsz1, al1) ->
              (Z.min amn mn1, Z.max amx mx1, Z.min arem (Z.sub bsz1 mx1), Z.gcd aal al1)
            ) (mn0, mx0, Z.sub bsz0 mx0, al0) tl
          in
          if Z.geq min_rem Z.zero && Z.gt al Z.zero then
            Some (`Assoc [
              ("var", str vi.vname); ("vid", int_j vi.vid);
              ("kind", str (if has_null then "ptr_opt" else "ptr_bound"));
              ("min_off", z_j mn); ("max_off", z_j mx); ("min_rem", z_j min_rem); ("align", z_j al);
            ])
          else None
  with _ -> None

let export_eva_val_for_var req vi : J.t option =
  match (Ast_types.C.unroll vi.vtype).tnode with
  | TInt ik ->
    (match Eva.Results.(req |> eval_var vi |> as_ival) with
     | Ok ival ->
       (match Ival.min_and_max ival with
        | Some mn, Some mx ->
          Some (`Assoc ([ ("var", str vi.vname); ("vid", int_j vi.vid); ("kind", str "int") ]
                        @ int_bounds_fields ik mn mx))
        | _ -> None)
     | Error _ -> None)
  | TFloat fk ->
    (match Eva.Results.(req |> eval_var vi |> as_fval) with
     | Ok fv ->
       (match fval_scaled_bounds fv with
        | Some (mn_s, mx_s) ->
          Some (`Assoc [
            ("var", str vi.vname); ("vid", int_j vi.vid); ("kind", str "float");
            ("bits", int_j (fkind_bits fk)); ("min_scaled", z_j mn_s); ("max_scaled", z_j mx_s);
          ])
        | None -> None)
     | Error _ -> None)
  | TPtr _ -> export_eva_ptr_for_var req vi
  | _ -> None

let export_eva_entry_slots req (formals : varinfo list) : J.t list =
  List.concat_map (fun vi ->
    match (Ast_types.C.unroll vi.vtype).tnode with
    | TPtr pt ->
      (match (Ast_types.C.unroll pt).tnode, export_eva_ptr_for_var req vi with
       | TComp ci, Some (`Assoc kvs) when ci.cstruct && List.assoc_opt "kind" kvs = Some (str "ptr") ->
         let bname = match List.assoc_opt "base" kvs with Some (`String s) -> s | _ -> "" in
         let comp_ty = mk_typ (TComp ci) in
         let ptr_exp = Cil.dummy_exp (Lval (Var vi, NoOffset)) in
         List.filter_map (fun fi ->
           let bit_off = try fst (Cil.bitsOffset comp_ty (Field (fi, NoOffset))) with _ -> -1 in
           if bit_off < 0 || bit_off mod 8 <> 0 || fi.fbitfield <> None then None
           else
             match (Ast_types.C.unroll fi.ftype).tnode with
             | TInt ik ->
               (match Eva.Results.(req |> eval_lval (Mem ptr_exp, Field (fi, NoOffset)) |> as_ival) with
                | Ok ival ->
                  (match Ival.min_and_max ival with
                   | Some mn, Some mx ->
                     Some (`Assoc ([
                       ("ptr_var", str vi.vname); ("base", str bname);
                       ("field", str fi.fname); ("offset", int_j (bit_off / 8));
                       ("type", export_type fi.ftype); ("kind", str "int");
                     ] @ int_bounds_fields ik mn mx))
                   | _ -> None)
                | Error _ -> None)
             | TFloat fk ->
               (match Eva.Results.(req |> eval_lval (Mem ptr_exp, Field (fi, NoOffset)) |> as_fval) with
                | Ok fv ->
                  (match fval_scaled_bounds fv with
                   | Some (mn_s, mx_s) ->
                     Some (`Assoc [
                       ("ptr_var", str vi.vname); ("base", str bname);
                       ("field", str fi.fname); ("offset", int_j (bit_off / 8));
                       ("type", export_type fi.ftype); ("kind", str "float");
                       ("bits", int_j (fkind_bits fk)); ("min_scaled", z_j mn_s); ("max_scaled", z_j mx_s);
                     ])
                   | None -> None)
                | Error _ -> None)
             | _ -> None
         ) (Option.value ~default:[] ci.cfields)
       | _ -> [])
    | _ -> []
  ) formals

let export_eva_return_bounds kf : J.t =
  try
    let ret_st = Kernel_function.find_return kf in
    if not (Eva.Results.is_reachable ret_st) then `Null
    else
      match ret_st.skind with
      | Return (Some e, _) ->
        (match (Ast_types.C.unroll (Cil.typeOf e)).tnode with
         | TInt ik ->
           (match Eva.Results.(before ret_st |> eval_exp e |> as_ival) with
            | Ok ival ->
              (match Ival.min_and_max ival with
               | Some mn, Some mx -> `Assoc (("kind", str "int") :: int_bounds_fields ik mn mx)
               | _ -> `Null)
            | Error _ -> `Null)
         | _ -> `Null)
      | _ -> `Null
  with _ -> `Null

let export_eva_invariants (user_fns : fundec list) : J.t =
  if not (Eva.Analysis.is_computed ()) then `List []
  else
    `List (List.filter_map (fun fd ->
      let kf = Globals.Functions.get fd.svar in
      if not (Eva.Results.are_available kf) then None
      else
        let non_ghost_formals = List.filter (fun vi -> not vi.vghost) fd.sformals in
        let non_ghost_locals = List.filter (fun vi -> not vi.vghost) fd.slocals in
        let track_vars =
          List.filter (fun vi ->
            match (Ast_types.C.unroll vi.vtype).tnode with TInt _ | TFloat _ | TPtr _ -> true | _ -> false
          ) (non_ghost_formals @ non_ghost_locals)
        in
        let start_req = Eva.Results.at_start_of kf in
        let stmt_bounds =
          List.filter_map (fun st ->
            if st.ghost || not (Eva.Results.is_reachable st) then None
            else
              let bs = List.filter_map (export_eva_val_for_var (Eva.Results.before st)) track_vars in
              Some (`Assoc [ ("sid", int_j st.sid); ("reachable", bool_j true); ("bounds", `List bs) ])
          ) fd.sallstmts
        in
        Some (`Assoc [
          ("function", str (canonical_var_name fd.svar.vname));
          ("reached_stmts", int_j (List.length stmt_bounds));
          ("total_stmts", int_j (List.length fd.sallstmts));
          ("entry_bounds", `List (List.filter_map (export_eva_val_for_var start_req) non_ghost_formals));
          ("entry_slots", `List (export_eva_entry_slots start_req non_ghost_formals));
          ("return_bounds", export_eva_return_bounds kf);
          ("stmt_bounds", `List stmt_bounds);
        ])
    ) user_fns)

let export_all (out_path : string) =
  reset_strlits ();
  let file = Ast.get () in
  let machdep_j = `Assoc [
    ("name", str (Machine.machdep_name ()));
    ("ptr_size", int_j (Machine.Sizeof.ptr ()));
    ("big_endian", bool_j (not (Machine.little_endian ())));
    ("char_signed", bool_j (not (Machine.char_is_unsigned ())));
    ("sizeof_short", int_j (Machine.Sizeof.short ()));
    ("sizeof_int", int_j (Machine.Sizeof.int ()));
    ("sizeof_long", int_j (Machine.Sizeof.long ()));
    ("sizeof_longlong", int_j (Machine.Sizeof.longlong ()));
    ("sizeof_float", int_j (Machine.Sizeof.float ()));
    ("sizeof_double", int_j (Machine.Sizeof.double ()));
    ("alignof_short", int_j (Machine.Alignof.short ()));
    ("alignof_int", int_j (Machine.Alignof.int ()));
    ("alignof_long", int_j (Machine.Alignof.long ()));
    ("alignof_longlong", int_j (Machine.Alignof.longlong ()));
    ("alignof_float", int_j (Machine.Alignof.float ()));
    ("alignof_double", int_j (Machine.Alignof.double ()));
    ("alignof_ptr", int_j (Machine.Alignof.ptr ()));
  ] in
  let composites = ref [] and globals = ref [] and functions = ref [] in
  let user_fundecs = ref [] and exports = ref [] in
  let defined_syms : (string, unit) Hashtbl.t = Hashtbl.create 32 in
  let import_tbl : (string, J.t) Hashtbl.t = Hashtbl.create 16 in
  let import_order = ref [] in
  let is_internal_extern_name nm =
    String.starts_with ~prefix:"__fc_" nm || String.starts_with ~prefix:"__builtin_" nm ||
    String.starts_with ~prefix:"__compcert_" nm || String.starts_with ~prefix:"Frama_C_" nm
  in
  let export_fn_sig_type (vty : typ) : J.t =
    match (Ast_types.C.unroll vty).tnode with
    | TFun (ret, args_opt, is_va) ->
      let param_t t = match (Ast_types.C.unroll t).tnode with TArray (et, _) -> export_type (mk_typ (TPtr et)) | _ -> export_type t in
      let args =
        match args_opt with
        | None -> []
        | Some lst ->
          List.filter_map (fun (_, at, pattrs) ->
            if is_ghost_param at pattrs then None else Some (param_t at)
          ) lst
      in
      `Assoc [
        ("kind", str "function"); ("ret", export_type ret);
        ("args", `List args); ("vararg", bool_j is_va);
      ]
    | _ ->
      failwith "export_cil: expected function type in function signature"
  in
  let record_import nm is_fn ty_j ro vol =
    if not (Hashtbl.mem defined_syms nm) && not (is_internal_extern_name nm) && not (Hashtbl.mem import_tbl nm) then begin
      Hashtbl.replace import_tbl nm (`Assoc [
        ("name", str nm); ("is_func", bool_j is_fn); ("type", ty_j);
        ("readonly", bool_j ro); ("volatile", bool_j vol);
      ]);
      import_order := nm :: !import_order
    end
  in
  (* Compute strictly read-only / pure user functions (zero writes to globals,
     caller-visible memory, or volatile locations, and no calls to impure
     functions except memcpy into a stack local) so order-independent expressions
     like R(x,28) ^ R(x,34) or get_unaligned(a) ^ get_unaligned(b) are not
     falsely flagged as evaluation-order side-effect hazards. *)
  Hashtbl.clear pure_fns;
  Hashtbl.clear readonly_mem_fns;
  (* Seed pure_fns strictly with audited ExtPure math/char/byte-order functions
     (zero global/memory/volatile side effects).
     NEVER include volatile or impure functions (mbedtls_ct_compiler_opaque, time, getpid, random, strerror, etc.). *)
  List.iter (fun nm -> Hashtbl.replace pure_fns nm ())
    [ "abs"; "labs"; "llabs"; "tolower"; "toupper";
      "fabs"; "fabsf"; "sqrt"; "sqrtf"; "cbrtf";
      "exp"; "expf"; "pow"; "powf"; "ldexp";
      "floor"; "floorf"; "ceil"; "ceilf"; "rint"; "rintf";
      "copysign"; "copysignf"; "scalbn";
      "sin"; "sinf"; "cos"; "cosf"; "tan"; "tanf";
      "asin"; "acos"; "atan"; "atan2"; "atan2f";
      "log"; "logf"; "log10"; "fmod"; "fmodf";
      "isnan"; "isinf"; "isfinite"; "__isnan"; "__isinf"; "__finite";
      "ntohl"; "htonl"; "ntohs"; "htons" ];
  (* Audited ExtReadOnlyMem libc functions: pure only when an UnspecifiedSequence performs zero memory writes
     and zero volatile accesses. *)
  List.iter (fun nm -> Hashtbl.replace readonly_mem_fns nm ())
    [ "strlen"; "strnlen"; "memcmp"; "memchr"; "strcmp"; "strncmp"; "strchr"; "strrchr"; "strstr" ];
  let user_fds =
    List.filter_map (function GFun (fd, loc) when is_user_loc loc && not fd.svar.vghost -> Some fd | _ -> None) file.globals
  in
  let rec exp_is_pure (e : exp) : bool =
    match e.enode with
    | Lval lv -> not (lval_is_volatile lv) && (match fst lv with Var _ -> true | Mem e1 -> exp_is_pure e1)
    | AddrOf (Mem e1, _) | StartOf (Mem e1, _) | UnOp (_, e1, _) | CastE (_, e1) -> exp_is_pure e1
    | BinOp (_, e1, e2, _) -> exp_is_pure e1 && exp_is_pure e2
    | _ -> true
  in
  let is_local_addr_arg (local_vids : (int, unit) Hashtbl.t) (e : exp) : bool =
    let rec strip (ex : exp) = match ex.enode with CastE (_, inner) -> strip inner | _ -> ex in
    match (strip e).enode with
    | AddrOf (Var vi, _) | StartOf (Var vi, _) ->
      (not vi.vglob) && (not (is_type_volatile vi.vtype)) && Hashtbl.mem local_vids vi.vid
    | _ -> false
  in
  let rec stmt_is_pure (local_vids : (int, unit) Hashtbl.t) (s : stmt) : bool =
    if s.ghost then true
    else
    match s.skind with
    | Instr (Set ((Var vi, _), e, _)) ->
      (not vi.vglob) && (not (is_type_volatile vi.vtype)) && exp_is_pure e
    | Instr (Set ((Mem _, _), _, _)) -> false
    | Instr (Call (ret_opt, Var fn_vi, args, _)) ->
      let ret_ok =
        match ret_opt with
        | None -> true
        | Some (Var vi, _) -> (not vi.vglob) && (not (is_type_volatile vi.vtype))
        | Some (Mem _, _) -> false
      in
      let fn_ok =
        Hashtbl.mem pure_fns fn_vi.vname ||
        (fn_vi.vname = "memcpy" &&
         match args with
         | [ dst; src; sz ] -> is_local_addr_arg local_vids dst && exp_is_pure src && exp_is_pure sz
         | _ -> false)
      in
      ret_ok && fn_ok && List.for_all exp_is_pure args
    | Instr (Call (_, Mem _, _, _)) -> false
    | Instr (Local_init (vi, AssignInit (SingleInit e), _)) ->
      (not vi.vglob) && (not (is_type_volatile vi.vtype)) && exp_is_pure e
    | Instr (Local_init (vi, ConsInit (fn_vi, args, _), _)) ->
      (not vi.vglob) && Hashtbl.mem pure_fns fn_vi.vname && List.for_all exp_is_pure args
    | Instr (Local_init (_, AssignInit (CompoundInit _), _)) -> false
    | Instr (Asm _) -> false
    | Instr (Skip _ | Code_annot _) -> true
    | Return (None, _) | Break _ | Continue _ -> true
    | Return (Some e, _) -> exp_is_pure e
    | If (c, tb, eb, _) ->
      exp_is_pure c && List.for_all (stmt_is_pure local_vids) tb.bstmts && List.for_all (stmt_is_pure local_vids) eb.bstmts
    | Switch (e, blk, _, _) -> exp_is_pure e && List.for_all (stmt_is_pure local_vids) blk.bstmts
    | Loop (_, blk, _, _, _) | Block blk -> List.for_all (stmt_is_pure local_vids) blk.bstmts
    | UnspecifiedSequence items -> List.for_all (fun (st, _, _, _, _) -> stmt_is_pure local_vids st) items
    | Goto _ | Throw _ | TryCatch _ | TryFinally _ | TryExcept _ -> false
  in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter (fun fd ->
      if not (Hashtbl.mem pure_fns fd.svar.vname) then begin
        let local_vids = Hashtbl.create 16 in
        List.iter (fun vi -> Hashtbl.replace local_vids vi.vid ()) fd.slocals;
        if List.for_all (stmt_is_pure local_vids) fd.sbody.bstmts then begin
          Hashtbl.replace pure_fns fd.svar.vname ();
          changed := true
        end
      end
    ) user_fds
  done;
  (* Collect static local vorig_name counts and non-pointer referenced composites
     (so system-header composites directly instantiated by user code, e.g. struct
     termios, are exported and validated lockstep against CompCert). *)
  let orig_name_counts : (string, int) Hashtbl.t = Hashtbl.create 32 in
  let bump_name nm =
    let c = Option.value ~default:0 (Hashtbl.find_opt orig_name_counts nm) in
    Hashtbl.replace orig_name_counts nm (c + 1)
  in
  List.iter (function
    | GFun (fd, loc) when is_user_loc loc && not fd.svar.vghost ->
      Hashtbl.replace defined_syms fd.svar.vname ();
      bump_name fd.svar.vname
    | GVar (vi, init_info, loc) when is_user_loc loc && not vi.vghost ->
      Hashtbl.replace defined_syms vi.vname ();
      bump_name vi.vname;
      if vi.vorig_name <> "" && vi.vorig_name <> vi.vname then bump_name vi.vorig_name;
      (match init_info.init with
       | Some (StrInit (Str s)) when is_fc_strlit_name vi.vname ->
         Hashtbl.replace fc_lit_canon vi.vname ("__fc_strlit_" ^ Digest.to_hex (Digest.string s));
         Hashtbl.replace fc_strlit_payload vi.vid s
       | Some (StrInit (Wstr ws)) when is_fc_wstrlit_name vi.vname ->
         Hashtbl.replace fc_lit_canon vi.vname (wstrlit_canon_name ws);
         Hashtbl.replace fc_wstrlit_payload vi.vid ws
       | _ -> ())
    | _ -> ()
  ) file.globals;
  List.iter (function
    | GVar (vi, _, loc) when is_user_loc loc && not vi.vghost && vi.vstorage = Static
        && (not (is_fc_strlit_name vi.vname))
        && (not (is_fc_wstrlit_name vi.vname))
        && vi.vorig_name <> "" && vi.vorig_name <> vi.vname ->
      if Hashtbl.find_opt orig_name_counts vi.vorig_name = Some 1 then
        Hashtbl.replace fc_lit_canon vi.vname vi.vorig_name
    | GFun (fd, loc) when is_user_loc loc && not fd.svar.vghost && fd.svar.vstorage = Static ->
      let nm = fd.svar.vname in
      let suf = "__fc_inline" in
      let slen = String.length suf in
      if String.ends_with ~suffix:suf nm && String.length nm > slen then begin
        let stripped = String.sub nm 0 (String.length nm - slen) in
        if not (Hashtbl.mem orig_name_counts stripped) then begin
          Hashtbl.replace orig_name_counts stripped 1;
          Hashtbl.replace defined_syms stripped ();
          Hashtbl.replace fc_lit_canon nm stripped
        end
      end
    | _ -> ()
  ) file.globals;
  let referenced_ckeys : (int, unit) Hashtbl.t = Hashtbl.create 16 in
  let referenced_lit_vids : (int, unit) Hashtbl.t = Hashtbl.create 16 in
  let referenced_varargs : (string, varinfo) Hashtbl.t = Hashtbl.create 16 in
  let referenced_vararg_order : string list ref = ref [] in
  let mark_var_ref (vi : varinfo) =
    if is_fc_strlit_name vi.vname || is_fc_wstrlit_name vi.vname then
      Hashtbl.replace referenced_lit_vids vi.vid ();
    if not vi.vghost && not (Hashtbl.mem defined_syms vi.vname) && not (is_internal_extern_name vi.vname) then
      match (Ast_types.C.unroll vi.vtype).tnode with
      | TFun (_, _, true) ->
        if not (Hashtbl.mem referenced_varargs vi.vname) then begin
          Hashtbl.replace referenced_varargs vi.vname vi;
          referenced_vararg_order := vi.vname :: !referenced_vararg_order
        end
      | _ -> ()
  in
  let rec mark_value_type (t : typ) =
    match (Ast_types.C.unroll t).tnode with
    | TComp ci ->
      if not (Hashtbl.mem referenced_ckeys ci.ckey) then begin
        Hashtbl.replace referenced_ckeys ci.ckey ();
        Option.iter (List.iter (fun fi -> mark_value_type fi.ftype)) ci.cfields
      end
    | TArray (et, _) -> mark_value_type et
    | TFun (rt, args_opt, _) ->
      mark_value_type rt;
      Option.iter (List.iter (fun (_, at, _) -> mark_value_type at)) args_opt
    | TPtr pt ->
      (match (Ast_types.C.unroll pt).tnode with
       | TFun _ -> mark_value_type pt
       | _ -> ())
    | _ -> ()
  in
  let rec mark_offset = function
    | NoOffset -> ()
    | Field (fi, rest) ->
      mark_value_type (mk_typ (TComp fi.fcomp));
      mark_offset rest
    | Index (e, rest) -> mark_exp e; mark_offset rest
  and mark_exp (e : exp) =
    match e.enode with
    | Lval (h, off) | AddrOf (h, off) | StartOf (h, off) ->
      (match h with
       | Mem e1 ->
         mark_exp e1;
         (match (Ast_types.C.unroll (Cil.typeOf e1)).tnode with
          | TPtr pt | TArray (pt, _) -> mark_value_type pt
          | _ -> ())
       | Var vi -> mark_var_ref vi; mark_value_type vi.vtype);
      mark_offset off
    | UnOp (_, e1, _) -> mark_exp e1
    | CastE (t, e1) -> mark_value_type t; mark_exp e1
    | BinOp (_, e1, e2, _) -> mark_exp e1; mark_exp e2
    | SizeOf t | AlignOf (t, _) -> mark_value_type t
    | SizeOfE e1 | AlignOfE (e1, _) -> mark_value_type (Cil.typeOf e1)
    | _ -> ()
  in
  let rec mark_init = function
    | SingleInit e -> mark_exp e
    | CompoundInit (_, xs) -> List.iter (fun (o, si) -> mark_offset o; mark_init si) xs
  in
  let rec mark_local_init (vi : varinfo) (off : offset) (init : init) =
    let lval_ty = Cil.typeOfLval (Var vi, off) in
    match local_char_array_str_init lval_ty init, local_wchar_array_str_init lval_ty init with
    | Some _, _ | _, Some _ -> ()
    | None, None ->
      (match init with
       | SingleInit e -> mark_exp e
       | CompoundInit (_, xs) ->
         List.iter (fun (o, si) ->
           mark_offset o;
           mark_local_init vi (Cil.addOffset o off) si
         ) xs)
  in
  let rec mark_stmt (s : stmt) =
    if s.ghost then ()
    else
    match s.skind with
    | Instr (Set ((Var vi, _), _, _)) when vi.vghost -> ()
    | Instr (Set ((h, off), e, _)) ->
      (match h with
       | Mem e1 ->
         mark_exp e1;
         (match (Ast_types.C.unroll (Cil.typeOf e1)).tnode with
          | TPtr pt | TArray (pt, _) -> mark_value_type pt
          | _ -> ())
       | Var vi -> mark_var_ref vi; mark_value_type vi.vtype);
      mark_offset off; mark_exp e
    | Instr (Call (_, Var fn_vi, _, _)) when fn_vi.vghost -> ()
    | Instr (Call (ret_opt, h, args, _)) ->
      (match ret_opt with
       | Some (Mem e1, off) ->
         mark_exp e1;
         (match (Ast_types.C.unroll (Cil.typeOf e1)).tnode with
          | TPtr pt | TArray (pt, _) -> mark_value_type pt
          | _ -> ());
         mark_offset off
       | Some (Var vi, off) -> mark_var_ref vi; mark_value_type vi.vtype; mark_offset off
       | None -> ());
      (match h with Mem e1 -> mark_exp e1 | Var vi -> mark_var_ref vi);
      List.iter mark_exp args
    | Instr (Local_init (vi, _, _)) when vi.vghost -> ()
    | Instr (Local_init (vi, AssignInit init, _)) ->
      mark_value_type vi.vtype;
      mark_local_init vi NoOffset init
    | Instr (Local_init (vi, ConsInit (fn_vi, args, _), _)) ->
      mark_var_ref fn_vi; mark_value_type vi.vtype; List.iter mark_exp args
    | Return (Some e, _) -> mark_exp e
    | If (c, tb, eb, _) -> mark_exp c; List.iter mark_stmt tb.bstmts; List.iter mark_stmt eb.bstmts
    | Switch (e, blk, _, _) -> mark_exp e; List.iter mark_stmt blk.bstmts
    | Loop (_, blk, _, _, _) | Block blk -> List.iter mark_stmt blk.bstmts
    | UnspecifiedSequence items -> List.iter (fun (st, _, _, _, _) -> mark_stmt st) items
    | _ -> ()
  in
  List.iter (function
    | GVar (vi, init_info, loc) when is_user_loc loc && not vi.vghost ->
      mark_value_type vi.vtype;
      (match init_info.init with Some (CInit ci) -> mark_init ci | _ -> ())
    | GFun (fd, loc) when is_user_loc loc && not fd.svar.vghost ->
      mark_value_type fd.svar.vtype;
      List.iter (fun vi -> if not vi.vghost then mark_value_type vi.vtype) (fd.sformals @ fd.slocals);
      List.iter mark_stmt fd.sbody.bstmts
    | GFunDecl (_, vi, loc) when is_user_loc loc && not vi.vghost ->
      mark_value_type vi.vtype
    | _ -> ()
  ) file.globals;
  (* Sound layout-invariant check for no-op `#pragma pack(1)` composites:
     a packed struct/union whose every member (recursively) has natural
     alignment 1, zero bitfields, zero alignas > 1, and whose packed sizeof
     and every field offset equal the natural unpacked layout (alignof = 1)
     produces the exact same CompCert 3.18 ABI layout with or without packing. *)
  let rec type_natural_align_is_one (visited : int list) (t : typ) : bool =
    let align_ok attrs =
      match extract_alignas_attrs attrs with
      | None | Some 1 -> true
      | Some _ -> false
    in
    if not (align_ok t.tattr) then false
    else
      match t.tnode with
      | TInt (IBool | IChar | ISChar | IUChar) -> true
      | TEnum ei ->
        (match ei.ekind with IBool | IChar | ISChar | IUChar -> true | _ -> false)
      | TNamed ti -> type_natural_align_is_one visited ti.ttype
      | TArray (et, Some _) -> type_natural_align_is_one visited et
      | TComp sub ->
        if List.mem sub.ckey visited || not (align_ok sub.cattr) then false
        else
          (match sub.cfields with
           | None | Some [] -> false
           | Some sfs ->
             let v' = sub.ckey :: visited in
             List.for_all (fun sfi ->
               sfi.fbitfield = None
               && align_ok sfi.fattr
               && type_natural_align_is_one v' sfi.ftype
             ) sfs)
      | _ -> false
  in
  let is_noop_packed_comp (ci : compinfo) (fields : fieldinfo list) (comp_sizeof : int) (comp_alignof : int) : bool =
    is_packed_attrs ci.cattr
    && fields <> []
    && comp_alignof = 1
    && (match extract_alignas_attrs ci.cattr with None | Some 1 -> true | Some _ -> false)
    && List.for_all (fun fi ->
         fi.fbitfield = None
         && (match extract_alignas_attrs fi.fattr with None | Some 1 -> true | Some _ -> false)
         && type_natural_align_is_one [ ci.ckey ] fi.ftype
       ) fields
    &&
    let comp_ty = mk_typ (TComp ci) in
    let rec check_offsets cur_off max_sz = function
      | [] ->
        let expected_sz = if ci.cstruct then cur_off else max_sz in
        comp_sizeof = expected_sz
      | fi :: rest ->
        (try
           let f_sz = Cil.bytesSizeOf fi.ftype in
           let (bit_off, _) = Cil.bitsOffset comp_ty (Field (fi, NoOffset)) in
           let expected_off = if ci.cstruct then cur_off else 0 in
           if f_sz < 0 || bit_off <> expected_off * 8 then false
           else if ci.cstruct then check_offsets (cur_off + f_sz) max_sz rest
           else check_offsets cur_off (max max_sz f_sz) rest
         with _ -> false)
    in
    check_offsets 0 0 fields
  in
  List.iter (function
    | GCompTag (ci, _) when Hashtbl.mem referenced_ckeys ci.ckey ->
      check_no_abi_attrs ("composite " ^ ci.cname) ci.cattr;
      let comp_ty = mk_typ (TComp ci) in
      let fields =
        match ci.cfields with
        | Some fs -> fs
        | None -> failwith (Printf.sprintf "export_cil: incomplete composite %s has no fields" ci.cname)
      in
      let fields_j =
        let is_packed_comp = is_packed_attrs ci.cattr in
        List.map (fun fi ->
          let bit_off =
            try fst (Cil.bitsOffset comp_ty (Field (fi, NoOffset)))
            with exn ->
              failwith (Printf.sprintf "export_cil: bitsOffset failed for %s.%s (%s)" ci.cname fi.fname (Printexc.to_string exn))
          in
          if bit_off < 0 then
            failwith (Printf.sprintf "export_cil: negative bitsOffset %d for %s.%s" bit_off ci.cname fi.fname);
          let f_alignas_j =
            match extract_alignas_attrs fi.fattr with
            | Some a -> int_j a
            | None -> `Null
          in
          match fi.fbitfield with
          | None ->
            `Assoc [
              ("name", str fi.fname);
              ("type", export_type ~allow_incomplete_array:(is_flex_array_field fi) fi.ftype);
              ("offset", int_j (bit_off / 8));
              ("is_bitfield", bool_j (bit_off mod 8 <> 0));
              ("bit_offset", int_j (bit_off mod 8));
              ("bit_width", int_j 0);
              ("padding", bool_j false);
              ("alignas", f_alignas_j);
            ]
          | Some w ->
            let unit_bits =
              match (Ast_types.C.unroll fi.ftype).tnode with
              | TInt ik -> let (_, _, bits, _) = ikind_meta ik in bits
              | TEnum ei -> let (_, _, bits, _) = ikind_meta ei.ekind in bits
              | _ -> 32
            in
            let is_pad = fi.fname = "" || w = 0 in
            let (byte_ofs, bit_ofs) =
              if w = 0 then (bit_off / 8, 0)
              else if is_packed_comp then (bit_off / 8, bit_off mod 8)
              else
                let u_bytes = unit_bits / 8 in
                let u_idx = bit_off / unit_bits in
                let rem = bit_off mod unit_bits in
                let bo = if Machine.little_endian () then rem else unit_bits - rem - w in
                (u_idx * u_bytes, bo)
            in
            `Assoc [
              ("name", str fi.fname);
              ("type", export_type ~allow_incomplete_array:false fi.ftype);
              ("offset", int_j byte_ofs);
              ("is_bitfield", bool_j true);
              ("bit_offset", int_j bit_ofs);
              ("bit_width", int_j w);
              ("padding", bool_j is_pad);
              ("alignas", f_alignas_j);
            ]
        ) fields
      in
      let comp_sizeof =
        try Cil.bytesSizeOf comp_ty
        with exn ->
          failwith (Printf.sprintf "export_cil: bytesSizeOf failed for composite %s (%s)" ci.cname (Printexc.to_string exn))
      in
      if comp_sizeof < 0 then
        failwith (Printf.sprintf "export_cil: negative bytesSizeOf %d for composite %s" comp_sizeof ci.cname);
      let comp_alignof =
        try Cil.bytesAlignOf comp_ty
        with exn ->
          failwith (Printf.sprintf "export_cil: bytesAlignOf failed for composite %s (%s)" ci.cname (Printexc.to_string exn))
      in
      if comp_alignof <= 0 then
        failwith (Printf.sprintf "export_cil: non-positive bytesAlignOf %d for composite %s" comp_alignof ci.cname);
      let effective_packed =
        is_packed_attrs ci.cattr && not (is_noop_packed_comp ci fields comp_sizeof comp_alignof)
      in
      composites := (`Assoc [
        ("name", str ci.cname); ("is_struct", bool_j ci.cstruct);
        ("packed", bool_j effective_packed);
        ("sizeof", int_j comp_sizeof);
        ("alignof", int_j comp_alignof);
        ("fields", `List fields_j);
      ]) :: !composites
    | GVar (vi, init_info, loc) when is_user_loc loc && not vi.vghost ->
      check_no_abi_attrs ("global " ^ vi.vname) vi.vattr;
      check_no_abi_attrs ("global type " ^ vi.vname) vi.vtype.tattr;
      let is_hoisted_str =
        is_fc_strlit_name vi.vname &&
        (match init_info.init with Some (StrInit (Str _)) -> true | _ -> false)
      in
      let is_hoisted_wstr =
        is_fc_wstrlit_name vi.vname &&
        (match init_info.init with Some (StrInit (Wstr _)) -> true | _ -> false)
      in
      let is_hoisted_lit = is_hoisted_str || is_hoisted_wstr in
      let out_name = canonical_var_name vi.vname in
      if is_hoisted_lit && (not (Hashtbl.mem referenced_lit_vids vi.vid) || Hashtbl.mem emitted_strlit_canons out_name) then
        ()
      else begin
        if is_hoisted_lit then Hashtbl.replace emitted_strlit_canons out_name ();
        let volatile = is_type_volatile vi.vtype in
        let readonly = is_hoisted_lit || (is_type_const vi.vtype && not volatile) in
        let init_j =
          match init_info.init with
          | None -> export_global_init vi.vtype None
          | Some (CInit i) -> export_global_init vi.vtype (Some i)
          | Some (StrInit (Str s)) ->
            if is_hoisted_str then export_hoisted_strlit_init ("global " ^ vi.vname) vi.vtype s
            else export_str_array_init ("global " ^ vi.vname) vi.vtype s
          | Some (StrInit (Wstr ws)) ->
            if is_hoisted_wstr then export_hoisted_wstrlit_init ("global " ^ vi.vname) vi.vtype ws
            else export_wstr_array_init ("global " ^ vi.vname) vi.vtype ws
        in
        let ty_j = export_type vi.vtype in
        globals := (`Assoc [
          ("name", str out_name); ("type", ty_j); ("readonly", bool_j readonly);
          ("volatile", bool_j volatile); ("init", `List init_j);
        ]) :: !globals;
        if (not is_hoisted_lit) && vi.vstorage <> Static then
          exports := (`Assoc [
            ("name", str out_name); ("is_func", bool_j false); ("type", ty_j);
            ("readonly", bool_j readonly); ("volatile", bool_j volatile);
          ]) :: !exports
      end
    | GFun (fd, loc) when is_user_loc loc && not fd.svar.vghost ->
      check_no_abi_attrs ("function " ^ fd.svar.vname) fd.svar.vattr;
      user_fundecs := fd :: !user_fundecs;
      let fn_out_name = canonical_var_name fd.svar.vname in
      let non_ghost_formals = List.filter (fun vi -> not vi.vghost) fd.sformals in
      let non_ghost_locals = List.filter (fun vi -> not vi.vghost) fd.slocals in
      let ret_ty =
        match (Ast_types.C.unroll fd.svar.vtype).tnode with
        | TFun (_, _, true) ->
          failwith (Printf.sprintf "export_cil: unsupported variadic function %s" fd.svar.vname)
        | TFun (rt, _, false) -> rt
        | _ ->
          failwith (Printf.sprintf "export_cil: non-function type on function definition %s" fd.svar.vname)
      in
      let sc_targets = collect_synth_sc_targets fd.sbody.bstmts in
      let export_body_with_labels emit_synth_labels =
        let sc_target_uses = Hashtbl.create 16 in
        let sc_inline_budget = ref default_sc_inline_budget in
        let sc_node_budget = ref default_sc_node_budget in
        let used_synth_labels = Hashtbl.create 8 in
        let emitted_synth_labels = Hashtbl.create 8 in
        let body_j =
          export_stmt_list ~sc_targets ~sc_target_uses ~sc_inline_budget ~sc_node_budget
            ~used_synth_labels ~emit_synth_labels ~emitted_synth_labels fd.sbody.bstmts
        in
        (body_j, used_synth_labels)
      in
      let emit_synth_labels = Hashtbl.create 8 in
      let (body_j0, used0) = export_body_with_labels emit_synth_labels in
      let body_j =
        if Hashtbl.length used0 = 0 then body_j0
        else begin
          let cur_body = ref body_j0 in
          let cur_used = ref used0 in
          let added = ref true in
          let iter_n = ref 0 in
          while !added && !iter_n < 16 do
            added := false;
            Hashtbl.iter (fun sid () ->
              if not (Hashtbl.mem emit_synth_labels sid) then begin
                Hashtbl.replace emit_synth_labels sid ();
                added := true
              end
            ) !cur_used;
            if !added then begin
              incr iter_n;
              let (b_next, u_next) = export_body_with_labels emit_synth_labels in
              cur_body := b_next;
              cur_used := u_next
            end
          done;
          !cur_body
        end
      in
      functions := (`Assoc [
        ("name", str fn_out_name); ("return_type", export_type ret_ty);
        ("params", `List (List.map mk_var_json non_ghost_formals));
        ("locals", `List (List.map mk_var_json non_ghost_locals));
        ("body", body_j);
      ]) :: !functions;
      if fd.svar.vstorage <> Static then
        exports := (`Assoc [
          ("name", str fn_out_name); ("is_func", bool_j true);
          ("type", `Assoc [
            ("kind", str "function"); ("ret", export_type ret_ty);
            ("args", `List (List.map (fun vi -> export_type vi.vtype) non_ghost_formals));
          ]);
          ("readonly", bool_j false); ("volatile", bool_j false);
        ]) :: !exports
    | GFunDecl (_, vi, loc) when is_user_loc loc && not vi.vghost ->
      if not (Hashtbl.mem defined_syms vi.vname) && not (is_internal_extern_name vi.vname)
         && not (Hashtbl.mem import_tbl vi.vname) then begin
        check_no_abi_attrs ("extern function " ^ vi.vname) vi.vattr;
        record_import vi.vname true (export_fn_sig_type vi.vtype) false false
      end
    | GVarDecl (vi, loc) when is_user_loc loc && not vi.vghost ->
      if not (Hashtbl.mem defined_syms vi.vname) && not (is_internal_extern_name vi.vname)
         && not (Hashtbl.mem import_tbl vi.vname) then begin
        check_no_abi_attrs ("extern " ^ vi.vname) vi.vattr;
        let is_fn = match (Ast_types.C.unroll vi.vtype).tnode with TFun _ -> true | _ -> false in
        let is_vol = not is_fn && is_type_volatile vi.vtype in
        let is_ro = not is_fn && is_type_const vi.vtype && not is_vol in
        record_import vi.vname is_fn
          (if is_fn then export_fn_sig_type vi.vtype else export_type ~allow_incomplete_array:true vi.vtype)
          is_ro
          is_vol
      end
    | GAsm (_, loc) when is_user_loc loc ->
      failwith "export_cil: unsupported top-level inline assembly"
    | GCompTag _ | GVar _ | GFun _ | GFunDecl _ | GVarDecl _ | GAsm _ -> ()
    | GType _ | GCompTagDecl _ | GEnumTag _ | GEnumTagDecl _ | GPragma _ | GText _ | GAnnot _ -> ()
  ) file.globals;
  let vararg_externs_j =
    List.filter_map (fun nm ->
      match Hashtbl.find_opt referenced_varargs nm with
      | None -> None
      | Some vi ->
        Some (`Assoc [
          ("name", str nm);
          ("type", export_fn_sig_type vi.vtype);
        ])
    ) (List.rev !referenced_vararg_order)
  in
  let root = `Assoc [
    ("machdep", machdep_j);
    ("composites", `List (List.rev !composites));
    ("globals", `List (List.rev !globals));
    ("functions", `List (List.rev !functions));
    ("exports", `List (List.rev !exports));
    ("imports", `List (List.filter_map (Hashtbl.find_opt import_tbl) (List.rev !import_order)));
    ("vararg_externs", `List vararg_externs_j);
    ("properties", export_properties ());
    ("eva_invariants", export_eva_invariants (List.rev !user_fundecs));
  ] in
  let oc = open_out_bin out_path in
  J.pretty_to_channel oc root;
  output_char oc '\n';
  close_out oc

let () =
  Cmdline.at_normal_exit (fun () ->
    match Sys.getenv_opt "FC_CERTC_EXPORT_JSON" with
    | Some path when path <> "" && Ast.is_computed () -> export_all path
    | _ -> ())
