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

let is_cil_temp (vi : varinfo) : bool =
  vi.vtemp || vi.vdescr <> None || vi.vname = "__retres"

let is_volatile_attrs attrs = Ast_attributes.contains "volatile" attrs
let is_const_attrs attrs = Ast_attributes.contains "const" attrs
let is_packed_attrs attrs = Ast_attributes.contains "packed" attrs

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

let rec export_type ?(vol = false) (t : typ) : J.t =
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
    `Assoc [ ("kind", str "pointer"); ("elem", export_type pt); ("volatile", bool_j v) ]
  | TArray (et, len_opt) ->
    let len_z =
      match len_opt with
      | Some e ->
        (match Cil.constFoldToInt e with
         | Some n when Z.geq n Z.zero -> n
         | Some n -> failwith (Printf.sprintf "export_cil: negative array length %s" (Z.to_string n))
         | None -> failwith "export_cil: non-constant array length")
      | None -> failwith "export_cil: incomplete array type without constant length"
    in
    `Assoc [ ("kind", str "array"); ("elem", export_type et); ("len", z_j len_z); ("volatile", bool_j v) ]
  | TComp ci ->
    `Assoc [
      ("kind", str (if ci.cstruct then "struct" else "union"));
      ("name", str ci.cname); ("volatile", bool_j v);
    ]
  | TEnum ei -> export_type ~vol:v (mk_typ (TInt ei.ekind))
  | TNamed ti -> export_type ~vol:v ti.ttype
  | TFun (_, _, true) ->
    failwith "export_cil: unsupported variadic function type"
  | TFun (ret, args_opt, false) ->
    let args = match args_opt with None -> [] | Some lst -> List.map (fun (_, at, _) -> export_type at) lst in
    `Assoc [ ("kind", str "function"); ("ret", export_type ret); ("args", `List args) ]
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

let rec export_offset_expr base_expr base_ty = function
  | NoOffset -> base_expr
  | Field (fi, rest) ->
    (match (Ast_types.C.unroll base_ty).tnode with
     | TComp _ -> ()
     | _ -> failwith (Printf.sprintf "export_cil: Field offset %s on non-composite base type" fi.fname));
    let kind = if fi.fbitfield <> None then "bitfield" else "field" in
    let expr = `Assoc [
      ("kind", str kind); ("base", base_expr);
      ("field", str fi.fname); ("type", export_type fi.ftype);
    ] in
    export_offset_expr expr fi.ftype rest
  | Index (idx_e, rest) ->
    let elem_ty =
      match (Ast_types.C.unroll base_ty).tnode with
      | TArray (et, _) | TPtr et -> et
      | _ -> failwith "export_cil: Index offset on non-pointer/non-array base type"
    in
    let add_e = `Assoc [
      ("kind", str "binop"); ("op", str "add");
      ("lhs", base_expr); ("rhs", export_exp idx_e);
      ("type", export_type (mk_typ (TPtr elem_ty)));
    ] in
    let deref_e = `Assoc [ ("kind", str "deref"); ("expr", add_e); ("type", export_type elem_ty) ] in
    export_offset_expr deref_e elem_ty rest

and export_lval_as_expr (host, off) =
  let base_ty, base_expr =
    match host with
    | Var vi ->
      (vi.vtype, `Assoc [
        ("kind", str (if is_cil_temp vi then "temp" else "var"));
        ("name", str vi.vname); ("vid", int_j vi.vid); ("type", export_type vi.vtype);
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
  export_offset_expr base_expr base_ty off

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
  | Const (CEnum ei) -> export_exp ei.eival
  | Lval lv | StartOf lv -> export_lval_as_expr lv
  | AddrOf lv ->
    `Assoc [ ("kind", str "addrof"); ("expr", export_lval_as_expr lv); ("type", export_type ety) ]
  | UnOp (Neg, { enode = Const (CReal (f, fk, _)); _ }, t) ->
    mk_float_const_json fk (-. f) t
  | UnOp (op, e1, t) ->
    `Assoc [ ("kind", str "unop"); ("op", str (unop_name op)); ("expr", export_exp e1); ("type", export_type t) ]
  | BinOp (op, e1, e2, t) ->
    `Assoc [
      ("kind", str "binop"); ("op", str (binop_name op));
      ("lhs", export_exp e1); ("rhs", export_exp e2); ("type", export_type t);
    ]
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

let lval_is_volatile (lv : lval) : bool = is_type_volatile (Cil.typeOfLval lv)

let mk_addrof_json expr ty =
  `Assoc [ ("kind", str "addrof"); ("expr", expr); ("type", export_type (mk_typ (TPtr ty))) ]

let export_assign_or_vstore (lv : lval) (rhs_j : J.t) : J.t list =
  let lval_j = export_lval_as_expr lv in
  let lv_ty = Cil.typeOfLval lv in
  if lval_is_volatile lv then
    [ `Assoc [
        ("kind", str "volatile_store"); ("addr", mk_addrof_json lval_j lv_ty);
        ("rhs", rhs_j); ("type", export_type lv_ty);
      ] ]
  else
    [ `Assoc [ ("kind", str "assign"); ("lhs", lval_j); ("rhs", rhs_j) ] ]

let mk_call_json ret_j fn_j args =
  [ `Assoc [ ("kind", str "call"); ("ret", ret_j); ("fn", fn_j); ("args", `List (List.map export_exp args)) ] ]

let rec export_local_init (vi : varinfo) (off : offset) = function
  | SingleInit e -> export_assign_or_vstore (Var vi, off) (export_exp e)
  | CompoundInit (_, items) ->
    List.concat_map (fun (sub_off, sub_init) ->
      export_local_init vi (Cil.addOffset sub_off off) sub_init
    ) items

let export_instr = function
  | Set (lv, e, _) ->
    let rhs_j = export_exp e in
    if lval_is_volatile lv then export_assign_or_vstore lv rhs_j
    else
      (match lv with
       | (Var vi, NoOffset) when is_cil_temp vi ->
         (match e.enode with
          | Lval rlv when lval_is_volatile rlv ->
            let rty = Cil.typeOfLval rlv in
            [ `Assoc [
                ("kind", str "volatile_load"); ("dst", str vi.vname); ("dst_vid", int_j vi.vid);
                ("addr", mk_addrof_json (export_lval_as_expr rlv) rty); ("type", export_type rty);
              ] ]
          | _ ->
            [ `Assoc [ ("kind", str "set_temp"); ("dst", str vi.vname); ("dst_vid", int_j vi.vid); ("rhs", rhs_j) ] ])
       | _ -> export_assign_or_vstore lv rhs_j)
  | Call (ret_opt, fn_host, args, _) ->
    let ret_j =
      match ret_opt with
      | None -> `Null
      | Some (Var vi, NoOffset) -> mk_var_json vi
      | Some lv -> `Assoc [ ("lval", export_lval_as_expr lv) ]
    in
    mk_call_json ret_j (export_lval_as_expr (fn_host, NoOffset)) args
  | Local_init (vi, AssignInit init, _) -> export_local_init vi NoOffset init
  | Local_init (vi, ConsInit (fn_vi, args, _), _) ->
    mk_call_json (mk_var_json vi) (export_lval_as_expr (Var fn_vi, NoOffset)) args
  | Asm (_, _, _, loc) -> [ `Assoc [ ("kind", str "asm"); ("id", int_j (Fclib.Fileloc.line loc)) ] ]
  | Skip _ | Code_annot _ -> []

let stmt_is_call (s : stmt) : bool =
  match s.skind with Instr (Call _ | Local_init (_, ConsInit _, _)) -> true | _ -> false

let non_temp_lvals (lvs : lval list) : string list =
  List.filter_map (function
    | (Var vi, _) when not (is_cil_temp vi) -> Some vi.vname
    | (Mem _, _) -> Some "<mem>"
    | _ -> None
  ) lvs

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
  | Instr (Call (_, _, args, _)) -> List.concat_map exp_temp_names args
  | _ -> []

let is_pure_temp_snapshot (s : stmt) : bool =
  match s.skind with
  | Instr (Set ((Var vi, NoOffset),
                ({ enode = Lval (Var _, NoOffset); _ }
                | { enode = CastE (_, { enode = Lval (Var _, NoOffset); _ }); _ }), _))
    when is_cil_temp vi -> true
  | _ -> false

let has_unsequenced_conflict items : bool =
  if List.length (List.filter (fun (st, _, _, _, _) -> stmt_is_call st) items) >= 2 then true
  else
    (* C99 6.5p2 / CIL UnspecifiedSequence conflict check (write-write or non-dependent write-read). *)
    let indexed = List.mapi (fun idx (st, _, writes, reads, _) ->
      (idx, st, non_temp_lvals writes, non_temp_lvals reads,
       stmt_produced_temps st, stmt_read_temps st)
    ) items in
    List.exists (fun (i, _, wi, _, _, tri) ->
      List.exists (fun (j, stj, wj, rj, tpj, _) ->
        i <> j &&
        let ww = List.exists (fun v -> List.mem v wj) wi in
        let wr = List.exists (fun v -> List.mem v rj) wi in
        let i_dep_j = List.exists (fun t -> List.mem t tpj) tri in
        ww || (wr && not i_dep_j && not (is_pure_temp_snapshot stj))
      ) indexed
    ) indexed

let seq_json = function
  | [] -> `Assoc [ ("kind", str "skip") ]
  | [ x ] -> x
  | xs -> `Assoc [ ("kind", str "seq"); ("stmts", `List xs) ]

let rec export_stmt_list (stmts : stmt list) : J.t =
  seq_json (List.concat_map export_stmt stmts)

and export_stmt (s : stmt) : J.t list =
  match s.skind with
  | Instr i -> export_instr i
  | Return (e_opt, _) ->
    [ `Assoc [ ("kind", str "return"); ("expr", Option.fold ~none:`Null ~some:export_exp e_opt) ] ]
  | Goto (target_ref, loc) ->
    let is_synth = List.exists (function Label (_, _, false) -> true | _ -> false) (!target_ref).labels in
    (match (!target_ref).skind with
     | Return (e_opt, _) when is_synth ->
       [ `Assoc [ ("kind", str "return"); ("expr", Option.fold ~none:`Null ~some:export_exp e_opt) ] ]
     | _ -> [ `Assoc [ ("kind", str "goto"); ("id", int_j (Fclib.Fileloc.line loc)) ] ])
  | Break _ -> [ `Assoc [ ("kind", str "break") ] ]
  | Continue _ -> [ `Assoc [ ("kind", str "continue") ] ]
  | If (cond, tb, eb, _) ->
    [ `Assoc [
        ("kind", str "if"); ("cond", export_exp cond);
        ("then", export_stmt_list tb.bstmts); ("else", export_stmt_list eb.bstmts);
      ] ]
  | Switch (e, blk, _, _) ->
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
           | (k, body) :: rest -> (k, body @ export_stmt st) :: rest
           | [] ->
             let st_j = export_stmt st in
             if st_j <> [] then
               failwith "export_cil: non-empty statement before first case/default label in switch"
             else acc)
        | [ k ] -> (k, export_stmt st) :: acc
        | ks -> let b = export_stmt st in List.fold_left (fun a k -> (k, b) :: a) acc ks
      ) [] blk.bstmts
      |> List.rev
    in
    let cases_j = List.map (fun (k, body) -> `Assoc [ ("case", k); ("body", seq_json body) ]) cases in
    [ `Assoc [ ("kind", str "switch"); ("expr", export_exp e); ("cases", `List cases_j) ] ]
  | Loop (_, blk, _, _, _) ->
    [ `Assoc [ ("kind", str "loop"); ("body", export_stmt_list blk.bstmts); ("incr", `Assoc [ ("kind", str "skip") ]) ] ]
  | Block blk -> List.concat_map export_stmt blk.bstmts
  | UnspecifiedSequence items ->
    if has_unsequenced_conflict items then
      [ `Assoc [ ("kind", str "side_effect_hazard"); ("id", int_j s.sid) ] ]
    else
      List.concat_map (fun (st, _, _, _, _) -> export_stmt st) items
  | Throw _ | TryCatch _ | TryFinally _ | TryExcept _ ->
    [ `Assoc [ ("kind", str "gnu_ext"); ("id", int_j s.sid) ] ]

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

let rec export_global_init (ty : typ) (init_opt : init option) : J.t list =
  let zero_bytes () =
    let sz = require_bytes_sizeof "global zero initializer" ty in
    [ `Assoc [ ("kind", str "space"); ("size", int_j sz) ] ]
  in
  match init_opt with
  | None -> zero_bytes ()
  | Some (SingleInit e) ->
    let e_fold = Cil.constFold true e in
    (match (Ast_types.C.unroll ty).tnode, e_fold.enode with
     | TInt ik, Const (CInt64 (i, ik_c, _)) ->
       ignore (ikind_meta ik_c);
       let (_, _, _, k) = ikind_meta ik in
       [ `Assoc [ ("kind", str k); ("value", z_j i) ] ]
     | TInt ik, Const (CChr c) ->
       let (_, _, _, k) = ikind_meta ik in
       [ `Assoc [ ("kind", str k); ("value", z_j (Z.of_int (Char.code c))) ] ]
     | TEnum ei, Const (CInt64 (i, ik_c, _)) ->
       ignore (ikind_meta ik_c);
       let (_, _, _, k) = ikind_meta ei.ekind in
       [ `Assoc [ ("kind", str k); ("value", z_j i) ] ]
     | TFloat (FFloat | FFloat32), Const (CReal (f, fk, _)) ->
       if fk = FLongDouble then
         failwith "export_cil: unsupported float literal kind FLongDouble in global initializer";
       [ `Assoc [ ("kind", str "float32"); ("bits", z_j (f32_ubits f)) ] ]
     | TFloat (FFloat | FFloat32), UnOp (Neg, { enode = Const (CReal (f, fk, _)); _ }, _) ->
       if fk = FLongDouble then
         failwith "export_cil: unsupported float literal kind FLongDouble in global initializer";
       [ `Assoc [ ("kind", str "float32"); ("bits", z_j (f32_ubits (-. f))) ] ]
     | TFloat (FDouble | FFloat64), Const (CReal (f, fk, _)) ->
       if fk = FLongDouble then
         failwith "export_cil: unsupported float literal kind FLongDouble in global initializer";
       [ `Assoc [ ("kind", str "float64"); ("bits", z_j (f64_ubits f)) ] ]
     | TFloat (FDouble | FFloat64), UnOp (Neg, { enode = Const (CReal (f, fk, _)); _ }, _) ->
       if fk = FLongDouble then
         failwith "export_cil: unsupported float literal kind FLongDouble in global initializer";
       [ `Assoc [ ("kind", str "float64"); ("bits", z_j (f64_ubits (-. f))) ] ]
     | TFloat FLongDouble, _ ->
       failwith "export_cil: unsupported global initializer float kind FLongDouble"
     | TPtr _, _ ->
       (match (unwrap_ptr_cast e_fold).enode with
        | AddrOf (Var vi, NoOffset) | StartOf (Var vi, NoOffset) ->
          [ `Assoc [ ("kind", str "addrof"); ("name", str vi.vname); ("offset", int_j 0) ] ]
        | Const (CInt64 (i, ik_c, _)) when Z.equal i Z.zero ->
          ignore (ikind_meta ik_c);
          zero_bytes ()
        | _ ->
          failwith "export_cil: unsupported pointer global SingleInit expression")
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
           prefix @ [ `Assoc [ ("kind", str "space"); ("size", int_j (trailing * elem_sz)) ] ]
         else prefix
       in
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
       if tz > 0 then p2 @ [ `Assoc [ ("kind", str "space"); ("size", int_j tz) ] ] else p2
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
       List.concat_map (fun fi ->
         let found = List.find_opt (function (Field (f2, NoOffset), _) -> f2.fname = fi.fname | _ -> false) items in
         export_global_init fi.ftype (Option.map snd found)
       ) fields
     | TArray (_, None) ->
       failwith "export_cil: incomplete array type in CompoundInit"
     | TComp ci ->
       failwith (Printf.sprintf "export_cil: unsupported union %s in CompoundInit" ci.cname)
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
  let props = ref [] in
  Property_status.iter (fun p ->
    let loc = Property.location p in
    let kf_name = Option.fold ~none:"<global>" ~some:Kernel_function.get_name (Property.get_kf p) in
    props :=
      (`Assoc [
        ("kind", str (property_kind p));
        ("status", str (feedback_to_string (Property_status.Feedback.get p)));
        ("function", str kf_name);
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
        let track_vars =
          List.filter (fun vi ->
            match (Ast_types.C.unroll vi.vtype).tnode with TInt _ | TFloat _ | TPtr _ -> true | _ -> false
          ) (fd.sformals @ fd.slocals)
        in
        let start_req = Eva.Results.at_start_of kf in
        let stmt_bounds =
          List.filter_map (fun st ->
            if not (Eva.Results.is_reachable st) then None
            else
              let bs = List.filter_map (export_eva_val_for_var (Eva.Results.before st)) track_vars in
              Some (`Assoc [ ("sid", int_j st.sid); ("reachable", bool_j true); ("bounds", `List bs) ])
          ) fd.sallstmts
        in
        Some (`Assoc [
          ("function", str fd.svar.vname);
          ("reached_stmts", int_j (List.length stmt_bounds));
          ("total_stmts", int_j (List.length fd.sallstmts));
          ("entry_bounds", `List (List.filter_map (export_eva_val_for_var start_req) fd.sformals));
          ("entry_slots", `List (export_eva_entry_slots start_req fd.sformals));
          ("return_bounds", export_eva_return_bounds kf);
          ("stmt_bounds", `List stmt_bounds);
        ])
    ) user_fns)

let export_all (out_path : string) =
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
    | TFun (_, _, true) ->
      failwith "export_cil: unsupported variadic function signature"
    | TFun (ret, args_opt, false) ->
      let param_t t = match (Ast_types.C.unroll t).tnode with TArray (et, _) -> export_type (mk_typ (TPtr et)) | _ -> export_type t in
      let args = match args_opt with None -> [] | Some lst -> List.map (fun (_, at, _) -> param_t at) lst in
      `Assoc [ ("kind", str "function"); ("ret", export_type ret); ("args", `List args) ]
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
  List.iter (function
    | GFun (fd, loc) when is_user_loc loc -> Hashtbl.replace defined_syms fd.svar.vname ()
    | GVar (vi, _, loc) when is_user_loc loc -> Hashtbl.replace defined_syms vi.vname ()
    | _ -> ()
  ) file.globals;
  List.iter (function
    | GCompTag (ci, loc) when is_user_loc loc ->
      let comp_ty = mk_typ (TComp ci) in
      let fields =
        match ci.cfields with
        | Some fs -> fs
        | None -> failwith (Printf.sprintf "export_cil: incomplete composite %s has no fields" ci.cname)
      in
      let fields_j =
        List.map (fun fi ->
          let bit_off =
            try fst (Cil.bitsOffset comp_ty (Field (fi, NoOffset)))
            with exn ->
              failwith (Printf.sprintf "export_cil: bitsOffset failed for %s.%s (%s)" ci.cname fi.fname (Printexc.to_string exn))
          in
          if bit_off < 0 then
            failwith (Printf.sprintf "export_cil: negative bitsOffset %d for %s.%s" bit_off ci.cname fi.fname);
          `Assoc [
            ("name", str fi.fname); ("type", export_type fi.ftype);
            ("offset", int_j (bit_off / 8));
            ("is_bitfield", bool_j (fi.fbitfield <> None || bit_off mod 8 <> 0));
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
      composites := (`Assoc [
        ("name", str ci.cname); ("is_struct", bool_j ci.cstruct);
        ("packed", bool_j (is_packed_attrs ci.cattr));
        ("sizeof", int_j comp_sizeof);
        ("alignof", int_j comp_alignof);
        ("fields", `List fields_j);
      ]) :: !composites
    | GVar (vi, init_info, loc) when is_user_loc loc ->
      let readonly = is_type_const vi.vtype and volatile = is_type_volatile vi.vtype in
      let init_j =
        match init_info.init with
        | None -> export_global_init vi.vtype None
        | Some (CInit i) -> export_global_init vi.vtype (Some i)
        | Some (StrInit (Str s)) ->
          let (len, et) =
            match (Ast_types.C.unroll vi.vtype).tnode with
            | TArray (et, Some len_e) ->
              (match Cil.constFoldToInt len_e with
               | Some n when Z.geq n Z.zero && Z.fits_int n -> (Z.to_int n, et)
               | Some n ->
                 failwith (Printf.sprintf "export_cil: invalid string-initialized array length %s on global %s" (Z.to_string n) vi.vname)
               | None ->
                 failwith (Printf.sprintf "export_cil: non-constant array length in StrInit on global %s" vi.vname))
            | _ ->
              failwith (Printf.sprintf "export_cil: StrInit on non-sized-array global %s" vi.vname)
          in
          let slen = String.length s in
          if len < slen then
            failwith (Printf.sprintf "export_cil: string initializer length %d exceeds array length %d on global %s" slen len vi.vname);
          let signed_char =
            match (Ast_types.C.unroll et).tnode with
            | TInt ISChar -> true
            | TInt IUChar -> false
            | TInt IChar -> not (Machine.char_is_unsigned ())
            | _ ->
              failwith (Printf.sprintf "export_cil: StrInit on non-character array element type for global %s" vi.vname)
          in
          let chars =
            List.init slen (fun i ->
              let c = Char.code s.[i] in
              `Assoc [ ("kind", str "int8"); ("value", z_j (Z.of_int (if signed_char && c >= 128 then c - 256 else c))) ]
            )
          in
          if len > slen then chars @ [ `Assoc [ ("kind", str "space"); ("size", int_j (len - slen)) ] ] else chars
        | Some (StrInit (Wstr _)) ->
          failwith (Printf.sprintf "export_cil: unsupported wide string initializer on global %s" vi.vname)
      in
      let ty_j = export_type vi.vtype in
      globals := (`Assoc [
        ("name", str vi.vname); ("type", ty_j); ("readonly", bool_j readonly);
        ("volatile", bool_j volatile); ("init", `List init_j);
      ]) :: !globals;
      if vi.vstorage <> Static then
        exports := (`Assoc [
          ("name", str vi.vname); ("is_func", bool_j false); ("type", ty_j);
          ("readonly", bool_j readonly); ("volatile", bool_j volatile);
        ]) :: !exports
    | GFun (fd, loc) when is_user_loc loc ->
      user_fundecs := fd :: !user_fundecs;
      let ret_ty =
        match (Ast_types.C.unroll fd.svar.vtype).tnode with
        | TFun (_, _, true) ->
          failwith (Printf.sprintf "export_cil: unsupported variadic function %s" fd.svar.vname)
        | TFun (rt, _, false) -> rt
        | _ ->
          failwith (Printf.sprintf "export_cil: non-function type on function definition %s" fd.svar.vname)
      in
      functions := (`Assoc [
        ("name", str fd.svar.vname); ("return_type", export_type ret_ty);
        ("params", `List (List.map mk_var_json fd.sformals));
        ("locals", `List (List.map mk_var_json fd.slocals));
        ("body", export_stmt_list fd.sbody.bstmts);
      ]) :: !functions;
      if fd.svar.vstorage <> Static then
        exports := (`Assoc [
          ("name", str fd.svar.vname); ("is_func", bool_j true);
          ("type", `Assoc [
            ("kind", str "function"); ("ret", export_type ret_ty);
            ("args", `List (List.map (fun vi -> export_type vi.vtype) fd.sformals));
          ]);
          ("readonly", bool_j false); ("volatile", bool_j false);
        ]) :: !exports
    | GFunDecl (_, vi, loc) when is_user_loc loc ->
      record_import vi.vname true (export_fn_sig_type vi.vtype) false false
    | GVarDecl (vi, loc) when is_user_loc loc ->
      let is_fn = match (Ast_types.C.unroll vi.vtype).tnode with TFun _ -> true | _ -> false in
      record_import vi.vname is_fn
        (if is_fn then export_fn_sig_type vi.vtype else export_type vi.vtype)
        (not is_fn && is_type_const vi.vtype)
        (not is_fn && is_type_volatile vi.vtype)
    | GAsm (_, loc) when is_user_loc loc ->
      failwith "export_cil: unsupported top-level inline assembly"
    | GCompTag _ | GVar _ | GFun _ | GFunDecl _ | GVarDecl _ | GAsm _ -> ()
    | GType _ | GCompTagDecl _ | GEnumTag _ | GEnumTagDecl _ | GPragma _ | GText _ | GAnnot _ -> ()
  ) file.globals;
  let root = `Assoc [
    ("machdep", machdep_j);
    ("composites", `List (List.rev !composites));
    ("globals", `List (List.rev !globals));
    ("functions", `List (List.rev !functions));
    ("exports", `List (List.rev !exports));
    ("imports", `List (List.filter_map (Hashtbl.find_opt import_tbl) (List.rev !import_order)));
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
