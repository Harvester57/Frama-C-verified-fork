(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module C = Frama_c_verified_eva_v7_cores.Eva_infra_core_rocq

let quals_of_typ (t : Cil_types.typ) : C.quals =
  { C.q_const = Ast_types.C.is_const t;
    C.q_volatile = Ast_types.C.is_volatile t }

let align_of_pointed (t : Cil_types.typ) : int =
  try Cil.bytesAlignOf t with Cil.SizeOfError _ -> 1

let rec ctyp_of_cil (t : Cil_types.typ) : C.ctyp =
  let q = quals_of_typ t in
  match t.Cil_types.tnode with
  | Cil_types.TNamed ti ->
    C.CTNamed (Z.of_int (Hashtbl.hash ti.tname), ctyp_of_cil ti.ttype, q)
  | Cil_types.TInt ik | Cil_types.TEnum { ekind = ik } ->
    let bits = Cil.bitsSizeOfInt ik in
    let signed = Cil.isSigned ik in
    C.CTInt (C.IInt (Z.of_int bits, signed), q)
  | Cil_types.TFloat fk ->
    let cfk = match fk with
      | Cil_types.FFloat | Cil_types.FFloat32 -> C.FFloat
      | Cil_types.FDouble | Cil_types.FFloat64 | Cil_types.FLongDouble -> C.FDouble
    in
    C.CTFloat (cfk, q)
  | Cil_types.TPtr pointed ->
    C.CTPtr (Z.of_int (align_of_pointed pointed), q)
  | Cil_types.TComp ci ->
    C.CTComp (Z.of_int ci.ckey, q)
  | Cil_types.TFun (_, args, var) ->
    let nargs = List.length (Cil.argsToList args) in
    C.CTFun (Z.zero, Z.of_int nargs, var)
  | _ -> C.CTVoid

(* #140: NaN-safe normalize_condition *)
let should_invert_condition (op : Eva_ast_types.binop) t1 t2 =
  let rel = match op with
    | Eva_ast_types.Le -> Some C.RLe
    | Eva_ast_types.Ne -> Some C.RNe
    | Eva_ast_types.Eq -> Some C.REq
    | Eva_ast_types.Gt -> Some C.RGt
    | Eva_ast_types.Lt -> Some C.RLt
    | Eva_ast_types.Ge -> Some C.RGe
    | _ -> None
  in
  match rel with
  | None -> false
  | Some r ->
    let e1 = C.mk_exp (C.ENLval (C.LVVar (Z.one, ctyp_of_cil t1))) in
    let e2 = C.mk_exp (C.ENLval (C.LVVar (Z.of_int 2, ctyp_of_cil t2))) in
    let cmp = C.mk_exp (C.ENBinOp (C.BRel r, e1, e2, C.c_int_typ)) in
    match C.exp_node (C.normalize_condition cmp false) with
    | C.ENBinOp (C.BRel r', _, _, _) ->
      (match r', C.invert_relation r with
       | C.RLe, C.RLe | C.RNe, C.RNe | C.REq, C.REq
       | C.RGt, C.RGt | C.RLt, C.RLt | C.RGe, C.RGe -> true
       | _ -> false)
    | _ -> false

(* #141A: LAnd / LOr constant folding *)
let const_fold_land_lor_choice (op : Eva_ast_types.binop) v1 v2 =
  let cop = match op with
    | Eva_ast_types.LAnd -> Some C.BLAnd
    | Eva_ast_types.LOr -> Some C.BLOr
    | _ -> None
  in
  match cop with
  | None -> `Keep
  | Some cop ->
    let mk_arg id = function
      | Some z -> C.mk_exp (C.ENConst (C.ECInt (z, C.IInt (Z.of_int 32, true))))
      | None -> C.mk_exp (C.ENLval (C.LVVar (Z.of_int id, C.c_int_typ)))
    in
    let res = C.const_fold_land_lor cop (mk_arg 1 v1) (mk_arg 2 v2) in
    match C.exp_node res with
    | C.ENConst (C.ECInt (z, _)) ->
      if Z.equal z Z.zero then `Zero else `One
    | _ -> `Keep

(* #141B: Single binary32 rounding of integer to float *)
let int_to_f32_single (i : Z.t) : float =
  if Z.equal i Z.zero then 0.0
  else if Z.gt i Z.zero then Z.to_float (C.int_to_f32_single i)
  else -. (Z.to_float (C.int_to_f32_single (Z.neg i)))

(* #142A: Build.field typedef unrolling *)
let field_belongs_to_typ (fi : Cil_types.fieldinfo) (typ : Cil_types.typ) : bool =
  let fd = {
    C.fd_id = Z.of_int fi.fcomp.ckey;
    C.fd_comp = Z.of_int fi.fcomp.ckey;
    C.fd_typ = C.c_int_typ;
  } in
  C.field_belongs fd (ctyp_of_cil typ)

(* #142B: Build.lval qualifier stripping *)
let strip_lval_qualifiers (typ : Cil_types.typ) : Cil_types.typ =
  let ct = ctyp_of_cil typ in
  let res_t = C.exp_typ (C.build_lval (C.LVVar (Z.zero, ct))) in
  if C.ctyp_eqb res_t (C.remove_qualifiers ct) then
    Ast_types.C.remove_qualifiers typ
  else typ

(* #143: need_cast alignment & int->ptr preservation *)
let need_cast_scalar (t1 : Cil_types.typ) (t2 : Cil_types.typ) : bool =
  C.need_cast (ctyp_of_cil t1) (ctyp_of_cil t2)

(* #144: ik_attrs_range, range bounds, refine_fun_ptr *)
let ik_attrs_range_bits ~base_bits ~signed (bf_opt : Z.t option) : int =
  let ik = C.IInt (Z.of_int base_bits, signed) in
  match C.ik_attrs_range ik bf_opt with
  | Some r -> Z.to_int r.C.i_bits
  | None -> base_bits

let range_lower_bound ~i_bits ~i_signed =
  match C.range_lower_bound_opt { C.i_bits = Z.of_int i_bits; C.i_signed } with
  | Some z -> z
  | None -> Z.zero

let range_upper_bound ~i_bits ~i_signed =
  match C.range_upper_bound_opt { C.i_bits = Z.of_int i_bits; C.i_signed } with
  | Some z -> z
  | None -> Z.zero

let refine_fun_ptr_is_fun (typ : Cil_types.typ) (nargs : int) : bool =
  match C.refine_fun_ptr (ctyp_of_cil typ) (Z.of_int nargs) with
  | Some _ -> true
  | None -> false

(* #145: dynamic_bases_of_lval on Error_Top *)
let dynamic_bases_is_empty_on_top (is_top : bool) (base_ids : int list) : int list =
  let abs =
    if is_top then C.ABTop else C.ABFin (List.map Z.of_int base_ids)
  in
  List.map Z.to_int (C.dynamic_bases_of_lval abs)

(* #146: SplitTermAnnotation codec *)
let export_split_is_cases (is_cases : bool) : bool =
  let st = if is_cases then C.STConditionalCases else C.STTermStr Z.zero in
  match C.export_split st with
  | C.VExtCases -> true
  | _ -> false

let import_split_is_cases (is_cases_payload : bool) : bool =
  let pl = if is_cases_payload then C.VExtCases else C.VExtTermStr Z.zero in
  match C.import_split pl with
  | C.STConditionalCases -> true
  | _ -> false

(* #147: Cvalue_queries.backward_location aggregate guard *)
let backward_is_aggregate (typ : Cil_types.typ) : bool =
  let is_scalar = Ast_types.C.is_scalar typ in
  let probe_struct = [ Some Z.one; None; Some (Z.of_int 2) ] in
  let kept =
    C.backward_location is_scalar [ (Z.zero, probe_struct) ] [ Z.one ]
  in
  (not is_scalar) && (kept <> [])

(* #148: Eva_results IPReachable preservation *)
let preserve_reachable_status (is_unreachable : bool) : bool =
  let entry = {
    C.pe_id = Z.zero;
    C.pe_status = C.PETrue;
    C.pe_reachable = not is_unreachable;
  } in
  match C.eva_results_roundtrip [ entry ] with
  | [ e ] -> e.C.pe_reachable = entry.C.pe_reachable
  | _ -> false

(* #149: Results queries *)
let consolidated_is_top = function
  | `Bottom ->
    (match C.consolidated C.PSBottom with C.RTop -> true | _ -> false)
  | `Top ->
    (match C.consolidated C.PSTop with C.RTop -> true | _ -> false)
  | `Value ->
    (match C.consolidated (C.PSVal ()) with C.RTop -> true | _ -> false)

let results_req_is_empty = function
  | `Cvalue is_bot -> C.res_is_empty (C.ReqCvalue (is_bot, ()))
  | `Point (st, n_cs) ->
    let ps = match st with
      | `Bottom -> C.PSBottom
      | `Top -> C.PSTop
      | `Value -> C.PSVal ()
    in
    let cs =
      if n_cs < 0 then None
      else Some (List.init n_cs (fun i -> (Z.of_int i, ())))
    in
    C.res_is_empty (C.ReqPoint (ps, cs))

let results_by_callstack_on_cvalue (is_bot : bool) =
  let _ : (Z.t * unit) list = C.res_by_callstack (C.ReqCvalue (is_bot, ())) in
  []

let results_eval_is_bottom r =
  let enc b = if b then C.EBot else C.EVal () in
  let resp = match r with
    | `Bottom -> C.RBottom
    | `Top -> C.RTop
    | `Consolidated b -> C.RConsolidated (enc b)
    | `ByCallstack bs ->
      C.RByCallstack (List.mapi (fun i b -> (Z.of_int i, enc b)) bs)
  in
  C.res_is_bottom resp

let results_filter_callees (nargs : int)
    (cands : (Kernel_function.t * int option) list) : Kernel_function.t list =
  let fixed, flexible =
    List.partition (fun (_, ar) -> Option.is_some ar) cands
  in
  let indexed =
    List.mapi (fun i (kf, ar) -> (Z.of_int i, Z.of_int (Option.get ar)), kf) fixed
  in
  let pairs = List.map fst indexed in
  let kept_ids =
    match C.callee_verified (Z.of_int nargs) (C.Inl pairs) with
    | C.Inl ids -> ids
    | C.Inr _ -> []
  in
  let kept_fixed =
    List.filter_map
      (fun ((id, _), kf) ->
         if List.exists (Z.equal id) kept_ids then Some kf else None)
      indexed
  in
  kept_fixed @ List.map fst flexible

(* #150: Red_statuses Kglobal + t *)
let red_is_red_query ~entry_sid ~query_ki ~prop_id ~entries =
  let enc_ki = function
    | `KGlobal -> C.KGlobal
    | `KStmt sid -> C.KStmt (Z.of_int sid)
  in
  let tbl =
    List.map
      (fun (ki, pid) -> { C.rr_ki = enc_ki ki; C.rr_pid = Z.of_int pid })
      entries
  in
  C.red_is_red (Z.of_int entry_sid) (enc_ki query_ki) (Z.of_int prop_id) tbl

(* #151: Builtins clobbered_set preservation *)
let preserve_clobbered_bases
    (post_clob : Base.SetLattice.t) (builtin_clob : Base.SetLattice.t) :
    Base.SetLattice.t =
  match post_clob, builtin_clob with
  | Base.SetLattice.Top, _ | _, Base.SetLattice.Top -> Base.SetLattice.top
  | Base.SetLattice.Set s1, Base.SetLattice.Set s2 ->
    let union = Base.Hptset.union s1 s2 in
    let ids1 = Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) s1 [] in
    let ids2 = Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) s2 [] in
    let cs = { C.cs_reachable = true; C.cs_ret_val = None; C.cs_clobbered = ids1 } in
    let out = C.process_result cs (C.BFull ([ (None, cs) ], ids2)) in
    let kept = match out with
      | s :: _ -> s.C.cs_clobbered
      | [] -> []
    in
    let kept_set =
      List.fold_left
        (fun acc z -> Datatype.Int.Set.add (Z.to_int z) acc)
        Datatype.Int.Set.empty kept
    in
    Base.SetLattice.inject
      (Base.Hptset.filter (fun b -> Datatype.Int.Set.mem (Base.id b) kept_set) union)

(* #152: inconsistent_builtin_typ & extra args *)
let inconsistent_builtin_is_fun (typ : Cil_types.typ) (expected_arity : int)
    (variadic : bool) : bool =
  let ct = ctyp_of_cil typ in
  let bsig = {
    C.bs_ret_id = Z.zero;
    C.bs_arity = Z.of_int expected_arity;
    C.bs_variadic = variadic;
  } in
  not (C.inconsistent_builtin_typ ct bsig)

let dispatch_extra_args_trim ~expected ~variadic n_args n_rest =
  let args = List.init n_args Z.of_int in
  let rest = List.init n_rest (fun i -> Z.of_int (n_args + i)) in
  match C.dispatch_args (Z.of_int expected) variadic args rest with
  | C.DOk kept -> Some (List.length kept)
  | C.DAbortInvalidArgs _ -> None

(* #153: Frama_C_assert scalar + bottom guard *)
let frama_c_assert_verdict ~is_scalar arg =
  let carg = match arg with
    | `Bottom -> C.AABottom
    | `Zero -> C.AAZero
    | `MayZero b -> C.AAMayZero b
    | `NonZero -> C.AANonZero
  in
  match C.frama_c_assert is_scalar carg with
  | C.AVTrue -> `True
  | C.AVUnknown -> `Unknown
  | C.AVFalseBottom -> `FalseBottom
  | C.AVTypeError | C.AVFatalCrash -> `TypeError
