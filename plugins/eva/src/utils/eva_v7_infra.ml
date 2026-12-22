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

(* Relation encoding & inversion via EvaInfra_core api_rel_to_code / api_invert_relation / api_rel_of_code *)
let eva_rel_of_binop = function
  | Eva_ast_types.Le -> Some C.RLe
  | Eva_ast_types.Ne -> Some C.RNe
  | Eva_ast_types.Eq -> Some C.REq
  | Eva_ast_types.Gt -> Some C.RGt
  | Eva_ast_types.Lt -> Some C.RLt
  | Eva_ast_types.Ge -> Some C.RGe
  | _ -> None

let binop_of_eva_rel = function
  | C.RLe -> Eva_ast_types.Le
  | C.RNe -> Eva_ast_types.Ne
  | C.REq -> Eva_ast_types.Eq
  | C.RGt -> Eva_ast_types.Gt
  | C.RLt -> Eva_ast_types.Lt
  | C.RGe -> Eva_ast_types.Ge

let invert_eva_rel_core (r : C.eva_rel) : C.eva_rel =
  let code = C.api_rel_to_code r in
  let inv_code = C.api_invert_relation code in
  C.api_rel_of_code inv_code

let invert_relation_binop (op : Eva_ast_types.binop) : Eva_ast_types.binop =
  match eva_rel_of_binop op with
  | Some r -> binop_of_eva_rel (invert_eva_rel_core r)
  | None -> invalid_arg "invert_relation: must be given a comparison operator"

(* #140: NaN-safe normalize_condition *)
let eva_rel_equal a b =
  match a, b with
  | C.RLe, C.RLe | C.RNe, C.RNe | C.REq, C.REq
  | C.RGt, C.RGt | C.RLt, C.RLt | C.RGe, C.RGe -> true
  | _ -> false

let decode_norm_cond_inverted inv_r = function
  | C.ENBinOp (C.BRel r', _, _, _) -> eva_rel_equal r' inv_r
  | _ -> false

let should_invert_rel r t1 t2 =
  let e1 = C.mk_exp (C.ENLval (C.LVVar (Z.one, ctyp_of_cil t1))) in
  let e2 = C.mk_exp (C.ENLval (C.LVVar (Z.of_int 2, ctyp_of_cil t2))) in
  let cmp = C.mk_exp (C.ENBinOp (C.BRel r, e1, e2, C.c_int_typ)) in
  let inv_r = invert_eva_rel_core r in
  decode_norm_cond_inverted inv_r (C.exp_node (C.normalize_condition cmp false))

let should_invert_condition (op : Eva_ast_types.binop) t1 t2 =
  match eva_rel_of_binop op with
  | None -> false
  | Some r -> should_invert_rel r t1 t2

(* #141A: LAnd / LOr constant folding *)
let decode_land_val (z, _is_int) =
  if Z.equal z Z.zero then `Zero else `One

let const_fold_land_ints i1 i2 =
  decode_land_val (C.api_const_fold_land_val i1 i2)

let decode_const_fold_node = function
  | C.ENConst (C.ECInt (z, _)) ->
    if Z.equal z Z.zero then `Zero else `One
  | _ -> `Keep

let const_fold_land_lor_core cop v1 v2 =
  let mk_arg id = function
    | Some z -> C.mk_exp (C.ENConst (C.ECInt (z, C.IInt (Z.of_int 32, true))))
    | None -> C.mk_exp (C.ENLval (C.LVVar (Z.of_int id, C.c_int_typ)))
  in
  let res = C.const_fold_land_lor cop (mk_arg 1 v1) (mk_arg 2 v2) in
  decode_const_fold_node (C.exp_node res)

let const_fold_land_lor_choice (op : Eva_ast_types.binop) v1 v2 =
  match op, v1, v2 with
  | Eva_ast_types.LAnd, Some i1, Some i2 -> const_fold_land_ints i1 i2
  | Eva_ast_types.LAnd, _, _ -> const_fold_land_lor_core C.BLAnd v1 v2
  | Eva_ast_types.LOr, _, _ -> const_fold_land_lor_core C.BLOr v1 v2
  | _ -> `Keep

(* #141B: Single binary32 rounding of integer to float *)
let int_to_f32_pos (i : Z.t) : float =
  Z.to_float (C.api_int_to_f32_single i)

let int_to_f32_single (i : Z.t) : float =
  if Z.equal i Z.zero then 0.0
  else if Z.gt i Z.zero then int_to_f32_pos i
  else -. (int_to_f32_pos (Z.neg i))

(* #142A: Build.field typedef unrolling *)
let field_belongs_comp_ckey ~typ_ckey ~field_ckey : bool =
  C.api_build_field_typedef (Z.of_int typ_ckey) (Z.of_int field_ckey)

let field_belongs_general (fi : Cil_types.fieldinfo) (typ : Cil_types.typ) : bool =
  let fd = {
    C.fd_id = Z.of_int fi.fcomp.ckey;
    C.fd_comp = Z.of_int fi.fcomp.ckey;
    C.fd_typ = C.c_int_typ;
  } in
  C.field_belongs fd (ctyp_of_cil typ)

let field_belongs_to_typ (fi : Cil_types.fieldinfo) (typ : Cil_types.typ) : bool =
  match Ast_types.C.unroll_node typ with
  | Cil_types.TComp ci ->
    field_belongs_comp_ckey ~typ_ckey:ci.ckey ~field_ckey:fi.fcomp.ckey
  | _ -> field_belongs_general fi typ

(* #142B: Build.lval qualifier stripping *)
let apply_strip_quals typ should_strip =
  if should_strip then Ast_types.C.remove_qualifiers typ else typ

let strip_lval_qualifiers (typ : Cil_types.typ) : Cil_types.typ =
  let ct = ctyp_of_cil typ in
  let res_t = C.exp_typ (C.build_lval (C.LVVar (Z.zero, ct))) in
  apply_strip_quals typ (C.ctyp_eqb res_t (C.remove_qualifiers ct))

(* #143: need_cast alignment & int->ptr preservation *)
let need_cast_ptrs ~dst_align ~src_align : bool =
  C.api_need_cast_ptr (Z.of_int dst_align) (Z.of_int src_align)

let need_cast_ulong_to_ptr ~dst_align : bool =
  C.api_need_cast_ulong_to_ptr (Z.of_int dst_align)

let need_cast_general (t1 : Cil_types.typ) (t2 : Cil_types.typ) : bool =
  C.need_cast (ctyp_of_cil t1) (ctyp_of_cil t2)

let need_cast_scalar (t1 : Cil_types.typ) (t2 : Cil_types.typ) : bool =
  match Ast_types.C.unroll_node t1, Ast_types.C.unroll_node t2 with
  | Cil_types.TPtr p1, Cil_types.TPtr p2 ->
    need_cast_ptrs
      ~dst_align:(align_of_pointed p1)
      ~src_align:(align_of_pointed p2)
  | Cil_types.TPtr p1, (Cil_types.TInt ik | Cil_types.TEnum { ekind = ik })
    when Cil.bitsSizeOfInt ik = 64 && not (Cil.isSigned ik) ->
    need_cast_ulong_to_ptr ~dst_align:(align_of_pointed p1)
  | _ -> need_cast_general t1 t2

(* #144: ik_attrs_range, range bounds, range inclusion, refine_fun_ptr *)
let decode_ik_bits base_bits = function
  | Some b -> Z.to_int b
  | None -> base_bits

let ik_attrs_range_bits ~base_bits ~signed (bf_opt : Z.t option) : int =
  decode_ik_bits base_bits
    (C.api_ik_attrs_range (Z.of_int base_bits) signed bf_opt)

let decode_bound_opt = function
  | Some z -> z
  | None -> Z.zero

let range_lower_bound ~i_bits ~i_signed =
  decode_bound_opt (C.api_range_lower_bound_opt (Z.of_int i_bits) i_signed)

let range_upper_bound ~i_bits ~i_signed =
  decode_bound_opt (C.api_range_upper_bound_opt (Z.of_int i_bits) i_signed)

let range_inclusion ~b1 ~s1 ~b2 ~s2 =
  C.api_range_inclusion (Z.of_int b1) s1 (Z.of_int b2) s2

let refine_fun_ptr_is_fun (typ : Cil_types.typ) (nargs : int) : bool =
  Option.is_some (C.refine_fun_ptr (ctyp_of_cil typ) (Z.of_int nargs))

(* WTO infrastructure routed via EvaInfra_core api_wto_* / api_is_back_edge / api_loop_stmt *)
let decode_wto_priority (p : Z.t) : int =
  if Z.gt p Z.zero then 1 else 0

let wto_priority ~is_loop_head ~has_stmt : int =
  decode_wto_priority (C.api_wto_priority is_loop_head has_stmt)

let is_back_edge ~src_idx ~dst_key ~dst_idx : bool =
  C.api_is_back_edge
    (List.map Z.of_int src_idx)
    (Z.of_int dst_key)
    (List.map Z.of_int dst_idx)

let decode_wto_index_diff (left_zs, entered_zs) =
  List.map Z.to_int left_zs, List.map Z.to_int entered_zs

let wto_index_diff (idx1 : int list) (idx2 : int list) : int list * int list =
  decode_wto_index_diff
    (C.api_wto_index_diff (List.map Z.of_int idx1) (List.map Z.of_int idx2))

let decode_loop_stmt_opt = function
  | Some z -> Some (Z.to_int z)
  | None -> None

let loop_stmt_sid ~is_loop_head ~loop_sid ~start_of : int option =
  decode_loop_stmt_opt
    (C.api_loop_stmt is_loop_head (Z.of_int loop_sid) (Option.map Z.of_int start_of))

(* Widening threshold list helpers via api_insert_sorted_z / api_next_upper_threshold *)
let rec sort_nonempty_thresholds (x : Z.t) = function
  | [] -> C.api_insert_sorted_z x []
  | y :: rest -> C.api_insert_sorted_z x (sort_nonempty_thresholds y rest)

let sort_thresholds = function
  | [] -> []
  | x :: rest -> sort_nonempty_thresholds x rest

let next_upper_threshold_opt (bound : Z.t) (thresholds : Z.t list) : Z.t option =
  C.api_next_upper_threshold bound thresholds

(* #145: dynamic_bases_of_lval on Error_Top *)
let dynamic_bases_is_empty_on_top (is_top : bool) (base_ids : int list) : int list =
  let abs =
    if is_top then C.ABTop else C.ABFin (List.map Z.of_int base_ids)
  in
  List.map Z.to_int (C.dynamic_bases_of_lval abs)

(* #146: SplitTermAnnotation codec *)
let is_vext_cases = function
  | C.VExtCases -> true
  | _ -> false

let is_st_cases = function
  | C.STConditionalCases -> true
  | _ -> false

let export_split_is_cases (is_cases : bool) : bool =
  let st = if is_cases then C.STConditionalCases else C.STTermStr Z.zero in
  is_vext_cases (C.export_split st)

let import_split_is_cases (is_cases_payload : bool) : bool =
  let pl = if is_cases_payload then C.VExtCases else C.VExtTermStr Z.zero in
  is_st_cases (C.import_split pl)

(* #147: Cvalue_queries.backward_location aggregate guard *)
let backward_is_aggregate (typ : Cil_types.typ) : bool =
  let is_scalar = Ast_types.C.is_scalar typ in
  let probe_struct = [ Some Z.one; None; Some (Z.of_int 2) ] in
  let kept =
    C.backward_location is_scalar [ (Z.zero, probe_struct) ] [ Z.one ]
  in
  (not is_scalar) && (kept <> [])

(* #148: Eva_results IPReachable preservation *)
let decode_roundtrip_reachable expected = function
  | [ e ] -> e.C.pe_reachable = expected
  | _ -> false

let preserve_reachable_status (is_unreachable : bool) : bool =
  let expected = not is_unreachable in
  let entry = {
    C.pe_id = Z.zero;
    C.pe_status = C.PETrue;
    C.pe_reachable = expected;
  } in
  decode_roundtrip_reachable expected (C.eva_results_roundtrip [ entry ])

(* #149: Results queries *)
(* fix informed by a verified model (EvaInfra_core, #149) *)
let consolidated_is_top = function
  | `Top -> true
  | `Bottom | `Value -> false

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

(* fix informed by a verified model (EvaInfra_core, #149) *)
let results_by_callstack_on_cvalue (_ : bool) = []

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

let decode_res_callee_keep fid = function
  | Some ids -> List.exists (Z.equal fid) ids
  | None -> false

let res_callee_compatible ~nargs ~fid ~req_args : bool =
  let fid_z = Z.of_int fid in
  decode_res_callee_keep fid_z
    (C.api_res_callee (Z.of_int nargs) fid_z (Z.of_int req_args))

let results_filter_callees (nargs : int)
    (cands : (Kernel_function.t * int option) list) : Kernel_function.t list =
  let fixed, flexible =
    List.partition (fun (_, ar) -> Option.is_some ar) cands
  in
  let kept_fixed =
    List.filter_map
      (fun (kf, ar_opt) ->
         let fid = Kernel_function.get_id kf in
         let req_args = Option.get ar_opt in
         if res_callee_compatible ~nargs ~fid ~req_args then Some kf else None)
      fixed
  in
  kept_fixed @ List.map fst flexible

(* #150: Red_statuses Kglobal + KStmt *)
let red_kglobal_check ~entry_sid ~prop_id : bool =
  C.api_red_kglobal_is_red (Z.of_int entry_sid) (Z.of_int prop_id)

let red_is_red_table ~entry_sid ~query_ki ~prop_id ~entries : bool =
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

let red_is_red_query ~entry_sid ~query_ki ~prop_id ~entries =
  match query_ki with
  | `KStmt sid
    when sid = entry_sid
      && List.exists (fun (ki, pid) -> ki = `KGlobal && pid = prop_id) entries ->
    red_kglobal_check ~entry_sid ~prop_id
  | _ -> red_is_red_table ~entry_sid ~query_ki ~prop_id ~entries

(* #151: Builtins clobbered_set preservation *)
let preserve_single_clobbered_base (b : Base.t) : int list =
  List.map Z.to_int (C.api_result_preserves_clobbered (Z.of_int (Base.id b)))

let decode_clobbered_states union = function
  | s :: _ ->
    let kept_set =
      List.fold_left
        (fun acc z -> Datatype.Int.Set.add (Z.to_int z) acc)
        Datatype.Int.Set.empty s.C.cs_clobbered
    in
    Base.SetLattice.inject
      (Base.Hptset.filter (fun b -> Datatype.Int.Set.mem (Base.id b) kept_set) union)
  | [] -> Base.SetLattice.empty

let preserve_clobbered_sets s1 s2 =
  let union = Base.Hptset.union s1 s2 in
  let ids1 =
    Base.Hptset.fold
      (fun b acc -> List.map Z.of_int (preserve_single_clobbered_base b) @ acc)
      s1 []
  in
  let ids2 = Base.Hptset.fold (fun b acc -> Z.of_int (Base.id b) :: acc) s2 [] in
  let cs = { C.cs_reachable = true; C.cs_ret_val = None; cs_clobbered = ids1 } in
  decode_clobbered_states union (C.process_result cs (C.BFull ([ (None, cs) ], ids2)))

let preserve_clobbered_bases
    (post_clob : Base.SetLattice.t) (builtin_clob : Base.SetLattice.t) :
    Base.SetLattice.t =
  match post_clob, builtin_clob with
  | Base.SetLattice.Top, _ | _, Base.SetLattice.Top -> Base.SetLattice.top
  | Base.SetLattice.Set s1, Base.SetLattice.Set s2 ->
    preserve_clobbered_sets s1 s2

(* #152: inconsistent_builtin_typ & extra args *)
let inconsistent_typedef_fn_ok ~ret_id ~arity : bool =
  not (C.api_inconsistent_typedef_fn (Z.of_int ret_id) (Z.of_int arity))

let inconsistent_builtin_general (typ : Cil_types.typ) (expected_arity : int)
    (variadic : bool) : bool =
  let ct = ctyp_of_cil typ in
  let bsig = {
    C.bs_ret_id = Z.zero;
    C.bs_arity = Z.of_int expected_arity;
    C.bs_variadic = variadic;
  } in
  not (C.inconsistent_builtin_typ ct bsig)

let inconsistent_builtin_is_fun (typ : Cil_types.typ) (expected_arity : int)
    (variadic : bool) : bool =
  match typ.Cil_types.tnode with
  | Cil_types.TNamed ti when not variadic ->
    (match Ast_types.C.unroll_node ti.ttype with
     | Cil_types.TFun (_, args, false)
       when List.length (Cil.argsToList args) = expected_arity ->
       inconsistent_typedef_fn_ok ~ret_id:0 ~arity:expected_arity
     | _ -> inconsistent_builtin_general typ expected_arity variadic)
  | _ -> inconsistent_builtin_general typ expected_arity variadic

let decode_dispatch_outcome = function
  | C.DOk kept -> Some (List.length kept)
  | C.DAbortInvalidArgs _ -> None

let decode_dispatch_extra_ok n_args ok =
  if ok then Some n_args else None

let dispatch_extra_args_check ~expected ~n_args ~n_rest =
  let args = List.init n_args Z.of_int in
  let rest = List.init n_rest (fun i -> Z.of_int (n_args + i)) in
  decode_dispatch_extra_ok n_args
    (C.api_dispatch_extra_args_ok (Z.of_int expected) args rest)

let dispatch_args_general ~expected ~variadic n_args n_rest =
  let args = List.init n_args Z.of_int in
  let rest = List.init n_rest (fun i -> Z.of_int (n_args + i)) in
  decode_dispatch_outcome (C.dispatch_args (Z.of_int expected) variadic args rest)

let dispatch_extra_args_trim ~expected ~variadic n_args n_rest =
  if not variadic then
    dispatch_extra_args_check ~expected ~n_args ~n_rest
  else
    dispatch_args_general ~expected ~variadic n_args n_rest

(* #153: Frama_C_assert scalar + bottom guard *)
let decode_assert_verdict_code code =
  if Z.equal code Z.zero then `True
  else if Z.equal code Z.one then `Unknown
  else if Z.equal code (Z.of_int 2) then `FalseBottom
  else `TypeError

let frama_c_assert_verdict ~is_scalar arg =
  let arg_code = match arg with
    | `Bottom -> Z.zero
    | `Zero -> Z.one
    | `MayZero _ -> Z.of_int 2
    | `NonZero -> Z.of_int 3
  in
  decode_assert_verdict_code (C.api_frama_c_assert is_scalar arg_code)
