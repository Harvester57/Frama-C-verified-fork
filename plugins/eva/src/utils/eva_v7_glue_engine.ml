(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat a l'energie atomique et aux energies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module G = Frama_c_verified_eva_v7_cores.Eva_glue_core_rocq
module ET = Frama_c_verified_eva_v7_cores.Eval_transfer_core_rocq

(* Status conversion helpers *)
let g_status_of = function
  | Abstract_interp.True -> G.STrue
  | Abstract_interp.False -> G.SFalse
  | Abstract_interp.Unknown -> G.SUnknown

let status_of_g = function
  | G.STrue -> Abstract_interp.True
  | G.SFalse -> Abstract_interp.False
  | G.SUnknown -> Abstract_interp.Unknown

let status_join (x : Abstract_interp.truth) (y : Abstract_interp.truth) :
    Abstract_interp.truth =
  status_of_g (G.api_status_join (g_status_of x) (g_status_of y))

let decode_status_inter = function
  | Some s -> `Value (status_of_g s)
  | None -> `Inconsistent

let status_inter (x : Abstract_interp.truth) (y : Abstract_interp.truth) :
    [ `Value of Abstract_interp.truth | `Inconsistent ] =
  decode_status_inter (G.api_status_inter (g_status_of x) (g_status_of y))

(* Dereference alarm closure & indeterminate copy flags via EvaGlue_core *)
let close_deref_alarms ~lv_id ~init_status ~escap_status :
    bool * Abstract_interp.truth * Abstract_interp.truth =
  let id_z = Z.of_int lv_id in
  let a_init = G.api_uninit id_z in
  let a_dang = G.api_dangling id_z in
  let s1 = G.api_singleton (g_status_of init_status) a_init in
  let s2 = G.api_set a_dang (g_status_of escap_status) s1 in
  let closed = G.api_close_deref id_z s2 in
  let is_emp = G.api_is_empty closed in
  let st_init = status_of_g (G.api_find a_init closed) in
  let st_dang = status_of_g (G.api_find a_dang closed) in
  is_emp, st_init, st_dang

let indeterminate_copy_flags ~lv_id ~init_status ~escap_status :
    bool * bool * Abstract_interp.truth * Abstract_interp.truth =
  let id_z = Z.of_int lv_id in
  let a_init = G.api_uninit id_z in
  let a_dang = G.api_dangling id_z in
  let s1 = G.api_singleton (g_status_of init_status) a_init in
  let s2 = G.api_set a_dang (g_status_of escap_status) s1 in
  let (initialized, escaping), cleaned = G.api_copy_flags id_z s2 in
  let st_init = status_of_g (G.api_find a_init cleaned) in
  let st_dang = status_of_g (G.api_find a_dang cleaned) in
  initialized, escaping, st_init, st_dang

(* #198: Equality_domain.coop_eval alarmset neutrality *)
let decode_eq_coop_is_all = function
  | G.AllBut _ -> true
  | G.Just _ -> false

let eq_coop_returns_all (atom_id : int) : bool =
  let eq_st = [ (Z.of_int atom_id, Z.of_int (atom_id + 1)) ] in
  decode_eq_coop_is_all (G.api_eq_coop eq_st (Z.of_int atom_id))

(* #111: Bitfield assignment truncation check routed through Eval_transfer_core.bf_abs *)
let rec bitfield_width_of_offset = function
  | Eva_ast_types.NoOffset -> None
  | Eva_ast_types.Index (_, sub) -> bitfield_width_of_offset sub
  | Eva_ast_types.Field (fi, Eva_ast_types.NoOffset) -> fi.Cil_types.fbitfield
  | Eva_ast_types.Field (_, sub) -> bitfield_width_of_offset sub

let decode_bf_truncates lo hi out_itv =
  match out_itv.ET.min, out_itv.ET.max with
  | Some olo, Some ohi -> not (Z.equal olo lo && Z.equal ohi hi)
  | _ -> true

let bf_range_truncates ~ik_size ~signed ~bf_w lo hi : bool =
  let lv : ET.lval = {
    ET.lv_host = ET.HVar Z.zero;
    ET.lv_off = Z.zero;
    ET.lv_kind = { ET.ik_size; ET.ik_signed = signed };
    ET.lv_bf = Some (Z.of_int bf_w);
  } in
  let in_itv = ET.inject_range (Some lo) (Some hi) in
  decode_bf_truncates lo hi (ET.bf_abs lv in_itv)

let bitfield_assign_truncates (lval : Eva_ast.lval)
    (rhs_bounds : (Z.t option * Z.t option) option) : bool =
  let bf_bits =
    match bitfield_width_of_offset (snd lval.Eva_ast.node) with
    | Some w -> Some w
    | None ->
      match Ast_attributes.find_params Ast_attributes.bitfield_attribute_name lval.Eva_ast.typ.Cil_types.tattr with
      | [ Cil_types.AInt z ] -> Some (Z.to_int z)
      | _ -> None
  in
  match bf_bits with
  | None -> false
  | Some w when w <= 0 -> true
  | Some w ->
    let signed =
      match Ast_types.C.unroll_node lval.Eva_ast.typ with
      | Cil_types.TInt ik | Cil_types.TEnum { ekind = ik } -> Cil.isSigned ik
      | _ -> false
    in
    let ik_size =
      match Ast_types.C.unroll_node lval.Eva_ast.typ with
      | Cil_types.TInt ik | Cil_types.TEnum { ekind = ik } ->
        Z.of_int (Cil.bitsSizeOfInt ik)
      | _ -> Z.of_int 32
    in
    match rhs_bounds with
    | Some (Some lo, Some hi) ->
      bf_range_truncates ~ik_size ~signed ~bf_w:w lo hi
    | _ -> true

(* #216: -eva-precision domains, slevel, and user ownership tracking *)
let decode_precision_domains (ds : G.domset) : string list =
  let add cond name acc = if cond then name :: acc else acc in
  []
  |> add ds.G.d_cvalue "cvalue"
  |> add ds.G.d_symlocs "symbolic-locations"
  |> add ds.G.d_equality "equality"
  |> add ds.G.d_gauges "gauges"
  |> add ds.G.d_octagon "octagon"

let precision_domains (n : int) : string list =
  decode_precision_domains (G.api_precision_domains (Z.of_int n))

let slevel_of_precision (n : int) : int =
  Z.to_int (G.api_slevel_of_precision (Z.of_int n))

let precision_option_step ~user_set ~owned ~reset_default =
  let base_vopt = { G.v_val = Z.zero; G.v_is_set = user_set; G.v_owned = owned } in
  let cur =
    if user_set && not owned then G.api_user_set Z.one base_vopt
    else base_vopt
  in
  let next = G.api_prec_set reset_default Z.one cur in
  let should_apply = not (cur.G.v_is_set && not cur.G.v_owned) in
  should_apply, next.G.v_owned

(* #218: -eva-equality-through-calls-function help text *)
let option_is_registered (opt : G.cli_opt) : bool =
  Bool.equal true (G.api_registered opt)

let decode_help_refers opt_name refs =
  match List.filter option_is_registered refs with
  | G.OEqualityThroughCalls :: _ -> "-eva-equality-through-calls"
  | G.OEqualityThroughCallsFunction :: _ -> "-eva-equality-through-calls-function"
  | G.OEqualityCall :: _ -> "-eva-equality-call"
  | [] -> opt_name

let equality_call_help_option (opt_name : string) =
  let opt =
    if String.equal opt_name "-eva-equality-through-calls-function"
    then G.OEqualityThroughCallsFunction
    else if String.equal opt_name "-eva-equality-through-calls"
    then G.OEqualityThroughCalls
    else G.OEqualityCall
  in
  decode_help_refers opt_name (G.api_help_refers opt)

(* #217: Invalid_shift LHS message direction *)
let rec find_shift_in_exp ~exact (target : Cil_types.exp) (e : Cil_types.exp) :
    G.shift_dir option =
  let matches lhs =
    if exact then lhs.Cil_types.eid = target.Cil_types.eid
    else Cil_datatype.ExpStructEq.equal lhs target
  in
  let first_some a b = match a with Some _ -> a | None -> b in
  match e.Cil_types.enode with
  | Cil_types.BinOp (Cil_types.Shiftrt, lhs, rhs, _) ->
    if matches lhs then Some G.ShRight
    else first_some (find_shift_in_exp ~exact target lhs) (find_shift_in_exp ~exact target rhs)
  | Cil_types.BinOp (Cil_types.Shiftlt, lhs, rhs, _) ->
    if matches lhs then Some G.ShLeft
    else first_some (find_shift_in_exp ~exact target lhs) (find_shift_in_exp ~exact target rhs)
  | Cil_types.BinOp (_, e1, e2, _) ->
    first_some (find_shift_in_exp ~exact target e1) (find_shift_in_exp ~exact target e2)
  | Cil_types.UnOp (_, e1, _) | Cil_types.CastE (_, e1) ->
    find_shift_in_exp ~exact target e1
  | Cil_types.Lval lv | Cil_types.AddrOf lv | Cil_types.StartOf lv ->
    find_shift_in_lval ~exact target lv
  | _ -> None

and find_shift_in_lval ~exact target (host, off) =
  let h = match host with
    | Cil_types.Var _ -> None
    | Cil_types.Mem e -> find_shift_in_exp ~exact target e
  in
  match h with
  | Some _ -> h
  | None -> find_shift_in_offset ~exact target off

and find_shift_in_offset ~exact target = function
  | Cil_types.NoOffset -> None
  | Cil_types.Field (_, off) -> find_shift_in_offset ~exact target off
  | Cil_types.Index (e, off) ->
    match find_shift_in_exp ~exact target e with
    | Some _ as r -> r
    | None -> find_shift_in_offset ~exact target off

let find_shift_in_stmt (stmt : Cil_types.stmt) (target : Cil_types.exp) :
    G.shift_dir option =
  let search_exp exact e = find_shift_in_exp ~exact target e in
  let search_list exact exps = List.find_map (search_exp exact) exps in
  let run exact =
    match stmt.Cil_types.skind with
    | Cil_types.Instr (Cil_types.Set (lv, e, _)) ->
      (match search_exp exact e with
       | Some _ as r -> r
       | None -> find_shift_in_lval ~exact target lv)
    | Cil_types.Instr (Cil_types.Local_init (_, Cil_types.AssignInit (Cil_types.SingleInit e), _)) ->
      search_exp exact e
    | Cil_types.Instr (Cil_types.Call (lv_opt, f, args, _)) ->
      (match find_shift_in_lval ~exact target (f, Cil_types.NoOffset) with
       | Some _ as r -> r
       | None ->
         match search_list exact args with
         | Some _ as r -> r
         | None ->
           match lv_opt with
           | None -> None
           | Some lv -> find_shift_in_lval ~exact target lv)
    | Cil_types.If (e, _, _, _) | Cil_types.Switch (e, _, _, _)
    | Cil_types.Return (Some e, _) ->
      search_exp exact e
    | _ -> None
  in
  match run true with
  | Some _ as r -> r
  | None -> run false

let decode_lhs_shift_msg = function
  | Some G.ShRight -> "invalid LHS operand for right shift"
  | Some G.ShLeft -> "invalid LHS operand for left shift"
  | None -> "invalid LHS operand for shift"

let lhs_shift_alarm_message (pos : Position.t) (lhs_exp : Cil_types.exp) : string =
  let dir =
    match Position.stmt pos with
    | Some stmt ->
      Option.value ~default:G.ShLeft (find_shift_in_stmt stmt lhs_exp)
    | None -> G.ShLeft
  in
  decode_lhs_shift_msg (G.api_lhs_shift_msg dir)

(* Bit-to-byte interval & hull helpers via EvaGlue_core *)
let byte_interval (lo : Z.t) (hi : Z.t) : Z.t * Z.t =
  G.api_byte_itv lo hi

let hull_of_ints (zs : Z.t list) : (Z.t * Z.t) option =
  G.api_hull zs
