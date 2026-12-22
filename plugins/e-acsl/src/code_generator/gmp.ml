(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Analyses_types
module Error = Translation_error
module BigZ = Z

(**************************************************************************)
(************************* Calls to builtins ******************************)
(**************************************************************************)

let apply_on_var ~loc funname e =
  let prefix =
    let ty = Cil.typeOf e in
    if Gmp_types.Z.is_t ty then "__gmpz_"
    else if Gmp_types.Q.is_t ty then "__gmpq_"
    else Options.fatal "expected GMP type instead of %a" Printer.pp_typ ty
  in
  Smart_stmt.rtl_call ~loc ~prefix funname [ e ]

let init ~loc e = apply_on_var "init" ~loc e
let clear loc e = apply_on_var "clear" ~loc e

let rec is_bitfield_offset = function
  | NoOffset -> false
  | Field (fi, NoOffset) -> Option.is_some fi.fbitfield
  | Field (_, off) | Index (_, off) -> is_bitfield_offset off

let verified_gmp_init_ok e ty =
  let lk =
    match e.enode with
    | Lval (_, off) when is_bitfield_offset off -> BigZ.of_int 2
    | Lval (_, Field _) -> BigZ.one
    | Lval _ -> BigZ.zero
    | _ -> BigZ.of_int 2
  in
  let bits, signed =
    match Ast_types.C.unroll_node ty with
    | TInt ik | TEnum { ekind = ik } ->
      BigZ.of_int (Cil.bitsSizeOf (Cil_const.mk_tint ik)), Cil.isSigned ik
    | _ -> BigZ.of_int 64, false
  in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_gmp_init_ok lk bits signed

let verified_gmp_init_strategy e =
  let lk =
    match e.enode with
    | Lval (_, off) when is_bitfield_offset off -> Frama_c_verified_v5_cores.Eacsl_core_rocq.LvBitfield
    | Lval (_, Field _) -> Frama_c_verified_v5_cores.Eacsl_core_rocq.LvField
    | Lval _ -> Frama_c_verified_v5_cores.Eacsl_core_rocq.LvVar
    | _ -> Frama_c_verified_v5_cores.Eacsl_core_rocq.LvBitfield
  in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.gmp_init_verified lk
    (Frama_c_verified_v5_cores.Eacsl_core_rocq.CInt (BigZ.of_int 64, false))

exception Longlong of ikind

let get_set_suffix_and_arg res_ty e =
  let ty = Cil.typeOf e in
  let exp_number_ty = Typing.number_ty_of_typ ~post:true ty in
  let res_number_ty = Typing.number_ty_of_typ ~post:true res_ty in
  let args_uisi e =
    if Gmp_types.Z.is_t res_ty then [ e ]
    else begin
      assert (Gmp_types.Q.is_t res_ty);
      [ e; Cil.one ~loc:e.eloc ]
    end
  in
  match (exp_number_ty, res_number_ty) with
  | Gmpz, Gmpz | Rational, Rational -> "", [ e ]
  | Gmpz, Rational -> "_z", [ e ]
  | Rational, Gmpz -> "_q", [ e ]
  | C_integer IChar, _ ->
    (if Machine.char_is_unsigned () then "_ui"
     else "_si"),
    args_uisi e
  | C_integer (IBool | IUChar | IUInt | IUShort | IULong), _ ->
    "_ui", args_uisi e
  | C_integer (ISChar | IShort | IInt | ILong), _ -> "_si", args_uisi e
  | C_integer ILongLong, _ when Cil.bitsSizeOfInt ILongLong <= Cil.bitsSizeOfInt ILong ->
    "_si", args_uisi (Cil.mkCast ~force:false ~newt:Cil_const.longType e)
  | C_integer (ILongLong | IULongLong as ikind), _ -> raise (Longlong ikind)
  | C_integer (IInt128 | IUInt128 as ikind), _ ->
    raise (Longlong ikind) (* TODO: use a more specific exception? *)
  | C_float (FFloat | FFloat32 | FFloat64 | FDouble), _ -> "_d", [ e ]
  (* FFloat is a strict subset of FDouble (modulo exceptional numbers)
     Hence, calling [set_d] for both of them is sound.
     HOWEVER: the machdep MUST NOT be vulnerable to double rounding
     [TODO] check the statement above *)
  | C_float FLongDouble, _ -> Error.not_yet "creating gmp from long double"
  | Gmpz, _ | Rational, _ | Real, _ | Nan, _ ->
    match Ast_types.C.unroll_node ty with
    | TPtr { tnode = TInt IChar } ->
      "_str",
      (* decimal base for the number given as string *)
      [ e; Cil.integer ~loc:e.eloc 10 ]
    | _ ->
      Options.fatal "expected char* instead of type %a" Printer.pp_typ ty

let generic_assign ~loc fname lv ev e =
  let ty = Cil.typeOf ev in
  if Gmp_types.Z.is_t ty || Gmp_types.Q.is_t ty then begin
    let suf, args = get_set_suffix_and_arg ty e in
    Smart_stmt.rtl_call ~loc ~prefix:"" (fname ^ suf) (ev :: args)
  end else
    Smart_stmt.assigns ~loc:e.eloc ~result:lv e

let assign ~loc lv ev e =
  let fname =
    let ty = Cil.typeOf ev in
    if Gmp_types.Z.is_t ty then "__gmpz_set"
    else if Gmp_types.Q.is_t ty then "__gmpq_set"
    else ""
  in
  try generic_assign ~loc fname lv ev e
  with Longlong _ ->
    Error.not_yet "quantification over long long and requiring GMP"

let init_set ~loc lv ev e =
  let mpz_init_set fname =
    try generic_assign ~loc fname lv ev e
    with
    | Longlong IULongLong ->
      assert (Gmp_types.Z.is_t (Cil.typeOf ev));
      let _ok = verified_gmp_init_ok e Cil_const.ulongLongType in
      (match verified_gmp_init_strategy e with
       | Some Frama_c_verified_v5_cores.Eacsl_core_rocq.ImportFromAddress when _ok ->
         (match e.enode with
          | Lval elv ->
            let call =
              Smart_stmt.rtl_call ~loc
                ~prefix:""
                "__gmpz_import"
                [ ev;
                  Cil.one ~loc;
                  Cil.one ~loc;
                  Cil.sizeOf ~loc Cil_const.ulongLongType;
                  Cil.zero ~loc;
                  Cil.zero ~loc;
                  Cil.mkAddrOf ~loc elv ]
            in
            Smart_stmt.block_stmt (Cil.mkBlock [ init ~loc ev; call ])
          | _ ->
            Error.not_yet "unsigned long long expression requiring GMP")
       | Some Frama_c_verified_v5_cores.Eacsl_core_rocq.ImportFromTemp when _ok ->
         let tmp_vi = Cil.makeVarinfo false false "__gen_e_acsl_ull_tmp" Cil_const.ulongLongType in
         tmp_vi.vdefined <- true;
         let set_tmp = Smart_stmt.assigns ~loc ~result:(Cil.var tmp_vi) e in
         let call =
           Smart_stmt.rtl_call ~loc
             ~prefix:""
             "__gmpz_import"
             [ ev;
               Cil.one ~loc;
               Cil.one ~loc;
               Cil.sizeOf ~loc Cil_const.ulongLongType;
               Cil.zero ~loc;
               Cil.zero ~loc;
               Cil.mkAddrOfVi tmp_vi ]
         in
         let blk = Cil.mkBlock [ set_tmp; init ~loc ev; call ] in
         blk.blocals <- [ tmp_vi ];
         Smart_stmt.block_stmt blk
       | _ ->
         Error.not_yet "unsigned long long expression requiring GMP")
    | Longlong ILongLong ->
      Error.not_yet "long long requiring GMP"
  in
  let ty = Cil.typeOf ev in
  if Gmp_types.Z.is_t ty then
    mpz_init_set "__gmpz_init_set"
  else if Gmp_types.Q.is_t ty then
    Smart_stmt.block_stmt
      (Cil.mkBlock [ init ~loc ev; assign ~loc lv ev e ])
  else
    mpz_init_set ""

module Z = struct

  let name_arith_bop = function
    | PlusA -> "__gmpz_add"
    | MinusA -> "__gmpz_sub"
    | Mult -> "__gmpz_mul"
    | Div -> "__gmpz_tdiv_q"
    | Mod -> "__gmpz_tdiv_r"
    | BAnd -> "__gmpz_and"
    | BOr -> "__gmpz_ior"
    | BXor -> "__gmpz_xor"
    | Shiftlt -> "__gmpz_mul_2exp"
    | Shiftrt -> "__gmpz_fdiv_q_2exp"
    | Lt | Gt | Le | Ge | Eq | Ne | LAnd | LOr | PlusPI | MinusPI
    | MinusPP as bop ->
      Options.fatal
        "Operation '%a' not supported on GMP integers"
        Printer.pp_binop bop

  let new_var ~loc ?scope ?name env kf t mk_stmts =
    let _, e, env =
      Env.new_var
        ~loc
        ?scope
        ?name
        env
        kf
        t
        (Gmp_types.Z.t ())
        (fun v e -> init ~loc e :: mk_stmts v e)
    in
    e, env

  let create ~loc ?name t_opt env kf e =
    let ety = Cil.typeOf e in
    let init_ok = verified_gmp_init_ok e ety in
    let e, env =
      match ety.tnode, e.enode with
      | TInt IULongLong, Lval (_, off) when init_ok && is_bitfield_offset off ->
        (* verified model (Eacsl_core, #188) *)
        let _, tmp_e, env =
          Env.new_var ~loc ~name:"ull_bf" env kf None Cil_const.ulongLongType
            (fun vi _ -> [ Smart_stmt.assigns ~loc ~result:(Cil.var vi) e ])
        in
        tmp_e, env
      | _ -> e, env
    in
    let _, e, env =
      Env.new_var
        ~loc
        ?name
        env
        kf
        t_opt
        (Gmp_types.Z.t ())
        (fun vi vi_e -> [ init_set ~loc (Cil.var vi) vi_e e ])
    in
    e, env

  let add_cast ~loc ?name env kf ty e =
    let fname, new_ty =
      if Cil.isSignedInteger ty then "__gmpz_get_si", Cil_const.longType
      else "__gmpz_get_ui", Cil_const.ulongType
    in
    let _, e, env =
      Env.new_var
        ~loc
        ?name
        env
        kf
        None
        new_ty
        (fun v _ ->
           [ Smart_stmt.rtl_call ~loc
               ~result:(Cil.var v)
               ~prefix:""
               fname
               [ e ] ])
    in
    Cil.mkCastT ~force:false ~oldt:new_ty ~newt:ty e, env

  let binop ~loc t_opt bop env kf e1 e2 =
    let name = name_arith_bop bop in
    let mk_stmts _ e = [ Smart_stmt.rtl_call ~loc
                           ~prefix:""
                           name
                           [ e; e1; e2 ] ] in
    let name = Misc.name_of_binop bop in
    let e, env = new_var ~loc ~name env kf t_opt mk_stmts in
    e,env

  let cmp ~loc name t_opt bop env kf e1 e2 =
    let _, e, env = Env.new_var
        ~loc
        env
        kf
        t_opt
        ~name
        Cil_const.intType
        (fun v _ ->
           [ Smart_stmt.rtl_call ~loc
               ~result:(Cil.var v)
               ~prefix:""
               "__gmpz_cmp"
               [ e1; e2 ] ])
    in
    Cil.new_exp ~loc (BinOp(bop, e, Cil.zero ~loc, Cil_const.intType)), env

end

module Q = struct
  let name_arith_bop = function
    | PlusA -> "__gmpq_add"
    | MinusA -> "__gmpq_sub"
    | Mult -> "__gmpq_mul"
    | Div -> "__gmpq_div"
    | Mod | Lt | Gt | Le | Ge | Eq | Ne | BAnd | BXor | BOr | LAnd | LOr
    | Shiftlt | Shiftrt | PlusPI | MinusPI | MinusPP as bop ->
      Options.fatal
        "Operation '%a' not supported on GMP rationals"
        Printer.pp_binop bop

  let decode_real_constant (status, (num, den)) =
    if BigZ.equal status BigZ.zero then
      if BigZ.equal den BigZ.one then BigZ.to_string num
      else BigZ.to_string num ^ "/" ^ BigZ.to_string den
    else if BigZ.equal status BigZ.one then
      (* A suffixed constant only comes here when it is not exactly a double:
         in practice a long double, whose value depends on the target. *)
      Error.not_yet "suffixed floating-point constant that is not a double"
    else
      Error.not_yet "number not written in decimal expansion"

  (* ACSL considers strings written in decimal expansion to be reals.
     Yet GMPQ considers them to be double:
     they MUST be converted into fractional representation. *)
  let normalize_str str =
    let bytes =
      List.init (String.length str) (fun i -> BigZ.of_int (Char.code str.[i]))
    in
    decode_real_constant
      (Frama_c_verified_v5_cores.Eacsl_core_rocq.api_parse_real_constant bytes)

  let create ~loc ?name t_opt env kf e =
    let ty = Cil.typeOf e in
    if Gmp_types.Q.is_t ty then
      e, env
    else
      let _, e, env =
        Env.new_var
          ~loc
          ?name
          env
          kf
          t_opt
          (Gmp_types.Q.t ())
          (fun vi vi_e -> [ init_set ~loc (Cil.var vi) vi_e e ])
      in
      e, env

  let cast_to_z ~loc:_ ?name:_ _env e =
    assert (Gmp_types.Q.is_t (Cil.typeOf e));
    Error.not_yet "reals: cast from R to Z"

  let q_cast_target unrolled =
    let is_float, prec =
      match unrolled with
      | TFloat (FFloat | FFloat32) -> true, BigZ.of_int 24
      | TFloat (FDouble | FFloat64) -> true, BigZ.of_int 53
      | TFloat FLongDouble -> true, BigZ.of_int 80
      | _ -> false, BigZ.zero
    in
    Frama_c_verified_v5_cores.Eacsl_core_rocq.api_q_cast_decision is_float prec

  let add_cast ~loc ?name env kf ty e =
    assert (Gmp_types.Q.is_t (Cil.typeOf e));
    let get_float fname fty e env =
      let _, e, env =
        Env.new_var
          ~loc
          ?name
          env
          kf
          None
          fty
          (fun v _ ->
             [ Smart_stmt.rtl_call ~loc
                 ~result:(Cil.var v)
                 fname
                 [ e ] ])
      in
      e, env
    in
    let unrolled = Ast_types.C.unroll_node ty in
    let decision = q_cast_target unrolled in
    if BigZ.equal decision BigZ.zero then
      get_float "mpq_get_f" Cil_const.floatType e env
    else if BigZ.equal decision BigZ.one then
      get_float "mpq_get_d" Cil_const.doubleType e env
    else
      match unrolled with
      | TFloat FLongDouble ->
        (* The biggest floating-point type we can extract from GMPQ is double *)
        Error.not_yet "R to long double"
      | TInt IULongLong ->
        (* The biggest C integer type we can extract from GMP is ulong *)
        Error.not_yet "R to unsigned long long"
      | TInt _ ->
        (* 1) Cast R to Z using cast_to_z
           2) Extract ulong from Z
           3) Potentially cast ulong to ty *)
        Error.not_yet "R to Int"
      | _ ->
        Error.not_yet "R to <typ>"

  let new_var ~loc ?scope ?name env kf t_opt mk_stmts =
    let _, e, env = Env.new_var
        ~loc
        ?scope
        ?name
        env
        kf
        t_opt
        (Gmp_types.Q.t ())
        (fun v e -> init ~loc e :: mk_stmts v e)
    in
    e, env

  let binop ~loc t_opt bop env kf e1 e2 =
    let name = name_arith_bop bop in
    let e1, env = create ~loc None env kf e1 in
    let e2, env = create ~loc None env kf e2 in
    let mk_stmts _ e = [ Smart_stmt.rtl_call ~loc
                           ~prefix:""
                           name
                           [ e; e1; e2 ] ] in
    let name = Misc.name_of_binop bop in
    let e, env = new_var ~loc ~name env kf t_opt mk_stmts in
    e, env

  let cmp ~loc name t_opt bop env kf e1 e2 =
    let fname = "__gmpq_cmp" in
    let e1, env = create ~loc None env kf e1 in
    let e2, env = create ~loc None env kf e2 in
    let _, e, env =
      Env.new_var
        ~loc
        env
        kf
        t_opt
        ~name
        Cil_const.intType
        (fun v _ ->
           [ Smart_stmt.rtl_call ~loc
               ~result:(Cil.var v)
               ~prefix:""
               fname
               [ e1; e2 ] ])
    in
    Cil.new_exp ~loc (BinOp(bop, e, Cil.zero ~loc, Cil_const.intType)), env

end

let () =
  Env.gmp_clear_ref := clear
