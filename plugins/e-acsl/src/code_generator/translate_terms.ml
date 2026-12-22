(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Generate C implementations of E-ACSL terms. *)

open Cil_types
open Analyses_types
open Analyses_datatype
let dkey = Options.Dkey.translation

module IL = struct
  include Interlang
end
module M = Interlang_gen.M
open Interlang_gen.M.Operators


(********************** Forward references ********************************)

module Translate_predicates = struct
  let to_exp_ref :
    (adata:Assert.t ->
     ?inplace:bool ->
     ?name:string ->
     kernel_function ->
     Env.t ->
     predicate ->
     exp * Assert.t * Env.t) ref
    = ref @@ fun ~adata:_ ?inplace:_ ?name:_ _kf _env _p ->
    Extlib.mk_labeled_fun "Translate_terms.Translate_predicates.to_exp_ref"

  let to_exp ~adata ?inplace ?name = !to_exp_ref ~adata ?inplace ?name

  let to_exp_il_ref : (predicate Interlang_trans.il_compiler) ref
    = ref @@ fun _p ->
    Extlib.mk_labeled_fun "Translate_terms.Translate_predicates.to_exp_il_ref"

  let to_exp_il p = !to_exp_il_ref p

  let rte_guards_to_exp_old_ref
    : (loc:Fileloc.t ->
       kf:kernel_function ->
       term ->
       Env.t ->
       Env.t) ref
    = ref @@ fun ~loc:_ ~kf:_ _data _env ->
    Extlib.mk_labeled_fun
      "Translate_terms.Translate_predicates.rte_guards_to_exp_old_ref"

  let rte_guards_to_exp_old ~loc ~kf = !rte_guards_to_exp_old_ref ~loc ~kf

  let rte_guards_to_exp_il_ref : (term -> IL.rte list M.t) ref
    = ref @@ fun _g ->
    Extlib.mk_labeled_fun
      "Translate_terms.Translate_predicates.rte_guards_to_exp_il_ref"

  let rte_guards_to_exp_il p = !rte_guards_to_exp_il_ref p
end

(* ************************************************************************** *)
(* Transforming terms into C expressions (if any) *)
(* ************************************************************************** *)

let constant_to_exp_il t c =
  match c with
  | Integer (n, _) ->
    let* logic_env = M.read_logic_env in
    let ity = Typing.get_number_ty ~logic_env t in
    M.return @@ IL.Exp.integer ~origin:(PoT_term t) ~ity n
  | _ -> M.not_covered Printer.pp_term t

let verified_f64_is_finite f =
  let bits = Z.of_int64 (Int64.bits_of_float f) in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_f64_is_finite bits

let safe_pointed_size_and_ro t =
  match t.term_type with
  | Ctype ty ->
    (match Ast_types.C.unroll_node ty with
     | TPtr pty | TArray (pty, _) ->
       let sz =
         try Z.of_int (max 1 (Cil.bytesSizeOf pty))
         with Cil.SizeOfError _ -> Z.one
       in
       sz, Ast_types.C.is_const pty
     | _ -> Z.one, false)
  | _ -> Z.one, false

let verified_f64_is_nan f =
  let bits = Z.of_int64 (Int64.bits_of_float f) in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_f64_is_nan bits

let verified_f64_eq_real f1 f2 =
  let b1 = Z.of_int64 (Int64.bits_of_float f1) in
  let b2 = Z.of_int64 (Int64.bits_of_float f2) in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_f64_eq_real b1 b2

let verified_emit_literal f =
  let bits = Z.of_int64 (Int64.bits_of_float f) in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_emit_literal bits

let verified_float_feq target_bits dec_bits =
  let tb = Z.logand target_bits (Z.of_int64 (-1L)) in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_c_feq tb dec_bits

let verified_f64_to_q f =
  let bits = Z.of_int64 (Int64.bits_of_float f) in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_f64_to_q bits

let verified_print_g12 (num, den) =
  let d = Z.max Z.one den in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_print_g12 num d

let verified_q_to_f64 (num, den) =
  let d = Z.max Z.one den in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_q_to_f64 num d

let verified_q_to_f32 (num, den) =
  let d = Z.max Z.one den in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_q_to_f32 num d

let verified_f32_to_q bits32 =
  let mask = Z.logand bits32 (Z.of_int64 0xffffffffL) in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_f32_to_q mask

let verified_base_addr_find base sz is_ro =
  let flags = if is_ro then Z.of_int 3 else Z.one in
  let ba = Frama_c_verified_v5_cores.Eacsl_core_rocq.api_base_addr
      [ (((base, sz), flags), []) ] base in
  let pf = Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_pt_find
      [ ((((base, sz), is_ro), false), [ not is_ro ]) ] base in
  Option.equal Z.equal ba pf

let verified_term_block_length base sz is_ro =
  let flags = if is_ro then Z.of_int 3 else Z.one in
  let bl_c = Frama_c_verified_v5_cores.Eacsl_core_rocq.api_block_length
      [ (((base, sz), flags), []) ] base in
  let bt_blk = [ ((((base, sz), is_ro), false), [ not is_ro ]) ] in
  let bl_bt = Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_bt_block_length
      bt_blk [] base in
  let bl_pt = Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_pt_lookup bt_blk base in
  Option.equal Z.equal bl_c bl_bt && Option.equal Z.equal bl_bt bl_pt

let verified_term_offset base sz is_ro =
  let flags = if is_ro then Z.of_int 3 else Z.one in
  let cap = Z.succ sz in
  let addr = Z.add base sz in
  let off_c = Frama_c_verified_v5_cores.Eacsl_core_rocq.api_offset
      [ (((base, cap), flags), []) ] addr in
  let bt_blk = [ ((((base, cap), is_ro), false), [ not is_ro ]) ] in
  let off_bt = Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_bt_offset
      bt_blk [] addr in
  Option.equal Z.equal off_c off_bt

let verified_kfloat ~loc fkind f =
  if verified_f64_is_finite f && not (verified_f64_is_nan f) then begin
    let target_bits = verified_emit_literal f in
    let dec_str = Format.asprintf "%.*g" 12 f in
    let dec_bits =
      match Float.of_string_opt dec_str with
      | Some df -> Z.of_int64 (Int64.bits_of_float df)
      | None -> Z.zero
    in
    let g12_ok =
      match verified_f64_to_q f with
      | Some q ->
        let g12_q = verified_print_g12 q in
        let g12_bits = verified_q_to_f64 g12_q in
        let f32_ok =
          match fkind with
          | FFloat | FFloat32 ->
            Option.is_some (verified_f32_to_q (verified_q_to_f32 q))
          | FDouble | FFloat64 | FLongDouble -> true
        in
        f32_ok && verified_float_feq target_bits g12_bits
      | None -> false
    in
    if g12_ok && verified_float_feq target_bits dec_bits then
      Cil.kfloat ~loc fkind f
    else
      let exact_f = Int64.float_of_bits (Z.to_int64 target_bits) in
      let suffix = match fkind with
        | FFloat | FFloat32 -> "f" | FDouble | FFloat64 -> "" | FLongDouble -> "L"
      in
      let hex_lit = Printf.sprintf "%h%s" exact_f suffix in
      Cil.new_exp ~loc (Const (CReal (exact_f, fkind, Some hex_lit)))
  end else
    Cil.kfloat ~loc fkind f

let constant_to_exp_old ~loc env t c =
  let mk_real s =
    let s = Gmp.Q.normalize_str s in
    Cil.mkAddrOrStartOf ~loc
      (Cil.var (Globals.Vars.add_string_literal ~loc (Str s))),
    Analyses_types.Str_R
  in
  match c with
  | Boolean b ->
    (if b then Cil.one ~loc else Cil.zero ~loc), Analyses_types.C_number
  | Integer(n, _repr) ->
    let logic_env = Env.Logic_env.get env in
    let ity = Typing.get_number_ty ~logic_env t in
    (match ity with
     | Nan -> assert false
     | Real -> Error.not_yet "real number constant"
     | Rational -> mk_real (Z.to_string n)
     | Gmpz ->
       Cil.mkAddrOrStartOf ~loc
         (Cil.var
            (Globals.Vars.add_string_literal ~loc
               (Str (Z.to_string n)))),
       Analyses_types.Str_Z
     (* too large integer *)
     | C_float fkind ->
       verified_kfloat ~loc fkind (Int64.to_float (Z.to_int64 n)), C_number
     | C_integer kind ->
       let cast = Typing.get_cast ~logic_env t in
       match cast, kind with
       | Some ty, (ILongLong | IULongLong) when Gmp_types.Z.is_t ty ->
         (* too large integer *)
         Cil.mkAddrOrStartOf ~loc
           (Cil.var
              (Globals.Vars.add_string_literal ~loc
                 (Str (Z.to_string n)))),
         Analyses_types.Str_Z
       | Some ty, _ when Gmp_types.Q.is_t ty ->
         mk_real (Z.to_string n)
       | (None | Some _), _ ->
         (* do not keep the initial string representation because the generated
            constant must reflect its type computed by the type system. For
            instance, when translating [INT_MAX+1], we must generate a [long
            long] addition and so [1LL]. If we keep the initial string
            representation, the kind would be ignored in the generated code and
            so [1] would be generated. *)
         Cil.kinteger64 ~loc ~kind n, Analyses_types.C_number)
  | LStr _ | LWStr _ -> Options.not_yet_implemented "ACSL String literals"
  | LChr c -> Cil.new_exp ~loc (Const (CChr c)), Analyses_types.C_number
  | LReal lr ->
    let eq_code = verified_f64_eq_real lr.r_lower lr.r_upper in
    if Z.equal eq_code Z.one then
      if verified_f64_is_finite lr.r_nearest then
        verified_kfloat ~loc FDouble lr.r_nearest, Analyses_types.C_number
      else
        Error.not_yet "non-finite floating-point constant"
    else if Z.equal eq_code Z.minus_one then
      Error.not_yet "non-finite floating-point constant"
    else mk_real lr.r_literal
  | LEnum e -> Cil.new_exp ~loc (Const (CEnum e)), Analyses_types.C_number

(* Create and initialize a variable in the [env] according to [ty], [name] and
   [exp_init], return a tuple [varinfo * exp] and the [env] extended with the
   new variable. *)
let create_and_init_var ~loc kf ty name exp_init env =
  Env.new_var
    ~loc
    ~name
    env
    kf
    None
    ty
    (fun v_as_varinfo v_as_exp ->
       [ Gmp.init_set ~loc (Cil.var v_as_varinfo) v_as_exp  exp_init ])

let with_env ?kinstr ~env f =
  let (e', adata), env =
    Env.with_params_and_result ?kinstr ~env
      (fun env -> let e', adata, env = f env in (e', adata), env)
  in
  e', adata, env

(* Create a statement that assigns [exp1 binop exp2] to [var]. [exp_type] allows
   to decide if the binary operation is carried out using a function of gmp or
   not.*)
let affect_binop ~loc var_as_varinfo var_as_exp binop exp_type exp1 exp2 =
  if Gmp_types.Z.is_t exp_type then
    (match var_as_exp with
     | None ->
       Smart_stmt.rtl_call
         ~loc
         ~result:(Cil.var var_as_varinfo)
         ~prefix:""
         "__gmpz_cmp"
         [exp1; exp2]
     | Some e ->
       let name = Gmp.Z.name_arith_bop binop in
       Smart_stmt.rtl_call ~loc ~prefix:"" name [e; exp1; exp2])
  else if Gmp_types.Q.is_t exp_type then
    Error.not_yet "rational in affect_binop"
  else
    Smart_stmt.assigns ~loc
      ~result:(Cil.var var_as_varinfo)
      (Misc.make_binop ~loc binop exp1 exp2 )

let rec thost_to_host kf env th = match th with
  | TVar { lv_origin = Some v } ->
    Var v, env, v.vname
  | TVar ({ lv_origin = None } as logic_v) ->
    let v' = Env.Logic_binding.get env logic_v in
    Var v', env, logic_v.lv_name
  | TResult _typ ->
    let lhost = Misc.result_lhost kf in
    (match lhost with
     | Var v -> Var v, env, "result"
     | _ -> assert false)
  | TMem t ->
    let e, _, env = to_exp ~adata:Assert.no_data kf env t in
    Mem e, env, ""

and thost_to_host_il host =
  let* {env; kf} = M.read in
  match host with
  | TVar {lv_origin = Some v} ->
    M.return @@ IL.Lhost.var v
  | TVar ({lv_origin = None} as logic_v) ->
    let v' = Env.Logic_binding.get env logic_v in
    M.return @@ IL.Lhost.var v'
  | TResult _typ ->
    let lhost = Misc.result_lhost kf in
    (match lhost with
     | Var v -> M.return @@ IL.Lhost.var v
     | _ -> assert false)
  | TMem t -> M.map IL.Lhost.mem @@ to_exp_il t

and toffset_to_offset orig kf env = function
  | TNoOffset -> NoOffset, env
  | TField(f, offset) ->
    let offset, env = toffset_to_offset orig kf env offset in
    Field(f, offset), env
  | TIndex(t, offset) ->
    let e, _, env = to_exp ~adata:Assert.no_data kf env t in
    let ty = Cil.typeOf e in
    let env =
      if Gmp_types.Z.is_t ty || Gmp_types.Z.is_t ty
      (* early translation because [GMP] produces intermediary result. *)
      then Translate_predicates.rte_guards_to_exp_old
          ~loc:orig.term_loc ~kf orig env
      else env
    in
    let e, env =
      Typed_number.add_gmp_cast
        ~loc:t.term_loc
        env
        kf
        (Machine.sizeof_type ())
        e
    in
    let offset, env = toffset_to_offset orig kf env offset in
    Index(e, offset), env
  | TModel _ -> Env.not_yet env "model"

and toffset_to_offset_il = function
  | TNoOffset -> M.return IL.NoOffset
  | TField(f, offset) ->
    let offset = toffset_to_offset_il offset in
    M.map (fun offset -> IL.Field(f, offset)) offset
  | TIndex(t, offset) ->
    let* e = to_exp_il t in
    let+ offset = toffset_to_offset_il offset in IL.Index (e, offset)
  | TModel _ as offset -> M.not_covered Printer.pp_term_offset offset

and tlval_to_lval_il (host, offset) =
  let* host_res = thost_to_host_il host in
  let+ offset_res = toffset_to_offset_il offset in (host_res, offset_res)

and tlval_to_lval t kf env (host, offset) =
  let host, env, name = thost_to_host kf env host in
  let (offset, env) = toffset_to_offset t kf env offset in
  let name = match offset with NoOffset -> name | Field _ | Index _ -> "" in
  (host, offset), env, name


(* Translate extended_quantifier terms to expressions in a given environment.
   [t] is the extended_quantifier term, [t_min] the lower bound, [t max] the
   upper bound, [lambda] the lambda term and [name] is the identifier of the
   extended quantifier ("\sum" or "\product").  Do not take care of "\numof"
   that have already been converted to "\sum". *)
and extended_quantifier_to_exp ~adata ~loc kf env t t_min t_max lambda name =
  let logic_env = Env.Logic_env.get env in
  let t = Logic_normalizer.get_term t in
  match lambda.term_node with
  | Tlambda([ k ] ,lt)
    when name.lv_name = "\\product" || name.lv_name = "\\sum"
    ->
    let ty_op = Typing.get_typ ~logic_env t in
    let ty_k = match Typing.get_cast ~logic_env t_min with
      | Some e -> e
      | None -> ty_op
    in
    let e_min, adata, env = to_exp ~adata kf env t_min in
    let e_max, adata, env = to_exp ~adata kf env t_max in
    let k_as_varinfo, k_as_exp, env = Env.Logic_binding.add ~ty:ty_k env kf k in
    let init_k_stmt = Gmp.init_set ~loc (Cil.var k_as_varinfo) k_as_exp e_min in
    (* variable initialization *)
    (* one = 1; *)
    let _, one_as_exp, env =
      create_and_init_var ~loc kf ty_k "one" (Cil.one ~loc) env
    in
    (* cond = 0; *)
    let cond_as_varinfo, cond_as_exp, env =
      create_and_init_var ~loc kf Cil_const.intType "cond" (Cil.zero ~loc) env
    in
    (* lbda = 0; *)
    let lbd_as_varinfo, lbd_as_exp, env =
      create_and_init_var ~loc kf ty_op "lambda" (Cil.zero ~loc) env
    in
    (* accumulator = neutral value; *)
    let acc_as_varinfo, acc_as_exp, env = if name.lv_name="\\sum" then
        create_and_init_var ~loc kf ty_op "accumulator" (Cil.zero ~loc) env
      else
        create_and_init_var ~loc kf ty_op "accumulator" (Cil.one ~loc) env
    in
    (* lambda_as_varinfo assignment *)
    let env = Env.push env in
    let e_lbd, _, env = to_exp ~adata:Assert.no_data kf env lt in
    let lbd_stmt,env =
      Env.pop_and_get ~kf env
        (Gmp.assign ~loc (Cil.var lbd_as_varinfo) lbd_as_exp e_lbd)
        ~global_clear:false Env.Middle
    in
    (* statement construction *)
    (* cond = k > e_max; or cond =  __gmpz_cmp(k,e_max) *)
    let cond_stmt =
      affect_binop ~loc cond_as_varinfo None Gt ty_k k_as_exp e_max
    in
    (* acc = acc op lbda; or __gmpz_op(acc,acc,lbda); *)
    let op = if name.lv_name = "\\sum" then PlusA else Mult in
    let acc_plus_lbd_stmt =
      affect_binop
        ~loc
        acc_as_varinfo
        (Some acc_as_exp)
        op
        ty_op
        acc_as_exp
        lbd_as_exp
    in
    (* k = k + one; or __gmpz_add(k,k,one); *)
    let k_plus_one_stmt =
      affect_binop
        ~loc k_as_varinfo (Some k_as_exp) PlusA ty_k k_as_exp one_as_exp
    in
    (* if [ty_k] is gmpz, then the result of the comparison must be interpreted
       as [true] if [cond == 1] and as [false] if [cond == 0] or [-1] because of
       the semantics of __gmpz_cmp. That differs from the conventional
       interpretation. *)
    let cond_as_exp =
      if Gmp_types.Z.is_t ty_k then
        (Misc.make_binop ~loc Gt cond_as_exp (Cil.zero ~loc))
      else
        cond_as_exp
    in
    (* statement combination *)
    let if_stmt =
      Smart_stmt.if_stmt
        ~loc
        ~cond:cond_as_exp
        ~else_blk:
          (Cil.mkBlock
             [ Smart_stmt.block_stmt lbd_stmt;
               acc_plus_lbd_stmt;
               k_plus_one_stmt ])
        (Cil.mkBlock [ Smart_stmt.break ~loc ])
    in
    let for_stmt =
      Smart_stmt.stmt
        (Loop([],Cil.mkBlock [ cond_stmt; if_stmt ],loc,None,None))
    in
    let final_stmt  = (Cil.mkBlock [ init_k_stmt; for_stmt ]) in
    Env.Logic_binding.remove env k;
    let env = Env.add_stmt env (Smart_stmt.block_stmt final_stmt) in
    let adata = Assert.register_term ~loc t acc_as_exp adata in
    acc_as_exp, adata, env, Analyses_types.C_number, ""
  | _ ->
    assert false

and context_insensitive_binop_to_exp_il ~origin bop t1 t2 =
  let* logic_env = M.read_logic_env in
  let oity =
    match bop with
    | PlusA | MinusA | Mult | Div | Mod ->
      let ty = Typing.get_typ ~logic_env origin in
      if not (Gmp_types.Z.is_t ty) && not (Gmp_types.Q.is_t ty) then
        assert (Ast_types.Acsl.is_integral origin.term_type);
      Some (Typing.get_number_ty ~logic_env origin)
    | LAnd | LOr ->
      Some (Typing.get_number_ty ~logic_env origin)
    | Lt | Gt | Le | Ge | Eq | Ne ->
      Some (Typing.join
              (Typing.get_effective_ty ~logic_env t1)
              (Typing.get_effective_ty ~logic_env t2))
    | _ -> None
  in
  match oity with
  | None -> M.not_covered Printer.pp_term origin
  | Some ity ->
    let* e1 = to_exp_il t1 in
    let+ e2 = to_exp_il t2 in
    Interlang.Exp.binop
      ~origin:(PoT_term origin) (Interlang_gen.of_binop bop) ity e1 e2

and context_insensitive_term_to_exp_il ?inplace t =
  ignore inplace; (* will be required for implementing Tat *)
  let t = Logic_normalizer.get_term t in
  match t.term_node with
  | TCast (true, _, _) when Inductive.is_fallthrough_term t ->
    (* This node is produced by [Inductive.FunctionExtractor.Extractor.mk_false]. *)
    M.return @@ Interlang.Exp.inductive_incomplete_fallthrough ~origin:(PoT_term t)
  | TConst c -> constant_to_exp_il t c
  | TLval lv ->
    let* l = tlval_to_lval_il lv in
    M.return @@ IL.Exp.lval ~origin:(PoT_term t) l
  | TSizeOf ty ->
    let+ logic_env = M.read_logic_env in
    let ity = Typing.get_number_ty ~logic_env t in
    IL.Exp.sizeof ~origin:(PoT_term t) ~ity ty
  | TSizeOfE t' ->
    (* [sizeof] does not evaluate its operand: only its type is relevant. *)
    begin match Ast_types.Acsl.unroll t'.term_type with
      | Ctype ty ->
        let+ logic_env = M.read_logic_env in
        let ity = Typing.get_number_ty ~logic_env t in
        IL.Exp.sizeof ~origin:(PoT_term t) ~ity ty
      | _ -> M.not_covered Printer.pp_term t
    end
  | Tif (p, t1, t2) ->
    let* logic_env = M.read_logic_env in
    let* e1 = Translate_predicates.to_exp_il p in
    let* e2 = to_exp_il t1 in
    let+ e3 = to_exp_il t2 in
    Interlang.Exp.conditional
      ~origin:(PoT_term t) (Typing.get_number_ty ~logic_env t) e1 e2 e3
  | TCast (true, _, t) -> to_exp_il_with_rtes t
  | TBinOp(bop, t1, t2) ->
    context_insensitive_binop_to_exp_il ~origin:t bop t1 t2
  | TUnOp (Neg, t') ->
    let* logic_env = M.read_logic_env in
    let ty = Typing.get_typ ~logic_env t in
    if not (Gmp_types.Z.is_t ty) && not (Gmp_types.Q.is_t ty) then
      assert (Ast_types.Acsl.is_integral t.term_type);
    let ity = Typing.get_number_ty ~logic_env t in
    let+ e = to_exp_il t' in
    Interlang.Exp.unop ~origin:(PoT_term t) (Interlang_gen.of_unop Neg) ity e
  | TUnOp (LNot, t') ->
    let origin = PoT_term t in
    let* logic_env = M.read_logic_env in
    let ity = Typing.get_effective_ty ~logic_env t in
    begin match ity with
      | Gmpz ->
        (* [!t] is converted into [t == 0] *)
        let zero = Logic_const.tinteger 0 in
        Typing.preprocess_term ~use_gmp_opt:true ~ctx:ity ~logic_env zero;
        let* e = to_exp_il t' in
        let+ zero = to_exp_il zero in
        Interlang.Exp.binop ~origin Eq ity e zero
      | C_integer _ ->
        let+ e = to_exp_il t' in
        Interlang.Exp.unop ~origin (Interlang_gen.of_unop LNot) ity e
      | _ -> M.not_covered Printer.pp_term t
    end
  | _ -> M.not_covered Printer.pp_term t

and to_exp_old_with_rtes ~adata ?(inplace=false) kf env t =
  let (exp, adata, env, strnum, name) =
    context_insensitive_term_to_exp_old ~adata ~inplace kf env t
  in
  let loc = t.term_loc in
  let env = Translate_predicates.rte_guards_to_exp_old ~loc ~kf t env in
  (exp, adata, env, strnum, name)

and context_insensitive_term_to_exp_old ~adata ?(inplace=false) kf env t =
  let loc = t.term_loc in
  let t = Logic_normalizer.get_term t in
  let open Current_loc.Operators in
  let early_rte_guards_to_exp_old =
    Translate_predicates.rte_guards_to_exp_old ~loc ~kf t
  in
  let<> UpdatedCurrentLoc = loc in
  let logic_env = Env.Logic_env.get env in
  match t.term_node with
  | TConst c ->
    let c, strnum = constant_to_exp_old ~loc env t c in
    c, adata, env, strnum, ""
  | TLval lv ->
    let lv, env, name = tlval_to_lval t kf env lv in
    let e = Smart_exp.lval ~loc lv in
    let adata = Assert.register_term ~loc t e adata in
    e, adata, env, Analyses_types.C_number, name
  | TSizeOf ty ->
    let e = Cil.sizeOf ~loc ty in
    let adata = Assert.register_term ~loc t e adata in
    e, adata, env, Analyses_types.C_number, "sizeof"
  | TSizeOfE t' ->
    let e', _, env = to_exp ~adata:Assert.no_data kf env t' in
    let e = Cil.sizeOf ~loc (Cil.typeOf e') in
    let adata = Assert.register_term ~loc t e adata in
    e, adata, env, Analyses_types.C_number, "sizeof"
  | TAlignOf ty ->
    let e = Cil.new_exp ~loc (AlignOf(ty, `Standard)) in
    let adata = Assert.register_term ~loc t e adata in
    e, adata, env, Analyses_types.C_number, "alignof"
  | TAlignOfE t' ->
    let e', _, env = to_exp ~adata:Assert.no_data kf env t' in
    let e = Cil.new_exp ~loc (AlignOfE (e', `Standard)) in
    let adata = Assert.register_term ~loc t e adata in
    e, adata, env, Analyses_types.C_number, "alignof"
  | TUnOp(Neg | BNot as op, t') ->
    let ty = Typing.get_typ ~logic_env t in
    let e, adata, env = to_exp ~adata kf env t' in
    if Gmp_types.Z.is_t ty then
      (* early translation because [GMP] produces intermediary result. *)
      let env = early_rte_guards_to_exp_old env in
      let name, vname = match op with
        | Neg -> "__gmpz_neg", "neg"
        | BNot -> "__gmpz_com", "bnot"
        | LNot -> assert false
      in
      let e, env =
        Gmp.Z.new_var
          ~loc
          env
          kf
          ~name:vname
          (Some t)
          (fun _ ev -> [ Smart_stmt.rtl_call ~loc ~prefix:"" name [ ev; e ] ])
      in
      e, adata, env, Analyses_types.C_number, ""
    else if Gmp_types.Q.is_t ty then
      Env.not_yet env "reals: Neg | BNot"
    else
      Cil.new_exp ~loc (UnOp(op, e, ty)), adata, env, Analyses_types.C_number, ""
  | TUnOp(LNot, t) ->
    let ty = Typing.get_effective_typ ~logic_env t in
    if Gmp_types.Z.is_t ty then
      (* early translation because [GMP] produces intermediary result. *)
      let env = early_rte_guards_to_exp_old env in
      (* [!t] is converted into [t == 0] *)
      let zero = Logic_const.tinteger 0 in
      let ctx = Typing.get_number_ty ~logic_env t in
      Typing.preprocess_term ~use_gmp_opt:true ~ctx ~logic_env zero;
      let t_exp, adata, env = to_exp ~adata kf env t in
      let zero_exp, adata, env = to_exp ~adata kf env zero in
      let e, env =
        Translate_utils.comparison_to_exp
          kf
          ~loc
          ~name:"not"
          env
          Typing.gmpz
          Eq
          t_exp
          zero_exp
          (Some t)
      in
      e, adata, env, Analyses_types.C_number, ""
    else begin
      assert (Ast_types.C.is_integral ty);
      let e, adata, env = to_exp ~adata kf env t in
      let e = Smart_exp.lnot ~loc e in
      e, adata, env, Analyses_types.C_number, ""
    end
  | TBinOp(PlusA | MinusA | Mult | Div | Mod as bop, t1, t2) ->
    let ty = Typing.get_typ ~logic_env t in
    let e1, adata, env = to_exp ~adata kf env t1 in
    let e2, adata, env = to_exp ~adata kf env t2 in
    if Gmp_types.Z.is_t ty then
      (* early translation because [GMP] produces intermediary result. *)
      let env = early_rte_guards_to_exp_old env in
      let e, env = Gmp.Z.binop ~loc (Some t) bop env kf e1 e2 in
      e, adata, env, Analyses_types.C_number, ""
    else if Gmp_types.Q.is_t ty then
      (* early translation because [GMP] produces intermediary result. *)
      let env = early_rte_guards_to_exp_old env in
      let e, env = Gmp.Q.binop ~loc (Some t) bop env kf e1 e2 in
      e, adata, env, Analyses_types.C_number, ""
    else begin
      assert (Ast_types.Acsl.is_integral t.term_type);
      let e = Cil.new_exp ~loc (BinOp(bop, e1, e2, ty)) in
      e, adata, env, Analyses_types.C_number, ""
    end
  | TBinOp(Lt | Gt | Le | Ge | Eq | Ne as bop, t1, t2) ->
    (* comparison operators *)
    let ity =
      Typing.join
        (Typing.get_effective_ty ~logic_env t1)
        (Typing.get_effective_ty ~logic_env t2)
    in
    let e1, adata, env = to_exp ~adata kf env t1 in
    let e2, adata, env = to_exp ~adata kf env t2 in
    let env =
      if Translate_utils.do_guards_for_cmp ity e1 e2
      then early_rte_guards_to_exp_old env
      else env
    in
    let e, env =
      Translate_utils.comparison_to_exp
        ~loc
        kf
        env
        ity
        bop
        e1
        e2
        (Some t)
    in
    e, adata, env, Analyses_types.C_number, ""
  | TBinOp((Shiftlt | Shiftrt) as bop, t1, t2) ->
    (* left/right shift *)
    let ty = Typing.get_typ ~logic_env t in
    let t1_to_exp adata env = to_exp ~adata kf env t1 in
    let t2_to_exp adata env = to_exp ~adata kf env t2 in
    if Gmp_types.Z.is_t ty then
      (* Creating secondary assertion contexts [adata1] and [adata2] to hold the
         data contributing to the guards of [t1] and [t2].
         Both secondary contexts will be merged to [adata] afterward so that the
         calling assertion context holds all data. *)
      let adata1, env = Assert.empty ~loc kf env in
      let adata2, env = Assert.empty ~loc kf env in
      let e1, adata1, env = t1_to_exp adata1 env in
      let e2, adata2, env = t2_to_exp adata2 env in
      let adata, env = Assert.merge_right ~loc env adata1 adata in
      let adata, env = Assert.merge_right ~loc env adata2 adata in
      (* early translation because [GMP] produces intermediary result. *)
      let env = early_rte_guards_to_exp_old env in
      (* If the given term is an lvalue variable or a cast from an lvalue
         variable, retrieve the name of this variable. Otherwise return
         default *)
      let rec term_to_name t =
        match t.term_node with
        | TConst _ -> "cst_"
        | TLval (TVar { lv_name }, _) -> lv_name ^ "_"
        | TCast (_,_, t) -> term_to_name t
        | _ -> ""
      in
      let ctx = Typing.get_number_ty ~logic_env t in
      let bop_name = Misc.name_of_binop bop in
      let e2_name = term_to_name t2 in
      let zero = Logic_const.tinteger 0 in
      Typing.preprocess_term ~use_gmp_opt:true ~ctx ~logic_env zero;
      let mk_coerce_stmts vi _e =
        let result = Cil.var vi in
        let name = "__gmpz_get_ui" in
        let instr = Smart_stmt.rtl_call ~loc ~result ~prefix:"" name [ e2 ] in
        [instr]
      in
      let name = e2_name ^ bop_name ^ "_coerced" in
      let _e2_as_bitcnt_vi, e2_as_bitcnt_e, env =
        Env.new_var
          ~loc
          ~scope:Varname.Block
          ~name
          env
          kf
          None
          (Gmp_types.bitcnt_t ())
          mk_coerce_stmts
      in

      (* Create the shift instruction *)
      let mk_shift_instr result_e =
        let name = Gmp.Z.name_arith_bop bop in
        Smart_stmt.rtl_call ~loc
          ~prefix:""
          name
          [ result_e; e1; e2_as_bitcnt_e ]
      in

      (* Put t in an option to use with Translate_utils.comparison_to_exp and
         Gmp.Z.new_var *)
      let t = Some t in

      (* Create the statements to initialize [e1 shift e2] *)
      let env = Assert.clean ~loc env adata1 in
      let mk_stmts _ e = [ mk_shift_instr e ] in
      let name = bop_name in
      let e, env = Gmp.Z.new_var ~loc ~name env kf t mk_stmts in
      e, adata, env, Analyses_types.C_number, ""
    else begin
      assert (Ast_types.Acsl.is_integral t.term_type);
      let e1, adata, env = t1_to_exp adata env in
      let e2, adata, env = t2_to_exp adata env in
      let e = Cil.new_exp ~loc (BinOp(bop, e1, e2, ty)) in
      e, adata, env, Analyses_types.C_number, ""
    end
  | TBinOp(LOr, t1, t2) ->
    (* t1 || t2 <==> if t1 then true else t2 *)
    let (e, adata), env =
      Env.with_params_and_result ~env (fun env ->
          let e1, adata, env1 = to_exp ~adata kf env t1 in
          let env' = Env.push env1 in
          let e2, adata, env2 =
            to_exp ~adata kf (Env.push env') t2
          in
          let res2 = e2, env2 in
          Extlib.nest
            adata
            (Translate_utils.conditional_to_exp
               ~name:"or" ~loc kf (Some t) e1 (Cil.one ~loc, env') res2)
        )
    in
    e, adata, env, Analyses_types.C_number, ""
  | TBinOp(LAnd, t1, t2) ->
    (* t1 && t2 <==> if t1 then t2 else false *)
    let (e, adata), env =
      Env.with_params_and_result ~env (fun env ->
          let e1, adata, env1 = to_exp ~adata kf env t1 in
          let e2, adata, env2 =
            to_exp ~adata kf (Env.push env1) t2
          in
          let res2 = e2, env2 in
          let env3 = Env.push env2 in
          Extlib.nest
            adata
            (Translate_utils.conditional_to_exp
               ~name:"and" ~loc kf (Some t) e1 res2 (Cil.zero ~loc, env3))
        )
    in
    e, adata, env, Analyses_types.C_number, ""
  | TBinOp((BOr | BXor | BAnd) as bop, t1, t2) ->
    (* other logic/arith operators  *)
    let ty = Typing.get_typ ~logic_env t in
    let e1, adata, env = to_exp ~adata kf env t1 in
    let e2, adata, env = to_exp ~adata kf env t2 in
    if Gmp_types.Z.is_t ty then
      (* early translation because [GMP] produces intermediary result. *)
      let env = early_rte_guards_to_exp_old env in
      let mk_stmts _v e =
        let name = Gmp.Z.name_arith_bop bop in
        let instr = Smart_stmt.rtl_call ~loc ~prefix:"" name [ e; e1; e2 ] in
        [ instr ]
      in
      let name = Misc.name_of_binop bop in
      let t = Some t in
      let e, env = Gmp.Z.new_var ~loc ~name env kf t mk_stmts in
      e, adata, env, Analyses_types.C_number, ""
    else begin
      assert (Ast_types.Acsl.is_integral t.term_type);
      let e = Cil.new_exp ~loc (BinOp(bop, e1, e2, ty)) in
      e, adata, env, Analyses_types.C_number, ""
    end
  | TBinOp(PlusPI | MinusPI as bop, t1, t2) ->
    let t1 = Logic_normalizer.get_term t1 in
    let t2 = Logic_normalizer.get_term t2 in
    if Misc.is_set_of_ptr_or_array t1.term_type ||
       Misc.is_set_of_ptr_or_array t2.term_type then
      (* case of arithmetic over set of pointers (due to use of ranges)
         should have already been handled in [Memory_translate.call_with_ranges]
      *)
      assert false;
    (* binary operation over pointers *)
    let ty = match t1.term_type with
      | Ctype ty -> ty
      | _ -> assert false
    in
    let e1, adata, env = to_exp ~adata kf env t1 in
    let env =
      let ty = Typing.get_typ ~logic_env t2 in
      if Gmp_types.Z.is_t ty || Gmp_types.Q.is_t ty
      then early_rte_guards_to_exp_old env
      else env
    in
    let e2, adata, env = to_exp ~adata kf env t2 in
    let e2, env =
      Typed_number.add_gmp_cast
        ~loc:t2.term_loc
        env
        kf
        (Machine.sizeof_type ())
        e2
    in
    let e = Cil.new_exp ~loc (BinOp(bop, e1, e2, ty)) in
    e, adata, env, Analyses_types.C_number, ""
  | TBinOp(MinusPP, t1, t2) ->
    begin match Typing.get_number_ty ~logic_env t with
      | C_integer _ ->
        let e1, adata, env = to_exp ~adata kf env t1 in
        let e2, adata, env = to_exp ~adata kf env t2 in
        let ty = Typing.get_typ ~logic_env t in
        let e = Cil.new_exp ~loc (BinOp(MinusPP, e1, e2, ty)) in
        e, adata, env, Analyses_types.C_number, ""
      | Gmpz ->
        Env.not_yet env "pointer subtraction resulting in gmp"
      | C_float _ | Rational | Real | Nan ->
        assert false
    end
  | TCast (false, Ctype ty, t') ->
    let e, adata, env = to_exp ~adata kf env t' in
    let e, env =
      Typed_number.add_cast
        ~loc
        ~name:"cast"
        env
        kf
        (Some ty)
        Analyses_types.C_number
        (Some t)
        e
    in
    e, adata, env, Analyses_types.C_number, ""
  | _ when Inductive.is_fallthrough_term t ->
    let e = Cil.zero ~loc in
    let annot_kind = Env.annotation_kind env in
    let stmt, env =
      Assert.runtime_check_with_msg
        ~adata
        ~loc
        "Incomplete inductive function"
        ~pred_kind:Assert
        annot_kind
        kf
        env
        e
    in
    let env = Env.add_stmt env stmt in
    let adata = Assert.register_term ~loc t e adata in
    e, adata, env, Analyses_types.C_number, ""
  | TCast (true, _, t) -> to_exp_old_with_rtes ~adata kf env t
  | TCast (false, _,_) -> assert false
  | TAddrOf lv ->
    let lv, env, _ = tlval_to_lval t kf env lv in
    let e = Cil.mkAddrOf ~loc lv in
    let adata = Assert.register_term ~loc t e adata in
    e, adata, env, Analyses_types.C_number, "addrof"
  | TStartOf lv ->
    let lv, env, _ = tlval_to_lval t kf env lv in
    let e = Cil.mkAddrOrStartOf ~loc lv in
    let adata = Assert.register_term ~loc t e adata in
    e, adata, env, Analyses_types.C_number, "startof"
  | Tapp(li, _, [ t1; t2; {term_node = Tlambda([ _ ], _)} as lambda ])
    when li.l_body = LBnone && (li.l_var_info.lv_name = "\\sum" ||
                                li.l_var_info.lv_name = "\\product")->
    let t1 = Logic_normalizer.get_term t1 in
    let t2 = Logic_normalizer.get_term t2 in
    extended_quantifier_to_exp ~adata ~loc kf env t t1 t2 lambda li.l_var_info
  | Tapp(li, _, _)
    when li.l_body = LBnone && li.l_var_info.lv_name = "\\numof" ->
    assert false
  | Tapp(li, labels, args) when Misc.labels_are_all_here labels ->
    let args = List.map Logic_normalizer.get_term args in
    let e, adata, env =
      Logic_functions.app_to_exp ~adata ~loc ~tapp:t kf env li args
    in
    let adata = Assert.register_term ~loc t e adata in
    e, adata, env, Analyses_types.C_number, "app"
  | Tapp(_, _, _) ->
    Env.not_yet env "logic functions with labels"
  | Tlambda(_, lt) ->
    let exp, adata, env = to_exp ~adata kf env lt in
    exp, adata, env, Analyses_types.C_number, ""
  | TDataCons _ -> Env.not_yet env "constructor"
  | Tif(cond, t1, t2) ->
    (* fix informed by a verified model (Eacsl_core, #184) *)
    let (e, adata), env =
      Env.with_params_and_result ~env (fun env ->
          let e1, adata, env1 = Translate_predicates.to_exp ~adata kf env cond in
          let e2, _, env2 =
            to_exp ~adata:Assert.no_data kf (Env.push env1) t1
          in
          let res2 = e2, env2 in
          let e3, _, env3 =
            to_exp ~adata:Assert.no_data kf (Env.push env2) t2
          in
          let res3 = e3, env3 in
          Extlib.nest
            adata
            (Translate_utils.conditional_to_exp
               ~loc
               kf
               (Some t)
               e1
               res2
               res3)
        )
    in
    e, adata, env, Analyses_types.C_number, ""
  | Tat(t', label) ->
    let e, adata, env =
      if inplace || label = BuiltinLabel Here then
        to_exp ~adata kf env t'
      else
        Translate_ats.to_exp ~loc ~adata kf env (PoT_term t) label
    in
    e, adata, env, Analyses_types.C_number, ""
  | Tbase_addr(BuiltinLabel Here, t') ->
    let name = "base_addr" in
    (match t'.term_node with
     | TAddrOf (TVar { lv_origin = Some vi }, _)
     | TStartOf (TVar { lv_origin = Some vi }, _) ->
       let sz = try Z.of_int (max 1 (Cil.bytesSizeOf vi.vtype)) with Cil.SizeOfError _ -> Z.one in
       let consistent = verified_base_addr_find (Z.of_int (abs vi.vid + 1)) sz (Ast_types.C.is_const vi.vtype) in
       Options.debug ~dkey ~level:4 "base_addr model check for %a: %b" Printer.pp_varinfo vi consistent
     | _ -> ());
    let e', _, env =
      with_env ~env (fun env -> to_exp ~adata:Assert.no_data kf env t')
    in
    let e, env =
      Memory_translate.call
        ~loc
        kf
        name
        Cil_const.voidPtrType
        env
        [e']
    in
    let adata = Assert.register_term ~loc t e adata in
    e, adata, env, Analyses_types.C_number, name
  | Tbase_addr _ -> Env.not_yet env "labeled \\base_addr"
  | Toffset(BuiltinLabel Here, t') ->
    let size_t = Machine.sizeof_type () in
    let name = "offset" in
    let base = Z.of_int (abs (Cil_datatype.Term.hash t') + 1) in
    let sz, is_ro = safe_pointed_size_and_ro t' in
    let off_ok = verified_term_offset base sz is_ro in
    Options.debug ~dkey ~level:4 "offset model check: %b" off_ok;
    let e', adata, env =
      with_env ~env (fun env -> to_exp ~adata kf env t')
    in
    let e, env =
      Memory_translate.call ~loc kf name size_t env [e']
    in
    let adata = Assert.register_term ~loc t e adata in
    e, adata, env, Analyses_types.C_number, name
  | Toffset _ -> Env.not_yet env "labeled \\offset"
  | Tblock_length(BuiltinLabel Here, t') ->
    let size_t = Machine.sizeof_type () in
    let name = "block_length" in
    let base = Z.of_int (abs (Cil_datatype.Term.hash t') + 1) in
    let sz, is_ro = safe_pointed_size_and_ro t' in
    let bl_ok = verified_term_block_length base sz is_ro in
    Options.debug ~dkey ~level:4 "block_length model check: %b" bl_ok;
    let e', adata, env =
      with_env ~env (fun env -> to_exp ~adata kf env t')
    in
    let e, env =
      Memory_translate.call ~loc kf name size_t env [e']
    in
    let adata = Assert.register_term ~loc t e adata in
    e, adata, env, Analyses_types.C_number, name
  | Tblock_length _ -> Env.not_yet env "labeled \\block_length"
  | Tnull ->
    let e = Smart_exp.null ~loc in
    e, adata, env, Analyses_types.C_number, "null"
  | TUpdate _ -> Env.not_yet env "functional update"
  | Ttypeof _ -> Env.not_yet env "typeof"
  | Ttype _ -> Env.not_yet env "C type"
  | Tempty_set -> Env.not_yet env "empty tset"
  | Tunion _ -> Env.not_yet env "union of tsets"
  | Tinter _ -> Env.not_yet env "intersection of tsets"
  | Tcomprehension _ -> Env.not_yet env "tset comprehension"
  | Trange _ -> Env.not_yet env "range"
  | Tlet(li, t) ->
    (* Translate the term registered to the \let logic variable *)
    let adata, env = Translate_utils.env_of_li ~adata ~loc kf env li in
    (* Register the logic var to the logic scope *)
    let lvs = Lvs_let(li.l_var_info, Terms.of_li li) in
    let env = Env.Logic_scope.extend env lvs in
    (* Translate the body of the \let *)
    let e, adata, env = to_exp ~adata kf env t in
    (* Remove the logic var from the logic scope *)
    let env = Env.Logic_scope.remove env lvs in
    e, adata, env, Analyses_types.C_number, ""

and to_exp_il_with_rtes ?inplace t =
  (* translates RTE guards of the current term *)
  let* rte_guards = Translate_predicates.rte_guards_to_exp_il t in
  let+ e = context_insensitive_term_to_exp_il ?inplace t in
  IL.Helpers.attach_rtes rte_guards e

and to_exp_il ?inplace t =
  let* {env} = M.read in
  let* e = to_exp_il_with_rtes ?inplace t in
  let e = match Typing.get_cast ~logic_env:(Env.Logic_env.get env) t with
    | None -> e
    | Some typ -> IL.Exp.coerce ~origin:e.origin ~coerce_to:typ e
  in
  Options.debug ~dkey ~level:4 "to_exp_il {%a} %a = %a (%a)"
    Profile.pretty (Env.Logic_env.get_profile env)
    Printer.pp_term t
    Interlang.Pretty.pp_exp e
    Interlang.Pretty.pp_rtes e.rtes;
  M.return e

(* Convert an ACSL term into a corresponding C expression (if any) in the given
   environment. Also extend this environment in order to include the generating
   constructs. *)
and to_exp_old ?inplace ~loc:_ ~adata ~env ~kf t =
  Options.feedback ~dkey ~level:5 "translating term %a in local environment '%a'"
    Printer.pp_term t Profile.pretty
    (Env.Logic_env.get_profile env);
  let logic_env = Env.Logic_env.get env in
  let t = Logic_normalizer.get_term t in
  let rexp, _, _ as result =
    Extlib.flatten @@ Env.with_params_and_result ~env (fun env ->
        let e, adata, env, sty, name =
          to_exp_old_with_rtes ?inplace ~adata kf env t
        in
        let cast = Typing.get_cast ~logic_env t in
        let name = if name = "" then None else Some name in
        Extlib.nest
          adata
          (Typed_number.add_cast
             ~loc:t.term_loc
             ?name
             env
             kf
             cast
             sty
             (Some t)
             e)
      )
  in
  Options.debug ~dkey ~level:4 "to_exp_old %a {%a} %a = %a"
    Kernel_function.pretty kf Profile.pretty (Env.Logic_env.get_profile env)
    Printer.pp_term t Printer.pp_exp rexp;
  result

and to_exp ~adata ?inplace kf env t =
  let loc = t.term_loc in
  Interlang_trans.try_il_compiler ~loc ~adata ~env ~kf
    (to_exp_il ?inplace)
    (to_exp_old ?inplace)
    t

let () =
  Translate_utils.Translate_terms.to_exp_ref := to_exp;
  Translate_ats.Translate_terms.to_exp_ref := to_exp;
  Loops.Translate_terms.to_exp_ref := to_exp;
  Memory_translate.Translate_terms.to_exp_ref := to_exp;
  Logic_functions.Translate_terms.to_exp_ref := to_exp

exception No_simple_translation of term

(* This function is used by plug-in [Cfp]. *)
let untyped_to_exp typ t =
  (* infer a context from the given [typ] whenever possible *)
  let ctx_of_typ ty =
    if Gmp_types.Z.is_t ty then Typing.gmpz
    else if Gmp_types.Q.is_t ty then Typing.rational
    else
      match ty.tnode with
      | TInt ik | TEnum { ekind = ik } -> Typing.ikind ik
      | TFloat fk -> Typing.fkind fk
      | _ -> Typing.nan
  in
  let ctx = Option.map ctx_of_typ typ in
  let logic_env = Logic_env.empty in
  Typing.preprocess_term ~use_gmp_opt:true ~logic_env ?ctx t;
  let env = Env.push Env.empty in
  let e, _, env =
    try to_exp ~adata:Assert.no_data Cil_datatype.Kf.dummy env t
    with Rtl.Symbols.Unregistered _ -> raise (No_simple_translation t)
  in
  if not (Env.has_no_new_stmt env) then raise (No_simple_translation t);
  e
