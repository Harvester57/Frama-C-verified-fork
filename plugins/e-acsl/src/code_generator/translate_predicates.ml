(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Generate C implementations of E-ACSL predicates. *)

open Cil_types
open Cil_datatype
let dkey = Options.Dkey.translation

module IL = struct
  include Interlang
end
module M = Interlang_gen.M
open M.Operators

(* ************************************************************************** *)
(* Transforming predicates into C expressions (if any) *)
(* ************************************************************************** *)

let c_int = Analyses_types.C_integer IInt

let verified_safeloc_valid addr sz writeable =
  let flags = if writeable then Z.one else Z.of_int 3 in
  let sem_v = Frama_c_verified_v5_cores.Eacsl_core_rocq.api_sem_valid
      [ (((addr, sz), flags), []) ] addr sz in
  let bt_v = Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_bt_valid
      [] [ ((((addr, sz), writeable), false), true) ] addr sz in
  let sl_v = Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_bt_safeloc_valid addr in
  sem_v && bt_v && sl_v

let verified_safeloc_valid_read addr sz writeable =
  let flags = if writeable then Z.one else Z.of_int 3 in
  let sem_vr = Frama_c_verified_v5_cores.Eacsl_core_rocq.api_sem_valid_read
      [ (((addr, sz), flags), []) ] addr sz in
  let bt_vr = Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_bt_valid_read
      [] [ ((((addr, sz), writeable), false), true) ] addr sz in
  sem_vr && bt_vr

let verified_safeloc_object_pointer addr sz writeable =
  Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_object_pointer
    [] [ ((((addr, sz), writeable), false), true) ] addr sz

let verified_safeloc_initialized addr sz writeable init =
  let flags = if writeable then Z.one else Z.of_int 3 in
  let inits = if init then [ Z.zero ] else [] in
  let sem_i = Frama_c_verified_v5_cores.Eacsl_core_rocq.api_sem_initialized
      [ (((addr, Z.one), flags), inits) ] addr Z.one in
  let bt_i = Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_bt_initialized
      [] [ ((((addr, sz), writeable), false), init) ] addr sz in
  sem_i && bt_i

let verified_safeloc_freeable addr sz writeable =
  let flags = if writeable then Z.one else Z.of_int 3 in
  let f_core = Frama_c_verified_v5_cores.Eacsl_core_rocq.api_freeable
      [ (((addr, sz), flags), []) ] addr in
  let f_sl = Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_freeable_safeloc addr in
  f_core || f_sl

let verified_static_addr_of_term t =
  match t.term_node with
  | TLval (TVar { lv_origin = Some vi }, _)
  | TAddrOf (TVar { lv_origin = Some vi }, _) ->
    let sz = try Z.of_int (max 1 (Cil.bytesSizeOf vi.vtype)) with Cil.SizeOfError _ -> Z.one in
    Z.of_int (abs vi.vid + 1), sz
  | _ ->
    Z.of_int (abs (Fileloc.hash t.term_loc) + 1), Z.one

let rec predicate_content_to_exp_il p =
  let p = Logic_normalizer.get_pred p in
  let origin = Analyses_types.PoT_pred p in
  match p.pred_content with
  | Ptrue -> M.return @@ IL.Exp.mk_true ~origin ()
  | Pfalse -> M.return @@ IL.Exp.mk_false ~origin ()
  | Prel(rel, t1, t2) ->
    let* logic_env = M.read_logic_env in
    let t1 = Logic_normalizer.get_term t1 in
    let t2 = Logic_normalizer.get_term t2 in
    let ity =
      Typing.join
        (Typing.get_effective_ty ~logic_env t1)
        (Typing.get_effective_ty ~logic_env t2)
    in
    let rel = Interlang_gen.of_relation rel in
    let* op1 = Translate_terms.to_exp_il t1 in
    let+ op2 = Translate_terms.to_exp_il t2 in
    Interlang.Exp.binop ~origin rel ity op1 op2
  | Pif (p1,p2,p3) ->
    let* e1 = to_exp_il p1 in
    let* e2 = to_exp_il p2 in
    let+ e3 = to_exp_il p3 in
    Interlang.Exp.conditional ~origin c_int e1 e2 e3
  | Pand(p1, p2) ->
    let* op1 = to_exp_il p1 in
    let+ op2 = to_exp_il p2 in
    Interlang.Exp.binop ~origin And c_int op1 op2
  | Por(p1, p2) ->
    let* op1 = to_exp_il p1 in
    let+ op2 = to_exp_il p2 in
    Interlang.Exp.binop ~origin Or c_int op1 op2
  | Pimplies(p1, p2) -> (* (p1 ==> p2) <==> !p1 || p2 *)
    let* op1 = to_exp_il p1 in
    let+ op2 = to_exp_il p2 in
    Interlang.Exp.binop ~origin Or c_int
      (Interlang.Exp.unop ~origin:(PoT_pred p1) Not c_int op1)
      op2
  | Piff(p1, p2) -> (* (p1 <==> p2) <==> (!p1 || p2 && !p2 || p1) *)
    let* op1 = to_exp_il p1 in
    let+ op2 = to_exp_il p2 in
    Interlang.Exp.binop ~origin And c_int
      (Interlang.Exp.binop ~origin Or c_int
         (Interlang.Exp.unop ~origin:(PoT_pred p1) Not c_int op1)
         op2)
      (Interlang.Exp.binop ~origin Or c_int
         (Interlang.Exp.unop ~origin:(PoT_pred p2) Not c_int op2)
         op1)
  | Pnot p ->
    let+ op = to_exp_il p in
    Interlang.Exp.unop ~origin Not c_int op
  | _ -> M.not_covered Printer.pp_predicate p

and rte_guards_to_exp_il pot =
  Rte_analysis.fold_guards ~default:(M.return []) pot @@ fun p guards ->
  let* e : IL.rte = M.map (Interlang.Rte.make p) @@ to_exp_il p in
  let* guards = guards in
  M.return (e :: guards)

and to_exp_il p =
  (* translates RTE guards of the current pred *)
  let* rte_guards = rte_guards_to_exp_il (Analyses_types.PoT_pred p) in
  let+ e = predicate_content_to_exp_il p in
  IL.Helpers.attach_rtes rte_guards e

(* Convert an ACSL predicate into a corresponding C expression (if any) in the
   given environment. Also extend this environment which includes the generating
   constructs.
   If [inplace] is true, then the root predicate is immediately translated
   regardless of its label. Otherwise [Translate_ats] is used to retrieve the
   translation. *)
let rec predicate_content_to_exp_old ?(inplace=false) ?name ~loc ~adata ~env ~kf p =
  let p = Logic_normalizer.get_pred p in
  let logic_env = Env.Logic_env.get env in
  let open Current_loc.Operators in
  let<> UpdatedCurrentLoc = loc in
  let of_bool = function true -> Cil.one ~loc | false -> Cil.zero ~loc in
  let early_rte_guards_to_exp_old =
    rte_guards_to_exp_old ~loc ~kf (Analyses_types.PoT_pred p)
  in
  match p.pred_content with
  | Pfalse -> Cil.zero ~loc, adata, env
  | Ptrue -> Cil.one ~loc, adata, env
  | Papp (li, labels, args) when Misc.labels_are_all_here labels ->
    let e, adata, env = Logic_functions.app_to_exp ~adata ~loc kf env li args in
    let adata = Assert.register_pred ~loc env p e adata in
    if Logic_normalizer.predicate_is_unsound_if_false li then
      let cond = Smart_exp.lnot ~loc e in
      let then_blk = Cil.mkBlock [Smart_stmt.set_unsound_verdict ~loc] in
      let env = Env.add_stmt env @@ Smart_stmt.if_stmt ~loc ~cond then_blk in
      e, adata, env
    else
      e, adata, env
  | Papp (_, _,_) -> Env.not_yet env "predicates with labels"
  | Pdangling _ -> Env.not_yet env "\\dangling"
  | Ppointer_comparable _ -> Env.not_yet env "\\pointer_comparable"
  | Pvalid_function _ -> Env.not_yet env "\\valid_function"
  | Prel(rel, t1, t2) ->
    let t1 = Logic_normalizer.get_term t1 in
    let t2 = Logic_normalizer.get_term t2 in
    let ity =
      Typing.join
        (Typing.get_effective_ty ~logic_env t1)
        (Typing.get_effective_ty ~logic_env t2)
    in
    let e1, adata, env = Translate_terms.to_exp ~adata kf env t1 in
    let e2, adata, env = Translate_terms.to_exp ~adata kf env t2 in
    let env =
      if Translate_utils.do_guards_for_cmp ity e1 e2
      then early_rte_guards_to_exp_old env
      else env
    in
    let e, env = Translate_utils.comparison_to_exp
        ~loc
        kf
        env
        ity
        (Logic_utils.relation_to_binop rel)
        e1
        e2
        None
    in
    e, adata, env
  | Pand(p1, p2) ->
    (* p1 && p2 <==> if p1 then p2 else false *)
    Extlib.flatten @@ Env.with_params_and_result ~env (fun env ->
        let e1, adata, env1 = to_exp ~adata kf env p1 in
        let e2, adata, env2 =
          to_exp ~adata kf (Env.push env1) p2 in
        let res2 = e2, env2 in
        let env3 = Env.push env2 in
        let name = match name with None -> "and" | Some n -> n in
        Extlib.nest
          adata
          (Translate_utils.conditional_to_exp
             ~name
             ~loc
             kf
             None
             e1
             res2
             (Cil.zero ~loc, env3))
      )
  | Por(p1, p2) ->
    (* p1 || p2 <==> if p1 then true else p2 *)
    Extlib.flatten @@ Env.with_params_and_result ~env (fun env ->
        let e1, adata, env1 = to_exp ~adata kf env p1 in
        let env' = Env.push env1 in
        let e2, adata, env2 =
          to_exp ~adata kf (Env.push env') p2
        in
        let res2 = e2, env2 in
        let name = match name with None -> "or" | Some n -> n in
        Extlib.nest
          adata
          (Translate_utils.conditional_to_exp
             ~name
             ~loc
             kf
             None
             e1
             (Cil.one ~loc, env')
             res2)
      )
  | Pxor _ -> Env.not_yet env "xor"
  | Pimplies(p1, p2) ->
    let rewritten = (* (p1 ==> p2) <==> !p1 || p2 *)
      Logic_const.por ~loc ((Logic_const.pnot ~loc p1), p2)
    in
    Typing.preprocess_predicate ~logic_env rewritten;
    to_exp ~adata ~name:"implies" kf env rewritten
  | Piff(p1, p2) ->
    (* (p1 <==> p2) <==> (!p1 == !p2). Both operands are always evaluated, so
       translate each of them once, as the interlang translation does. Do not
       rewrite the predicate with copies of [p1] and [p2]: the labels
       pre-analysis does not know the labelled terms of the copies. *)
    let e1, adata, env = to_exp ~adata kf env p1 in
    let e2, adata, env = to_exp ~adata kf env p2 in
    Misc.make_binop ~loc Eq (Smart_exp.lnot ~loc e1) (Smart_exp.lnot ~loc e2),
    adata,
    env
  | Pnot p ->
    let e, adata, env = to_exp ~adata kf env p in
    Smart_exp.lnot ~loc e, adata, env
  | Pif(c, p2, p3) ->
    Extlib.flatten @@ Env.with_params_and_result ~env (fun env ->
        let e1, adata, env1 = to_exp ~adata kf env c in
        let e2, adata, env2 =
          to_exp ~adata kf (Env.push env1) p2 in
        let res2 = e2, env2 in
        let e3, adata, env3 =
          to_exp ~adata kf (Env.push env2) p3
        in
        let res3 = e3, env3 in
        Extlib.nest
          adata
          (Translate_utils.conditional_to_exp ~loc kf None e1 res2 res3)
      )
  | Plet(li, p) ->
    (* Translate the term registered to the \let logic variable *)
    let adata, env = Translate_utils.env_of_li ~adata ~loc kf env li in
    (* Register the logic var to the logic scope *)
    let lvs = Analyses_types.Lvs_let(li.l_var_info, Terms.of_li li) in
    let env = Env.Logic_scope.extend env lvs in
    (* Translate the body of the \let *)
    let e, adata, env = to_exp ~adata kf env p in
    (* Remove the logic var from the logic scope *)
    let env = Env.Logic_scope.remove env lvs in
    e, adata, env
  | Pforall _ | Pexists _ ->
    let e, env = Quantif.quantif_to_exp kf env p in
    let adata = Assert.register_pred ~loc env p e adata in
    e, adata, env
  | Pat(p', label) ->
    if inplace || label = BuiltinLabel Here then
      to_exp ~adata kf env p'
    else
      Translate_ats.to_exp ~loc ~adata kf env (PoT_pred p) label
  | Pvalid_read(BuiltinLabel Here, t) as pc
  | (Pvalid(BuiltinLabel Here, t) as pc)
  | (Pobject_pointer(BuiltinLabel Here, t) as pc) ->
    begin
      match pc, Memory_tracking.SpecialPointers.pointer_of_term t with
      (* static resolution: \valid(stdout) ≡ 1; \valid(stdin) ≡ 0; etc. *)
      | Pvalid _, Some spec ->
        let addr, sz = verified_static_addr_of_term t in
        of_bool (verified_safeloc_valid addr sz spec.writeable), adata, env
      (* static resolution: \valid_read(stdin) ≡ 1; \valid_read(&errno) ≡ 1; etc. *)
      | Pvalid_read _, Some spec ->
        let addr, sz = verified_static_addr_of_term t in
        of_bool (verified_safeloc_valid_read addr sz spec.writeable), adata, env
      | Pobject_pointer _, Some spec ->
        let addr, sz = verified_static_addr_of_term t in
        of_bool (verified_safeloc_object_pointer addr sz spec.writeable), adata, env
      | _ ->
        let call_valid ~adata p =
          let e, adata, env =
            Memory_translate.call_valid ~adata ~loc kf Cil_const.intType env p
          in
          let adata = Assert.register_pred ~loc env p e adata in
          e, adata, env
        in
        (* we already transformed \valid(t) into \initialized(&t) && \valid(t):
           now convert this right-most valid. *)
        call_valid ~adata p
    end
  | Pvalid _ -> Env.not_yet env "labeled \\valid"
  | Pvalid_read _ -> Env.not_yet env "labeled \\valid_read"
  | Pobject_pointer _ -> Env.not_yet env "labeled \\object_pointer"
  | Pseparated _ ->
    let e, adata, env =
      Memory_translate.call_with_size
        ~adata
        ~loc
        kf
        Cil_const.intType
        env
        p
    in
    let adata = Assert.register_pred ~loc env p e adata in
    e, adata, env
  | Paligned (ptr, align) ->
    let align = Logic_normalizer.get_term align in
    let env =
      let ty = Typing.get_typ ~logic_env align in
      if Gmp_types.Z.is_t ty || Gmp_types.Q.is_t ty
      then early_rte_guards_to_exp_old env
      else env
    in
    let (align_e, adata), env =
      Env.with_params_and_result ~env (fun env ->
          let align_e, adata, env =
            Translate_terms.to_exp ~adata kf env align
          in
          (align_e, adata), env
        )
    in
    let align_e, env =
      Typed_number.add_gmp_cast
        ~loc:align.term_loc
        ?name
        env
        kf
        (Machine.sizeof_type ())
        align_e
    in
    let (ptr_e, adata), env =
      Env.with_params_and_result ~env (fun env ->
          let ptr_e, adata, env = Translate_terms.to_exp ~adata kf env ptr in
          (ptr_e, adata), env
        )
    in
    let env = early_rte_guards_to_exp_old env in
    let e, env =
      Memory_translate.call
        ~loc
        kf
        "aligned"
        Cil_const.intType
        env
        [ptr_e; align_e]
    in
    let adata = Assert.register_pred ~loc env p e adata in
    e, adata, env
  | Pinitialized(BuiltinLabel Here, t) ->
    let t = Logic_normalizer.get_term t in
    begin
      match Memory_tracking.SpecialPointers.pointer_of_term t with
      (* static resolutions: \initialized(stdout) ≡ 1; etc. *)
      | Some spec ->
        let addr, sz = verified_static_addr_of_term t in
        of_bool (verified_safeloc_initialized addr sz spec.writeable spec.initialized), adata, env
      | None ->
        match t.term_node with
        (* optimisation when we know that the initialisation is ok *)
        | TAddrOf (TResult _, TNoOffset) -> Cil.one ~loc, adata, env
        | TAddrOf (TVar { lv_origin = Some vi }, TNoOffset)
          when
            vi.vformal || vi.vglob || Functions.RTL.is_generated_name vi.vname ->
          Cil.one ~loc, adata, env
        | _ ->
          let e, adata, env =
            Memory_translate.call_with_size
              ~adata
              ~loc
              kf
              Cil_const.intType
              env
              p
          in
          let adata = Assert.register_pred ~loc env p e adata in
          e, adata, env
    end
  | Pinitialized _ -> Env.not_yet env "labeled \\initialized"
  | Pallocable _ -> Env.not_yet env "\\allocate"
  | Pfreeable(BuiltinLabel Here, t) ->
    let t = Logic_normalizer.get_term t in
    begin
      match Memory_tracking.SpecialPointers.pointer_of_term t with
      (* static resolutions: \freeable(stdout) ≡ 0; etc. *)
      | Some spec ->
        let addr, sz = verified_static_addr_of_term t in
        of_bool (verified_safeloc_freeable addr sz spec.writeable), adata, env
      | None ->
        let (t_exp, adata), env =
          Env.with_params_and_result ~env (fun env ->
              let t_exp, adata, env = Translate_terms.to_exp ~adata kf env t in
              (t_exp, adata), env
            )
        in
        let env = early_rte_guards_to_exp_old env in
        let e, env =
          Memory_translate.call ~loc kf "freeable" Cil_const.intType env [t_exp]
        in
        let adata = Assert.register_pred ~loc env p e adata in
        e, adata, env
    end
  | Pfreeable _ -> Env.not_yet env "labeled \\freeable"
  | Pfresh _ -> Env.not_yet env "\\fresh"

and rte_guards_to_exp_old ~loc ~kf pot env =
  let env =
    Rte_analysis.fold_guards ~default:env pot @@ fun p env ->
    Assert.push_pending_register_data ();
    let adata, env = Assert.empty ~loc kf env in
    Env.handle_error (fun env ->
        try
          let cil, adata, env = to_exp ~adata kf env p in
          let annot =
            Terms.Id.deep_copy_predicate @@
            Translate_utils.update_lv_origin env p
          in
          let stmt, env = Assert.runtime_check
              ~adata
              ~pred_kind:Assert
              RTE
              kf
              env
              cil
              annot
          in
          let env = Assert.do_pending_register_data env in
          Env.add_stmt ~annot env stmt
        with Error.Not_yet (_,_,s) as e ->
          Options.warning ~current:true
            "RTE guard %a cannot be translated because construct '%s' is not \
             supported yet. Ignoring RTE guard."
            Printer.pp_predicate p
            s;
          raise e)
      env
  in
  Rte_analysis.remove pot;
  env

and to_exp_old_with_rtes ~loc ~adata ?inplace ?name kf env p =
  let e, adata, env =
    predicate_content_to_exp_old ?inplace ?name ~loc ~env ~adata ~kf p
  in
  let env =
    rte_guards_to_exp_old
      ~loc ~kf (Analyses_types.PoT_pred (Logic_normalizer.get_pred p)) env
  in
  e, adata, env

and to_exp_old ~loc ?inplace ?name ~adata ~env ~kf p =
  Extlib.flatten @@ Env.with_params_and_result ~env @@ fun env ->
  let e, adata, env =
    to_exp_old_with_rtes ?inplace ?name ~loc ~adata kf env p
  in
  (e, adata), env

(** [to_exp ~adata ?inplace ?name kf env p] converts an ACSL predicate into
    a corresponding C expression.
    - [adata]: assertion context.
    - [inplace]: if the root predicate has a label, indicates if it should be
      immediately translated or if [Translate_ats] should be used to retrieve
      the translation.
    - [name]: name to use for generated variables.
    - [kf]: the enclosing function.
    - [env]: the current environment.
    - [p]: the predicate to translate. *)
and to_exp ~adata ?inplace ?name kf env p =
  let open Current_loc.Operators in
  let loc = p.pred_loc in
  let<> UpdatedCurrentLoc = loc in
  Assert.push_pending_register_data();
  let e, adata, env =
    Interlang_trans.try_il_compiler ~loc ~adata ~env ~kf
      (to_exp_il)
      (to_exp_old ?name ?inplace)
      p
  in
  let env = Assert.do_pending_register_data env in
  e, adata, env

let generalized_untyped_to_exp ~adata ?name kf env p =
  let e, adata, env = to_exp ~adata ?name kf env p in
  assert (Typ.equal (Cil.typeOf e) Cil_const.intType);
  let env = Env.Logic_scope.reset env in
  e, adata, env

let do_it kf env p =
  match p.tp_kind with
  | Assert | Check ->
    Options.feedback ~dkey ~level:3 "translating predicate %a"
      Printer.pp_toplevel_predicate p;
    let adata, env = Assert.empty ~loc:p.tp_statement.pred_loc kf env in
    let e, adata, env =
      generalized_untyped_to_exp ~adata kf env p.tp_statement
    in
    let stmt, env =
      Assert.runtime_check
        ~adata
        ~pred_kind:p.tp_kind
        (Env.annotation_kind env)
        kf
        env
        e
        p.tp_statement
    in
    Env.add_stmt env stmt
  | Admit -> env

let predicate_to_exp_without_name ~adata kf env p =
  (* forget optional argument ?name*)
  to_exp ~adata kf env p

let predicate_to_exp_without_inplace ~adata ?name kf env p =
  to_exp ~adata ?name kf env p

let () =
  Translate_utils.Translate_predicates.to_exp_ref :=
    predicate_to_exp_without_inplace;
  Translate_ats.Translate_predicates.to_exp_ref := to_exp;
  Loops.Translate_predicates.translate_ref := do_it;
  Loops.Translate_predicates.to_exp_ref := predicate_to_exp_without_name;
  Quantif.Translate_predicates.to_exp_ref := predicate_to_exp_without_name;
  Memory_translate.Translate_predicates.to_exp_ref :=
    predicate_to_exp_without_name;
  Memory_translate.Translate_predicates.rte_guards_to_exp_ref :=
    (fun ~loc ~kf p env ->
       rte_guards_to_exp_old ~loc ~kf (Analyses_types.PoT_pred p) env);
  Logic_functions.Translate_predicates.to_exp_ref :=
    predicate_to_exp_without_name;
  Translate_terms.Translate_predicates.rte_guards_to_exp_old_ref :=
    (fun ~loc ~kf t env ->
       rte_guards_to_exp_old ~loc ~kf (Analyses_types.PoT_term t) env);
  Translate_terms.Translate_predicates.rte_guards_to_exp_il_ref :=
    (fun t -> rte_guards_to_exp_il @@ Analyses_types.PoT_term t);
  Translate_terms.Translate_predicates.to_exp_ref := to_exp;
  Translate_terms.Translate_predicates.to_exp_il_ref := to_exp_il

exception No_simple_translation of predicate

(* This function is used by Guillaume.
   However, it is correct to use it only in specific contexts. *)
let untyped_to_exp p =
  let env = Env.push Env.empty in
  let e, _, env =
    try generalized_untyped_to_exp
          ~adata:Assert.no_data
          Cil_datatype.Kf.dummy
          env
          p
    with Rtl.Symbols.Unregistered _ -> raise (No_simple_translation p)
  in
  if not (Env.has_no_new_stmt env)
  then raise (No_simple_translation p);
  e
