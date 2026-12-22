(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Analyses_types

let verified_quantif_guard_ok lv_ty llo lhi hlo hhi =
  let bits, signed, has_binder =
    match lv_ty with
    | Ctype ty ->
      (match Ast_types.C.unroll_node ty with
       | TInt ik | TEnum { ekind = ik } ->
         Z.of_int (Cil.bitsSizeOf (Cil_const.mk_tint ik)), Cil.isSigned ik, true
       | _ -> Z.of_int 32, true, false)
    | _ -> Z.of_int 32, true, false
  in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_quantif_guard_ok
    bits signed has_binder llo lhi hlo hhi

(**************************************************************************)
(********************** Forward references ********************************)
(**************************************************************************)
module Translate_predicates = struct
  let translate_ref
    : (kernel_function -> Env.t -> toplevel_predicate -> Env.t) ref
    = ref @@ fun _kf _env _tp ->
    Extlib.mk_labeled_fun "Loops.Translate_predicates.translate_ref"

  let translate kf env tp = !translate_ref kf env tp

  let to_exp_ref:
    (adata:Assert.t ->
     kernel_function ->
     Env.t ->
     predicate ->
     exp * Assert.t * Env.t) ref
    =
    ref (fun ~adata:_ _kf _env _p ->
        Extlib.mk_labeled_fun "Loops.Translate_predicates.to_exp_ref")

  let to_exp ~adata kf env p = !to_exp_ref ~adata kf env p
end

module Translate_terms = struct
  let to_exp_ref:
    (adata:Assert.t ->
     ?inplace:bool ->
     kernel_function ->
     Env.t ->
     term ->
     exp * Assert.t * Env.t) ref
    = ref @@ fun ~adata:_ ?inplace:_ _kf _env _t ->
    Extlib.mk_labeled_fun "Loops.Translate_terms.to_exp_ref"

  let to_exp ~adata ?inplace kf env t = !to_exp_ref ~adata ?inplace kf env t
end

(**************************************************************************)
(************************* Loop annotations *******************************)
(**************************************************************************)

let handle_annotations env kf stmt =
  match stmt.skind with
  | Loop(_, ({ bstmts = stmts } as blk), loc, cont, break) ->
    (* Loop variant, save the current value of the variant *)
    let stmts, env, variant =
      Error.handle
        (fun (stmts, env, _) ->
           match Env.top_loop_variant env with
           | Some (t, measure_opt) ->
             let env = Env.set_annotation_kind env Variant in
             let env = Env.push env in
             let logic_env = Env.Logic_env.get env in
             Typing.preprocess_term ~use_gmp_opt:true ~logic_env t;
             let ty = Typing.get_typ ~logic_env t in
             let open Current_loc.Operators in
             let<> UpdatedCurrentLoc = t.term_loc in
             if Gmp_types.is_t ty then Error.not_yet "loop variant using GMP";
             let e, _, env = Translate_terms.to_exp ~adata:Assert.no_data kf env t in
             let vi_old, e_old, env =
               Env.new_var
                 ~loc
                 ~scope:Varname.Function
                 ~name:"old_variant"
                 env
                 kf
                 (Some t)
                 ty
                 (fun _ _ -> [])
             in
             let stmt =
               Smart_stmt.assigns ~loc ~result:(Cil.var vi_old) e
             in
             let blk, env =
               Env.pop_and_get ~kf env stmt ~global_clear:false Env.Middle
             in
             let stmts = Smart_stmt.block_stmt blk :: stmts in
             stmts, env, Some (t, e_old, measure_opt)
           | None -> stmts, env, None)
        (stmts, env, None)
    in
    (* Auxiliary function to generate variant and invariant checks *)
    let rec aux (stmts, env) = function
      | [] -> begin
          (* No statements remaining in the loop: variant check *)
          let env = Env.set_annotation_kind env Variant in
          match variant with
          | Some (t, e_old, Some measure) ->
            let env = Env.push env in
            let t_old = { t with term_node = t.term_node } in
            let tapp =
              { term_node = Tapp(measure, [], [t_old; t]);
                term_loc = loc;
                term_name = [];
                term_type = Linteger;}
            in
            let logic_env = Env.Logic_env.get env in
            Typing.preprocess_term ~use_gmp_opt:true ~logic_env tapp;
            let e, _, env = Translate_terms.to_exp ~adata:Assert.no_data kf env t in
            let e_tapp, _, env =
              Logic_functions.app_to_exp
                ~adata:Assert.no_data
                ~loc
                ~tapp
                kf
                env
                ~eargs:[e_old; e]
                measure
                [t_old; t]
            in
            let msg =
              Format.asprintf
                "%s(old %a, %a)"
                measure.l_var_info.lv_name
                Printer.pp_term t_old
                Printer.pp_term t
            in
            let adata, env = Assert.empty ~loc kf env in
            let adata =
              Assert.register
                ~loc
                (Format.asprintf "old %a" Printer.pp_term t_old)
                e_old
                adata
            in
            let adata =
              Assert.register
                ~loc
                (Format.asprintf "current %a" Printer.pp_term t)
                e
                adata
            in
            let stmt, env =
              Assert.runtime_check_with_msg
                ~adata
                ~loc
                msg
                ~pred_kind:Assert
                Variant
                kf
                env
                e_tapp
            in
            let blk, env =
              Env.pop_and_get ~kf env stmt ~global_clear:false Env.Middle
            in
            let stmts = Smart_stmt.block_stmt blk :: stmts in
            stmts, env
          | Some (t, e_old, None) ->
            let env = Env.push env in
            let t_old = Logic_utils.expr_to_term e_old in
            let variant_pos =
              Logic_const.prel ~loc (Rge, t_old, Logic_const.tinteger ~loc 0)
            in
            let logic_env = Env.Logic_env.get env in
            Typing.preprocess_predicate ~logic_env variant_pos;
            let variant_pos_e, _, env =
              Translate_predicates.to_exp
                ~adata:Assert.no_data kf env variant_pos
            in
            let msg1 =
              Format.asprintf
                "(old %a) %a 0"
                Printer.pp_term t
                Printer.pp_relation Rge
            in
            let adata1, env = Assert.empty ~loc kf env in
            let adata1 =
              Assert.register
                ~loc
                (Format.asprintf "old %a" Printer.pp_term t)
                e_old
                adata1
            in
            let e_old_ge_zero_stmt, env =
              Assert.runtime_check_with_msg
                ~adata:adata1
                ~loc
                msg1
                ~pred_kind:Assert
                Variant
                kf
                env
                variant_pos_e
            in
            let variant_dec =
              Logic_const.prel ~loc (Rgt, t_old, t)
            in
            Typing.preprocess_predicate ~logic_env variant_dec;
            let variant_dec_e, _, env =
              Translate_predicates.to_exp
                ~adata:Assert.no_data kf env variant_dec
            in
            let msg2 =
              Format.asprintf
                "(old %a) > %a"
                Printer.pp_term t
                Printer.pp_term t
            in
            let adata2, env = Assert.with_data_from ~loc kf env adata1 in
            let adata2, env =
              if Options.Optimisations.Print_values.get () then
                (* To be able to display to the user a meaningful message for
                   the old value and the current value, we need to retrieve the
                   expression for the term [t]. *)
                let e, _, env =
                  Translate_terms.to_exp ~adata:Assert.no_data kf env t
                in
                Assert.register
                  ~loc
                  (Format.asprintf "current %a" Printer.pp_term t)
                  e
                  adata2,
                env
              else
                adata2, env
            in
            let e_old_gt_e_stmt, env =
              Assert.runtime_check_with_msg
                ~adata:adata2
                ~loc
                msg2
                ~pred_kind:Assert
                Variant
                kf
                env
                variant_dec_e
            in
            let stmt =
              Smart_stmt.block_from_stmts
                [ e_old_ge_zero_stmt;
                  e_old_gt_e_stmt ]
            in
            let blk, env =
              Env.pop_and_get ~kf env stmt ~global_clear:false Env.Middle
            in
            let stmts = Smart_stmt.block_stmt blk :: stmts in
            stmts, env
          | None ->
            stmts, env
        end
      | [ last ] ->
        (* Last statement of the loop: invariant check *)
        (* Optimisation to only verify invariant on a non-empty body loop. *)
        let invariants = Env.top_loop_invariants env in
        let env = Env.set_annotation_kind env Invariant in
        let env = Env.push env in
        let env =
          List.fold_left (Translate_predicates.translate kf) env invariants
        in
        let blk, env =
          Env.pop_and_get ~kf env last ~global_clear:false Env.Before
        in
        aux (Smart_stmt.block last blk :: stmts, env) []
      | hd :: tl -> aux (hd :: stmts, env) tl
    in
    let stmts, env = aux ([], env) stmts in
    (* The loop annotations have been handled, the loop environment can be
       popped *)
    let env = Env.pop_loop env in
    let new_blk = { blk with bstmts = List.rev stmts } in
    { stmt with skind = Loop([], new_blk, loc, cont, break) }, env
  | _ ->
    stmt, env

(**************************************************************************)
(**************************** Nested loops ********************************)
(**************************************************************************)
let rec mk_nested_loops ~loc mk_innermost_block kf env lscope_vars =
  let logic_env = Env.Logic_env.get env in
  match lscope_vars with
  | [] ->
    mk_innermost_block env
  | Lvs_quantif(t1, rel1, logic_x, rel2, t2) :: lscope_vars' ->
    assert (rel1 == Rle && rel2 == Rlt);
    let ctx =
      Typing.number_ty_bound_variable
        ~profile:(Env.Logic_env.get_profile env)
        (t1, logic_x, t2)
    in
    let t_plus_one ~ty t =
      (* [ty] is the type of the result *)
      let tone = Cil.lone ~loc () in
      let res = Logic_const.term ~loc (TBinOp(PlusA, t, tone)) Linteger in
      Typing.unsafe_set ~logic_env tone ~ctx:ty ctx;
      Typing.unsafe_set ~logic_env t ~ctx:ty ctx;
      Typing.unsafe_set ~logic_env res ty;
      res
    in
    let ty =
      try Typing.typ_of_number_ty ctx
      with Typing.Not_a_number -> assert false
    in
    (* loop counter corresponding to the quantified variable *)
    let var_x, x, env = Env.Logic_binding.add ~ty env kf logic_x in
    let lv_x = Cil.var var_x in
    let env = match ctx with
      | C_integer _ -> env
      | Gmpz -> Env.add_stmt env (Gmp.init ~loc x)
      | C_float _ | Rational | Real | Nan -> assert false
    in
    (* build the inner loops and loop body *)
    let body, env =
      mk_nested_loops ~loc mk_innermost_block kf env lscope_vars'
    in
    (* initialize the loop counter to [t1] *)
    let e1, _, env = Translate_terms.to_exp ~adata:Assert.no_data kf (Env.push env) t1 in
    let init_blk, env = Env.pop_and_get ~kf
        env
        (Gmp.assign ~loc:e1.eloc lv_x x e1)
        ~global_clear:false
        Env.Middle
    in
    (* generate the guard [x < t2] *)
    let block_to_stmt b = Smart_stmt.block_stmt b in
    let tlv = Logic_const.tvar ~loc logic_x in
    (* if [t2] is of the form [t2'+1], generate the guard [x <= t2']
       to avoid the extra addition (relevant when computing with GMP).
       Deep-copy the bound and coerce both guard operands to counter [ctx]
       (fix informed by a verified model (Eacsl_core, #186)). *)
    let rec deep_copy_preserving_at t =
      match t.term_node with
      | Tat _ -> t
      | TUnOp (op, t1) -> { t with term_node = TUnOp (op, deep_copy_preserving_at t1) }
      | TBinOp (op, t1, t2) ->
        { t with term_node = TBinOp (op, deep_copy_preserving_at t1, deep_copy_preserving_at t2) }
      | TCast (b, ty, t1) -> { t with term_node = TCast (b, ty, deep_copy_preserving_at t1) }
      | _ -> { t with term_node = t.term_node }
    in
    let op, bound_term =
      match t2.term_node with
      | TBinOp (PlusA, t2_minus_one, {term_node = TConst(Integer (n, _))}) when
          Z.is_one n ->
        Le, deep_copy_preserving_at t2_minus_one
      | _ ->
        Lt, deep_copy_preserving_at t2
    in
    let tlv_guard = deep_copy_preserving_at tlv in
    (* verified model (Eacsl_core, #186) *)
    let guard_ok =
      match Interval.get_ival ~logic_env t1, Interval.get_ival ~logic_env t2 with
      | Some iv1, Some iv2 when not (Ival.is_bottom iv1) && not (Ival.is_bottom iv2) ->
        (match Ival.min_and_max iv1, Ival.min_and_max iv2 with
         | (Some llo, Some lhi), (Some hlo, Some hhi) ->
           verified_quantif_guard_ok logic_x.lv_type llo lhi hlo hhi
         | _ -> true)
      | _ -> true
    in
    if ctx = Gmpz && guard_ok then begin
      Typing.unsafe_set ~logic_env tlv_guard ctx;
      Typing.preprocess_term ~use_gmp_opt:false ~ctx ~logic_env bound_term
    end;
    let guard =
      Logic_const.term ~loc
        (TBinOp(op, tlv_guard, bound_term))
        Linteger
    in
    Typing.preprocess_term
      ~use_gmp_opt:false
      ~ctx:Typing.c_int
      ~logic_env guard;
    let guard_exp, _, env = Translate_terms.to_exp ~adata:Assert.no_data kf (Env.push env) guard in
    let break_stmt = Smart_stmt.break ~loc:guard_exp.eloc in
    let guard_blk, env = Env.pop_and_get ~kf
        env
        (Smart_stmt.if_stmt
           ~loc:guard_exp.eloc
           ~cond:guard_exp
           (Cil.mkBlock [ Cil.mkEmptyStmt ~loc () ])
           ~else_blk:(Cil.mkBlock [ break_stmt ]))
        ~global_clear:false
        Env.Middle
    in
    let guard = block_to_stmt guard_blk in
    (* increment the loop counter [x++];
       previous typing ensures that [x++] fits type [ty] *)
    let tlv_one = t_plus_one ~ty:ctx tlv in
    let incr, _, env = Translate_terms.to_exp ~adata:Assert.no_data kf (Env.push env) tlv_one in
    let next_blk, env = Env.pop_and_get ~kf
        env
        (Gmp.assign ~loc:incr.eloc lv_x x incr)
        ~global_clear:false
        Env.Middle
    in
    (* generate the whole loop *)
    let next = block_to_stmt next_blk in
    let guard_for_small_type_opt =
      Bound_variables.get_guard_for_small_type logic_x
    in
    let stmts, env = match guard_for_small_type_opt with
      | Some p when Rte_analysis.needs_rte_guards () ->
        let adata, env = Assert.empty ~loc kf env in
        Typing.preprocess_predicate ~logic_env p;
        let e, adata, env =
          (* Even though p is considered a RTE, it was generated while
             typing the loop, and was already typed at this moment. Thus
             there is no need to type it again *)
          Translate_predicates.to_exp ~adata kf (Env.push env) p
        in
        let stmt, env =
          Assert.runtime_check
            ~adata
            ~pred_kind:Assert
            RTE
            kf
            env
            e
            p
        in
        let b, env = Env.pop_and_get ~kf env stmt ~global_clear:false Env.After in
        let guard_for_small_type = Smart_stmt.block_stmt b in
        guard_for_small_type :: guard :: body @ [ next ], env
      | _ -> guard :: body @ [ next ], env
    in
    let start = block_to_stmt init_blk in
    let stmt = Cil.mkStmt
        ~valid_sid:true
        (Loop(
            [],
            Cil.mkBlock stmts,
            loc,
            None,
            Some break_stmt))
    in
    (* remove logic binding before returning *)
    Env.Logic_binding.remove env logic_x;
    [ start ;  stmt ], env
  | Lvs_let(lv, t) :: lscope_vars' ->
    let ty = Typing.get_typ ~logic_env t in
    let vi_of_lv, exp_of_lv, env = Env.Logic_binding.add ~ty env kf lv in
    let e, _, env = Translate_terms.to_exp ~adata:Assert.no_data kf env t in
    let let_stmt = Gmp.init_set ~loc (Cil.var vi_of_lv) exp_of_lv  e in
    let stmts, env =
      mk_nested_loops ~loc mk_innermost_block kf env lscope_vars'
    in
    (* remove the logic binding now that the block is constructed *)
    Env.Logic_binding.remove env lv;
    (* return *)
    let_stmt :: stmts, env
  | Lvs_formal _ :: _ ->
    Error.not_yet
      "creating nested loops from formal variable of a logic function"
  | Lvs_global _ :: _ ->
    Error.not_yet
      "creating nested loops from global logic variable"
