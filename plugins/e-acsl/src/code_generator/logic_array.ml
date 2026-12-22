(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types

let c_arith_ty_code_of_typ ty =
  match Ast_types.C.unroll_node ty with
  | TInt ik when not (Cil.isSigned ik) && Cil.bitsSizeOfInt ik <= 32 -> Z.zero
  | TInt ik when Cil.bitsSizeOfInt ik <= 32 -> Z.one
  | TInt _ -> Z.of_int 2
  | _ -> Z.of_int 3

let verified_array_cmp_safe gmp_only ty1 ty2 =
  let c1 = c_arith_ty_code_of_typ ty1 in
  let c2 = c_arith_ty_code_of_typ ty2 in
  Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_array_cmp_safe gmp_only c1 c2

(* Forward references *)

module Translate_utils = struct
  let comparison_to_exp_ref:
    (loc:Fileloc.t ->
     kernel_function ->
     Env.t ->
     Analyses_types.number_ty ->
     binop ->
     exp ->
     exp ->
     ?name:string ->
     term option ->
     exp * Env.t) ref
    = ref @@ fun ~loc:_ _kf _env _ity _binop _e1 _e2 ?name:_ _topt ->
    Extlib.mk_labeled_fun "Logic_array.Translate_utils.comparison_to_exp_ref"

  let comparison_to_exp ~loc kf env ity binop e1 e2 ?name topt =
    !comparison_to_exp_ref ~loc kf env ity binop e1 e2 ?name topt
end

(** Retrieve the length of the [array] expression in a new variable [name] and
    return it as an expression.
    If the length is present in the type then the function directly assigns the
    length to the variable, otherwise it is computed with the formula
    [length = (\block_length(array) - \offset(array)) / sizeof(elem_typ)]. *)
let length_exp ~loc kf env ~name array =
  let elem_typ, array_len =
    match Logic_aggr.get_array_typ_opt (Cil.typeOf array) with
    | None -> Options.fatal "Trying to retrieve the length of a non-array"
    | Some (t, len, _) -> t, len
  in
  try
    let len = Cil.lenOfArray64 array_len in
    (Cil.kinteger64 ~loc len), env
  with Cil.LenOfArray _ ->
    (* helper function *)
    let rtl env name =
      Env.rtl_call_to_new_var
        ~loc
        env
        kf
        None
        (Machine.sizeof_type ())
        name
        [ array ]
    in
    (* block_length(array) *)
    let block_length_exp, env = rtl env "block_length" in
    (* offset(array) *)
    let offset_exp, env = rtl env "offset" in
    (* sizeof(elem_typ) *)
    let sizeof_exp = Cil.new_exp ~loc (SizeOf elem_typ) in
    (* Create var and compute length *)
    let _, len_exp, env =
      Env.new_var
        ~loc
        env
        kf
        None
        ~name
        (Machine.sizeof_type ())
        (fun v _ -> [
             Smart_stmt.assigns
               ~loc
               ~result:(Cil.var v)
               (Misc.make_binop
                  ~loc
                  Div
                  (Misc.make_binop ~loc MinusA block_length_exp offset_exp)
                  sizeof_exp)
           ])
    in
    len_exp, env

let comparison_to_exp ~loc kf env ~name bop array1 array2 =
  (match bop with
   | Eq | Ne -> () (* Ok *)
   | _ ->
     Options.fatal ~current:true "Something else than comparison of equality\
                                  between two arrays.");

  (* The generated code can be the same for [Ne] and [Eq] if we just adjust the
     values for the result.
     [res_value()] returns the initial value for
     the result and [res_flip_value()] returns the flipped value of the result.
     If the arrays have been coerced in ACSL to a different array size, then we
     add a check to see if the coerced size is lesser or equal to then actual
     length of the array.
     The generated code returned by this function is equivalent to:
        int result = res_value();
        size_t len1 = length(array1);
        size_t len2 = length(array2);
        if (len1 == len2) {
            // Here we add check that the coerced length doesn't exceed the
            // actual length of the arrays.
            // Then we compare the content of the arrays, using the coerced
            // length.
            for (int i = 0 ; i < len1 ; ++i) {
                if (array1[i] != array2[i]) {
                    result = res_value(flip);
                    break;
                }
            }
        } else {
            result = res_value(flip);
        }
        result
  *)
  let res_value ?(flip=false) () =
    match flip, bop with
    | false, Eq | true,  Ne -> Cil.one ~loc
    | true,  Eq | false, Ne -> Cil.zero ~loc
    | _ -> assert false
  in

  (* Helper function: call [Env.pop_and_get] with [global_clear] and [where]
     pre-set *)
  let pop_and_get_env env stmt =
    Env.pop_and_get ~kf
      env
      stmt
      ~global_clear:false
      Env.Middle
  in

  (* Create var that will hold the result of the comparison between the
     two arrays *)
  let comparison_vi, comparison_exp, env =
    Env.new_var
      ~loc
      env
      kf
      None
      ~name
      Cil_const.intType
      (fun v _ -> [ Smart_stmt.assigns ~loc ~result:(Cil.var v) (res_value ()) ])
  in

  (* Retrieve the length of the arrays *)
  let len1_exp, env = length_exp ~loc kf env ~name:"length1" array1 in
  let len2_exp, env = length_exp ~loc kf env ~name:"length2" array2 in

  (* Push a new env to declare the variable that will hold the iterator of the
     loop *)
  let env = Env.push env in
  let iter, iter_e, env =
    Env.new_var
      ~loc
      env
      kf
      None
      ~name:"iter"
      (Machine.sizeof_type ())
      (fun _ _ -> [])
  in

  (* Push a new env to do the innermost comparison between two elements of the
     arrays. This env will enable us to also check RTEs *)
  let env = Env.push env in
  (* Create the access to the arrays *)
  let array1_iter_e = Smart_exp.subscript ~loc array1 iter_e in
  let array2_iter_e = Smart_exp.subscript ~loc array2 iter_e in
  (* Create the condition *)
  let cond, env =
    let ty_array1_iter = Cil.typeOf array1_iter_e in
    let ty_array2_iter = Cil.typeOf array2_iter_e in
    let ity =
      let ty1 = Typing.number_ty_of_typ ~post:true ty_array1_iter in
      let ty2 = Typing.number_ty_of_typ ~post:true ty_array2_iter in
      Typing.join ty1 ty2
    in
    let cmp_safe =
      verified_array_cmp_safe
        (Options.Optimisations.Gmp_only.get ())
        ty_array1_iter
        ty_array2_iter
    in
    let array1_iter_e, array2_iter_e, env =
      match ity with
      | Gmpz when cmp_safe ->
        let e1, env =
          if Gmp_types.Z.is_t ty_array1_iter then array1_iter_e, env
          else Gmp.Z.create ~loc ~name:"arr_elt1" None env kf array1_iter_e
        in
        let e2, env =
          if Gmp_types.Z.is_t ty_array2_iter then array2_iter_e, env
          else Gmp.Z.create ~loc ~name:"arr_elt2" None env kf array2_iter_e
        in
        e1, e2, env
      | _ -> array1_iter_e, array2_iter_e, env
    in
    Translate_utils.comparison_to_exp ~loc kf env ity
      ~name:"inner_ne"
      Ne array1_iter_e array2_iter_e None
  in
  (* Create the statement representing the body of the for loop *)
  let body =
    Smart_stmt.if_stmt
      ~loc
      ~cond
      (Cil.mkBlock [
          Smart_stmt.assigns ~loc ~result:(Cil.var comparison_vi) (res_value ~flip:true ());
          Smart_stmt.break ~loc
        ])
  in
  (* Pop the env to build the body of the for loop *)
  let body_blk, env = pop_and_get_env env body in

  (* Create the statement representing the full for loop *)
  let for_loop =
    (Smart_stmt.block_stmt
       (Cil.mkBlock
          (Cil.mkForIncr
             ~iter
             ~first:(Cil.zero ~loc)
             ~stopat:len1_exp
             ~incr:(Cil.one ~loc)
             ~body:[ Smart_stmt.block_stmt body_blk ]
             ()
          )
       )
    )
  in

  (* Create the list of statements that will be in the `then` block of the
     top-level if *)
  let then_stmts = [ for_loop ] in

  (* Add the check for the length before the for loop *)
  let prepend_coercion_check ~name env stmts array len =
    let array_orig = Option.get (Misc.extract_uncoerced_lval array) in
    if (not @@ Rte_analysis.needs_rte_guards ()) || array_orig == array then
      stmts, env
    else
      let len_orig, env =
        length_exp ~loc kf env ~name:(name ^ "_orig") array_orig
      in
      let e = Misc.make_binop ~loc Le len len_orig in
      let p =
        Logic_const.prel
          ~loc
          ~names:["array_coercion"]
          (Rle, Logic_utils.expr_to_term len, Logic_utils.expr_to_term len_orig)
      in
      Typing.preprocess_predicate ~logic_env:(Env.Logic_env.get env) p;
      let adata, env = Assert.empty ~loc kf env in
      let adata = Assert.register ~loc "destination length" len adata in
      let adata = Assert.register ~loc "current length" len_orig adata in
      let stmt, env =
        Assert.runtime_check ~adata ~pred_kind:Assert RTE kf env e p
      in
      stmt :: stmts, env
  in
  let then_stmts, env =
    prepend_coercion_check ~name:"length2" env then_stmts array2 len2_exp
  in
  let then_stmts, env =
    prepend_coercion_check ~name:"length1" env then_stmts array1 len1_exp
  in

  (* Pop the env to build the full then block *)
  let then_blk, env =
    pop_and_get_env env (Smart_stmt.block_stmt (Cil.mkBlock then_stmts))
  in

  (* Create the statement representing the whole generated code *)
  let stmt =
    Smart_stmt.if_stmt
      ~loc
      ~cond:(Misc.make_binop ~loc Eq len1_exp len2_exp)
      then_blk
      ~else_blk:(Cil.mkBlock
                   [ Smart_stmt.assigns
                       ~loc
                       ~result:(Cil.var comparison_vi)
                       (res_value ~flip:true ()) ])
  in
  (* Build the statement in the current env *)
  let env = Env.add_stmt env stmt in

  (* Return the result expression with the result of the comparison *)
  comparison_exp, env
