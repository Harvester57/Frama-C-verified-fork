(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Lattice_bounds.Bottom.Operators

let frama_C_assert state actuals =
  let do_bottom () =
    Self.warning ~current:true ~once:true "Frama_C_assert: false";
    Cvalue.Model.bottom
  in
  match actuals with
  | [arg_exp, arg] ->
    let is_scalar = Ast_types.C.is_scalar arg_exp.Eva_ast.typ in
    let state =
      if not is_scalar then begin
        match Eva_v7_infra.frama_c_assert_verdict ~is_scalar:false `Bottom with
        | `FalseBottom -> do_bottom ()
        | `TypeError | `Unknown | `True ->
          Self.warning ~current:true ~once:true
            "Frama_C_assert: non-scalar argument of type %a (ignored)"
            Printer.pp_typ arg_exp.Eva_ast.typ;
          state
      end
      else if Cvalue.V.is_bottom arg then begin
        match Eva_v7_infra.frama_c_assert_verdict ~is_scalar:true `Bottom with
        | `FalseBottom -> do_bottom ()
        | _ -> state
      end
      else if Cvalue.V.is_zero arg then begin
        match Eva_v7_infra.frama_c_assert_verdict ~is_scalar:true `Zero with
        | `FalseBottom -> do_bottom ()
        | _ -> state
      end
      else if Cvalue.V.contains_zero arg then begin
        let reduced =
          let* valuation = fst (Cvalue_queries.reduce state arg_exp true) in
          let valuation = Cvalue_queries.to_domain_valuation valuation in
          Cvalue_transfer.update valuation state
        in
        let non_bot = match reduced with `Value _ -> true | `Bottom -> false in
        match Eva_v7_infra.frama_c_assert_verdict ~is_scalar:true (`MayZero non_bot), reduced with
        | `Unknown, `Value state ->
          Self.warning ~current:true ~once:true "Frama_C_assert: unknown";
          state
        | _ -> do_bottom ()
      end
      else begin
        match Eva_v7_infra.frama_c_assert_verdict ~is_scalar:true `NonZero with
        | `True ->
          Self.warning ~current:true ~once:true "Frama_C_assert: true";
          state
        | _ -> do_bottom ()
      end
    in
    Builtins.States [ state ]
  | _ -> raise (Builtins.Invalid_nb_of_args 1)

let () = Builtins.register_builtin "Frama_C_assert" frama_C_assert
