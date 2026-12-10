open Frama_c_kernel
open Cil_types

let build_exn_ast () =
  let file = Ast.get () in
  let make_throw_int loc =
    Cil.mkStmt (Throw (Some (Cil.integer ~loc 1, Cil_const.intType), loc))
  in
  let make_rethrow loc = Cil.mkStmt (Throw (None, loc)) in
  let ret_zero loc = Cil.mkStmt (Return (Some (Cil.zero ~loc), loc)) in
  List.iter
    (fun g ->
      match g with
      | GFun (fd, loc) when fd.svar.vname = "test_exn_bug" ->
        let e_vi = Cil.makeLocalVar fd "e" Cil_const.intType in
        let inner_try =
          Cil.mkStmt
            (TryCatch
               ( Cil.mkBlock [ make_throw_int loc ],
                 [ (Catch_all, Cil.mkBlock [ make_rethrow loc ]) ],
                 loc ))
        in
        let outer_try =
          Cil.mkStmt
            (TryCatch
               ( Cil.mkBlock [ inner_try ],
                 [ (Catch_exn (e_vi, []), Cil.mkBlock []) ],
                 loc ))
        in
        fd.sbody.bstmts <- [ outer_try; ret_zero loc ];
        Oneret.oneret fd;
        Kernel.RemoveExn.on ();
        Exn_flow.remove_exn file;
        Format.printf "=== EXN_BUG_LOWERED ===@.%a@." Printer.pp_block fd.sbody
      | GFun (fd, loc) when fd.svar.vname = "test_exn_ctl" ->
        let e_vi = Cil.makeLocalVar fd "e" Cil_const.intType in
        let single_try =
          Cil.mkStmt
            (TryCatch
               ( Cil.mkBlock [ make_throw_int loc ],
                 [ (Catch_exn (e_vi, []), Cil.mkBlock []) ],
                 loc ))
        in
        fd.sbody.bstmts <- [ single_try; ret_zero loc ];
        Oneret.oneret fd;
        Kernel.RemoveExn.on ();
        Exn_flow.remove_exn file;
        Format.printf "=== EXN_CTL_LOWERED ===@.%a@." Printer.pp_block fd.sbody
      | _ -> ())
    file.globals

let () = Boot.Main.extend build_exn_ast
