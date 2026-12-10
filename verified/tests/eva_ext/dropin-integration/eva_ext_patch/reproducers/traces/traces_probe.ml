open Frama_c_kernel

let () =
  Boot.Main.extend (fun () ->
    let module TD = Eva__Traces_domain in
    let module D = TD.D in
    let kf = Globals.Functions.find_by_name "main" in
    let fundec = Kernel_function.get_definition kf in
    let vars = fundec.Cil_types.slocals in
    let v1, v2, v3 =
      match vars with
      | a :: b :: c :: _ -> (a, b, c)
      | _ -> failwith "dummy_ast.c needs >= 3 locals"
    in
    let loops =
      List.filter (fun s -> match s.Cil_types.skind with Cil_types.Loop _ -> true | _ -> false)
        fundec.Cil_types.sallstmts
    in
    let stmt1 = List.nth loops 0 in
    let stmt2 = List.nth loops 1 in
    (* #73: is_included empty top *)
    let emp = D.empty () in
    let s_init = D.enter_scope (Eva__Abstract_domain.Local kf) [v1] emp in
    let r73 = D.is_included emp D.top && D.is_included s_init D.top in
    Printf.printf "PROBE_73_IS_INCL_TOP=%b\n%!" r73;
    (* #74: UnrollLoop <= OpenLoop must be false *)
    Eva__Parameters.TracesUnrollLoop.set true;
    let s0 = D.enter_scope (Eva__Abstract_domain.Local kf) [v1] (D.empty ()) in
    let u_ent = D.enter_loop stmt1 s0 in
    let o_ent = D.widen kf stmt1 u_ent u_ent in
    let o_body = D.enter_scope (Eva__Abstract_domain.Local kf) [v2] o_ent in
    let r74_incl = D.is_included u_ent o_body in
    Printf.printf "PROBE_74_UNROLL_OPEN_INCL=%b\n%!" r74_incl;
    (* #78: leave_loop on empty OpenLoop must not raise Not_found *)
    Eva__Parameters.TracesUnrollLoop.set false;
    let l0 = D.enter_scope (Eva__Abstract_domain.Local kf) [v1] (D.empty ()) in
    let r78 =
      try
        let entered = D.enter_loop stmt1 l0 in
        ignore (D.leave_loop stmt1 entered);
        "OK"
      with exn -> "CRASH:" ^ Printexc.to_string exn
    in
    Printf.printf "PROBE_78_EMPTY_EXIT=%s\n%!" r78;
    (* #79: enter_loop / incr_loop_counter / leave_loop / widen on Top and Base must not crash *)
    Eva__Parameters.TracesUnrollLoop.set true;
    let r79 =
      try
        let e_top = D.enter_loop stmt1 D.top in
        if not (D.equal e_top D.top) then failwith "enter_loop top not top";
        ignore (D.incr_loop_counter stmt1 D.top);
        ignore (D.leave_loop stmt1 D.top);
        ignore (D.widen kf stmt1 D.top D.top);
        ignore (D.widen kf stmt1 l0 l0);
        let u_s1 = D.enter_loop stmt1 l0 in
        ignore (D.widen kf stmt2 u_s1 u_s1);
        "OK"
      with exn -> "CRASH:" ^ Printexc.to_string exn
    in
    Printf.printf "PROBE_79_TOP_LOOP_OPS=%s\n%!" r79;
    ignore v3)
