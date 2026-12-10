(* OCaml API probe for EvaInfra_core live defects (#141, #142, #144, #145,
   #148, #149, #150) executed via:
   V7_INFRA_STAGE=<stage> frama-c -no-unicode -kernel-verbose 0 -load-module ./v7_infra_probe.cmxs <args>
*)
open Frama_c_kernel
open Cil_types
module EA = Eva__Eva_ast
module ET = Eva__Eval_typ
module ER = Eva__Eva_results
module Res = Eva__Results
module RS = Eva__Red_statuses

let stage = try Sys.getenv "V7_INFRA_STAGE" with Not_found -> ""

let run () =
  match stage with
  | "141" ->
    let one = EA.Build.one in
    let int_ptr = Cil_const.mk_tptr Cil_const.intType in
    let e42 = EA.Build.cast int_ptr (EA.Build.int 42) in
    let land_e = EA.mk_exp (BinOp (LAnd, one, e42, Cil_const.intType)) in
    let folded = EA.const_fold land_e in
    let to_i = EA.fold_to_integer land_e in
    let land_val = match to_i with Some z -> Z.to_string z | None -> "None" in
    let land_typ_ok = Cil_datatype.Typ.equal folded.typ Cil_const.intType in
    let big = Z.(add (add (shift_left one 54) (shift_left one 30)) one) in
    let e_big = EA.Build.integer ~ikind:ILongLong big in
    let e_cast = EA.Build.cast Cil_const.floatType e_big in
    let folded_f = EA.const_fold e_cast in
    let fbits =
      match folded_f.node with
      | Const (CReal (f, _, _)) -> Int32.to_string (Int32.bits_of_float f)
      | _ -> "NON_CONST"
    in
    Format.printf "V7_141 LAND_VAL=%s LAND_TYP_INT=%b FBITS=%s@."
      land_val land_typ_ok fbits

  | "141_ctrl" ->
    let e1 = EA.Build.int 20 in
    let e2 = EA.Build.int 22 in
    let add_e = EA.mk_exp (BinOp (PlusA, e1, e2, Cil_const.intType)) in
    let to_i = EA.fold_to_integer add_e in
    let add_val = match to_i with Some z -> Z.to_string z | None -> "None" in
    let e_small = EA.Build.integer ~ikind:ILongLong (Z.of_int 42) in
    let e_cast = EA.Build.cast Cil_const.floatType e_small in
    let folded_f = EA.const_fold e_cast in
    let fbits =
      match folded_f.node with
      | Const (CReal (f, _, _)) -> Int32.to_string (Int32.bits_of_float f)
      | _ -> "NON_CONST"
    in
    Format.printf "V7_141_CTRL ADD_VAL=%s FBITS=%s@." add_val fbits

  | "142" ->
    let vi = Globals.Vars.find_from_astinfo "ts_glob" Global in
    let ci =
      match Ast_types.C.unroll_node vi.vtype with
      | TComp ci -> ci
      | _ -> assert false
    in
    let fi = List.hd (Option.get ci.cfields) in
    let lv = EA.Build.var vi in
    let field_ok =
      try ignore (EA.Build.field lv fi); true
      with Assert_failure _ -> false
    in
    let qvi = Globals.Vars.find_from_astinfo "cx_glob" Global in
    let qlv = EA.Build.var qvi in
    let e_mk = EA.mk_exp (Lval qlv) in
    let e_bl = EA.Build.lval qlv in
    let qual_ok = Cil_datatype.Typ.equal e_mk.typ e_bl.typ in
    Format.printf "V7_142 FIELD_OK=%b QUAL_OK=%b@." field_ok qual_ok

  | "142_ctrl" ->
    let vi = Globals.Vars.find_from_astinfo "plain_glob" Global in
    let ci =
      match Ast_types.C.unroll_node vi.vtype with
      | TComp ci -> ci
      | _ -> assert false
    in
    let fi = List.hd (Option.get ci.cfields) in
    let lv = EA.Build.var vi in
    let field_ok =
      try ignore (EA.Build.field lv fi); true
      with Assert_failure _ -> false
    in
    Format.printf "V7_142_CTRL FIELD_OK=%b@." field_ok

  | "144_api" ->
    let lo_ok =
      try ignore (ET.range_lower_bound { i_bits = 0; i_signed = true }); true
      with Invalid_argument _ -> false
    in
    let cf_ok =
      try ignore (ET.compatible_functions Cil_const.voidType ~args:[] []); true
      with Assert_failure _ -> false
    in
    Format.printf "V7_144_API LO_OK=%b CF_OK=%b@." lo_ok cf_ok

  | "144_ctrl" ->
    let lo = ET.range_lower_bound { i_bits = 8; i_signed = true } in
    let hi = ET.range_upper_bound { i_bits = 8; i_signed = true } in
    Format.printf "V7_144_CTRL LO=%s HI=%s@." (Z.to_string lo) (Z.to_string hi)

  | "145" ->
    ER.set_initial_state Cvalue.Model.top;
    let ok =
      try Eva__Analysis.compute (); true
      with Abstract_interp.Error_Top -> false
    in
    Format.printf "V7_145 WIDEN_TOP_OK=%b@." ok

  | "145_ctrl" ->
    let ok =
      try Eva__Analysis.compute (); true
      with Abstract_interp.Error_Top -> false
    in
    Format.printf "V7_145_CTRL OK=%b@." ok

  | "148" ->
    Eva__Analysis.compute ();
    let read_annot_status () =
      let found = ref "NONE" in
      Property_status.iter (fun ip ->
          match ip with
          | Property.IPCodeAnnot _ ->
            let s =
              match Property_status.Feedback.get ip with
              | Valid -> "Valid"
              | Valid_but_dead -> "Valid_but_dead"
              | Unknown | Unknown_but_dead -> "Unknown"
              | Invalid | Invalid_but_dead -> "Invalid"
              | _ -> "Other"
            in
            found := s
          | _ -> ());
      !found
    in
    let before_st = read_annot_status () in
    let r = ER.get_results () in
    ER.set_results r;
    let after_st = read_annot_status () in
    Format.printf "V7_148 BEFORE=%s AFTER=%s@." before_st after_st

  | "148_ctrl" ->
    Eva__Analysis.compute ();
    let r = ER.get_results () in
    ER.set_results r;
    let found = ref "NONE" in
    Property_status.iter (fun ip ->
        match ip with
        | Property.IPCodeAnnot _ ->
          let s =
            match Property_status.Feedback.get ip with
            | Valid -> "Valid"
            | Valid_but_dead -> "Valid_but_dead"
            | _ -> "Other"
          in
          found := s
        | _ -> ());
    Format.printf "V7_148_CTRL AFTER=%s@." !found

  | "149_res" ->
    Eva__Analysis.compute ();
    let main_kf = Globals.Functions.find_by_name "main" in
    let ret_stmt = Kernel_function.find_return main_kf in
    let loc = Current_loc.get () in
    let div0 =
      Cil.new_exp ~loc (BinOp (Div, Cil.one ~loc, Cil.zero ~loc, Cil_const.intType))
    in
    let ev = Res.(before ret_stmt |> eval_exp div0) in
    let eval_bot = Res.is_bottom ev in
    let cv_empty = Res.(in_cvalue_state Cvalue.Model.empty_map |> is_empty) in
    let by_cs_ok =
      try ignore (Res.(in_cvalue_state Cvalue.Model.empty_map |> by_callstack)); true
      with Assert_failure _ -> false
    in
    Format.printf "V7_149_RES EVAL_BOT=%b CV_EMPTY=%b BY_CS_OK=%b@."
      eval_bot cv_empty by_cs_ok

  | "149_nores" ->
    Eva__Analysis.compute ();
    let main_kf = Globals.Functions.find_by_name "main" in
    let ret_stmt = Kernel_function.find_return main_kf in
    let top_empty = Res.(before ret_stmt |> is_empty) in
    let plain_top =
      match Res.(before ret_stmt |> get_cvalue_model_result) with
      | Error Res.Top -> true
      | _ -> false
    in
    let filt_top =
      match Res.(before ret_stmt |> filter_callstack (fun _ -> true) |> get_cvalue_model_result) with
      | Error Res.Top -> true
      | _ -> false
    in
    Format.printf "V7_149_NORES TOP_EMPTY=%b PLAIN_TOP=%b FILT_TOP=%b@."
      top_empty plain_top filt_top

  | "149_callee" ->
    Eva__Analysis.compute ();
    let main_kf = Globals.Functions.find_by_name "main" in
    let fdec = Kernel_function.get_definition main_kf in
    let callees =
      List.concat_map
        (fun s ->
           match s.skind with
           | Instr (Call _) -> List.map Kernel_function.get_name (Res.callee s)
           | _ -> [])
        fdec.sallstmts
    in
    Format.printf "V7_149_CALLEE COUNT=%d NAMES=%s@."
      (List.length callees) (String.concat "," callees)

  | "150_kglobal" ->
    Eva__Analysis.compute ();
    let invalid_unmarked = ref 0 in
    let invalid_marked = ref 0 in
    Property_status.iter (fun ip ->
        match ip with
        | Property.IPCodeAnnot _ ->
          let fb = Property_status.Feedback.get ip in
          if fb = Invalid || fb = Invalid_under_hyp then
            if RS.is_red ip then incr invalid_marked else incr invalid_unmarked
        | _ -> ());
    Format.printf "V7_150_KGLOBAL MARKED=%d UNMARKED=%d@."
      !invalid_marked !invalid_unmarked

  | _ -> ()

let () = Boot.Main.extend run
