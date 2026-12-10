(* Dynamic OCaml probe for cil_acsl_glue_v10.patch (#199, #200, #210, #236, #239, #243):
   compiles against frama-c.kernel and frama-c.verified_non_eva_cores, exercising
   both the exact live Rocq functions delegated by the glue and the live patched
   Frama-C kernel APIs (Cil.constFold, Cil.constFoldBinOp, Logic_utils.numeric_coerce,
   Logic_utils.is_same_behavior). *)

open Frama_c_kernel

let is_var name e =
  match e.Cil_types.enode with
  | Cil_types.Lval (Cil_types.Var v, Cil_types.NoOffset) -> v.Cil_types.vname = name
  | _ -> false

let is_int n e =
  match Cil.constFoldToInt e with
  | Some z -> Z.equal z (Z.of_int n)
  | None -> false

let run_probe () =
  Ast.compute ();
  let loc = Kernel.gen_loc in
  let module CC = Frama_c_verified_non_eva_cores.Cil_core_rocq in
  let module AT = Frama_c_verified_non_eva_cores.Acsl_typing_core_rocq in
  let module CT = Frama_c_verified_non_eva_cores.Cil_transform_core_rocq in

  let vx = Cil.makeGlobalVar "x" Cil_const.intType in
  let vy = Cil.makeGlobalVar "y" Cil_const.intType in
  let ex = Cil.evar ~loc vx in
  let ey = Cil.evar ~loc vy in
  let e0 = Cil.kinteger ~loc Cil_types.IInt 0 in
  let e1 = Cil.kinteger ~loc Cil_types.IInt 1 in
  let e2 = Cil.kinteger ~loc Cil_types.IInt 2 in
  let e3 = Cil.kinteger ~loc Cil_types.IInt 3 in
  let e_imax = Cil.kinteger64 ~loc ~kind:Cil_types.IInt (Z.of_string "2147483647") in
  let e_imin = Cil.kinteger64 ~loc ~kind:Cil_types.IInt (Z.of_string "-2147483648") in
  let e_m1 = Cil.kinteger ~loc Cil_types.IInt (-1) in
  let e_31 = Cil.kinteger ~loc Cil_types.IInt 31 in
  let e_32 = Cil.kinteger ~loc Cil_types.IInt 32 in
  let div_xy = Cil.new_exp ~loc (Cil_types.BinOp (Cil_types.Div, ex, ey, Cil_const.intType)) in
  let eq_x1 = Cil.new_exp ~loc (Cil_types.BinOp (Cil_types.Eq, ex, e1, Cil_const.intType)) in

  (* #199: Cil.constFold / constFoldBinOp + Cil_core_rocq.eval_unop / eval_binop *)
  let neg_imin =
    Cil.constFold true (Cil.new_exp ~loc (Cil_types.UnOp (Cil_types.Neg, e_imin, Cil_const.intType)))
  in
  let add_ovf = Cil.constFoldBinOp ~loc true Cil_types.PlusA e_imax e1 Cil_const.intType in
  let div_ovf = Cil.constFoldBinOp ~loc true Cil_types.Div e_imin e_m1 Cil_const.intType in
  let mod_ovf = Cil.constFoldBinOp ~loc true Cil_types.Mod e_imin e_m1 Cil_const.intType in
  let shl_ovf = Cil.constFoldBinOp ~loc true Cil_types.Shiftlt e1 e_31 Cil_const.intType in
  let shl_neg = Cil.constFoldBinOp ~loc true Cil_types.Shiftlt e_m1 e1 Cil_const.intType in
  let add_ok = Cil.constFoldBinOp ~loc true Cil_types.PlusA e2 e3 Cil_const.intType in
  let rocq_199 =
    CC.eval_unop CC.x86_64 CC.ONeg CC.IInt (Z.of_string "-2147483648") = None
    && CC.eval_binop CC.x86_64 CC.OAdd CC.IInt CC.IInt (Z.of_string "2147483647") Z.one = None
    && CC.eval_binop CC.x86_64 CC.ODiv CC.IInt CC.IInt (Z.of_string "-2147483648") Z.minus_one = None
    && CC.eval_binop CC.x86_64 CC.OShl CC.IInt CC.IInt Z.one (Z.of_int 31) = None
    && (match CC.eval_binop CC.x86_64 CC.OAdd CC.IInt CC.IInt (Z.of_int 2) (Z.of_int 3) with
        | Some z -> Z.equal z (Z.of_int 5)
        | None -> false)
  in
  let ok_199 =
    rocq_199
    && (match neg_imin.Cil_types.enode with Cil_types.UnOp (Cil_types.Neg, _, _) -> true | _ -> false)
    && (match add_ovf.Cil_types.enode with Cil_types.BinOp (Cil_types.PlusA, _, _, _) -> true | _ -> false)
    && (match div_ovf.Cil_types.enode with Cil_types.BinOp (Cil_types.Div, _, _, _) -> true | _ -> false)
    && (match mod_ovf.Cil_types.enode with Cil_types.BinOp (Cil_types.Mod, _, _, _) -> true | _ -> false)
    && (match shl_ovf.Cil_types.enode with Cil_types.BinOp (Cil_types.Shiftlt, _, _, _) -> true | _ -> false)
    && (match shl_neg.Cil_types.enode with Cil_types.BinOp (Cil_types.Shiftlt, _, _, _) -> true | _ -> false)
    && is_int 5 add_ok
  in

  (* #200: UB-absorbing folds + Cil_core_rocq.fold_strict / never_ub *)
  let mul_0_div = Cil.constFoldBinOp ~loc true Cil_types.Mult e0 div_xy Cil_const.intType in
  let mul_0_var = Cil.constFoldBinOp ~loc true Cil_types.Mult e0 ex Cil_const.intType in
  let band_0_div = Cil.constFoldBinOp ~loc true Cil_types.BAnd e0 div_xy Cil_const.intType in
  let band_0_var = Cil.constFoldBinOp ~loc true Cil_types.BAnd e0 ex Cil_const.intType in
  let shl_0_var = Cil.constFoldBinOp ~loc true Cil_types.Shiftlt e0 ex Cil_const.intType in
  let shl_0_32 = Cil.constFoldBinOp ~loc true Cil_types.Shiftlt e0 e_32 Cil_const.intType in
  let shl_0_2 = Cil.constFoldBinOp ~loc true Cil_types.Shiftlt e0 e2 Cil_const.intType in
  let rocq_div = CC.EBin (CC.ODiv, CC.EVar (1, CC.IInt), CC.EVar (2, CC.IInt), CC.IInt, CC.IInt) in
  let rocq_200 =
    not (CC.never_ub rocq_div)
    && CC.never_ub (CC.EVar (1, CC.IInt))
    && (match CC.fold_strict CC.x86_64 CC.OMul (CC.EConst (Z.zero, CC.IInt)) rocq_div CC.IInt CC.IInt with
        | CC.EBin (CC.OMul, _, _, _, _) -> true
        | _ -> false)
    && (match CC.fold_strict CC.x86_64 CC.OMul (CC.EConst (Z.zero, CC.IInt)) (CC.EVar (1, CC.IInt)) CC.IInt CC.IInt with
        | CC.EConst (z, _) -> Z.is_zero z
        | _ -> false)
  in
  let ok_200 =
    rocq_200
    && (match mul_0_div.Cil_types.enode with Cil_types.BinOp (Cil_types.Mult, _, _, _) -> true | _ -> false)
    && is_int 0 mul_0_var
    && (match band_0_div.Cil_types.enode with Cil_types.BinOp (Cil_types.BAnd, _, _, _) -> true | _ -> false)
    && is_int 0 band_0_var
    && (match shl_0_var.Cil_types.enode with Cil_types.BinOp (Cil_types.Shiftlt, _, _, _) -> true | _ -> false)
    && (match shl_0_32.Cil_types.enode with Cil_types.BinOp (Cil_types.Shiftlt, _, _, _) -> true | _ -> false)
    && is_int 0 shl_0_2
  in

  (* #210: LAnd/LOr normalization + Cil_core_rocq.fold_bin / conv_ik *)
  let fold_l op a b = Cil.constFoldBinOp ~loc true op a b Cil_const.intType in
  let rocq_210 =
    (match CC.fold_bin CC.x86_64 CC.OLAnd (CC.EConst (Z.of_int 2, CC.IInt)) (CC.EConst (Z.of_int 3, CC.IInt)) CC.IInt CC.IInt with
     | CC.EConst (z, _) -> Z.equal z Z.one
     | _ -> false)
    && Z.equal (CC.conv_ik CC.x86_64 CC.IBool (Z.of_int 7)) Z.one
    && Z.equal (CC.conv_ik CC.x86_64 CC.IBool Z.zero) Z.zero
  in
  let ok_210 =
    rocq_210
    && is_int 1 (fold_l Cil_types.LAnd e2 e3)
    && (match (fold_l Cil_types.LAnd ex e1).Cil_types.enode with
        | Cil_types.BinOp (Cil_types.Ne, a, b, _) -> is_var "x" a && Cil.isZero b
        | _ -> false)
    && (match (fold_l Cil_types.LAnd div_xy e0).Cil_types.enode with
        | Cil_types.BinOp (Cil_types.LAnd, _, _, _) -> true
        | _ -> false)
    && (match (fold_l Cil_types.LOr div_xy e1).Cil_types.enode with
        | Cil_types.BinOp (Cil_types.LOr, _, _, _) -> true
        | _ -> false)
    && is_int 0 (fold_l Cil_types.LAnd e0 div_xy)
    && is_int 1 (fold_l Cil_types.LOr e1 div_xy)
    && (match (fold_l Cil_types.LAnd eq_x1 e1).Cil_types.enode with
        | Cil_types.BinOp (Cil_types.Eq, a, b, _) -> is_var "x" a && is_int 1 b
        | _ -> false)
  in

  (* #236: Logic_utils.numeric_coerce + Acsl_typing_core_rocq.api_numeric_coerce *)
  let dbl_ty = Cil_types.Ctype Cil_const.doubleType in
  let r_inexact : Cil_types.logic_real =
    { r_literal = "0.1"; r_nearest = 0.1; r_lower = 0.1; r_upper = 0.1 }
  in
  let r_exact : Cil_types.logic_real =
    { r_literal = "0.5"; r_nearest = 0.5; r_lower = 0.5; r_upper = 0.5 }
  in
  let t_inexact = Logic_const.term ~loc (Cil_types.TConst (Cil_types.LReal r_inexact)) dbl_ty in
  let t_exact = Logic_const.term ~loc (Cil_types.TConst (Cil_types.LReal r_exact)) dbl_ty in
  let c_inexact = Logic_utils.numeric_coerce Cil_types.Lreal t_inexact in
  let c_exact = Logic_utils.numeric_coerce Cil_types.Lreal t_exact in
  let lr_01 = AT.api_c_literal AT.FDouble Z.one Z.minus_one in
  let lr_05 = AT.api_c_literal AT.FDouble (Z.of_int 5) Z.minus_one in
  let rocq_236 =
    (match AT.api_numeric_coerce AT.ToReal (AT.CTCastF (AT.FDouble, lr_01)) with
     | AT.CTCoerce _ -> true
     | _ -> false)
    && (match AT.api_numeric_coerce AT.ToReal (AT.CTCastF (AT.FDouble, lr_05)) with
        | AT.CTReal _ -> true
        | _ -> false)
  in
  let ok_236 =
    rocq_236
    && (match c_inexact.Cil_types.term_node with Cil_types.TCast (true, Cil_types.Lreal, _) -> true | _ -> false)
    && (match c_exact.Cil_types.term_node with Cil_types.TConst (Cil_types.LReal _) -> true | _ -> false)
  in

  (* #239: Logic_utils.is_same_behavior + Acsl_typing_core_rocq.api_is_same_behavior *)
  let t_x = Logic_const.tvar ~loc (Cil.cvar_to_lvar vx) in
  let it_x = Logic_const.new_identified_term t_x in
  let b_any = Cil.mk_behavior ~name:"default!" ~allocation:Cil_types.FreeAllocAny () in
  let b_frees = Cil.mk_behavior ~name:"default!" ~allocation:(Cil_types.FreeAlloc ([it_x], [])) () in
  let b_frees2 = Cil.mk_behavior ~name:"default!" ~allocation:(Cil_types.FreeAlloc ([it_x], [])) () in
  let rb_any : AT.behavior =
    { b_name = 0; b_assumes = []; b_requires = []; b_post = [];
      b_assigns = AT.WritesAny; b_alloc = AT.AllocAny }
  in
  let rb_frees : AT.behavior =
    { rb_any with b_alloc = AT.Alloc ([0], []) }
  in
  let ok_239 =
    not (AT.api_is_same_behavior rb_any rb_frees)
    && AT.api_is_same_behavior rb_frees rb_frees
    && not (Logic_utils.is_same_behavior b_any b_frees)
    && Logic_utils.is_same_behavior b_frees b_frees2
  in

  (* #243: Cil_transform_core_rocq.api_lower + api_collapse on live conditional types *)
  let lowered_243 =
    CT.api_lower
      [(Z.one, CT.KLong); (Z.of_int 2, CT.KInt); (Z.of_int 3, CT.KUInt)]
      Z.one
      (CT.RCond
         (CT.pVar Z.zero,
          CT.RPure (CT.pVar (Z.of_int 2)),
          CT.RPure (CT.pVar (Z.of_int 3))))
  in
  let ok_243 =
    match lowered_243 with
    | CT.SIf (_, CT.SSet (_, _, CT.PCast (k2, _)), CT.SSet (_, _, CT.PCast (k3, _))) ->
      not (CT.api_collapse CT.KLong k2)
      && not (CT.api_collapse CT.KLong k3)
      && CT.api_collapse CT.KUInt k2
    | _ -> false
  in

  let checks = [
    ("cil_199_overflow_eval", ok_199);
    ("cil_200_absorb_fold_strict", ok_200);
    ("cil_210_logical_fold_bin", ok_210);
    ("acsl_236_numeric_coerce_real", ok_236);
    ("acsl_239_same_behavior_alloc", ok_239);
    ("cilt_243_cond_aset_lower", ok_243);
  ] in
  let failed = List.filter_map (fun (k, ok) -> if ok then None else Some k) checks in
  let sound = failed = [] in
  let obs =
    if sound then Printf.sprintf "%d/%d_ok" (List.length checks) (List.length checks)
    else "failed:" ^ String.concat "," failed
  in
  let line =
    Printf.sprintf "{\"id\": \"v10_cil_acsl_glue_probe\", \"observed\": \"%s\", \"sound\": %b}\n"
      (String.escaped obs) sound
  in
  match Sys.getenv_opt "CIL_ACSL_PROBE_OUT" with
  | None -> print_string line
  | Some path ->
    let oc = open_out path in
    output_string oc line;
    close_out oc

let () = Boot.Main.extend run_probe
