(* Dynamic runtime verification probe for the 7 RTE (#192--#195) and WP
   tactical (#231--#233) live-data Rocq glue upgrades in glue_v10_patch,
   compiling directly against Frama_c_verified_non_eva_cores. *)

module RT = Frama_c_verified_non_eva_cores.Rte_core_rocq
module WV = Frama_c_verified_non_eva_cores.Wp_vc_core_rocq

let check name cond =
  if not cond then failwith ("rte_wp_glue_probe failed on " ^ name)

let f64_of_float f =
  let z = Z.of_int64 (Int64.bits_of_float f) in
  let u = if Z.sign z < 0 then Z.add z (Z.shift_left Z.one 64) else z in
  RT.api_f64_of_bits u

let f32_of_float f =
  let z = Z.of_int32 (Int32.bits_of_float f) in
  let u = if Z.sign z < 0 then Z.add z (Z.shift_left Z.one 32) else z in
  RT.api_f32_of_bits u

let mk_var id ty =
  { RT.vid = Z.of_int id;
    RT.vtype = ty;
    RT.vglob = false;
    RT.vformal = false;
    RT.vtemp = false;
    RT.vaddrof = false }

let has_f2i alarms =
  List.exists (function (RT.AFloatToInt _, _) -> true | _ -> false) alarms

let has_mem_access alarms =
  List.exists (function (RT.AMemAccess _, _) -> true | _ -> false) alarms

let () =
  let fl_rt = { RT.api_flags_default with RT.f_remove_trivial = true; RT.f_float_to_int = true } in
  let fl_all = { RT.api_flags_default with RT.f_remove_trivial = false; RT.f_float_to_int = true } in
  let d_exp = RT.ELval (RT.LV (RT.LVar (mk_var 1 (RT.TFloat RT.FDouble)), RT.ONo)) in

  (* #192: typedef float_to_int via api_cast_node + api_f2i *)
  let td_int = RT.TNamed (RT.NOther (Z.of_int 192), RT.TInt RT.IInt) in
  let c192 = RT.api_cast_node fl_all td_int d_exp in
  check "#192_cast_node_typedef" (has_f2i c192 && List.length c192 = 2);
  let f192 = RT.api_f2i fl_rt td_int d_exp in
  let f192_up = RT.api_f2i_upstream fl_rt td_int d_exp in
  check "#192_f2i_typedef_vs_upstream" (List.length f192 = 2 && f192_up = []);
  let f192_safe = RT.api_f2i fl_rt td_int (RT.EFConst64 (f64_of_float 1.5)) in
  check "#192_f2i_safe_const" (f192_safe = []);
  let f192_ovf = RT.api_f2i fl_rt td_int (RT.EFConst64 (f64_of_float 1.5e255)) in
  check "#192_f2i_overflow_const"
    (match f192_ovf with
     | [ (RT.AFloatToInt (_, b, RT.Upper), true) ] -> Z.equal b (Z.of_string "2147483647")
     | _ -> false);
  check "#192_cast_void_neg" (not (has_f2i (RT.api_cast_node fl_all RT.TVoid d_exp)));

  (* #193: TEnum float_to_int via api_cast_node + api_f2i *)
  let enum_u32 = RT.TEnum RT.IUInt in
  let td_enum = RT.TNamed (RT.NOther (Z.of_int 193), RT.TEnum RT.IInt) in
  check "#193_cast_node_enum" (has_f2i (RT.api_cast_node fl_all enum_u32 d_exp));
  check "#193_cast_node_typedef_enum" (has_f2i (RT.api_cast_node fl_all td_enum d_exp));
  let f193 = RT.api_f2i fl_rt enum_u32 d_exp in
  let f193_up = RT.api_f2i_upstream fl_rt enum_u32 d_exp in
  check "#193_f2i_enum_vs_upstream"
    (f193_up = []
     && match f193 with
        | [ (RT.AFloatToInt (_, hi, RT.Upper), false);
            (RT.AFloatToInt (_, lo, RT.Lower), false) ] ->
          Z.equal hi (Z.of_string "4294967295") && Z.equal lo Z.zero
        | _ -> false);
  check "#193_f2i_enum_in_range"
    (RT.api_f2i fl_rt enum_u32 (RT.EFConst64 (f64_of_float 42.0)) = []);
  check "#193_f2i_enum_neg_oob"
    (match RT.api_f2i fl_rt enum_u32 (RT.EFConst64 (f64_of_float (-1.5))) with
     | [ (RT.AFloatToInt (_, lo, RT.Lower), true) ] -> Z.equal lo Z.zero
     | _ -> false);

  (* #194: Float_to_int rounded predicate via api_create_pred *)
  let a_f32 = RT.ELval (RT.LV (RT.LVar (mk_var 2 (RT.TFloat RT.FFloat)), RT.ONo)) in
  let sum_f32 =
    RT.EBinOp (RT.PlusA, a_f32, RT.EFConst32 (f32_of_float 64.0), RT.TFloat RT.FFloat)
  in
  let p194_hi = RT.api_create_pred (RT.AFloatToInt (sum_f32, Z.of_string "2147483647", RT.Upper)) in
  let p194_hi_up =
    RT.api_create_pred_upstream (RT.AFloatToInt (sum_f32, Z.of_string "2147483647", RT.Upper))
  in
  check "#194_create_pred_upper_tmc"
    (match p194_hi, p194_hi_up with
     | RT.PRel (RT.RLt, RT.TmC _, RT.TmZ z1), RT.PRel (RT.RLt, RT.TmMath _, RT.TmZ z2) ->
       Z.equal z1 (Z.of_string "2147483648") && Z.equal z2 (Z.of_string "2147483648")
     | _ -> false);
  let p194_lo =
    RT.api_create_pred (RT.AFloatToInt (sum_f32, Z.of_string "-2147483648", RT.Lower))
  in
  check "#194_create_pred_lower_tmc"
    (match p194_lo with
     | RT.PRel (RT.RLt, RT.TmZ z, RT.TmC _) -> Z.equal z (Z.of_string "-2147483649")
     | _ -> false);

  (* #195: zero-length array mem_access fallback via api_lval_assertion *)
  let idx_e = RT.ELval (RT.LV (RT.LVar (mk_var 3 (RT.TInt RT.IInt)), RT.ONo)) in
  let struct_var = mk_var 4 (RT.TComp (true, Z.of_int 4, Z.of_int 4)) in
  let lv_zero =
    RT.LV
      (RT.LVar struct_var,
       RT.OField (RT.TArray (RT.TInt RT.IInt, Some Z.zero), Z.of_int 4, RT.OIndex (idx_e, RT.ONo)))
  in
  let lv_sized =
    RT.LV
      (RT.LVar struct_var,
       RT.OField (RT.TArray (RT.TInt RT.IInt, Some (Z.of_int 4)), Z.of_int 4, RT.OIndex (idx_e, RT.ONo)))
  in
  let lv_flex =
    RT.LV
      (RT.LVar struct_var,
       RT.OField (RT.TArray (RT.TInt RT.IInt, None), Z.of_int 4, RT.OIndex (idx_e, RT.ONo)))
  in
  let fl_safe = { RT.api_flags_default with RT.f_safe_arrays = true } in
  let fl_unsafe = { RT.api_flags_default with RT.f_safe_arrays = false } in
  check "#195_zero_len_mem_access"
    (has_mem_access (RT.api_lval_assertion fl_safe lv_zero)
     && not (has_mem_access (RT.api_lval_assertion_upstream fl_safe lv_zero)));
  check "#195_sized_safe_no_mem_access"
    (not (has_mem_access (RT.api_lval_assertion fl_safe lv_sized)));
  check "#195_sized_unsafe_mem_access"
    (has_mem_access (RT.api_lval_assertion fl_unsafe lv_sized));
  check "#195_flex_mem_access"
    (has_mem_access (RT.api_lval_assertion fl_safe lv_flex));

  (* #231: TacCompute ITE split via api_tac_compute_ite *)
  let tc, ta, tb, tg = WV.LVar 0, WV.LVar 1, WV.LVar 2, WV.LVar 3 in
  let sq231 = { WV.hyps = WV.SNil; WV.goal = WV.FCmp (WV.REq, WV.LIte (tc, ta, tb), tg) } in
  check "#231_compute_ite_verified"
    (match WV.api_tac_compute_ite tc ta tb sq231 with
     | Some
         [ { WV.hyps = WV.SCons (WV.Have (WV.FCmp (WV.RNe, WV.LVar 0, WV.LCst z1)), WV.SNil);
             WV.goal = WV.FCmp (WV.REq, WV.LVar 1, WV.LVar 3) };
           { WV.hyps = WV.SCons (WV.Have (WV.FCmp (WV.REq, WV.LVar 0, WV.LCst z2)), WV.SNil);
             WV.goal = WV.FCmp (WV.REq, WV.LVar 2, WV.LVar 3) } ] ->
       Z.equal z1 Z.zero && Z.equal z2 Z.zero
     | _ -> false);
  let g231 = WV.api_genv_of_list [ Z.zero; Z.zero; Z.one; Z.zero ] in
  let sq231_witness =
    { WV.hyps = WV.SNil; WV.goal = WV.FCmp (WV.REq, WV.LIte (tc, tc, tb), tc) }
  in
  check "#231_compute_ite_refutes_upstream"
    (not (WV.api_refuted_at (WV.api_tac_compute_ite tc tc tb sq231_witness) g231 sq231_witness)
     && WV.api_refuted_at (WV.api_tac_compute_ite_upstream tc tc tb sq231_witness) g231 sq231_witness);
  check "#231_compute_ite_unclosed_none"
    (WV.api_tac_compute_ite (WV.LBnd 0) ta tb sq231 = None);

  (* #232: TacSplit XOR goal via api_tac_split *)
  let ax = WV.FCmp (WV.RNe, WV.LVar 0, WV.LCst Z.zero) in
  let ay = WV.FCmp (WV.RNe, WV.LVar 1, WV.LCst Z.zero) in
  let sq232 = { WV.hyps = WV.SNil; WV.goal = WV.FXor (ax, ay) } in
  check "#232_split_xor_three_subgoals"
    (match WV.api_tac_split sq232 with
     | Some [ s1; s2; s3 ] ->
       s1.WV.goal = WV.FOr (ax, ay)
       && s2.WV.goal = WV.FImp (ax, WV.FNot ay)
       && s3.WV.goal = WV.FImp (ay, WV.FNot ax)
     | _ -> false);
  let g232 = WV.api_genv_of_list [ Z.zero; Z.zero ] in
  check "#232_split_xor_refutes_upstream"
    (not (WV.api_refuted_at (WV.api_tac_split sq232) g232 sq232)
     && WV.api_refuted_at (WV.api_tac_split_upstream sq232) g232 sq232);
  check "#232_split_non_applicable"
    (WV.api_tac_split { WV.hyps = WV.SNil; WV.goal = WV.FTrue } = None);

  (* #233: WpTac CNF XOR via api_tac_nf_xor *)
  let sq233 = { WV.hyps = WV.SNil; WV.goal = WV.FXor (ax, ay) } in
  check "#233_nf_xor_two_clauses"
    (match WV.api_tac_nf_xor sq233 with
     | Some [ s1; s2 ] ->
       s1.WV.goal = WV.FOr (ax, ay)
       && s2.WV.goal = WV.FOr (WV.FNot ax, WV.FNot ay)
     | _ -> false);
  let g233 = WV.api_genv_of_list [ Z.one; Z.one ] in
  check "#233_nf_xor_refutes_upstream"
    (not (WV.api_refuted_at (WV.api_tac_nf_xor sq233) g233 sq233)
     && WV.api_refuted_at (WV.api_tac_nf_xor_upstream sq233) g233 sq233);
  check "#233_nf_xor_non_applicable"
    (WV.api_tac_nf_xor { WV.hyps = WV.SNil; WV.goal = WV.FFalse } = None);

  print_endline "RTE_WP_GLUE_7_OF_7=OK"
