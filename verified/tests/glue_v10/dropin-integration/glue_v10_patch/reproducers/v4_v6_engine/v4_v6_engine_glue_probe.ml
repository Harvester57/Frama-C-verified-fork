(* Dynamic runtime verification probe for the v4/v6/engine Rocq upgrades in
   glue_v10_patch (#339, #212, #316, #412, #34, #48), compiling directly
   against Frama_c_verified_v4_cores, Frama_c_verified_v6_cores, and
   Frama_c_verified_engine_cores. *)

module PC = Frama_c_verified_v4_cores.Parser_core_rocq
module KS = Frama_c_verified_v4_cores.Kernel_spec_core_rocq
module FPS = Frama_c_verified_v4_cores.From_pdg_slicing_core_rocq
module KSA = Frama_c_verified_v6_cores.Kernel_stdlib_aux_core_rocq
module TC = Frama_c_verified_engine_cores.Taint_core_rocq

let check name cond =
  if not cond then failwith ("v4_v6_engine_glue_probe failed on " ^ name)

let () =
  (* #339: Parser_core pop_lex_state pops exactly ONE frame (previously two) *)
  check "#339_pop_one_frame"
    (PC.pop_lex_state [ PC.STNormal; PC.STTest; PC.STNormal ]
     = [ PC.STTest; PC.STNormal ]);
  check "#339_pop_singleton"
    (PC.pop_lex_state [ PC.STTest ] = [ PC.STNormal ]);
  check "#339_pop_empty"
    (PC.pop_lex_state [] = [ PC.STNormal ]);
  check "#339_step_rparen_keeps_sttest"
    (let (st', tok'), hdr' =
       PC.step_state_verified [ PC.STNormal; PC.STTest; PC.STNormal ] PC.ATokRParen
     in
     st' = [ PC.STTest; PC.STNormal ] && tok' = PC.ATokRParen && not hdr');
  check "#339_nested_parens_in_ternary"
    (let st_end, toks =
       PC.api_lex_acsl_stream_with_state
         [ PC.ATokIdent (Z.of_int 1);
           PC.ATokQMark;
           PC.ATokLParen;
           PC.ATokIdent (Z.of_int 2);
           PC.ATokRParen;
           PC.ATokColon;
           PC.ATokIdent (Z.of_int 3);
           PC.ATokSemi ]
     in
     st_end = [ PC.STNormal ]
     && List.mem PC.ATokColon2 toks
     && not (List.mem PC.ATokColon toks));

  (* #212: KernelSpec_core >64-node cyclic graph consolidation (100 nodes) *)
  let n_cyc = 100 in
  let db =
    List.init n_cyc (fun i ->
        let pid = Z.of_int (i + 1) in
        let next_pid = Z.of_int (((i + 1) mod n_cyc) + 1) in
        { KS.pe_id = pid;
          pe_kind = KS.KNormal;
          pe_ems =
            [ { KS.em_emitter = Z.one;
                em_status = KS.ETrue;
                em_hyps = [ next_pid ] } ] })
  in
  let res212 = KS.api_consolidate db Z.one in
  check "#212_100_node_cycle_valid_under_hyp" (res212 = KS.CValidUnderHyp);

  (* #316: FromPdgSlicing_core >500-stmt CFG (600 stmts + nested loop entry) *)
  let n_stmts = 600 in
  let nodes = List.init n_stmts (fun i -> Z.of_int (i + 1)) in
  let chain_edges =
    List.init (n_stmts - 1) (fun i -> (Z.of_int (i + 1), Z.of_int (i + 2)))
  in
  (* Outer loop at 50..590, inner loop at 100..200 with back edges *)
  let cfg_edges =
    (Z.of_int 590, Z.of_int 50)
    :: (Z.of_int 200, Z.of_int 100)
    :: chain_edges
  in
  let cfg = { FPS.cfg_nodes = nodes; cfg_exit = Z.of_int n_stmts; cfg_edges } in
  let preds_50 = FPS.api_cfg_preds cfg (Z.of_int 50) in
  let preds_100 = FPS.api_cfg_preds cfg (Z.of_int 100) in
  check "#316_600_stmt_outer_loop_entry_and_back"
    (List.exists (Z.equal (Z.of_int 49)) preds_50
     && List.exists (Z.equal (Z.of_int 590)) preds_50);
  check "#316_600_stmt_inner_loop_entry_and_back"
    (List.exists (Z.equal (Z.of_int 99)) preds_100
     && List.exists (Z.equal (Z.of_int 200)) preds_100);

  (* #412: KernelStdlibAux_core symbolic ACSL formula-plan builders *)
  check "#412_printf_plan_pnone"
    (KSA.api_var_printf_s_precond_plan KSA.PNone = KSA.VPlanValidReadString);
  check "#412_printf_plan_neg_const"
    (KSA.api_var_printf_s_precond_plan (KSA.PInt (Z.of_int (-1)))
     = KSA.VPlanValidReadString);
  check "#412_printf_plan_pos_const"
    (KSA.api_var_printf_s_precond_plan (KSA.PInt (Z.of_int 4))
     = KSA.VPlanValidReadNStringConst (Z.of_int 4));
  check "#412_printf_plan_pstar"
    (KSA.api_var_printf_s_precond_plan KSA.PStar
     = KSA.VPlanAnd
         (KSA.VPlanOr (KSA.VPlanPrecLtZero, KSA.VPlanValidReadNStringDyn),
          KSA.VPlanOr (KSA.VPlanPrecGeZero, KSA.VPlanValidReadString)));
  check "#412_scanf_plan_guarded"
    (KSA.api_var_scanf_init_plan true false false Z.zero
     = (Some (KSA.VPlanOr (KSA.VPlanResLe Z.zero, KSA.VPlanInitialized)), Z.one));
  check "#412_scanf_plan_pct_n_excluded"
    (KSA.api_var_scanf_init_plan true false true Z.one = (None, Z.one));
  check "#412_scanf_plan_non_scanf"
    (KSA.api_var_scanf_init_plan false false false Z.zero
     = (Some KSA.VPlanInitialized, Z.zero));

  (* #34 & #48: Taint_core cache-key extension + conservative Not_found merge *)
  let ext_bases = TC.api_memexec_extend_bases [] [ Z.one ] in
  check "#34_extend_bases_includes_logic_written"
    (List.exists (Z.equal Z.one) ext_bases);
  let hc : TC.taint_hc_hooks =
    { TC.thc_intern_tz = Fun.id;
      thc_fast_eq_tz = ( == );
      thc_val_eq_itv = ( = );
      thc_intern_ss = Fun.id;
      thc_fast_eq_ss = ( == );
      thc_intern_mt = Fun.id;
      thc_fast_eq_mt = ( == );
      thc_val_eq_ts = ( = ) }
  in
  let z_lo =
    TC.api_tz_add_hc hc Z.one (TC.IItvList [ (Z.zero, Z.of_int 31) ]) TC.api_z_bottom
  in
  let z_hi =
    TC.api_tz_add_hc hc Z.one (TC.IItvList [ (Z.of_int 32, Z.of_int 63) ]) TC.api_z_bottom
  in
  let cur_in =
    TC.api_mt_acsl_taint_hc hc [ Z.zero ] TC.ATDirect z_lo TC.api_mt_empty
  in
  let prev_in = TC.api_mt_empty in
  let prev_out =
    TC.api_mt_acsl_taint_hc hc [ Z.zero ] TC.ATDirect z_hi TC.api_mt_empty
  in
  let zone_has_bit tz base bit =
    match TC.api_tz_to_list tz with
    | None -> true
    | Some entries ->
      List.exists
        (fun (b, itv) ->
          Z.equal b base
          &&
          match itv with
          | TC.IItvBot -> false
          | TC.IItvTop -> true
          | TC.IItvList spans ->
            List.exists (fun (lo, hi) -> Z.leq lo bit && Z.leq bit hi) spans)
        entries
  in
  let reused = TC.api_mt_reuse_hc hc ext_bases cur_in prev_out in
  let reused_has_bit0 =
    match TC.api_mt_bindings reused with
    | None -> true
    | Some ns_list ->
      List.exists (fun (_ns, ts) -> zone_has_bit ts.TC.ts_data Z.one Z.zero) ns_list
  in
  let mt_equiv a b =
    TC.api_mt_is_included_hc hc a b && TC.api_mt_is_included_hc hc b a
  in
  check "#34_unextended_key_collides_and_drops_partial_taint"
    (mt_equiv (TC.api_mt_filter_hc hc [] cur_in) (TC.api_mt_filter_hc hc [] prev_in)
     && not reused_has_bit0);
  check "#34_extended_key_distinguishes_partial_array"
    (not
       (mt_equiv
          (TC.api_mt_filter_hc hc ext_bases cur_in)
          (TC.api_mt_filter_hc hc ext_bases prev_in)));
  let postdom_conservative _cur s =
    (* Models hardened Engine_taint_hooks.must_merge returning true on Not_found *)
    Z.equal s (Z.of_int 999999)
  in
  check "#48_conservative_not_found_merges"
    (TC.api_partitions_must_merge postdom_conservative (Z.of_int 10)
       [ [ Z.of_int 999999 ] ]);
  print_endline "v4_v6_engine_glue_probe: ALL 16 CHECKS PASSED"
