(* Dynamic runtime verification probe for all 24 Section 3B structural glue
   upgrades routed through Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq. *)

module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq

let check name cond =
  if not cond then failwith ("glue_upgrade_probe failed on " ^ name)

let () =
  (* #49: reachable base state survives bottom OOB tail *)
  check "#49" (EG.api_glue_fix_49 (Some Z.one) None = Some Z.one);
  check "#49_both" (EG.api_glue_fix_49 (Some Z.one) (Some (Z.of_int 2)) = Some (Z.of_int 3));
  (* #55: realloc preserves source bases *)
  check "#55" (EG.api_glue_fix_55 [ Z.of_int 7 ] [ Z.of_int 9 ] = [ Z.of_int 7; Z.of_int 9 ]);
  (* #68: lockstep reset clears both partition and index *)
  check "#68_reset" (EG.api_glue_fix_68 true (Z.of_int 3) (Z.of_int 3) = (Z.zero, Z.zero));
  check "#68_keep" (EG.api_glue_fix_68 false (Z.of_int 3) (Z.of_int 2) = (Z.of_int 3, Z.of_int 2));
  (* #69: WTO loop head always rationed even on Skip *)
  check "#69" (EG.api_glue_fix_69 true false true = true);
  (* #70: cycle detection terminates on revisit *)
  let k = (Z.of_int 10, Z.of_int 20) in
  let c1, v1 = EG.api_glue_fix_70 [] k in
  let c2, _ = EG.api_glue_fix_70 v1 k in
  check "#70" (c1 && not c2);
  (* #71: non-C widen hints dropped cleanly *)
  check "#71" (EG.api_glue_fix_71 [ None; Some (Z.of_int 4) ] = [ Z.of_int 4 ]);
  (* #72: all outgoing edges checked *)
  check "#72"
    (EG.api_glue_fix_72 [ (Z.one, Z.of_int 2); (Z.one, Z.of_int 3) ] [ (Z.one, Z.of_int 2) ] = false);
  (* #73: Top absorbs every state on RHS, not on LHS *)
  check "#73" (EG.api_glue_fix_73 false true false = true && EG.api_glue_fix_73 true false true = false);
  (* #74: UnrollLoop <= OpenLoop requires eps path; join preserves bridge *)
  check "#74" (EG.api_glue_fix_74 false true = false && EG.api_glue_fix_74 true true = true);
  check "#74_join"
    (List.length (EG.api_glue_fix_74_join [ (Z.one, Z.of_int 2) ] [] [ (Z.zero, Z.one) ]) = 2);
  (* #75: distinct origins allocate fresh root *)
  let root, bridges = EG.api_glue_fix_75 Z.one (Z.of_int 2) (Z.of_int 3) in
  check "#75" (Z.equal root (Z.of_int 3) && List.length bridges = 2);
  (* #77: fresh per-formal temps disjoint from formals *)
  let plan = EG.api_glue_fix_77 [ Z.of_int 5; Z.of_int 8 ] (Z.of_int 9) in
  check "#77" (List.length plan = 2 && Z.gt (snd (List.hd plan)) (Z.of_int 8));
  (* #78: start node seeded in copied-node map *)
  check "#78" (EG.api_glue_fix_78 (Z.of_int 4) (Z.of_int 9) [] = [ (Z.of_int 4, Z.of_int 9) ]);
  (* #79: Top preserved & leave_loop underflow escalates to Top *)
  check "#79"
    (fst (EG.api_glue_fix_79 true Z.one Z.zero) = true
     && fst (EG.api_glue_fix_79 false (Z.of_int 3) Z.zero) = true);
  (* #83: !Pexists must not reduce positively *)
  check "#83" (EG.api_glue_fix_83 false true = false && EG.api_glue_fix_83 true false = true);
  (* #87: _Bool target is never no-op; nonzero normalizes to 1 *)
  check "#87"
    (EG.api_glue_fix_87 true true true = false
     && Z.equal (EG.api_glue_fix_87_norm_bool (Z.of_int 2)) Z.one
     && Z.equal (EG.api_glue_fix_87_norm_bool Z.zero) Z.zero);
  (* #88: \block_length is integral, not Ctype char* *)
  check "#88" (EG.api_glue_fix_88 true true = false);
  (* #90: forbid narrowing int logic var through Lreal *)
  check "#90" (EG.api_glue_fix_90 true true = false);
  (* #94: comprehension under-approx is bottom + may_be_empty *)
  check "#94" (EG.api_glue_fix_94 true true = (true, true));
  (* #95: multi-target register update is weak *)
  check "#95" (Z.equal (EG.api_glue_fix_95 false (Z.of_int 2) Z.one (Z.of_int 2)) (Z.of_int 3));
  (* #96: unlock error / imprecise target weakens to MaybeLocked (3) *)
  check "#96" (Z.equal (EG.api_glue_fix_96 true false Z.one) (Z.of_int 3));
  (* #100: keep writable local stack bases *)
  check "#100"
    (EG.api_glue_fix_100 false false false true = true
     && EG.api_glue_fix_100 true false false false = false);
  (* #101: inject across all active domains at sync point *)
  check "#101" (EG.api_glue_fix_101 [ Z.zero; Z.one ] true = [ Z.zero; Z.one ]);
  (* #103: propagate across all candidate target threads *)
  check "#103" (EG.api_glue_fix_103 [ Z.of_int 2; Z.of_int 3 ] [] = [ Z.of_int 2; Z.of_int 3 ]);
  (* #124: use-spec with unverified assumes emits ValidUnderHyps (1 != 2) *)
  check "#124"
    (Z.equal (EG.api_glue_fix_124 true false true) Z.one
     && Z.equal (EG.api_glue_fix_124 false true true) (Z.of_int 2));
  print_endline "GLUE_UPGRADE_24_OF_24=OK"
