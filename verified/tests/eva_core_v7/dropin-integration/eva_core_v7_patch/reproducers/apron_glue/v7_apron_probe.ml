(* Live OCaml probe for ApronGlue_core (#118..#122) exercising the installed
   frama-c.verified_eva_v7_cores (Apron_glue_core_rocq) and eva_v7_apron_glue
   helper against all 5 confirmed ApronGlue_core defects + paired controls.
   Note: framac-dropin-src:local does not ship the optional C/opam apron
   library; this probe exercises the exact installed verified core and adapter
   functions on the 5 concrete witnesses. *)
module A = Frama_c_verified_eva_v7_cores.Apron_glue_core_rocq

let () =
  let u32 = { A.ir_bits = Z.of_int 32; A.ir_signed = false; A.ir_is_bool = false } in
  let u64 = { A.ir_bits = Z.of_int 64; A.ir_signed = false; A.ir_is_bool = false } in
  let s64 = { A.ir_bits = Z.of_int 64; A.ir_signed = true; A.ir_is_bool = false } in
  let u8 = { A.ir_bits = Z.of_int 8; A.ir_signed = false; A.ir_is_bool = false } in
  let wrap_cfg = { A.warn_signed_overflow = true; A.warn_unsigned_overflow = false } in
  let ub_cfg = { A.warn_signed_overflow = true; A.warn_unsigned_overflow = true } in

  (* #118 (DEF-APRON-01): CastE operand coercion (u32 -> u64) *)
  let vr _ = Some u32 in
  let a_var = Z.of_int 1 in
  let st118 =
    A.BState ([ a_var ], [ (a_var, A.aitv_singleton (Z.of_string "4294967295")) ])
  in
  let eval118 te = A.box_bound_texpr st118 te in
  let oracle_none _ = None in
  let e118 =
    A.CECast
      (A.CTInt u64,
       A.CEBinop (A.CBPlus, A.CELval (A.LVVar (a_var, u32)), A.CEConst (Z.one, u32), u32))
  in
  let ok118 =
    match A.api_apron_translate_expr wrap_cfg vr eval118 oracle_none e118 with
    | Some te ->
      (match eval118 te with
       | A.AItv (Some lo, Some hi) -> Z.equal lo Z.zero && Z.equal hi Z.zero
       | _ -> false)
    | None -> false
  in
  (* #118 control: (u64)a when a = 5 stays 5 *)
  let st118c = A.BState ([ a_var ], [ (a_var, A.aitv_singleton (Z.of_int 5)) ]) in
  let eval118c te = A.box_bound_texpr st118c te in
  let e118c = A.CECast (A.CTInt u64, A.CELval (A.LVVar (a_var, u32))) in
  let ok118c =
    match A.api_apron_translate_expr wrap_cfg vr eval118c oracle_none e118c with
    | Some te ->
      (match eval118c te with
       | A.AItv (Some lo, Some hi) -> Z.equal lo (Z.of_int 5) && Z.equal hi (Z.of_int 5)
       | _ -> false)
    | None -> false
  in

  (* #119 (DEF-APRON-02): start_call argument coercion *)
  let p_var = Z.of_int 2 in
  let ca119 = {
    A.ca_formal = p_var;
    A.ca_formal_range = u32;
    A.ca_concrete =
      A.CEBinop (A.CBPlus, A.CELval (A.LVVar (a_var, u32)), A.CEConst (Z.one, u32), u32);
  } in
  let ok119 =
    match A.api_apron_start_call wrap_cfg vr oracle_none [ ca119 ] st118 with
    | A.Value st' ->
      (match A.box_bound_texpr st' (A.ATVar p_var) with
       | A.AItv (Some lo, Some hi) -> Z.equal lo Z.zero && Z.equal hi Z.zero
       | _ -> false)
    | A.Bottom -> false
  in
  let ca119c = { A.ca_formal = p_var; A.ca_formal_range = u32; A.ca_concrete = A.CELval (A.LVVar (a_var, u32)) } in
  let ok119c =
    match A.api_apron_start_call wrap_cfg vr oracle_none [ ca119c ] st118c with
    | A.Value st' ->
      (match A.box_bound_texpr st' (A.ATVar p_var) with
       | A.AItv (Some lo, Some hi) -> Z.equal lo (Z.of_int 5) && Z.equal hi (Z.of_int 5)
       | _ -> false)
    | A.Bottom -> false
  in

  (* #120 (DEF-APRON-03): truncate_interval overflow guard direction *)
  let big_itv = A.aitv_of_bounds (Some (Z.of_int 250)) (Some (Z.of_int 258)) in
  let trunc_wrap = A.api_apron_truncate_interval wrap_cfg u8 big_itv in
  let trunc_ub = A.api_apron_truncate_interval ub_cfg u8 big_itv in
  let ok120 =
    (match trunc_wrap with
     | A.AItv (Some lo, Some hi) -> Z.equal lo (Z.of_int 250) && Z.equal hi (Z.of_int 258)
     | _ -> false)
    &&
    (match trunc_ub with
     | A.AItv (Some lo, Some hi) -> Z.equal lo (Z.of_int 250) && Z.equal hi (Z.of_int 255)
     | _ -> false)
  in
  let ok120c =
    let in_rng = A.aitv_of_bounds (Some (Z.of_int 10)) (Some (Z.of_int 20)) in
    match A.api_apron_truncate_interval ub_cfg u8 in_rng with
    | A.AItv (Some lo, Some hi) -> Z.equal lo (Z.of_int 10) && Z.equal hi (Z.of_int 20)
    | _ -> false
  in

  (* #121 (DEF-APRON-04): reduce_apron_itv empty intersection & bottom guard *)
  let cv_even = { A.min = Some Z.zero; A.max = Some (Z.of_int 2); A.rem = Z.zero; A.modu = Z.of_int 2 } in
  let ap_one = { A.min = Some Z.one; A.max = Some Z.one; A.rem = Z.zero; A.modu = Z.one } in
  let ok121 =
    (match A.api_apron_reduce_itv cv_even (Some ap_one) with
     | A.Bottom -> true
     | A.Value _ -> false)
    && A.aitv_is_bottom (A.api_apron_ival_to_aitv A.Bottom)
  in
  let ap_two = { A.min = Some (Z.of_int 2); A.max = Some (Z.of_int 2); A.rem = Z.zero; A.modu = Z.one } in
  let ok121c =
    match A.api_apron_reduce_itv cv_even (Some ap_two) with
    | A.Value (r1, _) ->
      (match r1.A.min, r1.A.max with
       | Some lo, Some hi -> Z.equal lo (Z.of_int 2) && Z.equal hi (Z.of_int 2)
       | _ -> false)
    | A.Bottom -> false
  in

  (* #122 (DEF-APRON-05): env reconciliation, enter_scope nodup, antisymmetric compare, reduce width *)
  let s_a = A.BState ([ Z.one ], [ (Z.one, A.aitv_of_bounds (Some Z.zero) (Some (Z.of_int 5))) ]) in
  let s_b = A.BState ([ Z.of_int 2 ], [ (Z.of_int 2, A.aitv_of_bounds (Some Z.zero) (Some (Z.of_int 5))) ]) in
  let _ = A.api_apron_is_included s_a s_b in
  let _ = A.api_apron_widen s_a s_b in
  let _ = A.api_apron_narrow s_a s_b in
  let entered = A.api_apron_enter_scope [ Z.one; Z.one; Z.of_int 3 ] s_a in
  let nodup_ok = List.length (A.box_env entered) = 2 in
  let c_ab = A.api_apron_box_compare s_a s_b in
  let c_ba = A.api_apron_box_compare s_b s_a in
  let antisym_ok = c_ab <> 0 && c_ab = -c_ba in
  let wide_eval _ = A.aitv_of_bounds (Some Z.zero) (Some (Z.of_int 1000)) in
  let red_res = A.api_apron_reduce (fun _ -> Some s64) wide_eval (A.ATVar Z.one) u8 in
  let red_ok =
    match red_res with
    | A.ATItv (A.AItv (Some lo, Some hi)) -> Z.equal lo Z.zero && Z.equal hi (Z.of_int 255)
    | _ -> false
  in
  let ok122 = nodup_ok && antisym_ok && red_ok in
  let ok122c = A.api_apron_box_compare s_a s_a = 0 in

  Format.printf "V7_APRON_118 OK=%b CTRL=%b@." ok118 ok118c;
  Format.printf "V7_APRON_119 OK=%b CTRL=%b@." ok119 ok119c;
  Format.printf "V7_APRON_120 OK=%b CTRL=%b@." ok120 ok120c;
  Format.printf "V7_APRON_121 OK=%b CTRL=%b@." ok121 ok121c;
  Format.printf "V7_APRON_122 OK=%b CTRL=%b@." ok122 ok122c
