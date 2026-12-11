(* Compiled OCaml API probe for Drop-In Layer 16 (kernel_v11_patch).
   Loaded via `frama-c -load-module probe_kernel_v11.cmxs` to exercise every
   newly wired Track 2 verified operation across all 10 files under
   src/kernel/services/abstract_interp/ and verify fixes for #440, #442, #443,
   #444, residual #7, and Traps #6-#15. *)

open Frama_c_kernel

let passed = ref 0
let failed = ref 0
let results = ref []

let check name cond detail =
  if cond then begin
    incr passed;
    results := (name, true, detail) :: !results;
    Format.printf "PASS: %s (%s)@." name detail
  end else begin
    incr failed;
    results := (name, false, detail) :: !results;
    Format.printf "FAIL: %s (%s)@." name detail
  end

let run_probes () =
  (* 1. int_interval.ml (Ival_core_rocq) — incl. #442 *)
  let ii_0_10 =
    Int_interval.make ~min:(Some Z.zero) ~max:(Some (Z.of_int 10))
      ~rem:Z.zero ~modu:Z.one
  in
  let ii_5_15 =
    Int_interval.make ~min:(Some (Z.of_int 5)) ~max:(Some (Z.of_int 15))
      ~rem:Z.zero ~modu:Z.one
  in
  let ii_even =
    Int_interval.make ~min:(Some Z.zero) ~max:(Some (Z.of_int 10))
      ~rem:Z.zero ~modu:(Z.of_int 2)
  in
  let ii_odd =
    Int_interval.make ~min:(Some Z.one) ~max:(Some (Z.of_int 9))
      ~rem:Z.one ~modu:(Z.of_int 2)
  in
  check "int_interval_top"
    (Int_interval.cardinal Int_interval.top = None)
    "top has infinite cardinal";
  check "int_interval_intersects_disjoint_parity"
    (not (Int_interval.intersects ii_even ii_odd)
     && Int_interval.intersects ii_0_10 ii_5_15)
    "even vs odd disjoint, [0..10] vs [5..15] intersect";
  check "int_interval_cardinal"
    (Int_interval.cardinal ii_even = Some (Z.of_int 6)
     && not (Int_interval.cardinal_zero_or_one ii_even))
    "card([0..10,0%2])=6";
  let ii_neg_pos =
    Int_interval.make ~min:(Some (Z.of_int (-10))) ~max:(Some (Z.of_int 10))
      ~rem:Z.zero ~modu:(Z.of_int 2)
  in
  let rs_neg = Int_interval.reduce_sign ii_neg_pos true in
  let rs_pos = Int_interval.reduce_sign ii_neg_pos false in
  check "defect_442_int_interval_reduce_sign"
    ((match rs_pos with `Value r -> fst (Int_interval.min_and_max r) = Some Z.zero | `Bottom -> false)
     && (match rs_neg with `Value r -> snd (Int_interval.min_and_max r) = Some (Z.of_int (-2)) | `Bottom -> false))
    "reduce_sign(false)=[0..10,0%2], reduce_sign(true)=[-10..-2,0%2]";
  let lnk = Int_interval.link ii_0_10 ii_5_15 in
  check "defect_442_int_interval_link"
    (Int_interval.min_and_max lnk = (Some Z.zero, Some (Z.of_int 15)))
    "link([0..10],[5..15])=[0..15]";
  let s1, s2 = Int_interval.subdivide ii_0_10 in
  check "defect_442_int_interval_subdivide"
    (snd (Int_interval.min_and_max s1) = Some (Z.of_int 5)
     && fst (Int_interval.min_and_max s2) = Some (Z.of_int 6))
    "subdivide([0..10])=[0..5],[6..10]";
  let ii_10 =
    Int_interval.make ~min:(Some (Z.of_int 10)) ~max:(Some (Z.of_int 10))
      ~rem:Z.zero ~modu:Z.one
  in
  let d_res = Int_interval.diff_if_one ii_0_10 ii_10 in
  check "int_interval_diff_if_one"
    (match d_res with
     | `Value r -> Int_interval.min_and_max r = (Some Z.zero, Some (Z.of_int 9))
     | `Bottom -> false)
    "diff_if_one([0..10],{10})=[0..9]";
  let au = Int_interval.add_under ii_0_10 ii_5_15 in
  check "int_interval_add_under"
    (match au with
     | `Value r -> Int_interval.min_and_max r = (Some (Z.of_int 5), Some (Z.of_int 25))
     | `Bottom -> false)
    "add_under([0..10],[5..15])=[5..25]";
  let sd = Int_interval.scale_div ~pos:true (Z.of_int 2) ii_even in
  let sr = Int_interval.scale_rem ~pos:true (Z.of_int 2) ii_even in
  check "int_interval_scale_div_rem"
    (Int_interval.min_and_max sd = (Some Z.zero, Some (Z.of_int 5))
     && Int_interval.min_and_max sr = (Some Z.zero, Some Z.zero))
    "scale_div/rem by 2 on even [0..10]";
  let rb = Int_interval.reduce_bit 0 ii_0_10 true in
  check "int_interval_reduce_bit"
    (match rb with
     | `Value r ->
       Int_interval.min_and_max r = (Some Z.one, Some (Z.of_int 9))
     | `Bottom -> false)
    "reduce_bit bit 0 = 1 on [0..10] tightens bounds to [1..9]";

  (* 2. int_val.ml (Cvalue_core_rocq) — Traps #6, #7, #8 *)
  let iv_set_m4 =
    Int_val.join (Int_val.inject_singleton Z.zero)
      (Int_val.join (Int_val.inject_singleton (Z.of_int 4))
         (Int_val.inject_singleton (Z.of_int 8)))
  in
  let iv_itv_m4 =
    Int_val.inject_interval ~min:(Some (Z.of_int 12)) ~max:(Some (Z.of_int 100))
      ~rem:Z.zero ~modu:(Z.of_int 4)
  in
  let iv_j = Int_val.join iv_set_m4 iv_itv_m4 in
  let j_min, j_max, j_rem, j_modu = Int_val.min_max_rem_modu iv_j in
  check "trap6_int_val_join_congruence"
    (j_min = Some Z.zero && j_max = Some (Z.of_int 100)
     && Z.equal j_rem Z.zero && Z.equal j_modu (Z.of_int 4))
    "join({0,4,8},[12..100,0%4]) preserves 0%4";
  let iv_9 = Int_val.inject_range (Some Z.zero) (Some (Z.of_int 8)) in
  let iv_d1 = Int_val.diff_if_one iv_9 (Int_val.inject_singleton (Z.of_int 4)) in
  let iv_bneq =
    Int_val.backward_comp_left Cil_types.Rneq iv_9
      (Int_val.inject_singleton (Z.of_int 4))
  in
  check "trap7_int_val_diff_and_rneq_demotion"
    ((match iv_d1 with
      | `Value v ->
        (match Int_val.project_small_set v with
         | Some l -> List.length l = 8 && not (List.mem (Z.of_int 4) l)
         | None -> false)
      | `Bottom -> false)
     && (match iv_bneq with
         | `Value v ->
           (match Int_val.project_small_set v with
            | Some l -> List.length l = 8 && not (List.mem (Z.of_int 4) l)
            | None -> false)
         | `Bottom -> false))
    "diff_if_one/Rneq on card=sc+1 demotes Itv [0..8] to 8-element Set";
  let iv_0_15 = Int_val.inject_range (Some Z.zero) (Some (Z.of_int 15)) in
  let iv_0_7 = Int_val.inject_range (Some Z.zero) (Some (Z.of_int 7)) in
  let iv_4_7 = Int_val.inject_range (Some (Z.of_int 4)) (Some (Z.of_int 7)) in
  let iv_8_11 = Int_val.inject_range (Some (Z.of_int 8)) (Some (Z.of_int 11)) in
  let bw_and = Int_val.bitwise_and iv_0_15 iv_0_7 in
  let bw_or = Int_val.bitwise_or iv_4_7 iv_8_11 in
  let bw_xor = Int_val.bitwise_xor (Int_val.inject_range (Some Z.zero) (Some (Z.of_int 3))) iv_4_7 in
  check "trap8_int_val_bitwise_precise"
    (Int_val.equal bw_and iv_0_7
     && Int_val.equal bw_or (Int_val.inject_range (Some (Z.of_int 12)) (Some (Z.of_int 15)))
     && Int_val.equal bw_xor iv_4_7)
    "precise MSB-to-LSB bitwise_and/or/xor on intervals";
  let iv_mul = Int_val.mul (Int_val.inject_range (Some (Z.of_int 2)) (Some (Z.of_int 4)))
      (Int_val.inject_range (Some (Z.of_int 3)) (Some (Z.of_int 5))) in
  let iv_shl = Int_val.shift_left (Int_val.inject_range (Some Z.one) (Some (Z.of_int 3)))
      (Int_val.inject_singleton (Z.of_int 2)) in
  let iv_shr = Int_val.shift_right (Int_val.inject_range (Some (Z.of_int 8)) (Some (Z.of_int 15)))
      (Int_val.inject_singleton (Z.of_int 2)) in
  check "int_val_arith_shifts"
    (Int_val.min_and_max iv_mul = (Some (Z.of_int 6), Some (Z.of_int 20))
     && (match iv_shl with `Value v -> Int_val.min_and_max v = (Some (Z.of_int 4), Some (Z.of_int 12)) | `Bottom -> false)
     && (match iv_shr with `Value v -> Int_val.min_and_max v = (Some (Z.of_int 2), Some (Z.of_int 3)) | `Bottom -> false))
    "mul/shift_left/shift_right";

  (* 3. float_interval.ml & fval.ml (Fval_core_rocq) — #440, Traps #10, #11 *)
  let big_int = Z.of_string "9007200865353727" in
  let f_440 = Fval.cast_int_to_float Fval.Single (Some big_int) (Some big_int) in
  let b_440 =
    match Fval.min_and_max f_440 with
    | Some (lo, hi), false ->
      Fval.F.equal lo hi && Fval.F.to_float lo = 9007200328482816.0
    | _ -> false
  in
  check "defect_440_single_rounding_int_to_float" b_440
    "cast_int_to_float Single 9007200865353727 = 9007200328482816.0 (no double rounding)";
  let pi_f = Fval.F.next_float Fval.Double infinity in
  let ni_f = Fval.F.prev_float Fval.Double neg_infinity in
  let ni_next = Fval.F.next_float Fval.Double neg_infinity in
  let pi_prev = Fval.F.prev_float Fval.Double infinity in
  check "trap11_fval_next_prev_infinities"
    (pi_f = infinity && ni_f = neg_infinity
     && ni_next = neg_infinity && pi_prev = infinity)
    "F.next_float/prev_float preserve +/-infinity unchanged";
  let s_hint = Datatype.Float.Set.singleton 1.5 in
  let fw1 = Fval.inject Fval.Single (Fval.F.of_float 0.0) (Fval.F.of_float 1.0) in
  let fw2 = Fval.inject Fval.Single (Fval.F.of_float 0.0) (Fval.F.of_float 1.25) in
  let fw_res = Fval.widen ~hint:s_hint Fval.Single fw1 fw2 in
  let dw1 = Fval.inject Fval.Double (Fval.F.of_float 1.0) (Fval.F.of_float 3.0) in
  let dw2 = Fval.inject Fval.Double (Fval.F.of_float 1.0) (Fval.F.of_float Float.max_float) in
  let dw_res = Fval.widen Fval.Double dw1 dw2 in
  check "trap10_fval_widen_single_and_max_double"
    ((match Fval.min_and_max fw_res with Some (_, hi), false -> Fval.F.to_float hi = 1.5 | _ -> false)
     && (match Fval.min_and_max dw_res with Some (_, hi), false -> Fval.F.to_float hi = Float.max_float | _ -> false))
    "Single widen respects hint 1.5; Double widen stays at max_float (not +inf)";
  let f_15_25 = Fval.inject Fval.Double (Fval.F.of_float 1.5) (Fval.F.of_float 2.5) in
  let f_fl = Fval.floor Fval.Double f_15_25 in
  let f_cl = Fval.ceil Fval.Double f_15_25 in
  let f_tr = Fval.trunc Fval.Double f_15_25 in
  let f_rd = Fval.round Fval.Double f_15_25 in
  let fs1, fs2 = Fval.subdivide Fval.Double f_15_25 in
  check "fval_rounding_and_subdivide"
    ((match Fval.min_and_max f_fl with Some (lo, hi), false -> Fval.F.to_float lo = 1. && Fval.F.to_float hi = 2. | _ -> false)
     && (match Fval.min_and_max f_cl with Some (lo, hi), false -> Fval.F.to_float lo = 2. && Fval.F.to_float hi = 3. | _ -> false)
     && (match Fval.min_and_max f_tr with Some (lo, hi), false -> Fval.F.to_float lo = 1. && Fval.F.to_float hi = 2. | _ -> false)
     && (match Fval.min_and_max f_rd with Some (lo, hi), false -> Fval.F.to_float lo = 2. && Fval.F.to_float hi = 3. | _ -> false)
     && Fval.is_included fs1 f_15_25 && Fval.is_included fs2 f_15_25)
    "floor/ceil/trunc/round/subdivide";

  (* 4. ival.ml (Cvalue_core_rocq) — #444, Trap #9 *)
  let iv_nan = Ival.inject_float Fval.nan in
  let iv_p0 = Ival.inject_float Fval.plus_zero in
  let iv_m0 = Ival.inject_float Fval.minus_zero in
  let iv_f12 = Ival.inject_float (Fval.inject Fval.Double (Fval.F.of_float 1.0) (Fval.F.of_float 2.0)) in
  check "defect_444_ival_intersects_nan_bottom_zeros"
    (Ival.intersects iv_nan iv_nan
     && not (Ival.intersects iv_nan iv_f12)
     && not (Ival.intersects Ival.bottom iv_nan)
     && not (Ival.intersects Ival.bottom Ival.top)
     && not (Ival.intersects iv_m0 iv_p0)
     && Ival.intersects iv_p0 Ival.zero
     && not (Ival.intersects iv_m0 Ival.zero))
    "NaN/Bottom/+-0.0 intersection exact";
  let iv_n_ill = Ival.narrow iv_f12 (Ival.inject_singleton Z.one) in
  check "trap9_ival_narrow_ill_typed_float_int"
    (Ival.equal iv_n_ill Ival.top)
    "narrow(Float [1..2], Int {1}) = Ival.top (ill-typed -> top)";
  let iv_ra_int = Ival.reinterpret_as_int ~signed:false ~size:(Z.of_int 32)
      (Ival.inject_float (Fval.inject_singleton (Fval.F.of_float 1.0))) in
  check "ival_reinterpret_float_as_int_bits"
    (Ival.equal iv_ra_int (Ival.inject_singleton (Z.of_int 0x3f800000)))
    "reinterpret_as_int 1.0f = 0x3f800000";
  let iv_ra_flt = Ival.reinterpret_as_float Cil_types.FFloat
      (Ival.inject_range (Some (Z.of_int (-10))) (Some (Z.of_int 10))) in
  check "ival_reinterpret_int_as_float_sign_split"
    (match Ival.project_float iv_ra_flt |> Fval.min_and_max with
     | Some (lo, hi), true ->
       Fval.F.to_float lo = 0.0 && Fval.F.to_float hi < 1e-43
     | _ -> false)
    "reinterpret_as_float [-10..10] preserves subnormal + NaN precision";

  (* 5. cvalue.ml & offsetmap.ml (Cvalue_core_rocq, Offsetmap_core_rocq, Model_core_rocq)
        — Traps #12, #13, #14, residual #7 *)
  let vi_x = Cil.makeGlobalVar "probe_x" Cil_const.intType in
  let base_x = Base.of_varinfo vi_x in
  let ptr_x0 = Cvalue.V.inject base_x Ival.zero in
  let ptr_x100 = Cvalue.V.inject base_x (Ival.inject_singleton (Z.of_int 100)) in
  check "trap14_cvalue_contains_zero_oob"
    (not (Cvalue.V.contains_zero ptr_x0)
     && Cvalue.V.contains_zero ptr_x100
     && Cvalue.V.contains_zero Cvalue.V.singleton_zero)
    "contains_zero(&x)=false, contains_zero(&x+100)=true, contains_zero(0)=true";
  let v_u32 = Cvalue.V.inject_int (Z.of_int 42) in
  let v_cast = Cvalue.V.cast_int_to_int ~size:(Z.of_int 32) ~signed:true v_u32 in
  check "trap13_cvalue_cast_physical_sharing"
    (v_cast == v_u32)
    "cast_int_to_int preserves physical equality when unchanged";
  (* Trap #12: V_Or_Uninitialized constructor tags 0..3 & 23 flag ops *)
  let vou_ue = Cvalue.V_Or_Uninitialized.C_uninit_esc Cvalue.V.singleton_zero in
  let vou_un = Cvalue.V_Or_Uninitialized.C_uninit_noesc Cvalue.V.singleton_zero in
  let vou_ie = Cvalue.V_Or_Uninitialized.C_init_esc Cvalue.V.singleton_zero in
  let vou_in = Cvalue.V_Or_Uninitialized.C_init_noesc Cvalue.V.singleton_zero in
  check "trap12_vou_constructor_tags_and_flags"
    (Obj.tag (Obj.repr vou_ue) = 0
     && Obj.tag (Obj.repr vou_un) = 1
     && Obj.tag (Obj.repr vou_ie) = 2
     && Obj.tag (Obj.repr vou_in) = 3
     && not (Cvalue.V_Or_Uninitialized.is_initialized vou_un)
     && Cvalue.V_Or_Uninitialized.is_initialized vou_in
     && Cvalue.V_Or_Uninitialized.is_noesc vou_in
     && not (Cvalue.V_Or_Uninitialized.is_noesc vou_ie)
     && Cvalue.V_Or_Uninitialized.is_indeterminate vou_ue
     && not (Cvalue.V_Or_Uninitialized.is_indeterminate vou_in)
     && Cvalue.V_Or_Uninitialized.equal
          (Cvalue.V_Or_Uninitialized.join vou_un vou_ie) vou_ue)
    "V_Or_Uninitialized tags 0..3 and vou_flags_* exact";
  (* Residual #7: straddling weak isotropic write in Offsetmap *)
  let om64_val = Base.Known (Z.zero, Z.of_int 63) in
  let om0 = Cvalue.V_Offsetmap.create ~size:(Z.of_int 64)
      (Cvalue.V_Or_Uninitialized.initialized (Cvalue.V.inject_int (Z.of_int 0x12345678)))
      ~size_v:(Z.of_int 32) in
  let offs_straddle =
    Ival.inject_interval ~min:(Some (Z.of_int 8)) ~max:(Some (Z.of_int 40))
      ~rem:(Z.of_int 8) ~modu:(Z.of_int 32)
  in
  let om_straddled =
    match Cvalue.V_Offsetmap.update ~validity:om64_val ~exact:false
            ~offsets:offs_straddle ~size:(Z.of_int 32)
            (Cvalue.V_Or_Uninitialized.initialized Cvalue.V.singleton_zero) om0 with
    | `Value m -> m
    | `Bottom -> assert false
  in
  let v_read_lo =
    match Cvalue.V_Offsetmap.find ~validity:om64_val ~offsets:Ival.zero
            ~size:(Z.of_int 32) om_straddled with
    | `Value v -> Cvalue.V_Or_Uninitialized.get_v v
    | `Bottom -> Cvalue.V.bottom
  in
  check "residual7_straddling_weak_isotropic_write_sound"
    (Cvalue.V.is_included (Cvalue.V.inject_int (Z.of_int 0x12345678)) v_read_lo
     && Cvalue.V.is_included (Cvalue.V.inject_int (Z.of_int 0x78)) v_read_lo)
    "straddling weak isotropic write includes corrupted 0x00000078";

  (* Int_Intervals *)
  let ii_itvs =
    Int_Intervals.from_ival_size
      (Ival.inject_range (Some Z.zero) (Some (Z.of_int 16)))
      (`Value (Z.of_int 8))
  in
  check "int_intervals_from_ival_size"
    (Int_Intervals.is_included
       (Int_Intervals.inject [ (Z.zero, Z.of_int 23) ]) ii_itvs)
    "from_ival_size([0..16], 8) covers [0..23]";

  (* 6. locations.ml, lmap.ml, lmap_bitwise.ml (Model_core_rocq) — #443, Trap #15 *)
  let loc_x = Locations.of_varinfo vi_x in
  let loc_x_oob =
    Locations.make (Addresses.Bits.inject base_x (Ival.inject_singleton (Z.of_int 64)))
      (`Value (Z.of_int 32))
  in
  check "locations_is_valid_and_overlaps"
    (Locations.is_valid Locations.Read loc_x
     && not (Locations.is_valid Locations.Read loc_x_oob)
     && Locations.cardinal_zero_or_one loc_x
     && Locations.overlaps ~partial:false loc_x loc_x
     && not (Locations.overlaps ~partial:false loc_x loc_x_oob))
    "Locations.is_valid/card01/overlaps";
  (* Defect #443: Lmap.paste_offsetmap OOB -> Bottom *)
  let m0 = Cvalue.Model.empty_map in
  let m1 =
    Cvalue.Model.add_binding ~exact:true m0 loc_x (Cvalue.V.inject_int (Z.of_int 7))
  in
  let slice_32 =
    Cvalue.V_Offsetmap.create ~size:(Z.of_int 32)
      (Cvalue.V_Or_Uninitialized.initialized (Cvalue.V.inject_int (Z.of_int 99)))
      ~size_v:(Z.of_int 32)
  in
  let m_oob_paste =
    Cvalue.Model.paste_offsetmap ~from:slice_32
      ~dst_addr:(Addresses.Bits.inject base_x (Ival.inject_singleton (Z.of_int 64)))
      ~size:(Z.of_int 32) ~exact:true m1
  in
  let m_ok_paste =
    Cvalue.Model.paste_offsetmap ~from:slice_32
      ~dst_addr:(Addresses.Bits.inject base_x Ival.zero)
      ~size:(Z.of_int 32) ~exact:true m1
  in
  check "defect_443_lmap_oob_paste_returns_bottom"
    (Cvalue.Model.(equal bottom m_oob_paste)
     && not Cvalue.Model.(equal bottom m_ok_paste)
     && Cvalue.V.equal (Cvalue.Model.find m_ok_paste loc_x)
          (Cvalue.V.inject_int (Z.of_int 99)))
    "paste_offsetmap OOB returns Bottom; in-bounds paste writes 99";
  (* Trap #15: Lmap_bitwise canonical join when not V.default_is_bottom *)
  let module V_nonbot = struct
    include Datatype.Make (struct
      type t = int
      let name = "Probe_V_nonbot"
      let reprs = [ 0; 1; 2 ]
      let structural_descr = Structural_descr.t_int
      let equal = Int.equal
      let compare = Int.compare
      let hash = Hashtbl.hash
      let copy x = x
      let rehash x = x
      let pretty fmt x = Format.fprintf fmt "%d" x
      let mem_project = Datatype.never_any_project
    end)
    let bottom = 0
    let top = 3
    let join a b = a lor b
    let is_included a b = (a land b) = a
    let is_bottom a = a = 0
    let default = 3
    let default_is_bottom = false
    let pretty_debug = pretty
  end in
  let module LMB = Lmap_bitwise.Make_bitwise (V_nonbot) in
  let z_x = Locations.enumerate_bits loc_x in
  let lm1 = LMB.add_binding ~exact:true LMB.empty z_x 1 in
  let lm2 = LMB.add_binding ~exact:true LMB.empty z_x 2 in
  let lm_j = LMB.join lm1 lm2 in
  check "trap15_lmap_bitwise_canonical_join"
    (LMB.equal lm_j LMB.empty)
    "join(1, 2) = 3 = default -> canonicalized back to LMB.empty";

  Format.printf "SUMMARY: passed=%d failed=%d@." !passed !failed;
  if !failed > 0 then exit 1

let () = Boot.Main.extend run_probes
