(* Direct calls to the kernel operations of issues #1-#8, #12-#17, #38,
   #106, plus Cvalue_core, Offsetmap_core, and Model_core crash/precision
   defects, loaded with -load-module into the native and the verified-kernel
   Frama-C. Every check is decided on bounds read back with min_and_max or
   exception safety, never with the (possibly patched) lattice operations
   themselves. Writes one JSON object per line to the file named by
   KPROBE_OUT. *)

open Frama_c_kernel

let z = Z.of_int

let bounds_to_string = function
  | None -> "-oo"
  | Some b -> Z.to_string b

let itv_str t =
  let mn, mx = Int_interval.min_and_max t in
  Printf.sprintf "[%s..%s]" (bounds_to_string mn) (bounds_to_string mx)

let within lo hi = function
  | `Bottom -> true
  | `Value t ->
    (match Int_interval.min_and_max t with
     | Some a, Some b -> Z.leq lo a && Z.leq b hi
     | _ -> false)

let contains x (mn, mx) =
  (match mn with None -> true | Some a -> Z.leq a x)
  && (match mx with None -> true | Some b -> Z.leq x b)

let fval_str v = Format.asprintf "%a" Fval.pretty v

let fval_contains f v =
  match Fval.min_and_max v with
  | None, _ -> false
  | Some (b, e), _ -> Float.compare (Fval.F.to_float b) f <= 0
                      && Float.compare f (Fval.F.to_float e) <= 0

let lines = ref []
let record id ~observed ~sound =
  lines :=
    Printf.sprintf "{\"id\": \"%s\", \"observed\": \"%s\", \"sound\": %b}"
      id (String.escaped observed) sound
    :: !lines

module Bool_Val_Default_True = struct
  include Datatype.Make_with_collections (struct
    include Datatype.Bool
    let name = "Kprobe.BoolDefaultTrue"
    let rehash = Datatype.identity
    let structural_descr = Structural_descr.t_bool
  end)
  let pretty_debug = pretty
  let top = true
  let join = (||)
  let is_included a b = (not a) || b
  let default = true
  let default_is_bottom = false
  let widen _ _ b = b
  let narrow a b = `Value (a && b)
  let bottom = false
  let is_bottom x = not x
  let is_top x = x
end

module Bool_Val_Default_False = struct
  include Datatype.Make_with_collections (struct
    include Datatype.Bool
    let name = "Kprobe.BoolDefaultFalse"
    let rehash = Datatype.identity
    let structural_descr = Structural_descr.t_bool
  end)
  let pretty_debug = pretty
  let top = true
  let join = (||)
  let is_included a b = (not a) || b
  let default = false
  let default_is_bottom = true
  let widen _ _ b = b
  let narrow a b = `Value (a && b)
  let bottom = false
  let is_bottom x = not x
  let is_top x = x
end

module Lmb_Default_True = Lmap_bitwise.Make_bitwise (Bool_Val_Default_True)
module Lmb_Default_False = Lmap_bitwise.Make_bitwise (Bool_Val_Default_False)

let make_probe_base name validity =
  let vi = Cil.makeGlobalVar ~source:false name Cil_const.intType in
  Base.register_memory_var vi validity

let run_probe () =
  Ast.compute ();
  (* #1: complement_under ~min:0 ~max:255 {-2} must stay within [0..255]. *)
  let r = Int_interval.complement_under ~min:Z.zero ~max:(z 255)
      (Int_interval.inject_range (Some (z (-2))) (Some (z (-2)))) in
  record "k1_complement_under"
    ~observed:(match r with `Bottom -> "Bottom" | `Value t -> itv_str t)
    ~sound:(within Z.zero (z 255) r);
  (* #2: c_rem [1..10] [-10..0] must contain 1 % -3 = 1. *)
  let r = Int_interval.c_rem
      (Int_interval.inject_range (Some (z 1)) (Some (z 10)))
      (Int_interval.inject_range (Some (z (-10))) (Some Z.zero)) in
  record "k2_c_rem"
    ~observed:(match r with `Bottom -> "Bottom" | `Value t -> itv_str t)
    ~sound:(match r with
        | `Bottom -> false
        | `Value t -> contains Z.one (Int_interval.min_and_max t));
  (* #3: backward_mult_int_left right=[-10..10] result=[1..10] must keep x = -1. *)
  let r = Ival.backward_mult_int_left
      ~right:(Ival.inject_range (Some (z (-10))) (Some (z 10)))
      ~result:(Ival.inject_range (Some (z 1)) (Some (z 10))) in
  record "k3_backward_mult_int_left"
    ~observed:(match r with
        | `Bottom -> "Bottom"
        | `Value None -> "None"
        | `Value (Some v) -> Format.asprintf "Some %a" Ival.pretty v)
    ~sound:(match r with
        | `Bottom -> false
        | `Value None -> true
        | `Value (Some v) -> Ival.contains_non_zero v
                             && contains Z.minus_one (Ival.min_and_max v));
  (* #4: backward_cast Double -> Single of [-inf..+inf] must keep +inf. *)
  let all = Fval.inject ~nan:false Fval.Double
      (Fval.F.of_float Float.neg_infinity) (Fval.F.of_float Float.infinity) in
  let r = Fval.backward_cast ~src:Fval.Double ~dst:Fval.Single all in
  record "k4_backward_cast_d2s"
    ~observed:(match r with `Bottom -> "Bottom" | `Value v -> fval_str v)
    ~sound:(match r with
        | `Bottom -> false
        | `Value v -> fval_contains Float.infinity v
                      && fval_contains Float.neg_infinity v);
  (* #5 (Offsetmap_core): update_under on Tr_offset.Overlap must leave dst unchanged. *)
  let val72 = Base.Known (Z.zero, z 71) in
  let v0 = Cvalue.V_Or_Uninitialized.initialized Cvalue.V.singleton_zero in
  let v1 = Cvalue.V_Or_Uninitialized.initialized (Cvalue.V.inject_int Z.one) in
  let dst72 = Cvalue.V_Offsetmap.create_isotropic ~size:(z 72) v0 in
  let offs_ov = Ival.inject_interval ~min:(Some Z.zero) ~max:(Some (z 64))
      ~rem:Z.zero ~modu:(z 4) in
  let r5 = Cvalue.V_Offsetmap.update_under ~validity:val72 ~exact:true
      ~offsets:offs_ov ~size:(z 8) v1 dst72 in
  record "k5_om_update_under_overlap"
    ~observed:(match r5 with
        | `Bottom -> "Bottom"
        | `Value m -> Format.asprintf "%a" Cvalue.V_Offsetmap.pretty m)
    ~sound:(match r5 with
        | `Bottom -> false
        | `Value m -> Cvalue.V_Offsetmap.equal m dst72);
  (* #6 (Offsetmap_core): V_Or_Uninitialized.widen must preserve t1 uninit flag. *)
  let w1 = Cvalue.V_Or_Uninitialized.C_uninit_noesc Cvalue.V.singleton_zero in
  let w2 = Cvalue.V_Or_Uninitialized.C_init_noesc (Cvalue.V.inject_int Z.one) in
  let w = Cvalue.V_Or_Uninitialized.widen ~size:(z 8) w1 w2 in
  record "k6_vou_widen_flags"
    ~observed:(Format.asprintf "%a" Cvalue.V_Or_Uninitialized.pretty w)
    ~sound:(not (Cvalue.V_Or_Uninitialized.is_initialized w));
  (* #7 (Offsetmap_core): weak isotropic {0} (size=32) at [8..12872]8%64
     (202 offsets > plevel=200, period = 64 != size = 32, period mod size = 0)
     enters update_itv (~once:false, size=32) directly on misaligned 32-bit node
     [32..63]->257: native offsetmap.ml:1666 has new_node_size = 63 - 32 = 31 < 32
     and skips topification, dropping 1; verified Z.succ (63 - 32) = 32 topifies. *)
  let val13k = Base.Known (Z.zero, z 13000) in
  let v257 = Cvalue.V_Or_Uninitialized.initialized (Cvalue.V.inject_int (z 257)) in
  let m13k = Cvalue.V_Offsetmap.create_isotropic ~size:(z 13001) v0 in
  let m13k = Cvalue.V_Offsetmap.add ~exact:true (z 32, z 63) (v257, z 32, Abstract_interp.Rel.zero) m13k in
  let offs7 = Ival.inject_interval ~min:(Some (z 8)) ~max:(Some (z 12872)) ~rem:(z 8) ~modu:(z 64) in
  let m13k_w =
    match Cvalue.V_Offsetmap.update ~validity:val13k ~exact:false ~offsets:offs7 ~size:(z 32) v0 m13k with
    | `Bottom -> m13k
    | `Value m -> m
  in
  let rd7 = Cvalue.V_Offsetmap.find ~validity:val13k ~offsets:(Ival.of_int 32) ~size:(z 32) m13k_w in
  let rd7_v = Cvalue.V_Or_Uninitialized.get_v (Cvalue.V_Or_Uninitialized.inject_or_bottom rd7) in
  let contains_1 = Cvalue.V.is_included (Cvalue.V.inject_int Z.one) rd7_v in
  record "k7_om_add_weak_isotropic"
    ~observed:(Format.asprintf "%a" Cvalue.V.pretty rd7_v)
    ~sound:contains_1;
  (* #8 (Cvalue_core): Ival.narrow {0} {-0.0} must return Bottom. *)
  let neg_zero = Ival.inject_float Fval.minus_zero in
  let r = Ival.narrow Ival.zero neg_zero in
  record "k8_ival_narrow_signed_zero"
    ~observed:(Format.asprintf "%a" Ival.pretty r)
    ~sound:(Ival.is_bottom r);
  (* #12 (Model_core): Locations.overlaps ~partial:true on 8-bit vs 16-bit at offset 0. *)
  let b32 = make_probe_base "__kprobe_g32" (Base.Known (Z.zero, z 31)) in
  let b64 = make_probe_base "__kprobe_g64" (Base.Known (Z.zero, z 63)) in
  let l8 = Locations.make (Addresses.Bits.inject b32 Ival.zero) (`Value (z 8)) in
  let l16 = Locations.make (Addresses.Bits.inject b32 Ival.zero) (`Value (z 16)) in
  let ov12 = Locations.overlaps ~partial:true l8 l16 in
  record "k12_loc_overlaps_partial"
    ~observed:(string_of_bool ov12)
    ~sound:ov12;
  (* #13 (Model_core): Lmap_bitwise default=true is_included empty m2 must be false. *)
  let z32 = Memory_zone.inject b32 (Int_Intervals.inject_bounds Z.zero (z 31)) in
  let m2_13 = Lmb_Default_True.add_binding ~exact:true Lmb_Default_True.empty z32 false in
  let inc13 = Lmb_Default_True.is_included Lmb_Default_True.empty m2_13 in
  record "k13_lmb_is_included_default"
    ~observed:(string_of_bool inc13)
    ~sound:(not inc13);
  (* #14 (Model_core): Cvalue.Model.add_binding ~exact:true on multi-base preserves old value. *)
  let st14 = Cvalue.Model.empty_map in
  let lb32 = Locations.make (Addresses.Bits.inject b32 Ival.zero) (`Value (z 8)) in
  let lb64 = Locations.make (Addresses.Bits.inject b64 Ival.zero) (`Value (z 8)) in
  let st14 = Cvalue.Model.add_binding ~exact:true st14 lb32 (Cvalue.V.inject_int Z.one) in
  let st14 = Cvalue.Model.add_binding ~exact:true st14 lb64 (Cvalue.V.inject_int Z.one) in
  let multi14 = Locations.make
      (Addresses.Bits.join (Addresses.Bits.inject b32 Ival.zero) (Addresses.Bits.inject b64 Ival.zero))
      (`Value (z 8)) in
  let st14' = Cvalue.Model.add_binding ~exact:true st14 multi14 (Cvalue.V.inject_int (z 5)) in
  let rd14 = Cvalue.Model.find st14' lb64 in
  let snd14 = Cvalue.V.is_included (Cvalue.V.inject_int Z.one) rd14
              && Cvalue.V.is_included (Cvalue.V.inject_int (z 5)) rd14 in
  record "k14_lmap_add_binding_multibase"
    ~observed:(Format.asprintf "%a" Cvalue.V.pretty rd14)
    ~sound:snd14;
  (* #15 (Model_core): Lmap_bitwise.add_binding_loc ~exact:true on imprecise loc keeps true. *)
  let z64 = Memory_zone.inject b64 (Int_Intervals.inject_bounds Z.zero (z 63)) in
  let m15 = Lmb_Default_False.add_binding ~exact:true Lmb_Default_False.empty z64 true in
  let m15 = Lmb_Default_False.add_binding ~exact:true m15 z32 true in
  let m15' = Lmb_Default_False.add_binding_loc ~exact:true m15 multi14 false in
  let bit15 = Lmb_Default_False.find m15' (Memory_zone.inject b32 (Int_Intervals.inject_bounds Z.zero Z.zero)) in
  let snd15 = match bit15 with `Value true -> true | _ -> false in
  record "k15_lmb_add_binding_loc_imprecise"
    ~observed:(match bit15 with `Bottom -> "Bottom" | `Value b -> string_of_bool b)
    ~sound:snd15;
  (* #16 (Model_core): Cvalue.Model.merge ~into:Top empty_map must stay Top. *)
  let m16_res = Cvalue.Model.merge ~into:Cvalue.Model.top Cvalue.Model.empty_map in
  let snd16 = Cvalue.Model.is_top m16_res in
  record "k16_lmap_merge_into_top"
    ~observed:(if snd16 then "Top" else "NotTop")
    ~sound:snd16;
  (* #17 (Model_core): paste_offsetmap ~size:0 to garbled dst keeps state reachable. *)
  let garb17 = Addresses.Bits.inject_top_origin Origin.unknown
      (Base.Hptset.of_list [ b32; b64 ]) in
  let st17 = Cvalue.Model.paste_offsetmap ~from:Cvalue.V_Offsetmap.empty
      ~dst_addr:garb17 ~size:Z.zero ~exact:true st14 in
  let snd17 = Cvalue.Model.is_reachable st17 in
  record "k17_lmap_paste_size0_garbled"
    ~observed:(if snd17 then "Reachable" else "Bottom")
    ~sound:snd17;
  (* #38 (Cvalue_core / BitwiseOffsm): Ival.bitwise_signed_not on Float {1.0}. *)
  let f1 = Ival.inject_float (Fval.inject_singleton (Fval.F.of_float 1.0)) in
  let obs, snd =
    try
      let r = Ival.bitwise_signed_not f1 in
      Format.asprintf "%a" Ival.pretty r, Ival.equal r Ival.top
    with exn -> Printexc.to_string exn, false
  in
  record "k38_ival_bnot_float" ~observed:obs ~sound:snd;
  (* #106: pow(NaN, [0..1]) must contain 1. *)
  let y = Fval.inject ~nan:false Fval.Double (Fval.F.of_float 0.0) (Fval.F.of_float 1.0) in
  let r = Fval.pow Fval.Double Fval.nan y in
  record "k106_pow_nan_y"
    ~observed:(fval_str r) ~sound:(fval_contains 1.0 r);
  (* Cvalue_core (int_val.ml:549): Int_val.forward_comp Req on disjoint congruences. *)
  let evens = Int_val.inject_interval ~min:(Some Z.zero) ~max:(Some (z 20))
      ~rem:Z.zero ~modu:(z 2) in
  let odds = Int_val.inject_interval ~min:(Some Z.one) ~max:(Some (z 21))
      ~rem:Z.one ~modu:(z 2) in
  let c = Int_val.forward_comp Cil_types.Req evens odds in
  let c_str = match c with
    | Abstract_interp.True -> "True"
    | Abstract_interp.False -> "False"
    | Abstract_interp.Unknown -> "Unknown"
  in
  record "kc_int_val_forward_comp"
    ~observed:c_str ~sound:(c = Abstract_interp.False);
  (* Cvalue_core (ival.ml:260): Ival.cast_int_to_float_inverse on Int {5}. *)
  let obs, snd =
    try
      let r = Ival.cast_int_to_float_inverse ~single_precision:false (Ival.of_int 5) in
      Format.asprintf "%a" Ival.pretty r, Ival.is_bottom r
    with exn -> Printexc.to_string exn, false
  in
  record "kc_ival_cast_i2f_inv_int" ~observed:obs ~sound:snd;
  (* Cvalue_core (ival.ml:424): Cvalue.V.merge_distinct_bits on Float {1.0} and {1}. *)
  let obs, snd =
    try
      let r = Cvalue.V.merge_distinct_bits ~conflate_bottom:false
          ~topify:Origin.Merge
          (Cvalue.V.inject_ival f1) (Cvalue.V.inject_int Z.one) in
      Format.asprintf "%a" Cvalue.V.pretty r, not (Cvalue.V.is_bottom r)
    with exn -> Printexc.to_string exn, false
  in
  record "kc_cvalue_merge_distinct_float" ~observed:obs ~sound:snd;
  (* Cvalue_core (ival.ml:512): Cvalue.V.cast_int_to_int ~size:8 on Float {1.0}. *)
  let obs, snd =
    try
      let r = Cvalue.V.cast_int_to_int ~size:(z 8) ~signed:false (Cvalue.V.inject_ival f1) in
      Format.asprintf "%a" Cvalue.V.pretty r,
      Cvalue.V.is_included (Cvalue.V.inject_int (z 255)) r
      && Cvalue.V.is_included (Cvalue.V.inject_int Z.zero) r
    with exn -> Printexc.to_string exn, false
  in
  record "kc_cvalue_cast_i2i_float" ~observed:obs ~sound:snd;
  (* Cvalue_core (ival.ml:140): Ival.widen [--..--] Float {1.0}. *)
  let obs, snd =
    try
      let r = Ival.widen Ival.top f1 in
      Format.asprintf "%a" Ival.pretty r, Ival.equal r Ival.top
    with exn -> Printexc.to_string exn, false
  in
  record "kc_ival_widen_int_float" ~observed:obs ~sound:snd;
  (* Offsetmap_core (offsetmap.ml:2022): paste_slice with Ival.bottom must not crash. *)
  let obs, snd =
    try
      let from8 = Cvalue.V_Offsetmap.create ~size:(z 8) ~size_v:(z 8) v1 in
      let r = Cvalue.V_Offsetmap.paste_slice ~validity:(Base.Known (Z.zero, z 31))
          ~exact:true ~from:from8 ~size:(z 8) ~offsets:Ival.bottom dst72 in
      (match r with `Bottom -> "Bottom" | `Value _ -> "Value"), r = `Bottom
    with exn -> Printexc.to_string exn, false
  in
  record "kom_paste_slice_bottom" ~observed:obs ~sound:snd;
  (* Model_core (base.ml:358): valid_offset ~bitfield:false on Known(1,6) must not crash. *)
  let b_unaligned = make_probe_base "__kprobe_k16" (Base.Known (Z.one, z 6)) in
  let obs, snd =
    try
      let iv = Base.valid_offset ~bitfield:false (Base.Read Z.one) b_unaligned in
      Format.asprintf "%a" Ival.pretty iv, Ival.is_bottom iv
    with exn -> Printexc.to_string exn, false
  in
  record "km_base_offset_for_validity_crash" ~observed:obs ~sound:snd;
  match Sys.getenv_opt "KPROBE_OUT" with
  | None -> List.iter print_endline (List.rev !lines)
  | Some path ->
    let oc = open_out path in
    List.iter (fun l -> output_string oc (l ^ "\n")) (List.rev !lines);
    close_out oc

let () = Boot.Main.extend run_probe
