(* Live OCaml API reproducer and paired-control harness for Stage 50 Part B.
   Covers API-level defects EG-1 (#430), EG-4 (#433), EG-8 (#437), and the
   Rational.of_string API side of EG-10 (#439) against vanilla Frama-C 35.0~~dev.
   Selected via environment variable EG_CASE. *)

open Frama_c_kernel

module ProbeVal = struct
  include Eva__Sign_value
  include Datatype.Make_with_collections (struct
      include Datatype.Serializable_undefined
      type t = Eva__Sign_value.t
      let name = "EvaGap.ProbeVal"
      let reprs = [ Eva__Sign_value.top ]
      let structural_descr = Structural_descr.t_abstract
      let equal = Eva__Sign_value.equal
      let compare = Eva__Sign_value.compare
      let hash = Eva__Sign_value.hash
      let pretty = Eva__Sign_value.pretty
    end)
  let track_variable vi = Ast_types.C.is_integral vi.Cil_types.vtype
  let widen ~size:_ ~hint:_ = join
  let builtins = []
end

module SM = Eva__Simple_memory.Make_Memory
    (struct let name = "evagap_probe_sm" end)
    (ProbeVal)

let run_eg1_repro () =
  let p = Project.create "eg1_repro" in
  Project.set_current p;
  Kernel.AbsoluteValidRange.set [ "0x1001-0x1010" ];
  List.iter
    (fun (abs, base) ->
       let al = Base.alignof base in
       Format.printf "ABS_START_BITS=%a ABS_START_BYTES=%a BASE_ALIGNOF=%d MOD8=%d@."
         Z.pretty abs.Base.start
         Z.pretty (Z.div abs.Base.start (Z.of_int 8))
         al (al mod 8))
    (Base.absolute_addresses ())

let run_eg1_ctrl () =
  let vi = Cil.makeGlobalVar ~source:true "g_int" Cil_const.intType in
  Format.printf "INT_ALIGNOF=%d@." (Base.alignof (Base.of_varinfo vi))

let show_sot = function
  | `Bottom -> "Bottom"
  | `Set s ->
    let els = String.concat "; " (List.map Z.to_string (Int_set.to_list s)) in
    Printf.sprintf "Set({%s})" els
  | `Top (mn, mx, m) ->
    Printf.sprintf "Top(%s..%s, mod %s)" (Z.to_string mn) (Z.to_string mx) (Z.to_string m)

let run_eg4_repro () =
  let s1 = Int_set.inject_list [ Z.of_int 100 ] in
  let r1 = Int_set.complement_under ~min:Z.zero ~max:(Z.of_int 10) s1 in
  let s2 = Int_set.inject_list [ Z.of_int (-50) ] in
  let r2 = Int_set.complement_under ~min:Z.zero ~max:(Z.of_int 10) s2 in
  let s3 = Int_set.inject_list [ Z.one; Z.of_int 2 ] in
  let sc0 = Int_set.scale Z.zero s3 in
  let sc0_list = Int_set.to_list sc0 in
  let m0 = Int_set.mul s3 (Int_set.inject_singleton Z.zero) in
  Printf.printf "COMPLEMENT_UNDER=%s\n" (show_sot r1);
  Printf.printf "COMPLEMENT_UNDER_NEG=%s\n" (show_sot r2);
  Printf.printf "SCALE_ZERO={%s} len=%d\n"
    (String.concat "; " (List.map Z.to_string sc0_list))
    (List.length sc0_list);
  Printf.printf "MUL_ZERO=%s\n%!" (show_sot (m0 :> Int_set.set_or_top_or_bottom))

let run_eg4_ctrl () =
  let sc = Int_set.inject_list [ Z.of_int 5 ] in
  let rc = Int_set.complement_under ~min:Z.zero ~max:(Z.of_int 10) sc in
  let s3 = Int_set.inject_list [ Z.one; Z.of_int 2 ] in
  let sc2 = Int_set.scale (Z.of_int 2) s3 in
  let sc2_list = Int_set.to_list sc2 in
  Printf.printf "COMPLEMENT_UNDER_CTRL=%s\n" (show_sot rc);
  Printf.printf "SCALE_TWO={%s} len=%d\n%!"
    (String.concat "; " (List.map Z.to_string sc2_list))
    (List.length sc2_list)

let run_eg8_repro () =
  try
    ignore (SM.remove Precise_locs.loc_top SM.top);
    print_endline "SM_REMOVE_TOP=OK"
  with exn ->
    Printf.printf "SM_REMOVE_TOP=EXN(%s)\n%!" (Printexc.to_string exn)

let run_eg8_ctrl () =
  try
    ignore (SM.add Precise_locs.loc_top Cil_const.intType ProbeVal.top SM.top);
    print_endline "SM_ADD_TOP=OK"
  with exn ->
    Printf.printf "SM_ADD_TOP=EXN(%s)\n%!" (Printexc.to_string exn)

let run_eg10_api_repro () =
  let q_hex = Rational.of_string "0x1.8p+1" in
  let q_zexp = Rational.of_string "0.0e99999999999999999999" in
  Printf.printf "RATIONAL_HEX=%s RATIONAL_ZERO_EXP=%s\n%!"
    (Q.to_string q_hex) (Q.to_string q_zexp)

let run_eg10_api_ctrl () =
  let q_dec = Rational.of_string "3.0" in
  Printf.printf "RATIONAL_DEC=%s\n%!" (Q.to_string q_dec)

let main () =
  match Sys.getenv_opt "EG_CASE" with
  | Some "eg1_repro" -> run_eg1_repro ()
  | Some "eg1_ctrl" -> run_eg1_ctrl ()
  | Some "eg4_repro" -> run_eg4_repro ()
  | Some "eg4_ctrl" -> run_eg4_ctrl ()
  | Some "eg8_repro" -> run_eg8_repro ()
  | Some "eg8_ctrl" -> run_eg8_ctrl ()
  | Some "eg10_api_repro" -> run_eg10_api_repro ()
  | Some "eg10_api_ctrl" -> run_eg10_api_ctrl ()
  | Some other -> failwith ("Unknown EG_CASE: " ^ other)
  | None -> failwith "EG_CASE not set"

let () = Boot.Main.extend main
