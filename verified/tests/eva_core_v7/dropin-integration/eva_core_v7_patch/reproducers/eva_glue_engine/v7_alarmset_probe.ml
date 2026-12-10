(* OCaml API probe for Engine_core Alarmset.combine canonicality
   (bug_alarmset_combine_noncanonical) and Domain_mode Function_Mode.to_string. *)
open Frama_c_kernel
module AS = Eva__Alarmset
module DM = Eva__Domain_mode

let stage = try Sys.getenv "V7_GLUE_STAGE" with Not_found -> ""

let run () =
  match stage with
  | "alarmset_combine" ->
    let loc = Fileloc.generated "v7_probe" in
    let a0 = Alarms.Division_by_zero (Cil.zero ~loc) in
    let a1 = Alarms.Division_by_zero (Cil.integer ~loc 1) in
    let lhs = AS.set a0 AS.True AS.all in
    let c1 = AS.combine lhs AS.none in
    let f0 = AS.find a0 c1 = AS.True in
    let f1 = AS.find a1 c1 = AS.True in
    let empty = AS.is_empty c1 in
    let eq_none = AS.equal c1 AS.none in
    Format.printf "V7_ALARMSET_COMBINE F0=%b F1=%b EMPTY=%b EQ_NONE=%b@."
      f0 f1 empty eq_none

  | "alarmset_combine_ctrl" ->
    let loc = Fileloc.generated "v7_probe" in
    let a0 = Alarms.Division_by_zero (Cil.zero ~loc) in
    let s1 = AS.singleton ~status:AS.Unknown a0 in
    let c = AS.combine s1 AS.none in
    let is_unk = AS.find a0 c = AS.Unknown in
    let not_empty = not (AS.is_empty c) in
    Format.printf "V7_ALARMSET_CTRL UNK=%b NOT_EMPTY=%b@." is_unk not_empty

  | "domain_mode_print" ->
    let kf, mode_none = DM.Function_Mode.of_string "main-" in
    let _, mode_all = DM.Function_Mode.of_string "main+" in
    let s_none = DM.Function_Mode.to_string (kf, mode_none) in
    let s_all = DM.Function_Mode.to_string (kf, mode_all) in
    let _, parsed_none = DM.Function_Mode.of_string s_none in
    let roundtrip_ok = DM.Mode.equal parsed_none mode_none in
    Format.printf "V7_DMODE NONE=%s ALL=%s RT_OK=%b@." s_none s_all roundtrip_ok

  | _ -> ()

let () = Boot.Main.extend run
