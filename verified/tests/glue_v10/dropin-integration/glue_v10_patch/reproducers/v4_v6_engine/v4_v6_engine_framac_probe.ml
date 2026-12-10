(* In-process Frama-C dynamic probe (-load-module) verifying live upgrades in
   Property_status (#212 >64-node cyclic graph via Kernel_spec_core_rocq) and
   Eva__Engine_taint_hooks (#48 hardened Not_found -> true in must_merge). *)

open Frama_c_kernel

let run () =
  (* 1. #212: 100-node cyclic property graph (>64 nodes) in live Property_status *)
  let n = 100 in
  let props =
    Array.init n (fun i ->
        Property.ip_other (Printf.sprintf "v10_cyc_%d" i) (Property.OLGlob Kernel.gen_loc))
  in
  let emitter =
    Emitter.create "V10_Cycle_Probe" [ Emitter.Property_status ]
      ~correctness:[] ~tuning:[]
  in
  for i = 0 to n - 1 do
    let hyp = props.((i + 1) mod n) in
    Property_status.emit emitter ~hyps:[ hyp ] props.(i) Property_status.True
  done;
  let status = Property_status.Feedback.get props.(0) in
  (match status with
   | Property_status.Feedback.Valid_under_hyp ->
     Format.printf "v4_v6_engine_framac_probe: #212_100_node_cycle=OK (Valid_under_hyp)@."
   | _ ->
     Kernel.abort "v4_v6_engine_framac_probe: #212 expected Valid_under_hyp");

  (* 2. #48: hardened Not_found in Eva__Engine_taint_hooks.must_merge *)
  let dummy_stmt = Cil.mkEmptyStmt ~valid_sid:true () in
  let merged = Eva__Engine_taint_hooks.must_merge dummy_stmt [ [ 999999 ] ] in
  if not merged then
    Kernel.abort "v4_v6_engine_framac_probe: #48 expected must_merge=true on unknown sid";
  Format.printf "v4_v6_engine_framac_probe: #48_not_found_must_merge=OK (true)@."

let () = Boot.Main.extend run
