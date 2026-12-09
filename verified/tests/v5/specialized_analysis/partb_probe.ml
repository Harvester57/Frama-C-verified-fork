(* In-process Frama-C 35.0~~dev OCaml API probe for SpecializedPlugins_core
 * Part B live defect reproduction (SP-23, SP-32, SP-33).
 *
 * Linked against:
 *   frama-c.kernel,frama-c-eva.core,frama-c-callgraph.core,
 *   frama-c-security_slicing.core
 *
 * Modes (via SP_PROBE_MODE env var):
 *   - SP23_nb_calls: compares Callgraph.Cg.G.nb_edges vs Callgraph.Uses.nb_calls
 *   - SP32_sec_addr: runs Security_slicing.Components.get_forward_component and
 *                    impact_analysis from label TARGET in main
 *   - SP33_sec_top_crash: runs Security_slicing.Components.impact_analysis from
 *                         label TARGET in main (uncaught Pdg.Top on variadic)
 *)

open Frama_c_kernel
open Cil_types

let find_labeled_stmt kf label_name =
  let found = ref None in
  let vis = object
    inherit Visitor.frama_c_inplace
    method! vstmt_aux s =
      if !found = None then begin
        let has_lbl = List.exists (function
          | Label (name, _, _) -> name = label_name
          | _ -> false
        ) s.labels in
        if has_lbl then found := Some s
      end;
      Cil.DoChildren
  end in
  ignore (Visitor.visitFramacKf vis kf);
  match !found with
  | Some s -> s
  | None -> failwith ("label not found: " ^ label_name)

let run_sp23 () =
  let g = Callgraph.Cg.get () in
  let edges = Callgraph.Cg.G.nb_edges g in
  let calls = Callgraph.Uses.nb_calls () in
  Format.printf "SP23_NB_EDGES=%d@." edges;
  Format.printf "SP23_NB_CALLS=%d@." calls

let run_sp32 () =
  Eva.Analysis.compute ();
  let kf = Globals.Functions.find_by_name "main" in
  let target = find_labeled_stmt kf "TARGET" in
  let fwd = Security_slicing.Components.get_forward_component target in
  let imp = Security_slicing.Components.impact_analysis kf target in
  Format.printf "SP32_FORWARD_COUNT=%d@." (List.length fwd);
  Format.printf "SP32_IMPACT_COUNT=%d@." (List.length imp)

let run_sp33 () =
  Eva.Analysis.compute ();
  let kf = Globals.Functions.find_by_name "main" in
  let target = find_labeled_stmt kf "TARGET" in
  let imp = Security_slicing.Components.impact_analysis kf target in
  Format.printf "SP33_IMPACT_OK=true@.";
  Format.printf "SP33_IMPACT_COUNT=%d@." (List.length imp)

let main () =
  match Sys.getenv_opt "SP_PROBE_MODE" with
  | Some "SP23_nb_calls" -> run_sp23 ()
  | Some "SP32_sec_addr" -> run_sp32 ()
  | Some "SP33_sec_top_crash" -> run_sp33 ()
  | Some m -> failwith ("unknown SP_PROBE_MODE: " ^ m)
  | None -> ()

let () = Boot.Main.extend main
