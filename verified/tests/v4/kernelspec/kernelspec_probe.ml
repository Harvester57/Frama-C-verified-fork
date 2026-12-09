(* Minimal Frama-C probe for KernelSpec v4 drop-in verification (#212 and #215).
   Compiled at check time via:
     ocamlfind ocamlopt -shared -package frama-c.kernel -open Frama_c_kernel \
       kernelspec_probe.ml -o kernelspec_probe.cmxs
   Driven by environment variables:
     KS_EMITS : "E:name:T|DK|FIR|FAR:hyp,hyp;..."
     KS_QUERY : "A,D;D,A" (multiple query orders separated by ';') *)

open Cil_types

let emitters =
  Array.init 4 (fun i ->
      Emitter.create (Printf.sprintf "KsProbeE%d" (i + 1))
        [ Emitter.Property_status ] ~correctness:[] ~tuning:[])

let reset_emitter =
  Emitter.create "KsProbeReset"
    [ Emitter.Property_status ] ~correctness:[] ~tuning:[]

let feedback_name (s : Property_status.Feedback.t) =
  match s with
  | Never_tried -> "CNeverTried"
  | Considered_valid -> "CConsideredValid"
  | Valid -> "CValid"
  | Valid_under_hyp -> "CValidUnderHyp"
  | Unknown -> "CUnknown"
  | Invalid -> "CInvalid"
  | Invalid_under_hyp -> "CInvalidUnderHyp"
  | Invalid_but_dead -> "CInvalidButDead"
  | Valid_but_dead -> "CValidButDead"
  | Unknown_but_dead -> "CUnknownButDead"
  | Inconsistent -> "CInconsistent"

let status_of = function
  | "T" -> Property_status.True
  | "DK" -> Dont_know
  | "FIR" -> False_if_reachable
  | "FAR" -> False_and_reachable
  | s -> failwith ("kernelspec_probe: unknown status " ^ s)

let split c s =
  List.filter (fun x -> x <> "") (String.split_on_char c s)

let reset_count = ref 0
let reset_memo () =
  incr reset_count;
  let p =
    Property.ip_other
      (Printf.sprintf "ks_probe_reset_%d" !reset_count)
      (OLGlob Kernel.gen_loc)
  in
  Property_status.emit reset_emitter ~hyps:[] p Property_status.Dont_know

let named_annotations () =
  let l = ref [] in
  Annotations.iter_all_code_annot (fun stmt _ ca ->
      let names =
        match ca.annot_content with
        | AAssert (_, p) | AInvariant (_, _, p) -> p.tp_statement.pred_name
        | _ -> []
      in
      let kf = Kernel_function.find_englobing_kf stmt in
      List.iter
        (fun n -> l := (n, Property.ip_of_code_annot_single kf stmt ca) :: !l)
        names);
  !l

let find_named tbl n =
  try List.assoc n tbl
  with Not_found -> failwith ("kernelspec_probe: no annotation named " ^ n)

let run () =
  let tbl = named_annotations () in
  (match Sys.getenv_opt "KS_EMITS" with
   | None -> ()
   | Some sc ->
     List.iter
       (fun item ->
          match String.split_on_char ':' item with
          | [ e; n; s; hyps ] ->
            let hyps = List.map (find_named tbl) (split ',' hyps) in
            Property_status.emit
              emitters.(int_of_string e - 1)
              ~hyps
              (find_named tbl n)
              (status_of s)
          | _ -> failwith ("kernelspec_probe: bad emission " ^ item))
       (split ';' sc));
  match Sys.getenv_opt "KS_QUERY" with
  | None -> ()
  | Some q ->
    let orders = List.map (split ',') (split ';' q) in
    List.iteri
      (fun k names ->
         reset_memo ();
         List.iter
           (fun n ->
              let s = feedback_name (Property_status.Feedback.get (find_named tbl n)) in
              Format.printf "[ks-probe] order %d consolidated %s: %s@." (k + 1) n s)
           names)
      orders

let () = Boot.Main.extend run
