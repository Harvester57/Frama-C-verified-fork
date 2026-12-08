(* Direct kernel API probe for non-Eva defects that are normalized by the C
   front end in default CLI mode (issue #211: Cil.constFold CastE to IBool).
   Loaded via -load-module into native and verified non-Eva Frama-C. *)

open Frama_c_kernel

let run_probe () =
  Ast.compute ();
  let loc = Fileloc.unknown in
  (* #211: Cil.constFold true (CastE(TInt IBool, 256)) must fold to 1, not 0. *)
  let e_256 = Cil.kinteger ~loc Cil_types.IInt 256 in
  let e_cast = Cil.new_exp ~loc (Cil_types.CastE (Cil_const.boolType, e_256)) in
  let folded = Cil.constFold true e_cast in
  let obs, sound =
    match Cil.constFoldToInt folded with
    | Some z -> Z.to_string z, Z.equal z Z.one
    | None -> Format.asprintf "%a" Cil_printer.pp_exp folded, false
  in
  let line =
    Printf.sprintf "{\"id\": \"ne211_constfold_bool_cast\", \"observed\": \"%s\", \"sound\": %b}\n"
      (String.escaped obs) sound
  in
  match Sys.getenv_opt "NEPROBE_OUT" with
  | None -> print_string line
  | Some path ->
    let oc = open_out path in
    output_string oc line;
    close_out oc

let () = Boot.Main.extend run_probe
