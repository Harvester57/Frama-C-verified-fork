open Cil_types
open Logic_ptree

let typer _context _loc _tree = Ext_id 42
let short_printer _printer fmt _kind = Format.fprintf fmt "HS: some content"

let () =
  Acsl_extension.register
    ~plugin:"test" "without_short" Esyntax_list Ext_global typer false;
  Acsl_extension.register
    ~plugin:"test" "has_short" Esyntax_list Ext_global typer ~short_printer
    false

let process_global _ = function
  | Dextended(e, _, _) -> Kernel.feedback "%a" Cil_printer.pp_short_extended e
  | _ -> ()

let () = Boot.Main.extend (fun () -> Annotations.iter_global process_global)
