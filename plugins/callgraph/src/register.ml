(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

let main () =
  if not (Options.Filename.is_empty ()) then
    if Options.Services.get () then Services.dump ()
    else Cg.dump ()

let () = Boot.Main.extend main
