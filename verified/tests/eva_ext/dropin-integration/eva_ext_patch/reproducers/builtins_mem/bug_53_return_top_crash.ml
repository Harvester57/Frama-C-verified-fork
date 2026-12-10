(* BMEM-05 / GitHub issue #53 (Crash):
 * builtins_string.ml:302-305, 382-383 (return_top)
 * Inside `with Abstract_interp.Error_Top | Cvalue.V.Not_based_on_null`,
 * return_top ~length:false calls Cvalue.V.fold_bases on str, re-raising
 * uncaught Abstract_interp.Error_Top when str = Cvalue.V.top.
 *)
open Frama_c_kernel

let () =
  Boot.Main.extend (fun () ->
    let top_ptr = Cvalue.V.top in
    let ch_a = Cvalue.V.inject_int (Z.of_int 97) in
    let check name f args =
      try
        let v, alarm = f Cvalue.Model.empty_map args in
        Printf.printf "%s: OK %s alarm=%b\n%!"
          name (Format.asprintf "%a" Cvalue.V.pretty v) alarm
      with exn ->
        Printf.printf "%s: CRASH %s\n%!" name (Printexc.to_string exn)
    in
    check "strchr_v_top" Eva__Builtins_string.frama_c_strchr_wrapper [top_ptr; ch_a];
    check "wcschr_v_top" Eva__Builtins_string.frama_c_wcschr_wrapper [top_ptr; ch_a];
    check "strlen_v_top" Eva__Builtins_string.frama_c_strlen_wrapper [top_ptr])
