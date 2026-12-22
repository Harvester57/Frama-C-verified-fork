(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

type permission = { read: bool; write: bool; }
type mode = { current: permission; calls: permission; }

type function_mode = Kernel_function.t * mode

module Mode = struct
  let all_permission = { read = true; write = true; }
  let no_permission = { read = false; write = false; }

  let default = { current = all_permission; calls = no_permission; }
  let all = { current = all_permission; calls = all_permission; }

  let to_string t =
    Eva_v7_domain_product.mode_to_string
      ~read:t.current.read ~write:t.current.write
      ~call_read:t.calls.read ~call_write:t.calls.write

  let to_core_mode t =
    let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
    if not t.current.read && not t.current.write
       && not t.calls.read && not t.calls.write
    then EG.DMDisabled
    else if t.current.read && t.current.write
            && t.calls.read && t.calls.write
    then EG.DMEnabled
    else
      let bits =
        (if t.current.read then 1 else 0)
        + (if t.current.write then 2 else 0)
        + (if t.calls.read then 4 else 0)
        + (if t.calls.write then 8 else 0)
      in
      EG.DMRestricted (Z.of_int bits)

  let decode_pretty_mode fallback = function
    | Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.PROk tag ->
      if Z.equal tag Z.zero then "none"
      else if Z.equal tag Z.one then "all"
      else fallback ()
    | Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.PRAssertFailure ->
      fallback ()

  include Datatype.Make_with_collections
      (struct
        include Datatype.Serializable_undefined
        type t = mode
        let name = "Domain_mode.Mode"
        let reprs = [ default ]
        let compare = Stdlib.compare
        let equal = Datatype.from_compare
        let hash = Hashtbl.hash
        let pretty fmt t =
          (* EvaGap_core (#438): total verified pretty-printing via
             api_domain_mode_pretty instead of Datatype.undefined crash. *)
          let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
          Format.pp_print_string fmt
            (decode_pretty_mode (fun () -> to_string t)
               (EG.api_domain_mode_pretty (to_core_mode t)))
      end)

  let of_string str =
    match Eva_v7_domain_product.mode_of_string_opt str with
    | None -> raise (Invalid_argument ("invalid mode " ^ str))
    | Some (read, write, call_read, call_write) ->
      { current = { read; write }; calls = { read = call_read; write = call_write } }
end

module Function_Mode = struct
  include Datatype.Pair (Kernel_function) (Mode)

  let of_string str =
    let get_function str =
      try Globals.Functions.find_by_name str
      with Not_found -> raise (Invalid_argument ("no function " ^ str))
    in
    let parse_mode suffix =
      match Eva_v7_domain_product.fmode_parse_suffix suffix with
      | None -> raise (Invalid_argument ("invalid mode " ^ str))
      | Some (read, write, call_read, call_write) ->
        { current = { read; write }; calls = { read = call_read; write = call_write } }
    in
    match String.split_on_char '-' str with
    | [ kf; "" ] -> get_function kf, parse_mode `Minus
    | _ ->
      match String.split_on_char '+' str with
      | [ kf ]       -> get_function kf, parse_mode `Bare
      | [ kf; "" ]   -> get_function kf, parse_mode (`Plus "")
      | [ kf; mode ] -> get_function kf, Mode.of_string mode
      | _ -> raise (Invalid_argument ("invalid argument " ^ str))

  let to_string (kf, mode) =
    Eva_v7_domain_product.format_function_mode
      (Kernel_function.get_name kf)
      ~mode_str:(Mode.to_string mode)
      ~read:mode.current.read
      ~write:mode.current.write
      ~call_read:mode.calls.read
      ~call_write:mode.calls.write
end

include Datatype.List (Function_Mode)
