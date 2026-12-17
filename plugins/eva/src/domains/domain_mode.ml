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
  let none = { current = no_permission; calls = no_permission; }

  let to_string t =
    let string_if c b = if b then c else "" in
    string_if "r" t.current.read ^ string_if "w" t.current.write ^
    string_if "R" t.calls.read ^ string_if "W" t.calls.write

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

  let pretty_string_via_core t =
    (* EvaGap_core (#438): total verified pretty-printing via
       api_domain_mode_pretty instead of Datatype.undefined crash. *)
    decode_pretty_mode (fun () -> to_string t)
      (Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.api_domain_mode_pretty
         (to_core_mode t))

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
          Format.pp_print_string fmt (pretty_string_via_core t)
      end)

  let check str =
    String.iter
      (fun c ->
         if Char.lowercase_ascii c <> 'r' && Char.lowercase_ascii c <> 'w'
         then raise (Invalid_argument ("invalid mode " ^ str)))
      str

  let of_string str =
    check str;
    let calls =
      { read = String.contains str 'R';
        write = String.contains str 'W'; }
    and current =
      { read = String.contains str 'r';
        write = String.contains str 'w'; }
    in
    { current; calls; }
end

module Function_Mode = struct
  include Datatype.Pair (Kernel_function) (Mode)

  let of_string str =
    let get_function str =
      try Globals.Functions.find_by_name str
      with Not_found -> raise (Invalid_argument ("no function " ^ str))
    in
    match String.split_on_char '-' str with
    | [ kf; "" ] -> get_function kf, Mode.none
    | _ ->
      match String.split_on_char '+' str with
      | [ kf ]       -> get_function kf, Mode.default
      | [ kf; "" ]   -> get_function kf, Mode.all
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
