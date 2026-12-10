(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(* -------------------------------------------------------------------------- *)
(* --- Driver for External Files                                          --- *)
(* -------------------------------------------------------------------------- *)

open Qed.Logic
open Lexing
open Drvlexer

let dkey = Wp_parameters.register_category "driver"

let pretty fmt = function
  | EOF -> Format.pp_print_string fmt "<eof>"
  | KEY a | ID a -> Format.fprintf fmt "'%s'" a
  | LINK s -> Format.fprintf fmt "\"%s\"" s
  | BOOLEAN | INTEGER | REAL | INT _ | FLT _  | KIND _ ->
    Format.pp_print_string fmt "<type>"

type input = {
  lexbuf : Lexing.lexbuf ;
  mutable position : Lexing.position ;
  mutable current : token ;
}

let skip input =
  if input.current <> EOF then
    begin
      input.position <- input.lexbuf.lex_curr_p ;
      input.current <- tok input.lexbuf ;
    end

let token input = input.current

let source input = input.position

let key input a = match token input with
  | KEY b when a=b -> skip input ; true
  | _ -> false

let skipkey input a = match token input with
  | KEY b when a=b -> skip input
  | _ -> failwith (Printf.sprintf "Missing '%s'" a)

let ident input = match token input with
  | ID x | LINK x -> skip input ; x
  | _ -> failwith "missing identifier"

let kind input =
  (* Verified drop-in (WpGap_core, issue #429): delegate ACSL type-token kind
     resolution to Wp_gap_core_rocq.driver_kind_fixed so BOOLEAN maps to B. *)
  let module W = Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq in
  let map_acsl at =
    match W.driver_kind_fixed at with
    | W.KB -> LogicBuiltins.B
    | W.KZ -> LogicBuiltins.Z
    | W.KR -> LogicBuiltins.R
    | W.KA | W.KI _ | W.KF _ -> LogicBuiltins.A
  in
  let kd =
    let open LogicBuiltins in
    match token input with
    | INTEGER -> map_acsl W.ATInt
    | REAL -> map_acsl W.ATReal
    | BOOLEAN -> map_acsl W.ATBool
    | INT i -> I (Ctypes.c_int i)
    | FLT f -> F (Ctypes.c_float f)
    | KIND x -> x
    | ID _ -> map_acsl W.ATOther
    | _ -> failwith "<type> expected"
  in skip input ; kd

let parameter input =
  let k = kind input in
  match token input with
  | ID _ -> skip input ; k
  | _ -> k

let rec parameters input =
  if key input ")" then [] else
    let p = parameter input in
    if key input "," then p :: parameters input else
    if key input ")" then [p] else
      failwith "Missing ',' or ')'"

let signature input =
  if key input "(" then parameters input else []

let link input =
  match token input with
  | LINK f -> skip input ; f
  | _ -> failwith "String expected"

let input_string input =
  match token input with
  | LINK f | ID f -> skip input ; f
  | _ -> failwith "String or ident expected"

let op = {
  invertible = false ;
  associative = false ;
  commutative = false ;
  idempotent = false ;
  neutral = E_none ;
  absorbent = E_none ;
}

let op_elt input =
  let op = input_string input in
  skipkey input ":" ;
  match op with
  | "0" -> E_int 0
  | "1" -> E_int 1
  | "-1" -> E_int (-1)
  | "\\true" -> E_true
  | "\\false" -> E_false
  | _ ->
    match LogicBuiltins.constant op with
    | ACSLDEF -> failwith (Printf.sprintf "Symbol '%s' not found" op)
    | HACK _ -> failwith (Printf.sprintf "Symbol '%s' hacked" op)
    | LFUN lfun -> E_fun(lfun,[])

let rec op_link op input =
  match token input with
  | LINK _ ->
    Operator op, link input
  | ID "associative" -> skip input ; skipkey input ":" ;
    op_link { op with associative = true } input
  | ID "commutative" -> skip input ; skipkey input ":" ;
    op_link { op with commutative = true } input
  | ID "ac" -> skip input ; skipkey input ":" ;
    op_link { op with commutative = true ; associative = true } input
  | ID "idempotent" -> skip input ; skipkey input ":" ;
    op_link { op with idempotent = true } input
  | ID "invertible" -> skip input ; skipkey input ":" ;
    op_link { op with invertible = true } input
  | ID "neutral" ->
    skip input ; let e = op_elt input in
    op_link { op with neutral = e } input
  | ID "absorbent" ->
    skip input ; let e = op_elt input in
    op_link { op with absorbent = e } input
  | ID t -> failwith (Printf.sprintf "Unknown tag '%s'" t)
  | _ -> failwith "Missing <tag> or <link>"

let logic_link input =
  match token input with
  | LINK _ ->
    Function, link input
  | ID "constructor" ->
    skip input ; skipkey input ":" ;
    Qed.Logic.Constructor, link input
  | ID "injective" ->
    skip input ; skipkey input ":" ;
    Injection, link input
  | _ -> op_link op input

let rec parse input =
  match token input with
  | EOF -> ()
  | KEY "type" ->
    skip input ;
    let name = ident input in
    let source = source input in
    skipkey input "=" ;
    let link = link input in
    LogicBuiltins.add_type ~loc:(Fileloc.of_lexing_pos source) name ~link ;
    skipkey input ";" ;
    parse input
  | KEY "ctor" ->
    skip input ;
    let name = ident input in
    let source = source input in
    let args = signature input in
    skipkey input "=" ;
    let link = link input in
    LogicBuiltins.add_ctor ~loc:(Fileloc.of_lexing_pos source) name args ~link ;
    skipkey input ";" ;
    parse input
  | KEY "logic" ->
    skip input ;
    let result = kind input in
    let name = ident input in
    let src = source input in
    let args = signature input in
    if key input ":=" then
      begin
        let alias = ident input in
        LogicBuiltins.add_alias
          ~loc:(Fileloc.of_lexing_pos src)
          name args ~alias ;
      end
    else
      begin
        skipkey input "=" ;
        let category,link = logic_link input in
        LogicBuiltins.add_logic
          ~loc:(Fileloc.of_lexing_pos src)
          ~category result name args ~link ;
      end ;
    skipkey input ";" ;
    parse input
  | KEY "predicate" ->
    skip input ;
    let name = ident input in
    let source = source input in
    let args = signature input in
    if key input ":=" then
      begin
        let alias = ident input in
        LogicBuiltins.add_alias
          ~loc:(Fileloc.of_lexing_pos source)
          name args ~alias ;
      end
    else
      begin
        skipkey input "=" ;
        let link = link input in
        LogicBuiltins.add_predicate
          ~loc:(Fileloc.of_lexing_pos source)
          name args ~link ;
      end ;
    skipkey input ";" ;
    parse input
  | _ -> failwith "Unexpected entry"

let load_file ?(ontty=`Transient) file =
  try
    Wp_parameters.feedback ~dkey:dkey ~ontty "Loading driver '%a'"
      Filepath.pretty file;
    let inc = open_in (Filepath.to_string_abs file) in
    let lex = Lexing.from_channel inc in
    let position = {
      lex.lex_curr_p with pos_fname = Filepath.to_string_abs file
    } in
    lex.lex_curr_p <- position ;
    lex.lex_start_p <- position ;
    let current = tok lex in
    let input = { current ; position = position ; lexbuf = lex } in
    try
      parse input ;
      close_in inc
    with Failure msg ->
      close_in inc ;
      let source = lex.lex_start_p in
      Wp_parameters.abort ~current:false
        ~loc:(Fileloc.of_lexing_pos source) "(Driver Error) %s (at %a)" msg
        pretty (token input)
  with exn ->
    Wp_parameters.abort
      ~current:false
      "Error in driver '%a': %s" Filepath.pretty file (Printexc.to_string exn)

let loaded : (Filepath.t list, LogicBuiltins.driver) Hashtbl.t =Hashtbl.create 10
let load_driver () =
  let drivers = Wp_parameters.Drivers.get () in
  begin try
      Hashtbl.find loaded drivers
    with Not_found ->
      let driver_basename (file : Filepath.t) =
        let base = Filepath.basename file in
        try Filename.chop_extension base
        with Invalid_argument _ -> base in
      let drvs = List.map driver_basename drivers in
      let id = String.concat "_" drvs in
      let descr = String.concat "," drvs in
      let configure ()=
        let default = Wp_parameters.Share.get_file "wp.driver" in
        let feedback = Wp_parameters.Share.is_set () in
        let ontty = if feedback then `Message else `Transient in
        load_file ~ontty default;
        List.iter load_file drivers
      in
      let driver = LogicBuiltins.new_driver ~id ~descr ~configure () in
      Hashtbl.add loaded drivers driver; driver
  end
