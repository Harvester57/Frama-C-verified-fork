(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types

let error ?msg loc typing_context =
  typing_context.Logic_typing.error loc
    "invalid widen_hints annotation%a"
    (Pretty_utils.pp_opt ~pre:": " Format.pp_print_string) msg

type hint_vars =
  | HintAllVars (* "all" vars: static hint *)
  | HintVar of varinfo (* static hint *)
  | HintMem of exp * offset (* dynamic hint *)

type hint_lval = {
  vars : hint_vars;
  names : string list;
  loc : Fileloc.t;
}

type t = hint_lval * term list

(* Textual representation of the hint corresponding to "widen all variables". *)
let all_vars_str = "\"all\""

let pp_hvars fmt = function
  | HintAllVars -> Format.fprintf fmt "%s" all_vars_str
  | HintVar vi -> Format.fprintf fmt "%a" Printer.pp_varinfo vi
  | HintMem (e, offset) -> Format.fprintf fmt "%a" Printer.pp_lval (Mem e, offset)

exception Parse_error of string option

let parse_error ?msg () = raise (Parse_error msg)

(* Converts a [lexpr] list into a [term] list.
   Requires a non-empty list.
   Note that the hints are not actually parsed, i.e. they may be
   syntactically invalid. We cannot parse them here because global variables
   are not available yet, so we defer parsing to Value. *)
let terms_of_hints typing_context hints =
  if hints = [] then parse_error ~msg:"no hints" ()
  else
    List.map (fun hint ->
        (typing_context.Logic_typing.type_term
           typing_context typing_context.Logic_typing.pre_state hint))
      hints

(* Parses [arg] using [typing_context].
   This function filters special cases ("all" variables, global label)
   to parse them using specific rules.
   All other cases are redispatched to the standard logic typer. *)
let rec parse_lval typing_context loc arg =
  let open Logic_ptree in
  match arg.lexpr_node with
  | PLnamed (name, node) (* global:x *) ->
    if name <> "global" then
      parse_error ~msg:("invalid label " ^ name) ()
    else
      let term = parse_lval typing_context loc node in
      { term with term_name = [name] }
  | PLconstant (StringConstant str) when str = "all" (* "all" variables *) ->
    Logic_const.tstring ~loc all_vars_str
  | _ ->
    let open Logic_typing in
    typing_context.type_term typing_context typing_context.pre_state arg

(* Converts the parsing tokens to a list of terms. May raise Kernel.error. *)
let terms_of_parsed_widen_hints typing_context loc args =
  try
    match args with
    | arg :: hints ->
      let var = parse_lval typing_context loc arg in
      var, terms_of_hints typing_context hints
    | [] -> parse_error ()
  with Parse_error msg ->
    error ?msg loc typing_context

exception Invalid_hint

(* given a list of terms [var_term :: hint_terms], returns
   Some (var_string, hint_terms) or None in case of an error. *)
let widen_hint_terms_of_terms terms =
  try
    match terms with
    | lval_term :: hint_thresholds ->
      begin
        match lval_term with
        | {term_name; term_node = TConst (LStr s)} when s = all_vars_str ->
          let named_lval =
            {names = term_name; loc = lval_term.term_loc; vars = HintAllVars}
          in
          Some (named_lval, hint_thresholds)
        | {term_node = TLval tlv} ->
          let (lhost, offset) =
            Logic_to_c.term_lval_to_lval tlv
          in
          let hint_vars = match lhost with
            | Mem e -> HintMem (e, offset)
            | Var vi -> HintVar vi
          in
          let hint_lval =
            { names = lval_term.term_name; loc = lval_term.term_loc;
              vars = hint_vars }
          in
          Some (hint_lval, hint_thresholds)
        | _ ->
          Self.debug ~loc:lval_term.term_loc ~dkey:Log_key.debug_widen_hints
            "invalid var_term: %a@." Printer.pp_term lval_term;
          raise Invalid_hint
      end
    | _ ->
      Self.debug ~dkey:Log_key.debug_widen_hints "invalid terms: %a@."
        (Pretty_utils.pp_list ~sep:", " Printer.pp_term) terms;
      raise Invalid_hint
  with
  | Invalid_hint | Logic_to_c.No_conversion -> None

let typer typing_context loc = function
  | Logic_ptree.Ext_list args ->
    let var_term, hint_terms =
      terms_of_parsed_widen_hints typing_context loc args
    in
    let terms = var_term :: hint_terms in
    Ext_terms terms
  | _ -> typing_context.Logic_typing.error loc "Unexpected extension content."

let printer _pp fmt ext =
  match ext with
  | Ext_id _ -> assert false
  | Ext_preds _ -> assert false
  | Ext_record _ -> assert false
  | Ext_terms terms ->
    match widen_hint_terms_of_terms terms with
    | Some (hint_lval, hint_terms) ->
      Format.fprintf fmt "%a%a, %a"
        (Pretty_utils.pp_list ~sep:" " ~suf:":" Format.pp_print_string)
        hint_lval.names pp_hvars hint_lval.vars
        (Pretty_utils.pp_list ~sep:", " Printer.pp_term) hint_terms
    | None ->
      Format.fprintf fmt "<invalid widen_hints>"

let () =
  Acsl_extension.register
    ~plugin:"eva" "widen_hints" Esyntax_list Ext_code_annot_loop_and_stmt
    typer ~printer false

let get_widen_hints_annots stmt =
  Annotations.fold_code_annot
    (fun _emitter annot acc ->
       match annot with
       | {annot_content =
            AExtended (_, _, {ext_clause = "widen_hints"; ext_content = Ext_terms terms})} ->
         (* loop widen_hints *)
         acc @ [terms]
       | _ -> acc
    ) stmt []

(* Partitioning_core (#71) upgraded via EvaGap_core api_glue_fix_71:
   drop non-C logic lval widen hints cleanly across statement annotations. *)
let filter_valid_widen_hints parsed_arr parsed_opts =
  let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
  let idx_opts =
    List.mapi
      (fun i o -> match o with Some _ -> Some (Z.of_int i) | None -> None)
      parsed_opts
  in
  List.rev_map
    (fun zi -> Option.get parsed_arr.(Z.to_int zi))
    (EG.api_glue_fix_71 idx_opts)

let get_stmt_widen_hint_terms s =
  match get_widen_hints_annots s with
  | [] -> []
  | terms ->
    let parsed_opts = List.map widen_hint_terms_of_terms terms in
    let parsed_arr = Array.of_list parsed_opts in
    filter_valid_widen_hints parsed_arr parsed_opts

let is_global (hlv, _wh) =
  List.mem "global" hlv.names

let is_dynamic (hlv, _wh) =
  match hlv.vars with
  | HintMem _ -> true
  | _ -> false
