(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Logic_typing
open Logic_ptree

type extension_preprocessor =
  extension_content -> extension_content
type extension_typer =
  typing_context -> Fileloc.t -> extension_content -> acsl_extension_content
type extension_visitor =
  Cil.cilVisitor -> acsl_extension_content -> acsl_extension_content Cil.visitAction
type extension_printer =
  Printer_api.extensible_printer_type -> Format.formatter ->
  acsl_extension_content -> unit
type extension_same =
  acsl_extension_content -> acsl_extension_content -> Ast_diff.is_same_env -> bool
type extension_module_importer =
  module_builder -> Fileloc.t -> string list -> unit

type register_extension =
  plugin:string -> string ->
  ?preprocessor:extension_preprocessor -> extension_typer ->
  ?visitor:extension_visitor ->
  ?printer:extension_printer -> ?short_printer:extension_printer ->
  ?is_same_ext:extension_same -> bool ->
  unit

type extension = {
  preprocessor: extension_preprocessor ;
  typer: extension_typer ;
  status: bool ;
  plugin: string ;
  category: ext_category ;
  syntax: ext_syntax ;
  scope: (string * ext_syntax) list ;
  visitor: extension_visitor ;
  printer: extension_printer ;
  short_printer: extension_printer ;
  is_same_ext: extension_same;
}

type extension_importer = {
  plugin: string;
  importer: extension_module_importer;
}

let rec default_printer_block printer fmt (clause,content) =
  match content with
  | Ext_record (id,_) ->
    Format.fprintf fmt "@[<v 2>@[%s %s {@]@\n%a}@]"
      clause id (default_printer printer) content
  | _ ->
    Format.fprintf fmt "@[<hov 2>%s %a;@]"
      clause (default_printer printer) content

and default_printer printer fmt = function
  | Ext_id i -> Format.pp_print_int fmt i
  | Ext_terms ts -> Pretty_utils.pp_list ~sep:",@ " printer#term fmt ts
  | Ext_preds ps -> Pretty_utils.pp_list ~sep:",@ " printer#predicate fmt ps
  | Ext_record (_,an) ->
    Pretty_utils.pp_list ~pre:"@[<v 0>" ~suf:"@]@\n" ~sep:"@\n"
      (default_printer_block printer) fmt an

let default_short_printer clause _printer fmt _ext_content =
  Format.pp_print_string fmt clause

let rec default_is_same_ext ext1 ext2 env =
  match ext1, ext2 with
  | Ext_id n1, Ext_id n2 -> n1 = n2
  | Ext_terms l1, Ext_terms l2 ->
    Ast_diff.is_same_list Ast_diff.is_same_term l1 l2 env
  | Ext_preds l1, Ext_preds l2 ->
    Ast_diff.is_same_list Ast_diff.is_same_predicate l1 l2 env
  | Ext_record(s1,l1), Ext_record(s2,l2) ->
    s1 = s2 && Ast_diff.is_same_list default_is_same_ext_content l1 l2 env
  | (Ext_id _ | Ext_terms _ | Ext_preds _ | Ext_record _), _ -> false

and default_is_same_ext_content (s1,ext1) (s2,ext2) env =
  s1 = s2 && default_is_same_ext ext1 ext2 env

let check_scope clause = function
  | (Esyntax_list | Esyntax_default | Esyntax_behavior | Esyntax_value |
     Esyntax_function | Esyntax_predicate | Esyntax_typedef ), [] -> ()
  | (Esyntax_block | Esyntax_control), [] ->
    let msg =
      Format.sprintf
        "Acsl_extension.register(scope): ACSL extension %s requires a non-empty scope."
        clause
    in
    raise (Invalid_argument msg)
  | (Esyntax_block | Esyntax_control), _ -> ()
  | _, _ ->
    let msg =
      Format.sprintf
        "Acsl_extension.register(scope): ACSL extension %s requires an empty scope."
        clause
    in
    raise (Invalid_argument msg)

let check_cat clause = function
  | (Esyntax_block | Esyntax_list), _ -> ()
  | (Esyntax_control | Esyntax_function | Esyntax_predicate |
     Esyntax_typedef), Ext_global -> ()
  | _, _ ->
    let msg =
      Format.sprintf
        "Acsl_extension.register(category): Trying to register ACSL extension \
         %s for an incompatible pair of syntax and category." clause
    in
    raise (Invalid_argument msg)

let make
    ~plugin
    clause syntax category
    ?(scope = [])
    ?(preprocessor=Fun.id)
    typer
    ?(visitor=fun _ _ -> Cil.DoChildren)
    ?(printer=default_printer)
    ?(short_printer=default_short_printer clause)
    ?(is_same_ext=default_is_same_ext)
    status : extension =
  check_scope clause (syntax, scope);
  check_cat clause (syntax, category);
  { preprocessor; typer; status; plugin; category; syntax; scope; visitor;
    printer; short_printer; is_same_ext }

let make_importer ~plugin importer : extension_importer =
  { plugin; importer }

module Extensions = struct
  (* Hash table for extension_common. A name can be use by different plugins to
     register an extension so we keep a list. *)
  let ext_tbl : (string, extension list) Hashtbl.t =
    Hashtbl.create 5

  (* Hash table for extension_importer. A name can be use by different plugins
     to register an extension so we keep a list. *)
  let ext_importer_tbl : (string, extension_importer list) Hashtbl.t =
    Hashtbl.create 5

  let add_to_list tbl key value =
    match Hashtbl.find_opt tbl key with
    | None -> Hashtbl.add tbl key [value]
    | Some values -> Hashtbl.replace tbl key (value :: values)

  (* [get_plugin] is a getter to access the [plugin] field from extension_*
     types, to keep this function generic. *)
  let mem_gen ~get_plugin tbl ~plugin clause =
    match Hashtbl.find_opt tbl clause with
    | None -> false
    | Some [] -> assert false
    | Some [e] -> String.equal plugin (get_plugin e)
    (* Ambiguity on name, look for an extension with the right plugin. *)
    | Some l -> List.exists (fun e -> String.equal plugin (get_plugin e)) l

  (* Generic function for find functions, catch Not_found and throw a fatal
     instead. [get_plugin] is a getter to access the [plugin] field from
     extension_* types, to keep this function generic. *)
  let find_gen ~get_plugin data tbl ~plugin clause =
    try
      match Hashtbl.find tbl clause with
      | [] -> assert false
      | [e] -> if String.equal plugin (get_plugin e) then e else raise Not_found
      | l -> List.find (fun e -> String.equal plugin (get_plugin e)) l
    with Not_found ->
      Kernel.fatal ~current:true "Unsupported %s extension named '\\%s::%s'"
        data plugin clause

  let get_plugin (e : extension) = e.plugin

  let get_plugin_importer (e : extension_importer) = e.plugin

  let find =
    find_gen ~get_plugin:get_plugin "clause" ext_tbl

  let find_importer =
    find_gen ~get_plugin:get_plugin_importer "module importer" ext_importer_tbl

  let category ~plugin clause = (find ~plugin clause).category

  let syntax ~plugin clause = (find ~plugin clause).syntax

  let scope ~plugin clause = (find ~plugin clause).scope

  let importer ~plugin clause = (find_importer ~plugin clause).importer

  let is_extension = mem_gen ~get_plugin:get_plugin ext_tbl

  let is_importer = mem_gen ~get_plugin:get_plugin_importer ext_importer_tbl

  let fullclause plugin clause =
    if Datatype.String.equal plugin "kernel"
    then clause
    else Format.sprintf "\\%s::%s" plugin clause

  let register ~plugin clause syntax cat ?scope
      ?preprocessor typer ?visitor ?printer ?short_printer ?is_same_ext status =
    Kernel.debug ~dkey:Kernel.dkey_acsl_extension
      "Registering ACSL extension %s" (fullclause plugin clause);
    let info = make ~plugin clause syntax cat ?scope ?preprocessor typer
        ?visitor ?printer ?short_printer ?is_same_ext status
    in
    if is_extension ~plugin:"kernel" clause ||
       Logic_lexer.is_acsl_keyword clause then
      Kernel.warning ~wkey:Kernel.wkey_acsl_extension
        "Trying to register ACSL extension %s reserved by frama-c. \
         Rename this extension to avoid conflict. Ignored \
         extension" clause
    else begin
      if is_extension ~plugin clause then
        Kernel.warning ~wkey:Kernel.wkey_acsl_extension
          "Trying to register ACSL extension %s twice with plugin %s. \
           Ignoring the second extension"
          clause plugin
      else begin
        add_to_list ext_tbl clause info
      end
    end

  let register_module_importer ~plugin clause importer =
    Kernel.debug ~dkey:Kernel.dkey_acsl_extension
      "Registering module importer extension %s" (fullclause plugin clause);
    if is_importer ~plugin:"kernel" clause then
      Kernel.warning ~wkey:Kernel.wkey_acsl_extension
        "Trying to register module importer extension %s reserved by frama-c. \
         Rename to avoid conflict with the kernel. Ignored module importer" clause
    else
      begin
        if is_importer ~plugin clause then
          Kernel.warning ~wkey:Kernel.wkey_acsl_extension
            "Trying to register module importer extension %s twice with plugin \
             %s. Ignoring the second extension" clause plugin
        else
          add_to_list ext_importer_tbl clause (make_importer ~plugin importer)
      end

  let preprocess ~plugin clause = (find ~plugin clause).preprocessor

  let typing ~plugin clause typing_context loc es =
    let ext_info = find ~plugin clause in
    let status = ext_info.status in
    let typer =  ext_info.typer in
    let normal_error = ref false in
    let has_error _ = normal_error := true in
    let wrapper =
      typing_context.on_error (typer typing_context loc) has_error
    in
    try status, wrapper es
    with
    | (Log.AbortError _ | Log.AbortFatal _) as exn -> raise exn
    | exn when not !normal_error ->
      Kernel.fatal "Typechecking ACSL extension %s raised exception %s"
        clause (Printexc.to_string exn)

  let visit ~plugin clause = (find ~plugin clause).visitor

  let print ~plugin clause printer fmt content =
    let ext = find ~plugin clause in
    let plugin = get_plugin ext in
    let full_clause = fullclause plugin clause in
    let pp = ext.printer printer in
    match content with
    | Ext_record (id,_) ->
      Format.fprintf fmt "@[<v 2>@[%s %s {@]@\n%a}@]" full_clause id pp content
    | _ ->
      Format.fprintf fmt "@[<hov 2>%s %a;@]" full_clause pp content

  let short_print ~plugin clause printer fmt content =
    let pp = (find ~plugin clause).short_printer in
    Format.fprintf fmt "%a" (pp printer) content

  let is_same_ext ~plugin clause ext1 ext2 =
    let is_same = (find ~plugin clause).is_same_ext in
    is_same ext1 ext2

  (* Called if we cannot discriminate between several extensions. Cannot happen
     if the parameter [plugin] is provided to mem/find functions. *)
  let throw_ambiguity_error ~get_plugin clause l =
    let pp_plugin fmt e = Format.fprintf fmt "%s" (get_plugin e) in
    Kernel.abort ~current:true
      "Conflicts on extension named '%s' registered by different \
       plugins (%a), use '\\plugin::ext_clause' syntax to avoid this ambiguity"
      clause (Pretty_utils.pp_list ~pre:"" ~suf:"" ~sep:",@ " pp_plugin) l

  let find_plugin ~get_plugin tbl ~plugin clause =
    match plugin with
    | Some plugin ->
      if mem_gen ~get_plugin tbl ~plugin clause then plugin
      else raise Not_found
    | None ->
      match Hashtbl.find_opt tbl clause with
      | None -> raise Not_found
      | Some [] -> assert false
      | Some [e] -> get_plugin e
      | Some l -> throw_ambiguity_error ~get_plugin clause l

  let extension_from ?plugin clause =
    find_plugin ~get_plugin:get_plugin ext_tbl ~plugin clause

  let importer_from ?plugin clause =
    find_plugin ~get_plugin:get_plugin_importer ext_importer_tbl ~plugin clause
end

(* Registration functions *)

let register = Extensions.register
let register_behavior ~plugin clause =
  Extensions.register ~plugin clause Esyntax_list Ext_contract ~scope:[]
let register_global ~plugin clause =
  Extensions.register ~plugin clause Esyntax_list Ext_global ~scope:[]
let register_global_block ~plugin clause =
  Extensions.register ~plugin clause Esyntax_block Ext_global ~scope:[]
let register_code_annot ~plugin clause =
  Extensions.register ~plugin clause Esyntax_list Ext_code_annot_stmt ~scope:[]
let register_code_annot_next_stmt ~plugin clause =
  Extensions.register ~plugin clause Esyntax_list Ext_code_annot_next_stmt
    ~scope:[]
let register_code_annot_next_loop ~plugin clause =
  Extensions.register ~plugin clause Esyntax_list Ext_code_annot_loop ~scope:[]
let register_code_annot_next_both ~plugin clause =
  Extensions.register ~plugin clause Esyntax_list Ext_code_annot_loop_and_stmt
    ~scope:[]
let register_module_importer =
  Extensions.register_module_importer

(* Setup global references *)

let () =
  Logic_env.set_extension_handler
    ~category:Extensions.category
    ~syntax:Extensions.syntax
    ~scope:Extensions.scope
    ~is_extension: Extensions.is_extension
    ~is_importer:Extensions.is_importer
    ~preprocess: Extensions.preprocess
    ~extension_from: Extensions.extension_from
    ~importer_from: Extensions.importer_from;
  Logic_typing.set_extension_handler
    ~is_extension: Extensions.is_extension
    ~typer: Extensions.typing
    ~importer: Extensions.importer;
  Cil.set_extension_handler
    ~visit: Extensions.visit ;
  Cil_printer.set_extension_handler
    ~print: Extensions.print
    ~short_print:Extensions.short_print;
  Ast_diff.set_extension_diff
    ~is_same_ext: Extensions.is_same_ext
[@@alert "-acsl_extension_handler"]
