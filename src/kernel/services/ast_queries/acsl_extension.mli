(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** ACSL extensions registration module
    @since 21.0-Scandium
*)

open Cil_types
open Logic_typing
open Logic_ptree

(** Untyped ACSL extensions transformers *)
type extension_preprocessor =
  extension_content -> extension_content

(** Transformers from untyped to typed ACSL extension *)
type extension_typer =
  typing_context -> Fileloc.t -> extension_content -> acsl_extension_content

(** Visitor functions for ACSL extensions *)
type extension_visitor =
  Cil.cilVisitor -> acsl_extension_content -> acsl_extension_content Cil.visitAction

type extension_module_importer =
  module_builder -> Fileloc.t -> string list -> unit

(** Pretty printers for ACSL extensions *)
type extension_printer =
  Printer_api.extensible_printer_type -> Format.formatter ->
  acsl_extension_content -> unit

(** type of functions that compare two extensions (with the same keyword)
    to decide if they're identical or not. See {!Ast_diff} for more information.
    @since 29.0-Copper
*)
type extension_same =
  acsl_extension_content -> acsl_extension_content -> Ast_diff.is_same_env -> bool

(** type of functions that register new ACSL extensions to be used in place of
    various kinds of ACSL annotations.

    The labelled parameter [plugin] is used to specify which plugin registers
    this new extension. It can be used, together with the syntax
    [\plugin::name _] in ACSL annotations (instead of just [name _]), to do some
    verifications and get better warnings/errors messages.

    The [Logic_ptree.ext_syntax] parameter of the extension specifies its syntax
    among different kinds of clauses:
    - a list of expressions;
    - a named block of global declarations;
    - a block with expression parameter;
    - a function or predicate or type declaration.

    The [Logic_ptree.ext_category] parameter of the extension specifies where it
    can be used: in contracts, code annotation or at top level.

    The optional [scope] is a list of named clauses with their respective
    [Logic_ptree.ext_syntax] that can be used inside a block of global
    declarations. Additional syntaxes may be used to define separators, named
    separator, and separator with an expression; they can only be used in scope
    in order to allow using separators inside blocks similarly to behaviors.
    All nested blocks inside the registered extension will use the
    same set of sub-clauses and syntax. The typechecker may later restrict
    the precise role and usage of inner clauses for each kind of (nested) blocks.

    The [scope] shall be non-empty for extensions with block syntax at top-level,
    and empty for non-block syntax, otherwise an [Invalid_argument] is emitted.

    The optional [preprocessor] is a function to be applied by the parser on the
    untyped content of the extension before parsing the rest of the processed
    file. By default, this function is the identity.

    The [typer] is applied when transforming the untyped AST to Cil. It receives
    the typing context of the annotation that can be used to type the received
    logic expressions (see [Logic_typing.typing_context]), and the location of
    the annotation.

    The optional [visitor] allows changing the way the ACSL extension is visited.
    By default, the behavior is [Cil.DoChildren], which ends up visiting
    each identified predicate/term in the list and leave the id as is.

    The optional [printer] allows changing the way the ACSL extension is pretty
    printed. By default, it prints the name of the extension followed by the
    formatted predicates, terms or identifier according to the
    [Cil_types.acsl_extension_content].

    The optional [short_printer] allows changing the [Printer.pp_short_extended]
    behavior for the ACSL extension. By default, it just prints the [name]. It
    is for example used for the filetree in the GUI.

    The optional [is_same_ext] parameter allows checking whether two versions
    of the extended annotation are identical or not during a run of
    {!Ast_diff.compare_ast}. By default, [Ast_diff] will compare the lists
    of terms/predicates.

    The [status] indicates whether the extension can be assigned a property
    status or not.

    Here is a basic example:
    {[
      let count = ref 0
      let foo_typer ctxt loc = function
        | Logic_ptree.Ext_list l ->
          begin
            match l with
            | [] ->
              let id = !count in incr count;
              Ext_id id
            | [p] ->
              Ext_preds [ctxt.type_predicate ctxt (ctxt.post_state [Normal]) p]
            | _ ->
              ctxt.Logic_typing.error loc "Expecting a predicate after keyword FOO."
          end
        | _ -> ctxt.Logic_typing.error loc "Unexpected extension content."

      let () =
        Acsl_extension.register Esyntax_list Ext_contract ~plugin:"myplugin"
          "FOO" foo_typer false
    ]}
    @before 29.0-Copper parameters [plugin] and [is_same_ext] were not present.
    @before Frama-C+dev [ext_syntax], [ext_category], and [scope] were not
    present.
    @see <https://frama-c.com/download/frama-c-plugin-development-guide.pdf>
*)
val register :
  plugin:string -> string -> ext_syntax -> ext_category ->
  ?scope:(string * ext_syntax) list ->
  ?preprocessor:extension_preprocessor -> extension_typer ->
  ?visitor:extension_visitor ->
  ?printer:extension_printer -> ?short_printer:extension_printer ->
  ?is_same_ext:extension_same -> bool ->
  unit

type register_extension =
  plugin:string -> string ->
  ?preprocessor:extension_preprocessor -> extension_typer ->
  ?visitor:extension_visitor ->
  ?printer:extension_printer -> ?short_printer:extension_printer ->
  ?is_same_ext:extension_same -> bool ->
  unit

(** Register a behavior extension, i.e. new clauses of contracts *)
val register_behavior: register_extension
[@@deprecated "Use Acsl_extension.register Logic_ptree.Esyntax_list \
               Logic_ptree.Ext_contract instead."]
[@@migrate {
  repl = fun ~plugin clause ?preprocessor typer ?visitor ?printer ?short_printer
    ?is_same_ext status ->
    Rel.register ~plugin clause Esyntax_list Ext_contract ~scope:[]
      ?preprocessor typer ?visitor ?printer ?short_printer ?is_same_ext status }]

(** Register extension for global annotation. *)
val register_global: register_extension
[@@deprecated "Use Acsl_extension.register Logic_ptree.Esyntax_list \
               Logic_ptree.Ext_global instead."]
[@@migrate {
  repl = fun ~plugin clause ?preprocessor typer ?visitor ?printer ?short_printer
    ?is_same_ext status ->
    Rel.register ~plugin clause Esyntax_list Ext_global ~scope:[]
      ?preprocessor typer ?visitor ?printer ?short_printer ?is_same_ext status }]

(** Registers extension for global block annotation. *)
val register_global_block: register_extension
[@@deprecated "Use Acsl_extension.register Logic_ptree.Esyntax_block \
               Logic_ptree.Ext_global instead."]
[@@migrate {
  repl = fun ~plugin clause ?preprocessor typer ?visitor ?printer ?short_printer
    ?is_same_ext status ->
    Rel.register ~plugin clause Esyntax_block Ext_global ~scope:[]
      ?preprocessor typer ?visitor ?printer ?short_printer ?is_same_ext status }]

(** Registers extension for code annotation to be evaluated at _current_
    program point. *)
val register_code_annot: register_extension
[@@deprecated "Use Acsl_extension.register Logic_ptree.Esyntax_list \
               Logic_ptree.Ext_code_annot_stmt instead."]
[@@migrate {
  repl = fun ~plugin clause ?preprocessor typer ?visitor ?printer ?short_printer
    ?is_same_ext status ->
    Rel.register ~plugin clause Esyntax_list Ext_code_annot_stmt ~scope:[]
      ?preprocessor typer ?visitor ?printer ?short_printer ?is_same_ext status }]

(** Registers extension for code annotation to be evaluated for the _next_
    statement. *)
val register_code_annot_next_stmt: register_extension
[@@deprecated "Use Acsl_extension.register Logic_ptree.Esyntax_list \
               Logic_ptree.Ext_code_annot_next_stmt instead."]
[@@migrate {
  repl = fun ~plugin clause ?preprocessor typer ?visitor ?printer ?short_printer
    ?is_same_ext status ->
    Rel.register ~plugin clause Esyntax_list Ext_code_annot_next_stmt ~scope:[]
      ?preprocessor typer ?visitor ?printer ?short_printer ?is_same_ext status }]

(** Registers extension for loop annotation. *)
val register_code_annot_next_loop: register_extension
[@@deprecated "Use Acsl_extension.register Logic_ptree.Esyntax_list \
               Logic_ptree.Ext_code_annot_loop instead."]
[@@migrate {
  repl = fun ~plugin clause ?preprocessor typer ?visitor ?printer ?short_printer
    ?is_same_ext status ->
    Rel.register ~plugin clause Esyntax_list Ext_code_annot_loop ~scope:[]
      ?preprocessor typer ?visitor ?printer ?short_printer ?is_same_ext status }]

(** Registers extension both for code and loop annotations. *)
val register_code_annot_next_both: register_extension
[@@deprecated "Use Acsl_extension.register Logic_ptree.Esyntax_list \
               Logic_ptree.Ext_code_annot_loop_and_stmt instead."]
[@@migrate {
  repl = fun ~plugin clause ?preprocessor typer ?visitor ?printer ?short_printer
    ?is_same_ext status ->
    Rel.register ~plugin clause Esyntax_list Ext_code_annot_loop_and_stmt
      ~scope:[] ?preprocessor typer ?visitor ?printer ?short_printer
      ?is_same_ext status }]

(**
   Module importer extensions allow extending the import clause with external
   loaders. For instance, consider the following declaration:
   {[
     //@ import \myplugin::A: foo::bar;
   ]}

   This import clause will invoke an external module importer named ["A"]
   provided it has been properly registered by plugin [myplugin].

   A module importer extension is a function that receives a [module_builder]
   parameter to be populated with contents of the module. The module name is
   provided as list (See {!Logic_utils.longident} for details).

   New type and function symbols shall be created with `Cil.make_xxx` functions.
   The registered symbols {i will} be automatically prefixed with the name of
   the imported module if necessary.

   The register module importer function might be invoked several times,
   typically when a given module is imported from several files. Although
   external module importers might use memoization internally, the provided
   module builder shall be populated on every call.
*)
val register_module_importer :
  plugin:string -> string -> extension_module_importer -> unit

(** Default printer for acsl_extension_content. *)
val default_printer :
  Printer_api.extensible_printer_type -> Format.formatter ->
  Cil_types.acsl_extension_content -> unit

(** Default printer for Ext_record content element. *)
val default_printer_block :
  Printer_api.extensible_printer_type -> Format.formatter ->
  string * Cil_types.acsl_extension_content -> unit
