(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(** Visitor to visit the AST in E-ACSL's specific manner.

    Historically this could be described as: visiting the AST in the same manner
    as the injector. But there are some more ways in which E-ACSL has specific
    ways of traversing the AST that differ from [Visitor.frama_c_inplace] from
    which this module is derived through class inheritance:

    1. [Logic_normalizer] defines a number of implicit rewritings of the AST.
    They are implicit in that the AST is actually never modified; it only stores
    the modifications in a map. It is then the responsibility of each use site,
    where the AST is examined to call the [Logic_normalizer.get_*] functions to
    act on the (implicitly) rewritten terms and predicates. The [E_acsl_visitor]
    takes these rewritings into account in its descent.

    2. For the root of the AST, not the global level, only visit the cases that
    are relevant to E-ACSL. Each case is handled by a method of the visitor. The
    cases are similar, and similarly named as the ones of the function
    [case_globals]. The general principle is not to visit all the globals, but
    only those that are actually used, that will actually be translated.
    Thus, [E_acsl_visitor] does not visit all [logic_info] declarations, but
    will visit them when it comes upon the use of a [logic_info] for the first
    time.

    3. For the rest of the AST, the kind of the visited annotation is recorded
    and accessed through the method [get_akind]. While visiting annotations
    currently not supported by E-ACSL, the [get_visit_error] returns a [not_yet]
    exception. Any visitor that inherits from [E_acsl_visitor.visitor] can
    decide whether continue its processing or not as it sees fit.

    4. As a result of the custom visit of the AST, the methods [vcode_annot] and
    [vspec] skip their children, since they are already visited by [vstmt_aux].
    Be sure to use the method [visit_code_annot] to visit the children.

    To support these functionalities, the methods [vglob_aux] and [vstmt_aux]
    have been heavily modified and should not be overridden further. *)

(** This module is in a transitional state, which is why the above caveats are
    only temporary or half-true. The old state had to do with a limitation of
    OCaml class inheritance mechanism, for which a new approach has been found
    to overcome it: inverse inheritance.
    The limitation: for an inheritance [A->B->C], if [B] overrides one of [A]'s
    method's [f], and [C] overrides that same method, then [B]'s specific change
    is lost. In this context, [A] is [Visitor.frama_c_inplace], [B] is
    [E_acsl_visitor] and [C] the specialised E-ACSL visitor, like the type
    checking visitor. [E_acsl_visitor] has a specific way of visiting terms for
    example, taking into account [Logic_normalizer.get_term], therefore
    overriding the [vterm] method. If a visitor derived from [E_acsl_visitor]
    overrides [vterm], then [E_acsl_visitor] it will no longer take into account
    [Logic_normalizer].
    The solution: [C] does not inherit from [B], but it is [B] that inherits
    from [C]. In this way [B] can take into account [C]'s implementation of
    the method [m] in its own implementation of [m]. [C] can remain oblivious
    as to what [B] does wrt. [m].
    This schema of inverse inheritance is implemented in the [Specialize] functor.
    This functor is in a transitional state in the sense that some aspects of
    the E_acsl_visitor have not yet been ported to this new paradigm. *)

open Cil_types
open Analyses_types

(** [specification] is a class type for describing a specialisation of the
    E_acsl_visitor. It is based on [Visitor.frama_c_inplace] class, and visitor
    functions like [vterm] can be overridden as usual to modify its behaviour.

    To obtain a usable visitor from a specification of type [specification],
    the functor [Specialize] has to be used. That functor turns the specification
    into a usable visitor adding E-ACSL's visitor logic to it, which is
    described above.

    [specification] extends [Visitor.frama_c_inplace] in the following ways:
    1. A number of methods specify the visit policy, which is taken into account
    by [Specialize]. For instance if [descend_into_logic_info] is overridden with
    [false], then the visitor will not descend into the definition of
    [logic_info]s at their use site.
    2. Some additional information is made available by the functor, such as the
    annotation kind, which is currently being visited. *)
class type specification = object
  inherit Visitor.frama_c_inplace

  (* visit policy: additional ways to control the visitor behaviour *)

  method descend_into_logic_info : bool
  (** At [logic_info] use sites, descend into the definition? Only done once per
      [logic_info] definition so as to prevent non-termination. Default: [true] *)

  (* Functions for [case_globals] *)
  method private default : unit -> global list Cil.visitAction
  method vbuiltin : varinfo -> global list Cil.visitAction
  method vfc_compiler_builtin : varinfo -> global list Cil.visitAction
  method vrtl_symbol : global -> global list Cil.visitAction
  method vfc_stdlib_generated : varinfo -> global list Cil.visitAction
  method vvar_fun_decl : varinfo -> global list Cil.visitAction
  method vvar_init : varinfo -> global list Cil.visitAction
  method vvar_def : varinfo -> init_or_str -> global list Cil.visitAction
  method vglob_annot : global_annotation -> global list Cil.visitAction
  method vfun_def : fundec -> global list Cil.visitAction

  (* features: additional functionality that the client visitors are provided with *)

  val mutable akind : annotation_kind
  val mutable visit_error : exn option
  val error_module : (module Error.S)

  method get_visit_error : unit -> exn option
  (** @return a potential error during the visit of the AST (for instance a
      [not_yet] error while visiting assigns clause in behaviors). *)

  method set_visit_error : exn -> unit
  (** set the current error *)

  method reset_visit_error : ?force:exn option -> unit -> unit
  (** reset the current potential error and set it as [force] if any. *)

  method get_akind : unit -> annotation_kind
  (** @return The current kind of annotation being visited. *)

  method set_akind : annotation_kind -> unit
  (** set the current kind of annotation *)
end

(** create a base visitor that can be used as an argument for [Specialize]
    [base cat] creates a visitor with [cat] as the category to use for
    the [Error] module in the visitor. *)
class base : Options.category -> specification

module type S = sig
  val set_current_kf : kernel_function -> unit
  val visit_file : file -> unit
  val visit_code_annot : code_annotation -> code_annotation
  val visit_predicate : predicate -> predicate
  val visit_id_predicate : identified_predicate -> identified_predicate
  val visit_term : term -> term
  val visit_logic_info : logic_info -> logic_info
  val visit_exp : exp -> exp
end

(** This functor takes a visitor specification of class type [specification],
    and generates from that a "concrete" visitor, which is not a proper
    descendant of any visitor, but simply a collection of visit functions for
    applying the visitor to some node. *)
module Specialize : functor (_ : sig class s : specification end) -> S

val case_globals :
  default:(unit -> 'a) ->
  ?builtin:(varinfo -> 'a) ->
  ?fc_compiler_builtin:(varinfo -> 'a) ->
  ?rtl_symbol:(global -> 'a) ->
  ?fc_stdlib_generated:(varinfo -> 'a) ->
  ?var_fun_decl:(varinfo -> 'a) ->
  ?var_init:(varinfo -> 'a) ->
  ?var_def:(varinfo -> init_or_str -> 'a) ->
  ?glob_annot:(global_annotation -> 'a) ->
  fun_def:(fundec -> 'a) ->
  global -> 'a
(** Function to descend into the root of the ast according to the various cases
    relevant for E-ACSL. Each of the named argument corresponds to the function
    to be applied in the corresponding case. The [default] case is used if any
    optional argument is not given
    - [builtin] is the case for C builtins
    - [fc_builtin_compiler] is the case for frama-c or compiler builtins
    - [rtl_symbol] is the case for any global coming from the runtime library
    - [fc_stdlib_generated] is the case for frama-c or standard library
      generated functions
    - [var_fun_decl] is the case for variables or functions declarations
    - [var_init] is the case for variable definition without an initialization
      value
    - [var_def] is the case for variable definitions with an initialization
      value
    - [glob_annot] is the case for global annotations
    - [fun_def] is the case for function definition. *)


(********************** Forward references ********************************)

module Logic_normalizer : sig
  val get_pred_ref : (predicate -> predicate) ref
  val get_term_ref : (term -> term) ref
end

val must_translate_ppt_ref: (Property.t -> bool) ref

val must_translate_ppt_opt_ref: (Property.t option -> bool) ref
