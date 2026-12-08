(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Cil_datatype
open Analyses_types

(********************** Forward references ********************************)

module Logic_normalizer = struct
  let get_pred_ref : (predicate -> predicate) ref
    = ref @@ fun _ ->
    Extlib.mk_labeled_fun "E_acsl_visitor.Logic_normalizer.get_pred_ref"

  let get_pred p = !get_pred_ref p

  let get_term_ref : (term -> term) ref
    = ref @@ fun _ ->
    Extlib.mk_labeled_fun "E_acsl_visitor.Logic_normalizer.get_term_ref"

  let get_term t = !get_term_ref t
end

let must_translate_ppt_ref : (Property.t -> bool) ref =
  Extlib.mk_fun "must_translate_ppt_ref"

let must_translate_ppt_opt_ref : (Property.t option -> bool) ref =
  Extlib.mk_fun "must_translate_ppt_opt_ref"

(************************* Case globals ***********************************)

let case_globals
    ~default
    ?(builtin = fun _ -> default ())
    ?(fc_compiler_builtin = fun _ -> default ())
    ?(rtl_symbol = fun _ -> default ())
    ?(fc_stdlib_generated = fun _ -> default ())
    ?(var_fun_decl = fun _ -> default ())
    ?(var_init = fun _ -> default ())
    ?(var_def = fun _ _ -> default ())
    ?(glob_annot = fun _ -> default ())
    ~fun_def
  = function
    (* library functions and built-ins *)
    | GVarDecl(vi, _) | GVar(vi, _, _) | GFunDecl(_, vi, _)
    | GFun({ svar = vi }, _) when Builtins.mem vi.vname -> builtin vi
    (* Cil built-ins and other library globals*)
    | GVarDecl(vi, _) | GVar(vi, _, _) | GFun({ svar = vi }, _)
      when Misc.is_fc_or_compiler_builtin vi -> fc_compiler_builtin vi
    | g when Rtl.Symbols.mem_global g -> rtl_symbol g
    (* generated function declaration *)
    | GFunDecl(_, vi, _) when Misc.is_fc_stdlib_generated vi ->
      fc_stdlib_generated vi
    (* variable declarations *)
    | GVarDecl(vi, _) | GFunDecl(_, vi, _) -> var_fun_decl vi
    (* variable definition *)
    | GVar(vi, { init = None }, _) -> var_init vi
    | GVar(vi, { init = Some init }, _) -> var_def vi init
    (* function definition *)
    | GFun(fundec, _) -> fun_def fundec
    (* global annotation *)
    | GAnnot (ga, _) -> glob_annot ga
    (* other globals: nothing to do *)
    | GType _ | GCompTag _ | GCompTagDecl _ | GEnumTag _ | GEnumTagDecl _
    | GAsm _ | GPragma _ | GText _ -> default ()

(****************************** Policy ************************************)

(** The [policy] class gathers the fundamental functions needed by [cas_globals]. *)
class type policy = object
  method descend_into_logic_info : bool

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
end

(** By default, the visitor applies the [default] behavior, that skips children,
    except for global annotation and functions. *)
class default_policy : policy = object (self)
  method descend_into_logic_info = true

  (* Functions for [case_globals] *)
  method private default : unit -> global list Cil.visitAction =
    fun _ -> Cil.SkipChildren

  method vbuiltin : varinfo -> global list Cil.visitAction =
    fun _ -> self#default ()

  method vfc_compiler_builtin : varinfo -> global list Cil.visitAction =
    fun _ -> self#default ()

  method vrtl_symbol : global -> global list Cil.visitAction =
    fun _ -> self#default ()

  method vfc_stdlib_generated : varinfo -> global list Cil.visitAction =
    fun _ -> self#default ()

  method vvar_fun_decl : varinfo -> global list Cil.visitAction =
    fun _ -> self#default ()

  method vvar_init : varinfo -> global list Cil.visitAction =
    fun _ -> self#default ()

  method vvar_def : varinfo -> init_or_str -> global list Cil.visitAction =
    fun _ _ -> self#default ()

  method vglob_annot: global_annotation -> global list Cil.visitAction =
    fun _ -> Cil.DoChildren (* do visit ACSL annotations by default *)

  method vfun_def ({svar = vi}) =
    let kf = try Globals.Functions.get vi with Not_found -> assert false in
    if Functions.check kf then Cil.DoChildren else Cil.SkipChildren
end

(****************************** Features **********************************)

(** The [features] class contains the kind of error potentially returned by the
    visit and the default kind of annotation. *)
class type features = object
  val mutable akind : annotation_kind
  val mutable visit_error : exn option
  val error_module : (module Error.S)

  method get_visit_error : unit -> exn option
  method set_visit_error : exn -> unit
  method reset_visit_error : ?force:exn option -> unit -> unit

  method get_akind : unit -> annotation_kind
  method set_akind : annotation_kind -> unit
end

(** By default, the annotation kind is [Assertion] and the error is based on
    a given [category]. *)
class default_features cat : features = object
  val mutable akind: annotation_kind = Assertion
  val mutable visit_error: exn option = None
  val error_module = (module Error.Make (struct let phase = cat end) : Error.S)

  method get_visit_error () = visit_error
  method set_visit_error e = visit_error <- Some e
  method reset_visit_error ?(force = None) () = visit_error <- force

  method get_akind () = akind
  method set_akind a = akind <- a
end

(*************************** Specification ********************************)

class type specification = object
  inherit Visitor.frama_c_inplace
  inherit policy
  inherit features
end

class base dkey : specification = object
  inherit Visitor.frama_c_inplace
  inherit default_policy
  inherit default_features dkey
end

(****************************** Visitor ***********************************)

(** The interface produced by the functor [Specialized] *)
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

module Specialize (V : sig class s : specification end) : S =
struct

  let visitor = object (self)
    inherit V.s as specialized

    val mutable visited_logic_infos = Logic_info.Hashtbl.create 9

    (** whether the method [vcode_annot] will visit its children *)
    val mutable do_visit_code_annot: bool = false

    (** whether the method [vspec] will visit its children *)
    val mutable do_visit_spec: bool = false

    (** If [value_opt] is [Some value], then set field [do_visit_code_annot] to
        [value] and return the old value of [do_visit_code_annot] in an option.
        Otherwise do nothing and return [None]. *)
    method private set_do_visit_code_annot value_opt =
      Option.bind
        (fun value ->
           let old = do_visit_code_annot in
           do_visit_code_annot <- value; Some old)
        value_opt

    (** If [value_opt] is [Some value], then set field [do_visit_spec] to
        [value] and return the old value of [do_visit_spec] in an option.
        Otherwise do nothing and return [None]. *)
    method private set_do_visit_funspec value_opt =
      Option.bind
        (fun value ->
           let old = do_visit_spec in
           do_visit_spec <- value; Some old)
        value_opt

    (** default version of the visitor *)
    method private inplace = (self :> Visitor.frama_c_inplace)

    method private visit_id_predicates idps =
      ignore @@ List.map (Visitor.visitFramacIdPredicate self#inplace) idps

    method private visit_id_predicate idp =
      ignore @@ Visitor.visitFramacIdPredicate self#inplace idp

    method private visit_predicate pred =
      ignore @@ Visitor.visitFramacPredicate self#inplace pred

    method private visit_allocates allocates =
      ignore @@ Visitor.visitFramacAllocation self#inplace allocates

    method private visit_assigns assigns =
      ignore @@ Visitor.visitFramacAssigns self#inplace assigns

    method private visit_term term =
      ignore @@ Visitor.visitFramacTerm self#inplace term

    method private visit_logic_info logic_info =
      Visitor.visitFramacLogicInfo self#inplace logic_info

    (** [do_with ?not_yet ?akind ~f arg] changes the visit error to [not_yet]
        and changes the annotation kind to [akind] if provided, then execute
        [f arg]. Finally, it restores the visit error and annotation kind to
        their old values and returns the result of [f arg]. *)
    method private do_with: 'a 'b.
      ?not_yet:string -> ?akind:annotation_kind -> f:('a -> 'b) -> 'a -> 'b =
      fun ?not_yet ?akind ~f arg ->
      let module Error = (val error_module: Error.S) in
      let old_akind = self#get_akind () in
      let old_visit_error = self#get_visit_error () in
      Option.iter self#set_akind akind;
      Option.iter (fun e -> self#set_visit_error (Error.make_not_yet e)) not_yet;
      let finally () =
        self#reset_visit_error ~force:old_visit_error ();
        self#set_akind old_akind
      in
      Fun.protect ~finally (fun () -> f arg)

    (** [process_spec spec] visits the given [spec] in the same manner than
        the E-ACSL injector, setting the annotation kind to its correct value as
        it visits the different nodes. *)
    method private process_spec spec =
      let kf = Option.get self#current_kf in
      let kinstr = self#current_kinstr in
      List.iter
        (fun bhv ->
           self#do_with
             ~akind:Precondition
             ~f:self#visit_id_predicates
             bhv.b_assumes;
           self#do_with
             ~akind:Precondition
             ~f:(List.iter
                   (fun requires ->
                      if !must_translate_ppt_ref
                          (Property.ip_of_requires kf kinstr bhv requires) then
                        self#visit_id_predicate requires))
             bhv.b_requires;
           (* The links between the [identified_property]s and the [assigns] or
              [allocates] clauses are not clear. For now, store a [not_yet]
              error for every term of the clauses. Update the code to add the
              relevant [must_translate] calls once the [assigns] or [allocates]
              clauses translation are supported. *)
           self#do_with
             ~akind:Postcondition
             ~not_yet:"assigns clause in behavior"
             ~f:self#visit_assigns
             bhv.b_assigns;
           self#do_with
             ~akind:Postcondition
             ~not_yet:"allocates clause in behavior"
             ~f:self#visit_allocates
             bhv.b_allocation;
           List.iter
             (fun ((termination, post_cond) as tp) ->
                if !must_translate_ppt_ref
                    (Property.ip_of_ensures kf kinstr bhv tp) then
                  let not_yet =
                    match termination with
                    | Normal ->
                      None
                    | Exits | Breaks | Continues | Returns ->
                      Some "abnormal termination case in behavior"
                  in
                  self#do_with
                    ~akind:Postcondition
                    ?not_yet
                    ~f:self#visit_id_predicate
                    post_cond)
             bhv.b_post_cond
        )
        spec.spec_behavior

    (** [set_global_kinstr ()] sets the [current_kinstr] field of the visitor
        to [Kglobal] and returns the old value of [current_kinstr]. This
        function is used in [vstmt_aux] to process the function specification
        with a [current_kinstr] correctly set. *)
    method private set_global_kinstr () =
      let rec aux acc =
        match self#current_stmt with
        | Some stmt ->
          self#pop_stmt stmt;
          aux (stmt :: acc)
        | None ->
          acc
      in
      aux []

    (** Visit AST globals according to the provided methods. *)
    method !vglob_aux =
      case_globals
        ~default:self#default
        ~builtin:self#vbuiltin
        ~fc_compiler_builtin:self#vfc_compiler_builtin
        ~rtl_symbol:self#vrtl_symbol
        ~fc_stdlib_generated:self#vfc_stdlib_generated
        ~var_fun_decl:self#vvar_fun_decl
        ~var_init:self#vvar_init
        ~var_def:self#vvar_def
        ~glob_annot:self#vglob_annot
        ~fun_def:self#vfun_def

    (** Visit the annotations of the statement in the same manner as the
        E-ACSL injector. *)
    method! vstmt_aux stmt =
      let kf = Option.get self#current_kf in
      if Kernel_function.is_first_stmt kf stmt then begin
        (* Analyze the funspec before visiting the first statement *)
        if Annotations.has_funspec kf then begin
          let old_kinstr_stmts = self#set_global_kinstr () in
          Populate_spec.populate_funspec kf [`Assigns];
          self#process_spec (Annotations.funspec kf);
          List.iter self#push_stmt old_kinstr_stmts
        end
      end;
      (* Analyze the code annotation of the current statement *)
      Annotations.iter_code_annot
        (fun _ annot ->
           self#reset_visit_error ();
           match annot.annot_content with
           | AAssert(l, p) ->
             if !must_translate_ppt_ref
                 (Property.ip_of_code_annot_single kf stmt annot) then begin
               let not_yet =
                 match l with
                 | [] -> None
                 | _ :: _ -> Some "assertion applied only on some behaviors"
               in
               self#do_with
                 ~akind:Assertion
                 ?not_yet
                 ~f:self#visit_predicate
                 p.tp_statement
             end
           | AStmtSpec(l, spec) ->
             let not_yet =
               match l with
               | [] -> None
               | _ :: _ ->
                 Some "statement contract applied only on some behaviors"
             in
             self#do_with
               ?not_yet
               ~f:self#process_spec
               spec
           | AInvariant(l, _, p) ->
             if !must_translate_ppt_ref
                 (Property.ip_of_code_annot_single kf stmt annot) then begin
               let not_yet =
                 match l with
                 | [] -> None
                 | _ :: _ -> Some "invariant applied only on some behaviors"
               in
               self#do_with
                 ~akind:Invariant
                 ?not_yet
                 ~f:self#visit_predicate
                 p.tp_statement
             end
           | AVariant(t, _) ->
             if !must_translate_ppt_ref
                 (Property.ip_of_code_annot_single kf stmt annot) then begin
               self#do_with
                 ~akind:Variant
                 ~f:self#visit_term
                 t
             end
           | AAssigns (_, assigns) ->
             (* The link between the [identified_property] and the [assigns]
                clause is not clear. For now store a [not_yet] error for every
                term of the clause. Update the code to add the relevant
                [must_translate] calls once the [assigns] clause translation is
                supported. *)
             self#do_with
               ~akind:Postcondition
               ~not_yet:"assigns"
               ~f:self#visit_assigns
               assigns
           | AAllocation (_, allocates) ->
             (* The link between the [identified_property] and the [allocates]
                clause is not clear. For now store a [not_yet] error for every
                term of the clause. Update the code to add the relevant
                [must_translate] calls once the [allocates] clause translation
                is supported. *)
             self#do_with
               ~akind:Postcondition
               ~not_yet:"allocates"
               ~f:self#visit_allocates
               allocates
           | AExtended _ -> ()
        )
        stmt;
      self#reset_visit_error ();
      Cil.DoChildren

    method! vspec _ = if do_visit_spec then Cil.DoChildren else Cil.SkipChildren

    method! vcode_annot _ =
      if do_visit_code_annot then Cil.DoChildren else Cil.SkipChildren

    (** Override the visiting functions of [Visitor.frama_c_inplace] so as to
        visit nodes in [E_acsl_visitor]'s specific ways (for instance taking
        into account [Logic_normalizer]), while ensuring that the client's
        visiting functions are not overridden, but taken into account. *)

    method private visit_client
      : 'a. ('a -> 'a Cil.visitAction) -> 'a -> 'a -> 'a Cil.visitAction
      = fun visit orig normalised ->
        if orig == normalised
        then visit orig
        else match visit normalised with
          (* If the client descends into the children, we need to furnish the
             normalised sub-AST to these children and since the AST might have
             been changed by the children, we need to rebuild the node. *)
          | Cil.SkipChildren -> Cil.SkipChildren
          | Cil.DoChildren -> Cil.ChangeDoChildrenPost (normalised, fun x -> x)
          | Cil.ChangeTo n' -> Cil.ChangeToPost (normalised, fun _ -> n')
          | Cil.DoChildrenPost f -> Cil.ChangeDoChildrenPost (normalised, f)
          | _ -> Options.fatal "unsupported visit action"

    method! vlogic_info_decl li =
      if not @@ Logic_info.Hashtbl.mem visited_logic_infos li then begin
        Logic_info.Hashtbl.add visited_logic_infos li ();
        self#visit_client specialized#vlogic_info_decl li li
      end else
        Cil.SkipChildren

    method! vlogic_info_use li =
      let li' =
        if self#descend_into_logic_info then self#visit_logic_info li else li
      in
      self#visit_client specialized#vlogic_info_use li li'

    method! vpredicate p =
      let p' = Logic_normalizer.get_pred p in
      self#visit_client specialized#vpredicate p p'

    method! vterm t =
      let t' = Logic_normalizer.get_term t in
      self#visit_client specialized#vterm t t'

    (* Set of methods that matches the [visit_functions] interface. *)

    method visit: 'a 'b.
      ?vcode_annot:bool ->
      ?vspec:bool
      -> (Visitor.frama_c_visitor -> 'a -> 'b)
      -> 'a
      -> 'b
      = fun ?vcode_annot ?vspec visit_func item ->
        let old_vcode_annot = self#set_do_visit_code_annot vcode_annot in
        let old_vfunspec = self#set_do_visit_funspec vspec in
        let finally () =
          ignore @@ self#set_do_visit_code_annot old_vcode_annot;
          ignore @@ self#set_do_visit_funspec old_vfunspec;
          Logic_info.Hashtbl.clear visited_logic_infos
        in
        Fun.protect ~finally (fun () -> visit_func self#inplace item)

  end

  let set_current_kf = visitor#set_current_kf

  let visit_file file = visitor#visit Visitor.visitFramacFileSameGlobals file

  let visit_code_annot code_annot =
    visitor#visit ~vcode_annot:true Visitor.visitFramacCodeAnnotation code_annot

  let visit_id_predicate = visitor#visit Visitor.visitFramacIdPredicate

  let visit_predicate = visitor#visit Visitor.visitFramacPredicate

  let visit_term = visitor#visit Visitor.visitFramacTerm

  let visit_logic_info = visitor#visit Visitor.visitFramacLogicInfo

  let visit_exp = visitor#visit Visitor.visitFramacExpr

end
