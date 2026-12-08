(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

module Resulting_projects =
  State_builder.Hashtbl
    (Datatype.String.Hashtbl)
    (Project.Datatype)
    (struct
      let name = "E-ACSL resulting projects"
      let size = 7
      let dependencies = Ast.self :: Options.parameter_states
    end)

let generate_code =
  Resulting_projects.memo
    (fun name ->
       Options.feedback "beginning translation.";
       Temporal.enable (Options.Temporal_validity.get ());
       Options.setup ();
       (* slightly more efficient to copy the project before computing the AST
          if it is not yet computed *)
       let rtl_prj_name = Options.Project_name.get () ^ " RTL" in
       let rtl_prj = Project.create_by_copy ~last:false rtl_prj_name in
       (* force AST computation before copying the project it belongs to *)
       Ast.compute ();
       let copied_prj = Project.create_by_copy ~last:true name in
       Project.on
         copied_prj
         (fun () ->
            (* preparation of the AST does not concern the E-ACSL RTL:
               do it first *)
            Prepare_ast.prepare ();
            Analyses.check_integrity ();
            Memory_tracking.SpecialPointers.initialize ();
            Rtl.link rtl_prj;
            (* the E-ACSL type system ensures the soundness of the generated
               arithmetic operations. Therefore, deactivate the corresponding
               options in order to prevent RTE to generate spurious alarms. *)
            let signed = Kernel.SignedOverflow.get () in
            let unsigned = Kernel.UnsignedOverflow.get () in
            (* we do know that setting these flags does not modify the program's
               semantics: using their unsafe variants is thus safe and preserve
               all emitted property statuses. *)
            Kernel.SignedOverflow.unsafe_set false;
            Kernel.UnsignedOverflow.unsafe_set false;
            let finally () =
              Kernel.SignedOverflow.unsafe_set signed;
              Kernel.UnsignedOverflow.unsafe_set unsigned
            in
            Fun.protect
              ~finally
              (fun () ->
                 Gmp_types.init ();
                 Analyses.preprocess ();
                 Injector.inject ()) ;
            Analyses.check_integrity ();
            (* remove the RTE's results computed from E-ACSL: they are partial
               and associated with the wrong kernel function (the one of the old
               project). *)
            (* [TODO] what if RTE was already computed? To be fixed when
               redoing the RTE management system  *)
            let selection =
              State_selection.union
                (State_selection.with_dependencies RteGen.Generator.self)
                (State_selection.with_dependencies Options.Run.self)
            in
            Project.clear ~selection ~project:copied_prj ();
            Resulting_projects.mark_as_computed ())
         ();
       if not (Options.debug_atleast 1) then Project.remove ~project:rtl_prj ();
       Options.feedback "translation done in project \"%s\"."
         (Options.Project_name.get ());
       copied_prj)

let generate_code =
  Dynamic.register
    ~plugin:"E_ACSL"
    "generate_code"
    (Datatype.func Datatype.string Project.ty)
    generate_code

(* The Frama-C standard library contains specific built-in variables prefixed by
   "__fc_" and declared as extern: they prevent the generated code to be
   linked. They are used for instance to represent internal states of the
   specifications and should not be printed.
   Moreover, the builtins for VLA allocation and deallocation are specific to
   Frama-C. This printer reprint the original builtins (or nothing for the
   deallocation).

   TODO: could be done by the Frama-C default printer at some points, but since
   the transformation is very specific to E-ACSL it should probably be
   configurable. *)
let change_printer =
  (* not projectified on purpose: this printer change is common to each
     project. *)
  let first = ref true in
  fun () ->
    if !first then begin
      first := false;
      let module Printer_class(X: Printer.PrinterClass) = struct
        class printer () = object (self)
          inherit X.printer () as super

          method !varinfo fmt vi =
            if Functions.Libc.is_vla_alloc_name vi.Cil_types.vname then
              (* Replace VLA allocation with calls to [__builtin_alloca] *)
              Format.fprintf fmt "%s" Functions.Libc.actual_alloca
            else if Options.Replace_libc_functions.get () &&
                    Functions.Libc.has_replacement vi.vorig_name
            then
              (* Pretty-prints builtin declarations when in libc replacement
                 mode *)
              Format.pp_print_string fmt
                (Functions.Libc.replacement_name vi.vorig_name)
            else
              (* Otherwise use the original printer *)
              super#varinfo fmt vi

          method private rtes_of_pot fmt pot =
            let first = ref true in
            Rte_analysis.iter_on_guards pot (fun p ->
                if !first then
                  let () = Format.pp_print_string fmt "[RTEs: " in first := false
                else Format.pp_print_string fmt ", ";
                if Options.debug_atleast 2
                then self#predicate fmt p
                else Format.pp_print_string fmt (List.hd p.pred_name)
              );
            if not !first then Format.pp_print_string fmt "]"

          method !predicate fmt p =
            let p = if Options.is_debug_key_enabled Options.Dkey.printer_normalized
              then Logic_normalizer.get_pred p
              else p
            in
            if Options.is_debug_key_enabled Options.Dkey.printer_labels then
              Pretty_utils.pp_opt ~pre:"[L:" ~suf:"]" Printer.pp_logic_label fmt
                (Labels.label_for_pot_debug @@ PoT_pred p);
            if Options.is_debug_key_enabled Options.Dkey.printer_bound_variables then
              Bound_variables.pp_preprocessed_quantifier_debug fmt p;
            if Options.is_debug_key_enabled Options.Dkey.printer_pred_addr then
              Format.fprintf fmt "%#x:" (Obj.magic p);
            super#predicate fmt p;
            if Options.is_debug_key_enabled Options.Dkey.printer_rte then
              self#rtes_of_pot fmt @@ Analyses_types.PoT_pred p

          method !global_annotation fmt g = match g with
            | Cil_types.Dfun_or_pred (li, loc)
              when Options.is_debug_key_enabled Options.Dkey.printer_normalized ->
              let derived = Logic_normalizer.Logic_infos.generated_of li in
              Cil_datatype.Logic_info.Set.iter
                (fun li -> self#global_annotation fmt @@ Cil_types.Dfun_or_pred (li, loc))
                derived;
              super#global_annotation fmt g
            | _ -> super#global_annotation fmt g

          method !term fmt t =
            let t = if Options.is_debug_key_enabled Options.Dkey.printer_normalized
              then Logic_normalizer.get_term t
              else t
            in
            if Options.is_debug_key_enabled Options.Dkey.printer_labels then
              Pretty_utils.pp_opt ~pre:"[L:" ~suf:"]" Printer.pp_logic_label fmt
                (Labels.label_for_pot_debug @@ PoT_term t);
            if Options.is_debug_key_enabled Options.Dkey.printer_untyped then
              if not @@ Typing.has_been_typed t then
                Format.fprintf fmt "[UNTYPED]";
            if Options.is_debug_key_enabled Options.Dkey.printer_term_addr then
              Format.fprintf fmt "%x#:" (Obj.magic t);
            super#term fmt t;
            if Options.is_debug_key_enabled Options.Dkey.printer_rte then
              self#rtes_of_pot fmt @@ Analyses_types.PoT_term t

          method !instr fmt i =
            match i with
            | Call(_, fct, _, _) when Functions.Libc.is_vla_free fct ->
              (* Nothing to print: VLA deallocation is done automatically when
                 leaving the scope *)
              Format.fprintf fmt "/* ";
              super#instr fmt i;
              Format.fprintf fmt " */"
            | _ ->
              super#instr fmt i

          method !global fmt g =
            let is_vla_builtin vi =
              Functions.Libc.is_vla_alloc_name vi.Cil_types.vname ||
              Functions.Libc.is_vla_free_name vi.Cil_types.vname
            in
            let is_fc_internal (vi : Cil_types.varinfo) =
              vi.vstorage == Cil_types.Extern &&
              Ast_attributes.(contains fc_stdlib_internal vi.vattr)
            in
            match g with
            | GFunDecl (_, vi, _) when is_vla_builtin vi ->
              (* Nothing to print: the VLA builtins don't have an original libc
                 version. *)
              ()
            | GFunDecl (_, vi, _) | GVarDecl (vi, _) when is_fc_internal vi ->
              (* Do not print definitions internal to Frama-C's libc. *)
              ()
            | _ ->
              super#global fmt g
        end
      end in
      Printer.update_printer (module Printer_class: Printer.PrinterExtension)
    end

let main () =
  if Options.Run.get () then begin
    change_printer ();
    ignore (generate_code (Options.Project_name.get ()));
  end

let () = Boot.Main.extend main
