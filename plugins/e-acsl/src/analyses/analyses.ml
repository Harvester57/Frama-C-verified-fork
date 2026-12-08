(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

let analyses_feedback msg =
  Options.feedback ~level:2 "%s in %a" msg Project.pretty (Project.current ())

module Terms = Terms.Id.Hashtbl
module Logic_infos = Cil_datatype.Logic_info.Hashtbl

let check_integrity () =
  if Kernel.Check.get () then begin
    let visited_terms = Terms.create 7 in
    let module Integrity_checker = E_acsl_visitor.Specialize (struct
        class s = object
          inherit E_acsl_visitor.base Options.Dkey.analysis

          (* do not check function declaration
             reason: for some function definition with a contract
             Prepare_ast.prepare_global will generate a declaration
             for that function with the same contract *)
          method! vvar_fun_decl _ = Cil.SkipChildren

          method! vlogic_info_decl li =
            (* because of Here-inlining:
               it creates a copy without unsharing the contracts, but
               we only translate predicates/functions without labels *)
            if li.l_labels <> [] then Cil.SkipChildren else Cil.DoChildren

          method! vterm t =
            let () =
              if Terms.mem visited_terms t
              then Options.fatal "shared term %a in AST" Printer.pp_term t
              else Terms.add visited_terms t ()
            in
            Cil.DoChildren
        end
      end)
    in
    Integrity_checker.visit_file @@ Ast.get ();
  end

let preprocess () =
  let ast = Ast.get () in
  analyses_feedback "preprocessing annotations";
  Logic_normalizer.preprocess ast;
  analyses_feedback "normalizing quantifiers";
  Bound_variables.preprocess ast;
  analyses_feedback "inferring RTEs";
  Rte_analysis.preprocess ast;
  analyses_feedback "inferring interval of annotations";
  Interval.infer_program ast;
  check_integrity ();
  analyses_feedback "typing annotations";
  Typing.type_program ast;
  analyses_feedback
    "computing future locations of labeled predicates and terms";
  Labels.preprocess ast;
  Options.debug ~dkey:Options.Dkey.analysis_print_ast "%a"
    Printer.pp_file (Ast.get ())

let reset () =
  Memory_tracking.reset ();
  Literal_strings.reset ();
  Bound_variables.clear_guards ();
  Logic_normalizer.clear ();
  Rte_analysis.clear ();
  Inductive.clear ();
  Interval.clear ();
  Typing.clear ();
  Labels.reset ()
