(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Cil_datatype


let same_integral_types t1 t2 =
  match Ast_types.C.unroll_node t1, Ast_types.C.unroll_node t2 with
  | TInt ik1, TInt ik2 ->
    Cil.bitsSizeOfInt ik1 = Cil.bitsSizeOfInt ik2 &&
    Cil.isSigned ik1 = Cil.isSigned ik2
  | _ -> false

let is_admissible_conversion e ot nt =
  let ot' = Cil.typeDeepDropAllAttributes ot in
  let nt' = Cil.typeDeepDropAllAttributes nt in
  not (Cil.need_cast ot' nt') ||
  same_integral_types ot' nt' ||
  (match e.enode, Ast_types.C.unroll_node nt with
   | Const(CEnum { eihost = ei }), TEnum ei' -> ei.ename = ei'.ename
   | _ -> false)

let pretty_logic_var_kind fmt = function
  | LVGlobal -> Format.pp_print_string fmt "global logic declaration"
  | LVC -> Format.pp_print_string fmt "C variable"
  | LVFormal -> Format.pp_print_string fmt "formal parameter"
  | LVQuant -> Format.pp_print_string fmt "quantified variable"
  | LVLocal -> Format.pp_print_string fmt "local parameter"

module Fc_printer = Printer
(* ensure we don't have unguarded usage of toplevel Printer module *)
module Printer = struct end

module Base_checker = struct
  class check ?(is_normalized=true) what : Visitor.frama_c_visitor =
    let check_abort fmt =
      Kernel.fatal ~current:true ("[AST Integrity Check]@ %s@ " ^^ fmt) what
    in
    let abort_if cond = if cond then check_abort else Pretty_utils.nullprintf in
    let pretty =
      if is_normalized then (module Fc_printer: Printer_api.S_pp)
      else (module Cil_printer: Printer_api.S_pp)
    in
    (* ideally, we would create a local module here, but the code
       below is syntactically forbidden at this point. Hence,
       each method wanting to pretty-print an AST node must
       define its own module based on pretty.
       [let module Printer = (val pretty: Printer_api.S_pp) in]
    *)
    object(self)
      inherit Visitor.frama_c_inplace as plain
      val known_enuminfos = Enuminfo.Hashtbl.create 7
      val known_enumitems = Enumitem.Hashtbl.create 7
      val known_loop_annot_id = Hashtbl.create 7
      val known_code_annot_id = Hashtbl.create 7
      val known_fields = Fieldinfo.Hashtbl.create 7
      val known_compinfos = Compinfo.Hashtbl.create 7
      val known_stmts = Stmt.Hashtbl.create 7
      val known_vars = Varinfo.Hashtbl.create 7
      val known_logic_info = Logic_var.Hashtbl.create 7
      val mutable local_vars = Varinfo.Set.empty
      val known_logic_vars = Logic_var.Hashtbl.create 7
      val switch_cases = Stack.create ()
      val unspecified_sequence_calls = Stack.create ()
      val mutable labelled_stmt = []
      val mutable logic_labels = [ BuiltinLabel Init ]
      val mutable globals_functions = Varinfo.Set.empty
      val mutable local_statics = Varinfo.Set.empty
      val mutable globals_vars = Varinfo.Set.empty
      val mutable return_stmt = None

      val quant_orig = Stack.create ()

      val behavior_stack = Stack.create ()

      method private push_behavior_stack () =
        Stack.push (Datatype.String.Set.empty) behavior_stack
      method private pop_behavior_stack () = ignore (Stack.pop behavior_stack)
      method private add_behavior_stack_name b =
        let current = Stack.pop behavior_stack in
        Stack.push (Datatype.String.Set.add b current) behavior_stack
      method private add_spec_behavior_names spec =
        List.iter
          (fun b -> self#add_behavior_stack_name b.b_name) spec.spec_behavior

      method private mem_behavior_stack_name b =
        try
          Stack.iter
            (fun s -> if Datatype.String.Set.mem b s then raise Exit)
            behavior_stack;
          false
        with Exit -> true

      method private remove_globals_function vi =
        globals_functions <- Varinfo.Set.remove vi globals_functions

      method private remove_globals_var vi =
        globals_vars <- Varinfo.Set.remove vi globals_vars

      method private add_local_static vi =
        local_statics <- Varinfo.Set.add vi local_statics

      method private remove_local_static vi =
        local_statics <- Varinfo.Set.remove vi local_statics

      method! venuminfo ei =
        Enuminfo.Hashtbl.add known_enuminfos ei ei;
        Cil.DoChildren

      method! venumitem ei =
        let orig =
          try Enuminfo.Hashtbl.find known_enuminfos ei.eihost
          with Not_found -> check_abort "Unknown enuminfo %s" ei.eihost.ename
        in
        if orig != ei.eihost then
          check_abort "Item %s is not tied correctly to its enuminfo %s"
            ei.einame
            ei.eihost.ename;
        Enumitem.Hashtbl.add known_enumitems ei ei;
        Cil.DoChildren

      method private remove_unspecified_sequence_calls s =
        Stack.iter
          (fun calls -> calls:= Stmt.Set.remove s !calls)
          unspecified_sequence_calls

      method! vvdec v =
        Kernel.debug
          ~dkey:Kernel.dkey_check "Declaration of %s(%d)" v.vname v.vid;
        if v.vname = "" then begin
          let module Printer = (val pretty: Printer_api.S_pp) in
          check_abort "variable of id %d and type %a has an empty name"
            v.vid Printer.pp_typ v.vtype
        end;
        if Varinfo.Hashtbl.mem known_vars v then
          (let v' = Varinfo.Hashtbl.find known_vars v in
           if v != v' then (* we can see the declaration twice
                              (decl and def in fact) *)
             (check_abort "variables %s and %s have the same id (%d)"
                v.vname v'.vname v.vid))
        else
          Varinfo.Hashtbl.add known_vars v v;
        match v.vlogic_var_assoc with
        | None -> Cil.DoChildren
        | Some ({ lv_origin = Some v'} as lv) when v == v' ->
          Kernel.debug ~dkey:Kernel.dkey_check
            "var %s(%d) has an associated %s(%d)"
            v.vname v.vid lv.lv_name lv.lv_id;
          (match lv.lv_type with
           | Ctype t ->
             if not (Cil_datatype.TypNoUnroll.equal t v.vtype) then begin
               let module Printer = (val pretty: Printer_api.S_pp) in
               check_abort
                 "C variable %s and its associated variable do not have the \
                  same type:@\nC     type is %a@\nLogic type is %a"
                 v.vname Printer.pp_typ v.vtype
                 Printer.pp_typ t
             end
           | lt ->
             let module Printer = (val pretty: Printer_api.S_pp) in
             check_abort
               "Logic variable %s is associated to a C variable but has \
                a purely logic type, %a@."
               lv.lv_name Printer.pp_logic_type lt);
          Cil.DoChildren
        | Some lv ->
          (check_abort "C variable %s is not properly referenced by its \
                        associated logic variable %s"
             v.vname lv.lv_name)

      method! vvrbl v =
        let not_shared () =
          check_abort
            "variable %s is not shared between definition and use" v.vname
        in
        let unknown () =
          check_abort "variable %s(%d) is not declared" v.vname v.vid
        in
        if not v.vglob || not (Ast_info.start_with_frama_c_builtin v.vname) then
          (try
             if Varinfo.Hashtbl.find known_vars v != v then not_shared ()
           with Not_found -> unknown ()
          );
        Cil.DoChildren

      method! vquantifiers l =
        let module Printer = (val pretty: Printer_api.S_pp) in
        let orig =
          try Stack.top quant_orig
          with Stack.Empty ->
            check_abort
              "Internal error of check visitor: don't know which origin a logic \
               variable should be checked against"
        in
        List.iter
          (fun lv ->
             if lv.lv_kind <> orig then
               check_abort
                 "logic variable %a is flagged as %a but declared as a %a"
                 Printer.pp_logic_var lv
                 pretty_logic_var_kind lv.lv_kind
                 pretty_logic_var_kind orig)
          l;
        Cil.DoChildren

      method! vlogic_var_decl lv =
        let module Printer = (val pretty: Printer_api.S_pp) in
        if lv.lv_name = "" then
          check_abort "logic variable of id %d has an empty name" lv.lv_id;
        Logic_var.Hashtbl.add known_logic_vars lv lv;
        match lv.lv_origin with
        (* lvkind for purely logical variables is checked at the parent level. *)
        | None -> Cil.DoChildren
        | Some v when lv.lv_kind <> LVC ->
          check_abort
            "logic variable %a as an associated variable %a, but is not \
             flagged as having a C origin"
            Printer.pp_logic_var lv Printer.pp_varinfo v
        | Some { vlogic_var_assoc = Some lv' } when lv == lv' ->
          ignore
            Visitor.(visitFramacLogicType (self:>frama_c_visitor) lv.lv_type);
          (* Cil.DoChildren on initialized local variables would fail, as it performs
             a vvrbl on the C variable, before having reached the initializer. *)
          Cil.SkipChildren
        | Some v ->
          check_abort
            "logic variable %a is not properly referenced by the original \
             C variable %a"
            Printer.pp_logic_var lv Printer.pp_varinfo v

      method! vlogic_var_use v =
        if v.lv_name <> "\\exit_status" then begin
          if Logic_env.is_builtin_logic_function v.lv_name then begin
            match Logic_env.find_all_logic_functions v.lv_name with
            | [] ->
              check_abort "No logic variable registered for built-in %s" v.lv_name
            | _ :: _ as l ->
              if not (List.exists (fun x -> x.l_var_info == v) l) then
                check_abort
                  "Built-in logic variable %s information is not shared \
                   between environment and use"
                  v.lv_name
          end else begin
            let unknown () =
              check_abort "logic variable %s (%d) is not declared" v.lv_name v.lv_id
            in
            let not_shared () =
              check_abort
                "logic variable %s (%d) is not shared between definition and use"
                v.lv_name v.lv_id
            in
            try
              if Logic_var.Hashtbl.find known_logic_vars v != v then not_shared ()
            with Not_found -> unknown ()
          end
        end;
        Cil.DoChildren

      method! vfunc f =
        self#push_behavior_stack ();
        let module Printer = (val pretty: Printer_api.S_pp) in
        (* Initial AST does not have kf *)
        if is_normalized then begin
          let kf = Option.get self#current_kf in
          if not (Kernel_function.is_definition kf) then
            check_abort
              "Kernel function %a is supposed to be a prototype, but it has a body"
              Kernel_function.pretty kf;
          if Kernel_function.get_definition kf != f then
            check_abort
              "Body of %a is not shared between kernel function and AST"
              Kernel_function.pretty kf;
          return_stmt <- Some (Kernel_function.find_return kf);
          let spec = Annotations.funspec kf in
          self#add_spec_behavior_names spec;
        end else begin self#add_spec_behavior_names f.sspec; end;
        labelled_stmt <- [];
        Stmt.Hashtbl.clear known_stmts;
        local_vars <- Varinfo.Set.empty;
        List.iter
          (fun x -> local_vars <- Varinfo.Set.add x local_vars) f.slocals;
        let print_stmt fmt stmt =
          Format.fprintf fmt "@[%a (%d)@]" Printer.pp_stmt stmt stmt.sid
        in
        let check f =
          List.iter
            (fun stmt ->
               try
                 let stmt' = Stmt.Hashtbl.find known_stmts stmt in
                 if  stmt' != stmt then
                   check_abort
                     "Label @[%a@]@ in function %a@ \
                      is not linked to the correct statement:@\n\
                      statement in AST is %a@\n\
                      statement referenced in goto or \\at is %a"
                     Printer.pp_stmt {stmt with skind = Instr (Skip (Stmt.loc stmt)) }
                     Printer.pp_varinfo f.svar
                     print_stmt stmt'
                     print_stmt stmt
               with Not_found ->
                 check_abort
                   "Label @[%a@]@ in function %a@ \
                    does not refer to an existing statement"
                   Printer.pp_stmt {stmt with skind = Instr (Skip (Stmt.loc stmt)) }
                   Printer.pp_varinfo f.svar)
            labelled_stmt;
          labelled_stmt <- [];
          (match return_stmt with
           | None -> ()
           | Some _ -> (* can only happen in normalized mode. *)
             check_abort
               "Function %a does not have a return statement in its body"
               Kernel_function.pretty (Option.get self#current_kf));
          let check_one_stmt stmt _ =
            let check_cfg_edge stmt' =
              try
                let ast_stmt = Stmt.Hashtbl.find known_stmts stmt' in
                if  ast_stmt != stmt' then
                  check_abort
                    "cfg info of statement %a in function %a \
                     is not linked to correct statement:@\n\
                     statement in AST is %a@\n\
                     statement referenced in cfg info is %a"
                    print_stmt stmt
                    Printer.pp_varinfo f.svar
                    print_stmt ast_stmt
                    print_stmt stmt'
              with Not_found ->
                check_abort
                  "cfg info of statement %a in function %a does not \
                   refer to an existing statement.@\n\
                   Referenced statement is %a"
                  print_stmt stmt Printer.pp_varinfo f.svar print_stmt stmt'
            in
            List.iter check_cfg_edge stmt.succs;
            List.iter check_cfg_edge stmt.preds;
            match stmt.skind with
            | Return _ | Throw _ ->
              if stmt.succs <> [] then
                check_abort
                  "return statement %a in function %a \
                   has successors:@\n%a"
                  print_stmt stmt Printer.pp_varinfo f.svar
                  (Pretty_utils.pp_list ~sep:"@\n" print_stmt) stmt.succs
            | Instr i when not (Cil.instr_falls_through i) ->
              if stmt.succs <> [] then
                check_abort
                  "exit statement %a in function %a \
                   has successors:@\n%a"
                  print_stmt stmt Printer.pp_varinfo f.svar
                  (Pretty_utils.pp_list ~sep:"@\n" print_stmt) stmt.succs
            | _ ->
              (* unnormalized code may not contain return statement,
                 leaving perfectly normal statements without succs. *)
              if is_normalized && stmt.succs = [] then
                check_abort
                  "statement %a in function %a has no successor."
                  print_stmt stmt Printer.pp_varinfo f.svar
          in
          Stmt.Hashtbl.iter check_one_stmt known_stmts;
          Stmt.Hashtbl.clear known_stmts;
          if not (Varinfo.Set.is_empty local_vars) then begin
            check_abort
              "Local variables %a of function %a are not part of any block"
              (Pretty_utils.pp_list ~sep:",@ " Printer.pp_varinfo)
              (Varinfo.Set.elements local_vars)
              Printer.pp_varinfo f.svar
          end;
          self#pop_behavior_stack ();
          f
        in
        Cil.DoChildrenPost check

      method private check_label s =
        let module Printer = (val pretty: Printer_api.S_pp) in
        let ok = List.exists (function Label _ -> true | _ -> false) !s.labels in
        if not ok then
          check_abort
            "@[<v 2>Statement is referenced by \\at or goto without \
             having a label:@\n%a@]"
            Printer.pp_stmt !s
        ;
        labelled_stmt <- !s :: labelled_stmt

      method private check_switch_post s remaining_cases =
        let module Printer = (val pretty: Printer_api.S_pp) in
        Stmt.Hashtbl.iter
          (fun x _ ->
             check_abort
               "@[<v 2>This switch statement is referencing a statement that \
                does not appear in its body:@\n%a@\n\
                The referenced statement is:@\n%a@]"
               Printer.pp_stmt s
               Printer.pp_stmt x)
          remaining_cases

      method private check_labels s =
        let module Printer = (val pretty: Printer_api.S_pp) in
        let check_one = function
          | Label _ -> () (* Nothing to check *)
          | Case _ | Default _ as label ->
            match Stack.top_opt switch_cases with
            | None ->
              check_abort
                "@[<v 2>The label %a is outside of a switch statement@]"
                Printer.pp_label label
            | Some cases when not @@ Stmt.Hashtbl.mem cases s ->
              check_abort
                "@[<v 2>The label %a is not referenced by the (innermost) \
                 switch statement@]"
                Printer.pp_label label
            | Some _ -> ()
        in
        List.iter check_one s.labels;
        Stack.top_opt switch_cases
        |> Option.iter (fun cases -> Stmt.Hashtbl.remove cases s)

      method private check_try_catch_decl (decl,_) =
        match decl with
        | Catch_exn(v,l) ->
          self#check_local_var v;
          List.iter (fun (v,_) -> self#check_local_var v) l
        | Catch_all -> ()

      method! vstmt_aux s =
        let module Printer = (val pretty: Printer_api.S_pp) in
        Stmt.Hashtbl.add known_stmts s s;
        self#check_labels s;
        self#push_behavior_stack ();
        self#remove_unspecified_sequence_calls s;
        if is_normalized then begin
          let contracts =
            Annotations.code_annot ~filter:Logic_utils.is_contract s
          in
          List.iter
            (function
              | {annot_content = AStmtSpec(_,spec)} ->
                self#add_spec_behavior_names spec
              | _ -> assert false (* filter should prevent anything else. *))
            contracts;
          let kf = Option.get self#current_kf in
          let s',kf' =
            try
              Kernel_function.find_from_sid s.sid
            with Not_found ->
              check_abort
                "Statement %a of function %s  is unknown in internal tables"
                Printer.pp_stmt s (Kernel_function.get_name kf)
          in
          if s != s' then
            check_abort
              "Statement %a of function %s \
               is not shared with internal tables"
              Printer.pp_stmt s (Kernel_function.get_name kf);
          if kf != kf' then
            check_abort
              "Statement %a of function %s is registered with a wrong kf"
              Printer.pp_stmt s (Kernel_function.get_name kf);
          let blocks = Kernel_function.find_all_enclosing_blocks s in
          let b = List.last blocks in
          let body = Kernel_function.get_definition kf in
          if b != body.sbody then
            check_abort
              "In function %s, statement %a is supposed to belong \
               to an outermost block different from function's body"
              (Kernel_function.get_name kf)
              Printer.pp_stmt s
        end;
        let post_action s = self#pop_behavior_stack (); s in
        (match s.skind with
         | Goto (l,_) ->
           self#check_label l; Cil.ChangeDoChildrenPost(s,post_action)
         | Switch(_,_,cases,_) ->
           let cases =
             List.to_seq cases
             |> Seq.map (fun s -> s, ())
             |> Stmt.Hashtbl.of_seq
           in
           Stack.push cases switch_cases;
           Cil.ChangeDoChildrenPost(s, fun s ->
               let remaining_cases = Stack.pop switch_cases in
               self#check_switch_post s remaining_cases;
               post_action s)
         | UnspecifiedSequence seq ->
           let calls =
             List.fold_left
               (fun acc (_,_,_,_,calls) ->
                  List.fold_left (fun acc x -> Stmt.Set.add !x acc) acc calls)
               Stmt.Set.empty
               seq
           in
           Stack.push (ref calls) unspecified_sequence_calls;
           let f s =
             let calls = Stack.pop unspecified_sequence_calls in
             if Stmt.Set.is_empty !calls then post_action s
             else
               check_abort
                 "@[Calls referenced in unspecified sequence \
                  are not in the AST:@[<v>%a@]@]"
                 (Pretty_utils.pp_list ~sep:"@ " Printer.pp_stmt)
                 (Stmt.Set.elements !calls)
           in Cil.ChangeDoChildrenPost(s,f)
         | If (_,bt,be,_) when is_normalized -> begin
             (* Check that we have 2 successors, in the right order (then before
                else) *)
             match s.succs with
             | [st; se] -> begin
                 (match bt.bstmts with
                  | st' :: _ ->
                    abort_if (not (st == st')) "Invalid 'then' successor for If"
                  | _ -> ());
                 (match be.bstmts with
                  | se' :: _ ->
                    abort_if (not (se == se')) "Invalid 'else' successor for If"
                  | _ -> ());
                 Cil.ChangeDoChildrenPost(s,post_action)
               end
             | l -> check_abort "If with %d successors" (List.length l)
           end
         | Loop _ ->
           let old_labels = logic_labels in
           logic_labels <-
             Logic_const.(loop_current_label :: loop_entry_label :: logic_labels);
           Cil.ChangeDoChildrenPost
             (s, fun s -> logic_labels <- old_labels; post_action s)
         | TryCatch(_,c,_) ->
           List.iter self#check_try_catch_decl c;
           Cil.ChangeDoChildrenPost(s, post_action)
         | Return _ ->
           if is_normalized then begin
             match return_stmt with
             | None ->
               check_abort
                 "Found a second return statement in body of function %a"
                 Kernel_function.pretty (Option.get self#current_kf)
             | Some s' when s != s' ->
               check_abort
                 "Function %a is supposed to have as return statement %d:@\n%a@\n\
                  Found in its body statement %d:@\n%a@\n"
                 Kernel_function.pretty (Option.get self#current_kf)
                 s'.sid Printer.pp_stmt s'
                 s.sid Printer.pp_stmt s
             | Some _ -> return_stmt <- None
           end;
           Cil.ChangeDoChildrenPost(s,post_action)
         | _ -> Cil.ChangeDoChildrenPost (s,post_action));

      method private check_local_var v =
        let module Printer = (val pretty: Printer_api.S_pp) in
        let prefix fmt =
          Format.fprintf fmt "Local variable %a(%d) in function %a"
            Printer.pp_varinfo v v.vid
            Printer.pp_varinfo (Option.get self#current_func).svar
        in
        if v.vglob then check_abort "%t is marked as global" prefix;
        if v.vformal then check_abort "%t is marked as formal" prefix;
        if Varinfo.Set.mem v local_vars then begin
          local_vars <- Varinfo.Set.remove v local_vars;
        end else begin
          check_abort
            "%t is present in a block's blocals but not in the function's slocals"
            prefix
        end

      method private check_local_static v =
        let module Printer = (val pretty: Printer_api.S_pp) in
        let prefix fmt =
          Format.fprintf fmt
            "Local variable %a(%d) in function %a"
            Printer.pp_varinfo v v.vid
            Printer.pp_varinfo (Option.get self#current_func).svar
        in
        if not v.vglob then
          check_abort
            "%t is supposed to be static, but varinfo has automatic storage."
            prefix;
        if not (Ast_attributes.(contains fc_local_static v.vattr)) then
          check_abort "%t is declared as a global static." prefix;
        ignore (self#vvrbl v);
        (* Ensure that the variable was not already claimed by another block. *)
        if not (Cil_datatype.Varinfo.Set.mem v local_statics) then
          check_abort "%t is supposed to be in scope in two blocks" prefix;
        self#remove_local_static v

      (* Stack of local variables that are supposed to be initialized in
         each currently opened block (with [bscoping=true]), the top of the
         stack corresponding to the innermost block. Used to check that these
         variables have a Local_init instruction in the appropriate block.
      *)
      val current_block_vars = Stack.create ()

      method! vblock b =
        let module Printer = (val pretty: Printer_api.S_pp) in
        let check_locals b =
          List.iter
            (fun v ->
               if v.vdefined then
                 check_abort
                   "Local variable %a is supposed to be defined, \
                    but no initializer found in the block where it is in scope"
                   Printer.pp_varinfo v)
            (Stack.pop current_block_vars);
          b
        in
        List.iter self#check_local_var b.blocals;
        List.iter self#check_local_static b.bstatics;
        if b.bscoping then begin
          Stack.push b.blocals current_block_vars;
          Cil.DoChildrenPost check_locals
        end else if b.blocals <> [] then
          (* non-scoping block mustn't declare locals *)
          check_abort
            "Block below is declaring local variables %a, but its attributes \
             indicates that it is not used as a scope boundary.@\n%a"
            (Pretty_utils.pp_list ~sep:", " Printer.pp_varinfo) b.blocals
            Printer.pp_block b
        else Cil.DoChildren

      method! vbehavior b =
        let vpred p =
          ignore Visitor.(visitFramacIdPredicate (self:>frama_c_visitor) p)
        in
        let vextend b =
          ignore Visitor.(visitFramacExtended (self:>frama_c_visitor) b)
        in
        List.iter vpred b.b_requires;
        List.iter vpred b.b_assumes;
        List.iter vextend b.b_extended;
        let old_labels = logic_labels in
        logic_labels <- Logic_const.post_label :: logic_labels;
        List.iter (Fun.compose vpred snd) b.b_post_cond;
        ignore Visitor.(visitFramacAssigns (self:>frama_c_visitor) b.b_assigns);
        ignore
          Visitor.(visitFramacAllocation (self:>frama_c_visitor) b.b_allocation);
        logic_labels <- old_labels;
        Cil.SkipChildren

      method! vspec _ =
        let old_labels = logic_labels in
        logic_labels <-
          Logic_const.(
            init_label :: here_label :: pre_label :: old_label :: logic_labels);
        Cil.DoChildrenPost (fun s -> logic_labels <- old_labels; s)

      method! vcode_annot ca =
        let module Printer = (val pretty: Printer_api.S_pp) in
        if Hashtbl.mem known_code_annot_id ca.annot_id then begin
          check_abort "duplicated code annotation id: %d@\n%a@\nand@\n%a"
            ca.annot_id
            Printer.pp_code_annotation
            (Hashtbl.find known_code_annot_id ca.annot_id)
            Printer.pp_code_annotation ca
        end else Hashtbl.add known_code_annot_id ca.annot_id ca;
        let old_labels = logic_labels in
        let my_labels =
          Logic_const.([init_label; here_label; pre_label])
        in
        let my_labels =
          match ca.annot_content with
          | AExtended (_, is_loop, {ext_clause; ext_plugin}) ->
            (match Logic_env.extension_category ~plugin:ext_plugin ext_clause, is_loop with
             | Ext_code_annot_next_stmt, false
             | Ext_code_annot_loop_and_stmt, false ->
               Logic_const.post_label :: my_labels
             | Ext_code_annot_stmt, false -> my_labels
             | Ext_code_annot_loop, true
             | Ext_code_annot_loop_and_stmt, true ->
               Logic_const.loop_current_label ::
               Logic_const.loop_entry_label :: my_labels
             | Ext_code_annot_stmt, true | Ext_code_annot_next_stmt, true ->
               Kernel.(
                 warning ~wkey:wkey_acsl_extension
                   "%s is a code annotation extension, \
                    but used as a loop annotation" ext_clause);
               my_labels
             | Ext_code_annot_loop, false ->
               Kernel.(
                 warning ~wkey:wkey_acsl_extension
                   "%s is a loop annotation extension, \
                    but used as a code annotation" ext_clause;
                 my_labels)
             | (Ext_contract | Ext_global), _ ->
               Kernel.(
                 warning ~wkey:wkey_acsl_extension
                   "%s is not a code annotation extension" ext_clause);
               my_labels)
          | AAssert _ | AStmtSpec _ | AInvariant _ | AVariant _
          | AAssigns _ | AAllocation _ -> my_labels
        in
        logic_labels <- my_labels @ logic_labels;
        (* on non-normalized code, we can't really check the scope of behavior
           names of statement contracts. *)
        if is_normalized then begin
          match ca.annot_content with
          | AAssert(bhvs,_) | AStmtSpec(bhvs,_) | AInvariant (bhvs,_,_)
          | AAssigns(bhvs,_) | AAllocation(bhvs,_) | AExtended (bhvs,_,_) ->
            List.iter
              (fun b ->
                 if not (self#mem_behavior_stack_name b) then
                   check_abort
                     "code annotation %a is restricted to unknown behavior %s"
                     Printer.pp_code_annotation ca b)
              bhvs
          | _ -> ()
        end;
        Cil.DoChildrenPost (fun ca -> logic_labels <- old_labels; ca)

      method! voffs = function
        | NoOffset -> Cil.SkipChildren
        | Index _ -> Cil.DoChildren
        | Field(fi,_) ->
          begin
            try
              if not (fi == Fieldinfo.Hashtbl.find known_fields fi)
              then
                (check_abort
                   "field %s of type %s(%d) is not \
                    shared between declaration and use"
                   fi.fname fi.fcomp.cname fi.fcomp.ckey)
            with Not_found ->
              (check_abort "field %s of type %s(%d) is unbound in the AST"
                 fi.fname fi.fcomp.cname fi.fcomp.ckey)
          end;
          Cil.DoChildren

      method! vterm_offset o =
        let module Printer = (val pretty: Printer_api.S_pp) in
        match o with
        | TNoOffset -> Cil.SkipChildren
        | TIndex _ -> Cil.DoChildren
        | TModel(mi,_) ->
          (try
             let mi' = Logic_env.find_model_field mi.mi_name mi.mi_base_type in
             if mi' != mi then begin
               check_abort
                 "model field %s of type %a is not shared \
                  between declaration and use"
                 mi.mi_name Printer.pp_typ mi.mi_base_type
             end
           with Not_found ->
             check_abort "unknown model field %s in type %a"
               mi.mi_name Printer.pp_typ mi.mi_base_type);
          Cil.DoChildren
        | TField(fi,_) ->
          begin
            try
              if not (fi == Fieldinfo.Hashtbl.find known_fields fi)
              then
                (check_abort "field %s of type %s is not \
                              shared between declaration and use"
                   fi.fname fi.fcomp.cname)
            with Not_found ->
              (check_abort
                 "field %s of type %s(%d) is unbound in the AST"
                 fi.fname fi.fcomp.cname fi.fcomp.ckey)
          end;
          Cil.DoChildren

      method! vterm_lhost = function
        | TResult t when is_normalized ->
          (* if not normalized, contracts are visited while kf is not set *)
          (match self#current_kf with
           | None ->
             check_abort "\\result found outside of a function contract"
           | Some kf ->
             let t1 = Kernel_function.get_return_type kf in
             let t1 =
               if Kernel_function.is_ghost kf
               then Ast_types.C.add_ghost t1 else t1
             in
             if Ast_types.C.is_void t1 then
               check_abort
                 "\\result found in a contract for function %a that returns void"
                 Kernel_function.pretty kf;
             if not (Cil_datatype.TypNoUnroll.equal t t1) then begin
               let module Printer = (val pretty: Printer_api.S_pp) in
               check_abort
                 "\\result of type %a found in a contract for function %a that \
                  returns %a"
                 Printer.pp_typ t
                 Kernel_function.pretty kf
                 Printer.pp_typ t1
             end
          );
          Cil.DoChildren
        | _ -> Cil.DoChildren

      method private check_ei ei =
        try
          let ei' = Enumitem.Hashtbl.find known_enumitems ei in
          if ei != ei' then
            check_abort "enumitem %s is not shared between declaration and use"
              ei.einame
        with Not_found ->
          check_abort "enumitem %s is used but not declared"
            ei.einame

      (* can't use vlogic_label, as it also visits the declared labels in
         Tapp and Papp. *)
      method private check_logic_label lab =
        let module Printer = (val pretty: Printer_api.S_pp) in
        match lab with
        | StmtLabel _ -> ()
        | FormalLabel _
        | BuiltinLabel _ ->
          let is_declared =
            List.exists
              (fun x -> Cil_datatype.Logic_label.equal x lab) logic_labels
          in
          if not is_declared then
            check_abort "Logic label %a is not declared in this scope"
              Printer.pp_logic_label lab

      method private check_logic_app li labs args =
        let module Printer = (val pretty: Printer_api.S_pp) in
        let expect = List.length li.l_profile in
        let actual = List.length args in
        let pred_or_func =
          match li.l_type with
          | None -> "Predicate"
          | Some _ -> "Logic function"
        in
        if not (expect = actual) then
          check_abort "%s %a expects %d arguments but is used with %d"
            pred_or_func Printer.pp_logic_var li.l_var_info expect actual;
        List.iter2
          (fun lv arg ->
             if not
                 (Logic_utils.is_instance_of
                    li.l_tparams arg.term_type lv.lv_type)
             then
               check_abort
                 "term %a has type %a, but is used as a parameter of type %a"
                 Printer.pp_term arg Printer.pp_logic_type arg.term_type
                 Printer.pp_logic_type lv.lv_type)
          li.l_profile args;
        let lab_declared = List.length li.l_labels in
        let lab_provided = List.length labs in
        if not (lab_declared = lab_provided) then
          check_abort "%s %a expects %d logic labels, but is used with %d"
            pred_or_func Printer.pp_logic_var li.l_var_info
            lab_declared lab_provided;
        List.iter
          (fun lab -> self#check_logic_label lab) labs

      method! vterm t =
        let module Printer = (val pretty: Printer_api.S_pp) in
        let pp_term fmt t =
          if Kernel.(is_debug_key_enabled dkey_print_logic_coercions) then
            Printer.pp_term fmt t
          else begin
            Kernel.(add_debug_keys dkey_print_logic_coercions);
            Printer.pp_term fmt t;
            Kernel.(del_debug_keys dkey_print_logic_coercions)
          end
        in
        let expected_type =
          match Logic_utils.type_of_term_node t.term_node with
          | Error msg ->
            check_abort "Could not infer a type for term node %a: %s" pp_term t msg
          | Ok t -> t
        in
        let types_coherent =
          let open Ast_types.Acsl in
          (* special case for void [] and void * as substitute for polymorphism under array or pointers *)
          if is_array expected_type && Ast_types.C.(is_void (array_element (get_ctype expected_type)))
          then is_array t.term_type
          else if is_void_ptr expected_type then is_ptr t.term_type
          else Cil_datatype.Logic_type.equal t.term_type expected_type ||
               (* special case for enum. *)
               is_integral t.term_type && is_integral expected_type &&
               is_plain_set t.term_type = is_plain_set expected_type &&
               (plain_or_set_ctype
                  (fun t1 -> plain_or_set_ctype
                      (fun t2 ->
                         match Ast_types.C.(unroll_node t1,  unroll_node t2) with
                         | TInt k, TEnum { ekind = k'} | TEnum { ekind = k'}, TInt k -> k = k'
                         | _ -> false)
                      expected_type)
                  t.term_type)
               ||
               (* it may be the case that the node has polymorphic type, instantiated by the context *)
               Result.is_ok (Logic_utils.substitution expected_type t.term_type)
        in
        (* we first check children for well-typedness in order to report
           the smallest incoherent subterm. *)
        let check_type () =
          if not types_coherent then begin
            check_abort "%a is expected to have type %a, but declared to have type %a"
              pp_term t Printer.pp_logic_type expected_type Printer.pp_logic_type t.term_type;
          end
        in
        let just_check_type t = check_type (); t in
        match t.term_node with
        | TLval lv ->
          (match lv with
           | TVar lvi, TNoOffset ->
             if lvi.lv_kind = LVGlobal && not (Logic_const.is_exit_status t)
             then begin
               try
                 let li = Logic_env.find_logic_cons lvi in
                 (match li.l_type with
                  | None ->
                    check_abort "Trying to use predicate %a as a term"
                      Printer.pp_logic_var lvi
                  | Some rt ->
                    let ft = Ast_types.Acsl.make_arrow li.l_profile rt in
                    if
                      not
                        (Logic_utils.is_instance_of li.l_tparams t.term_type ft)
                    then
                      check_abort
                        "%a is declared with type %a. It cannot be used as \
                         a term of type %a"
                        Printer.pp_logic_var lvi
                        Printer.pp_logic_type ft
                        Printer.pp_logic_type t.term_type)
               with Not_found ->
                 check_abort
                   "%a is supposed to be a global logic constant, \
                    but cannot be found in the logic environment."
                   Printer.pp_logic_var lvi
             end
           | _ -> ());
          begin match t.term_type with
            | Ctype ty ->
              if Ast_types.C.is_void ty then
                check_abort "logic term with void type: %a" Printer.pp_term t;
              Cil.DoChildrenPost just_check_type
            | _ -> Cil.DoChildrenPost just_check_type
          end
        | TConst (LEnum ei) -> self#check_ei ei; Cil.DoChildrenPost just_check_type
        | Tif (_,t1,t2) ->
          if not (Cil_datatype.Logic_type.equal t1.term_type t2.term_type) then
            check_abort
              "Conditional operator %a@\nFirst branch has type %a@\n\
               Second branch has type %a"
              Printer.pp_term t
              Printer.pp_logic_type t1.term_type
              Printer.pp_logic_type t2.term_type;
          Cil.DoChildrenPost just_check_type
        | Tlet(li,_) ->
          if li.l_var_info.lv_kind <> LVLocal then
            check_abort
              "Local logic variable %a is flagged with wrong origin"
              Printer.pp_logic_var li.l_var_info;
          Cil.DoChildrenPost just_check_type
        | Tlambda _ ->
          Stack.push LVFormal quant_orig;
          Cil.DoChildrenPost (fun t -> ignore (Stack.pop quant_orig); check_type (); t)
        | Tcomprehension _ ->
          Stack.push LVQuant quant_orig;
          Cil.DoChildrenPost (fun t -> ignore (Stack.pop quant_orig); check_type(); t)
        | Tapp(li,labs,args) ->
          (match li.l_type with
           | Some ty when
               Logic_utils.is_instance_of li.l_tparams t.term_type ty -> ()
           | Some ty ->
             check_abort
               "logic function %a has return type %a, \
                but application %a has type %a"
               Printer.pp_logic_var li.l_var_info
               Printer.pp_logic_type ty
               pp_term t
               Printer.pp_logic_type t.term_type
           | None ->
             check_abort "predicate %a is used as a logic function"
               Printer.pp_logic_var li.l_var_info);
          self#check_logic_app li labs args;
          Cil.DoChildrenPost just_check_type
        | Tat(_,l) | Tbase_addr(l,_) | Toffset(l,_) | Tblock_length(l,_) ->
          self#check_logic_label l; Cil.DoChildrenPost just_check_type
        | TBinOp (bop, lterm, _) ->
          begin
            match bop, Ast_types.Acsl.is_ptr lterm.term_type with
            | (PlusA | MinusA), true ->
              check_abort "PlusA/MinusA operator with pointer argument @[(%a)@]"
                Printer.pp_logic_type lterm.term_type
            | (PlusPI | MinusPI), false ->
              check_abort "PlusPI/MinusPI with non-pointer argument @[(%a)@]"
                Printer.pp_logic_type lterm.term_type
            | _ -> Cil.DoChildrenPost just_check_type
          end
        | _ -> Cil.DoChildrenPost just_check_type

      method! vinitoffs = self#voffs

      method! vcompinfo c =
        let make_plain_field f fcomp = { f with fcomp } in
        let make_bitfield =
          let nb = ref 0 in
          fun t fcomp ->
            incr nb;
            let fname = "__bf_" ^ (string_of_int !nb) in
            { fname; forig_name = fname;
              ftype = t;
              fbitfield = None;
              falignas = None;
              fattr = [];
              floc = Kernel.gen_loc;
              forder = 0; (* not the case, but since the whole record is short lived,
                             this shouldn't cause any issue. *)
              fcomp;
              fsize_in_bits = None;
              foffset_in_bits = None;
              faddrof = false
            }
        in
        let module Pretty = (val pretty) in
        let check_bitfields ci =
          let new_ci = Cil_const.copyCompInfo ~fresh:false ci ("__new_ci" ^ ci.cname) in
          let one_field (new_fields, current, prev_fi,align) fi =
            match fi.fbitfield, current with
            | None, None ->
              let curr_field = make_plain_field fi new_ci in
              let align = max align (Cil.bytesAlignOfField fi) in
              (curr_field::new_fields, None, Some fi,align)
            | None, Some (o,t,a) ->
              let fo = fst (Cil.fieldBitsOffset fi) in
              abort_if (fo < o + Cil.bitsSizeOf t)
                "In type %a, field %a is not separated from previous bitfields"
                Pretty.pp_compinfo ci Pretty.pp_field fi;
              let align = max align (Cil.bytesAlignOfField fi) in
              let curr = make_plain_field fi new_ci in
              let bitfield = make_bitfield t new_ci in
              (curr :: bitfield :: new_fields, None, Some fi, max a align)
            | Some i, None ->
              let (o, w) = Cil.bitfield_access_unit fi in
              (* bitfield_access_unit return offset in bytes. *)
              let o = 8 * o in
              (match prev_fi with
               | None ->
                 abort_if (o <> 0)
                   "In type %a, access unit of initial bitfield %a starts at offset %d"
                   Pretty.pp_compinfo ci Pretty.pp_field fi o
               | Some pfi ->
                 let (prev_o, prev_w) = Cil.fieldBitsOffset pfi in
                 abort_if (o < prev_o + prev_w)
                   "In type %a, access unit of bitfield %a at offset %d overlaps \
                    with previous plain field %a at offset %d and width %d"
                   Pretty.pp_compinfo ci Pretty.pp_field fi o Pretty.pp_field pfi prev_o prev_w);
              let my_a = if i = 0 then 1 else Cil.bytesAlignOfField fi in
              (new_fields, Some (o,w, my_a), Some fi, align)
            | Some i, Some (o,t,a) ->
              let (my_o, my_t) = Cil.bitfield_access_unit fi in
              let my_o = my_o * 8 in
              let my_a = if i = 0 then 1 else Cil.bytesAlignOfField fi in
              abort_if (my_o < o)
                "In type %a, access unit of bitfield %a start at smaller offset %d than \
                 access unit of previous bitfield (%d)"
                Pretty.pp_compinfo ci Pretty.pp_field fi my_o o;
              if my_o = o then begin
                abort_if (not (Cil_datatype.Typ.equal t my_t))
                  "In type %a, access unit of bitfield %a has type %a, but a previous \
                   bitfield in same access unit considers it with type %a"
                  Pretty.pp_compinfo ci Pretty.pp_field fi Pretty.pp_typ my_t Pretty.pp_typ t;
                (new_fields, Some(o,t,max a my_a), Some fi, align)
              end else begin
                abort_if (my_o < o + Cil.bitsSizeOf t)
                  "In type %a, access unit of bitfield %a (offset %d) overlaps \
                   with access unit of previous bitfields (offset %d, type %a)"
                  Pretty.pp_compinfo ci Pretty.pp_field fi my_o o Pretty.pp_typ t;
                (make_bitfield t new_ci :: new_fields, Some (my_o, my_t, my_a), Some fi, max a align)
              end
          in
          let new_fields, current, _, align =
            List.fold_left one_field ([], None, None, 1) (Option.get ci.cfields)
          in
          let fields, align =
            match current with
            | None -> Some (List.rev new_fields), align
            | Some (_,t, a) -> let f = make_bitfield t new_ci in
              Some (List.rev (f::new_fields)), max a align
          in
          if not (Ast_attributes.contains "aligned" new_ci.cattr ||
                  Ast_attributes.contains "packed" new_ci.cattr)
          then
            new_ci.cattr <-
              Ast_attributes.add ("aligned", [AInt (Z.of_int align)]) new_ci.cattr;
          new_ci.cfields <- fields;
          let ty = { tattr = []; tnode = TComp ci } in
          let new_ty = { tattr = []; tnode = TComp new_ci } in
          let size = Cil.bitsSizeOf ty in
          let new_size = Cil.bitsSizeOf new_ty in
          let align = Cil.bytesAlignOf ty in
          let new_align = Cil.bytesAlignOf new_ty in
          let pretty_field_align_size fmt fi =
            let (o,w) = Cil.fieldBitsOffset fi in
            Format.fprintf fmt "%s: %a, offset %d, width %d"
              fi.fname Pretty.pp_typ fi.ftype o w
          in
          let pretty_fields_align_size fmt ci =
            Format.fprintf fmt "@[<v 2>%a %a {@;%a@;@]}"
              Pretty.pp_compinfo ci Pretty.pp_attributes ci.cattr
              (Format.pp_print_list pretty_field_align_size) (Option.get ci.cfields)
          in
          abort_if (size <> new_size || align <> new_align)
            "Type with access units not equivalent to original.@\n\
             sizes: %d vs %d, alignment: %d vs %d@\n%a@\n%a@\n"
            size new_size align new_align
            pretty_fields_align_size ci
            pretty_fields_align_size new_ci
        in
        Kernel.debug
          ~dkey:Kernel.dkey_check "Checking composite type %s(%d)" c.cname c.ckey;
        Compinfo.Hashtbl.add known_compinfos c c;
        Kernel.debug
          ~dkey:Kernel.dkey_check "Adding fields for type %s(%d)" c.cname c.ckey;
        List.iter
          (fun x -> Fieldinfo.Hashtbl.add known_fields x x)
          (Option.value ~default:[] c.cfields);
        Cil.DoChildrenPost (fun ci -> if ci.cstruct then check_bitfields ci; ci)

      method! vfieldinfo f =
        Kernel.debug ~dkey:Kernel.dkey_check
          "Check field %s of type %s" f.fname f.fcomp.cname;
        try
          let c = Compinfo.Hashtbl.find known_compinfos f.fcomp in
          if f.fcomp != c then
            check_abort
              "field %s of type %s does not refer to the appropriate compinfo node"
              f.fname f.fcomp.cname;
          Cil.DoChildren
        with Not_found ->
          check_abort
            "field %s belongs to an unknown type %s" f.fname f.fcomp.cname

      (* In non-normalized mode, we can't rely on the Globals tables used by
         the normal Frama-C's vglob: jump directly to vglob_aux. *)
      method! vglob g = if is_normalized then plain#vglob g else self#vglob_aux g

      method! vglob_aux g =
        let module Printer = (val pretty: Printer_api.S_pp) in
        match g with
        | GFunDecl(_,v,_) ->
          self#remove_globals_function v;
          if not (Ast_types.C.is_fun v.vtype) then
            check_abort "Function %a has non-function type" Printer.pp_varinfo v;
          if is_normalized then begin
            if v.vdefined &&
               not (Kernel_function.is_definition (Globals.Functions.get v))
            then
              check_abort
                "Function %s(%d) is supposed to be defined, \
                 but not registered as such"
                v.vname v.vid;
            if not v.vdefined &&
               Kernel_function.is_definition (Globals.Functions.get v)
            then
              check_abort
                "Function %s has a registered definition, \
                 but is supposed to be only declared"
                v.vname
          end;
          (match Cil.splitFunctionType v.vtype with
           | (_,None,_,_) -> ()
           | (_,Some l,_,_) ->
             if is_normalized then begin
               try
                 let l' = Cil.getFormalsDecl v in
                 if List.length l <> List.length l' then
                   check_abort
                     "prototype %s has %d arguments but is associated to \
                      %d formals in FormalsDecl"
                     v.vname (List.length l) (List.length l')
                 else
                   let kf = Globals.Functions.get v in
                   let l'' = Kernel_function.get_formals kf in
                   if List.length l' <> List.length l'' then
                     check_abort
                       "mismatch between FormalsDecl and Globals.Functions \
                        on prototype %s." v.vname;
                   if Kernel_function.is_definition kf then begin
                     List.iter2
                       (fun v1 v2 ->
                          if v1 != v2 then
                            check_abort
                              "formal parameters of %s are not shared \
                               between declaration and definition"
                              v.vname)
                       l' l''
                   end
               with Not_found ->
                 check_abort
                   "prototype %s (%d) has no associated \
                    parameters in FormalsDecl"
                   v.vname v.vid
             end);
          Cil.DoChildren
        | GVar(v,_,_) when not v.vdefined ->
          check_abort "Variable %a has a definition, but is considered as not defined"
            Printer.pp_varinfo v
        | GVarDecl(v,_) | GVar(v,_,_) ->
          if Ast_types.C.is_fun v.vtype then
            check_abort "Variable %a has function type" Printer.pp_varinfo v;
          self#remove_globals_var v;
          if Ast_attributes.(contains fc_local_static v.vattr) then
            self#add_local_static v;
          Cil.DoChildren
        | GFun (f,_) ->
          if not (Ast_types.C.is_fun f.svar.vtype) then
            check_abort "Function %a has non-function type"
              Printer.pp_varinfo f.svar;
          if not f.svar.vdefined then
            check_abort
              "Function %s has a definition, but is considered as not defined"
              f.svar.vname;
          self#remove_globals_function f.svar;
          if is_normalized then begin
            try
              let kf = Globals.Functions.get f.svar in
              if not (Kernel_function.is_definition kf) then
                check_abort
                  "Function %s has a definition in the AST, but is not defined \
                   according to Globals.Functions"
                  f.svar.vname;
              let f' = Kernel_function.get_definition kf in
              if f != f' then
                check_abort
                  "Definition of function %s is not shared \
                   between AST and Globals.Functions"
                  f.svar.vname;
            with Not_found ->
              check_abort
                "Function %s is present in the AST but not in Globals.Functions"
                f.svar.vname
          end;
          Cil.DoChildren
        | _ -> Cil.DoChildren

      method! vfile _ =
        let module Printer = (val pretty: Printer_api.S_pp) in
        let print_var_vid fmt vi =
          Format.fprintf fmt "%a(%d)" Printer.pp_varinfo vi vi.vid
        in
        let check_end f =
          if not (Cil_datatype.Varinfo.Set.is_empty globals_functions)
          || not (Cil_datatype.Varinfo.Set.is_empty globals_vars)
          then begin
            check_abort
              "Following functions and variables are present \
               in global tables but not in AST:%a%a"
              (Pretty_utils.pp_list
                 ~pre:"@\nFunctions:@\n" ~sep:"@ " print_var_vid)
              (Cil_datatype.Varinfo.Set.elements globals_functions)
              (Pretty_utils.pp_list
                 ~pre:"@\nVariables:@\n" ~sep:"@ " print_var_vid)
              (Cil_datatype.Varinfo.Set.elements globals_vars)
          end;
          if not (Cil_datatype.Varinfo.Set.is_empty local_statics) then begin
            check_abort
              "Following variables are supposed to be local static variables, \
               but haven't been found in any block:@\n%a"
              (Pretty_utils.pp_list ~sep:"@ " print_var_vid)
              (Cil_datatype.Varinfo.Set.elements local_statics)
          end;
          f
        in
        Cil.DoChildrenPost check_end

      method! vannotation a =
        let module Printer = (val pretty: Printer_api.S_pp) in
        match a with
        | Dfun_or_pred (li,_) | Dinvariant (li,_) | Dtype_annot (li,_) ->
          if
            not
              (List.memq li
                 (Logic_env.find_all_logic_functions li.l_var_info.lv_name))
          then
            check_abort
              "Global logic function %a information is not in the environment"
              Printer.pp_logic_var li.l_var_info;
          if li.l_var_info.lv_kind <> LVGlobal then
            check_abort
              "Global logic function %a is flagged with a wrong origin"
              Printer.pp_logic_var li.l_var_info;
          (match li.l_type, li.l_profile with
           | Some ty, [] ->
             if not (Cil_datatype.Logic_type.equal ty li.l_var_info.lv_type) then
               check_abort
                 "Logic constant %a is declared with type %a, but \
                  its logic_var has type %a"
                 Printer.pp_logic_var li.l_var_info
                 Printer.pp_logic_type ty
                 Printer.pp_logic_type li.l_var_info.lv_type
           | None, _ | Some _, _::_ -> ());
          Cil.DoChildren
        | Dmodel_annot (mi, _) ->
          (try
             let mi' = Logic_env.find_model_field mi.mi_name mi.mi_base_type in
             if mi != mi' then
               check_abort
                 "field %s of type %a is not shared between \
                  declaration and environment"
                 mi.mi_name Printer.pp_typ mi.mi_base_type;
           with Not_found ->
             check_abort
               "field %s of type %a is not present in environment"
               mi.mi_name Printer.pp_typ mi.mi_base_type);
          Cil.DoChildren
        | Dlemma(_,labels,_,_,_,_) ->
          let old_labels = logic_labels in
          logic_labels <- labels @ logic_labels;
          Cil.DoChildrenPost (fun g -> logic_labels <- old_labels; g)
        | Dtype (t,_) ->
          let t' =
            try Logic_env.find_logic_type t.lt_name
            with Not_found ->
              check_abort "logic type %s is not present in the environment"
                t.lt_name
          in
          if t != t' then
            check_abort
              "Definition of logic type %s is not shared between \
               AST and environment" t.lt_name;
          let treat_cons c =
            let c' =
              try Logic_env.find_logic_ctor c.ctor_name
              with Not_found ->
                check_abort
                  "logic constructor %s is not present in the environment"
                  c.ctor_name
            in
            if c != c' then
              check_abort
                "Definition of logic constructor %s is not shared between \
                 AST and environment"
                c.ctor_name
          in
          (match t.lt_def with
           | Some (LTsum l) -> List.iter treat_cons l
           | Some (LTsyn _) -> ()
           | None -> ());
          Cil.DoChildren
        | _ -> Cil.DoChildren

      method! vlogic_label = function
        | StmtLabel l -> self#check_label l; Cil.SkipChildren
        | _ -> Cil.DoChildren

      method! vpredicate_node p =
        let module Printer = (val pretty: Printer_api.S_pp) in
        match p with
        | Papp(li,labs,args) ->
          (match li.l_type with
           | None -> ()
           | Some _ ->
             check_abort "Logic function %a is used as a predicate"
               Printer.pp_logic_var li.l_var_info);
          self#check_logic_app li labs args;
          Cil.DoChildren
        | Plet(li,_) ->
          if li.l_var_info.lv_kind <> LVLocal then
            check_abort
              "Local logic variable %a is flagged with wrong origin"
              Printer.pp_logic_var li.l_var_info;
          Cil.DoChildren
        | Pforall _ | Pexists _ ->
          Stack.push LVQuant quant_orig;
          Cil.DoChildrenPost (fun p -> ignore (Stack.pop quant_orig); p)
        | Pat(_,l) | Pvalid_read(l,_) | Pvalid(l,_) | Pinitialized(l,_)
        | Pdangling(l,_) | Pallocable(l,_) | Pfreeable(l,_) ->
          self#check_logic_label l; Cil.DoChildren
        | Pfresh(l1,l2,_,_) ->
          self#check_logic_label l1; self#check_logic_label l2; Cil.DoChildren
        | _ -> Cil.DoChildren

      method private vinductive_case (_,labels,_,p) =
        let old_labels = logic_labels in
        logic_labels <- labels @ logic_labels;
        ignore
          (Visitor.visitFramacPredicate (self:>Visitor.frama_c_visitor) p);
        logic_labels <- old_labels

      method! vlogic_info_decl li =
        let module Printer = (val pretty: Printer_api.S_pp) in
        Logic_var.Hashtbl.add known_logic_info li.l_var_info li;
        List.iter
          (fun lv ->
             if lv.lv_kind <> LVFormal then
               check_abort
                 "Formal parameter %a of logic function/predicate %a is \
                  flagged with wrong origin"
                 Printer.pp_logic_var lv Printer.pp_logic_var li.l_var_info)
          li.l_profile;
        match li.l_body with
        | LBinductive l ->
          List.iter self#vinductive_case l; Cil.SkipChildren
        | _ ->
          let old_labels = logic_labels in
          logic_labels <- li.l_labels @ logic_labels;
          Cil.DoChildrenPost (fun li -> logic_labels <- old_labels; li)

      method! vlogic_info_use li =
        let unknown () =
          check_abort "logic function %s has no information" li.l_var_info.lv_name
        in
        let not_shared () =
          check_abort
            "logic function %s information is not shared between declaration and \
             use"
            li.l_var_info.lv_name
        in
        if Logic_env.is_builtin_logic_function li.l_var_info.lv_name then
          begin
            if not
                (List.memq li
                   (Logic_env.find_all_logic_functions li.l_var_info.lv_name))
            then
              check_abort "Built-in logic function %s information is not shared \
                           between environment and use"
                li.l_var_info.lv_name
          end else begin
          try
            if not
                (li == Logic_var.Hashtbl.find known_logic_info li.l_var_info)
            then not_shared ()
          with Not_found -> unknown ()
        end;
        Cil.DoChildren

      val accept_array = Stack.create ()

      method private accept_array = function
        | SizeOfE _ | AlignOfE _ | CastE _ -> true
        | _ -> false

      method! vexpr e =
        let module Printer = (val pretty: Printer_api.S_pp) in
        if Ast_types.C.has_attribute "volatile" (Cil.typeOf e) then begin
          Kernel.warning ~wkey:Kernel.wkey_check_volatile ~current:true
            "Expression with volatile qualification %a" Printer.pp_exp e
        end;
        let continue () =
          Stack.push (self#accept_array e.enode) accept_array;
          let pop e = ignore (Stack.pop accept_array); e in
          Cil.ChangeDoChildrenPost (e, pop)
        in
        match e.enode with
        | Const (CEnum ei) -> self#check_ei ei; DoChildren
        | Lval ((Var v, _) as lv) when
            Ast_types.C.is_array (Cil.typeOfLval lv)
            && (not (Ast_info.is_string_literal v))
            && (Stack.is_empty accept_array || not (Stack.top accept_array)) ->
          check_abort "%a is an array, but used as an lval"
            Printer.pp_lval lv
        | StartOf lv when not (Ast_types.C.is_array (Cil.typeOfLval lv)) ->
          check_abort "%a is supposed to be an array, but has type %a"
            Printer.pp_lval lv Printer.pp_typ (Cil.typeOfLval lv)
        | AddrOf (Var vi, _) when vi.vstorage = Register ->
          check_abort "register variable %a (id: %d) has its address taken"
            Printer.pp_varinfo vi vi.vid;
        | AddrOf (Var vi, off) ->
          begin match Cil.lastOffset off with
            | NoOffset | Index _ when not vi.vaddrof ->
              check_abort
                "%a (id: %d) has its address taken (%a) but vaddrof is not set"
                Printer.pp_varinfo vi vi.vid
                Printer.pp_exp e
              ;
            | Field ({ fname ; fbitfield = Some _ }, _) ->
              check_abort "bitfield %s has its address taken" fname
            | Field ({ fname ; faddrof = false }, _) ->
              check_abort
                "field %s has its address taken but faddrof is not set"
                fname

            | _ -> continue ()
          end
        | _ -> continue ()

      method private check_initialized_var v =
        let module Printer = (val pretty: Printer_api.S_pp) in
        let block_vars = Stack.pop current_block_vars in
        match List.partition (Cil_datatype.Varinfo.equal v) block_vars with
        | [_], block_vars ->
          Stack.push block_vars current_block_vars;
          Cil_datatype.Varinfo.Hashtbl.add known_vars v v
        | [], _ ->
          if Cil_datatype.Varinfo.Hashtbl.mem known_vars v then
            check_abort "Local variable %a is initialized twice"
              Printer.pp_varinfo v
          else
            check_abort
              "%a is initialized, but not marked as a local variable \
               of the nearest enclosing block"
              Printer.pp_varinfo v
        | _, _ ->
          check_abort
            "Local variable %a is present several times in block's locals list"
            Printer.pp_varinfo v

      method! vinst i =
        let module Printer = (val pretty: Printer_api.S_pp) in
        let treat_call lvopt f args _loc =
          match f with
          | Var f ->
            let (treturn,targs,is_variadic,_) = Cil.splitFunctionTypeVI f in
            if Ast_types.C.is_void treturn && lvopt != None then
              check_abort
                "in call %a, assigning result of a function returning void"
                Printer.pp_instr i;
            (match lvopt with
             | None -> ()
             | Some lv ->
               let tlv = Cil.typeOfLval lv in
               let tlv = Ast_types.C.remove_qualifiers tlv in
               if not (Cabs2cil.allow_return_collapse ~tlv ~tf:treturn) then
                 check_abort "in call %a, cannot implicitly cast from \
                              function return type %a to type of %a (%a)"
                   Printer.pp_instr i
                   Printer.pp_typ treturn
                   Printer.pp_lval lv
                   Printer.pp_typ tlv);
            let rec aux l1 l2 =
              match l1,l2 with
              | [],[] -> Cil.DoChildren
              | _::_, [] ->
                check_abort "call %a has too few arguments" Printer.pp_instr i
              | [],e::_ ->
                if is_variadic then Cil.DoChildren
                else
                  check_abort "call %a has too many arguments, starting from %a"
                    Printer.pp_instr i Printer.pp_exp e
              | (_,ty1,_)::l1,arg::l2 ->
                let ty2 = Cil.typeOf arg in
                if not (is_admissible_conversion arg ty2 ty1) then
                  check_abort "in call %a, arg %a has type %a instead of %a"
                    Printer.pp_instr i
                    Printer.pp_exp arg
                    Printer.pp_typ ty2
                    Printer.pp_typ ty1;
                aux l1 l2
            in
            (match targs with
             | None -> Cil.DoChildren
             | Some targs -> aux targs args)
          | _ -> (* indirect call. Can't check coherence with a given kf *)
            Cil.DoChildren
        in
        match i with
        | Call(lvopt,f,args,loc) ->
          treat_call lvopt f args loc
        | Local_init (v, AssignInit _, _) ->
          self#check_initialized_var v;
          Cil.DoChildren
        | Local_init (v, ConsInit(f,args,k),loc) ->
          self#check_initialized_var v;
          Cil.treat_constructor_as_func treat_call v f args k loc
        | Set(lv, rv, _) ->
          let t1 = Cil.typeOfLval lv in
          let t2 = Cil.typeOf rv in
          if not (is_admissible_conversion rv t2 t1) then
            check_abort
              "Incompatible types in assignment %a:\
               location has type %a, value has type %a"
              Printer.pp_instr i Printer.pp_typ t1 Printer.pp_typ t2;
          Cil.DoChildren
        | Asm(_,_,Some { asm_gotos },_) ->
          List.iter self#check_label asm_gotos; Cil.DoChildren
        | _ -> Cil.DoChildren

      method! vtype ty =
        let module Printer = (val pretty: Printer_api.S_pp) in
        match ty.tnode with
        | TArray _ ->
          let elt, _ = Ast_attributes.split_array_attributes ty.tattr in
          if elt != [] then
            Kernel.fatal
              "Element attribute on array type itself: %a"
              Printer.pp_attributes elt;
          Cil.DoChildren
        | TFun(rt, _, _) ->
          (* we do not visit parameters. This is handled elsewhere, and it
             is not possible to perform a sensible check for dependent types
             at this level, e.g. for
             void f(int n, int arr[10][n]);
             as in TFun the parameters are simple string, and not tied to
             the varinfo that we would like to put in scope to check that
             arr[10][n] is well formed.
          *)
          ignore (Cil.visitCilType (self:>Cil.cilVisitor) rt);
          ignore (Cil.visitCilAttributes (self:>Cil.cilVisitor) ty.tattr);
          Cil.SkipChildren
        | _ -> Cil.DoChildren


      initializer
        let add_func kf =
          let vi = Kernel_function.get_vi kf in
          if vi.vsource then
            globals_functions <- Cil_datatype.Varinfo.Set.add vi globals_functions
        in
        let add_var vi _ =
          if vi.vsource then
            globals_vars <- Cil_datatype.Varinfo.Set.add vi globals_vars
        in
        Globals.Functions.iter add_func;
        Globals.Vars.iter add_var

    end
end

module type Extensible_checker =
sig
  class check: ?is_normalized:bool -> string -> Visitor.frama_c_visitor
end

let current_checker = ref (module Base_checker: Extensible_checker)

let extend_checker f = current_checker := f !current_checker

let check_ast ?is_normalized ?(ast = Ast.get()) what =
  let module M = (val !current_checker : Extensible_checker) in
  Kernel.debug ~dkey:Kernel.dkey_check
    "Checking integrity of %s (%snormalized):@\n%a"
    what (if Option.value ~default:true is_normalized then "" else "not ")
    (if Option.value ~default:true is_normalized
     then Fc_printer.pp_file else Cil_printer.pp_file)
    ast;
  Cil.visitCilFileSameGlobals
    (new M.check ?is_normalized what :> Cil.cilVisitor) ast
