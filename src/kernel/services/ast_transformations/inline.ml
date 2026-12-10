(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
module Kernel_file = File

let () = Parameter_customize.set_group Kernel.normalisation
module InlineCalls =
  Kernel.Kernel_function_set(struct
    let option_name = "-inline-calls"
    let module_name = "InlineCalls"
    let arg_name = "f1, ..., fn"
    let help = "inline calls to functions f1, ..., fn"
  end)

let () = Parameter_customize.set_group Kernel.normalisation
module RemoveInlined =
  Kernel.Kernel_function_set(struct
    let option_name = "-remove-inlined"
    let module_name = "RemoveInlined"
    let arg_name = "f1, ..., fn"
    let help = "remove inlined functions f1, ..., fn, which must have been \
                given to " ^ InlineCalls.option_name ^
               ". Warning: this does not check if the given functions were \
                fully inlined."
  end)

let inline_parameter_category = object
  method fold: 'a. (kernel_function -> 'a -> 'a) -> 'a -> 'a =
    fun f acc ->
    Globals.Functions.fold
      (fun kf acc ->
         let vi = Kernel_function.get_vi kf in
         match kf.fundec with
         | Definition _ -> if vi.vinline then f kf acc else acc
         | Declaration _ -> acc)
      acc
  method mem kf =
    Kernel_function.is_definition kf && (Kernel_function.get_vi kf).vinline
end

let _ =
  InlineCalls.Category.add "inline" [Globals.Functions.self]
    inline_parameter_category

let _ =
  RemoveInlined.Category.add "inline" [Globals.Functions.self]
    inline_parameter_category


let inline_call loc caller callee return args =
  let caller_fd = Kernel_function.get_definition caller in
  let caller_labels = ref (Kernel_function.find_all_labels caller) in
  let fresh_label lab =
    let (_,lab) =
      Extlib.make_unique_name
        (fun x -> Datatype.String.Set.mem x !caller_labels)
        ~sep:"_" ~start:0 lab
    in
    caller_labels:= Datatype.String.Set.add lab !caller_labels; lab
  in
  let module CT = Frama_c_verified_non_eva_cores.Cil_transform_core_rocq in
  let pre_stmt = Cil.mkEmptyStmt ~valid_sid:true ~loc () in
  let pre_label_name =
    fresh_label ("__inline_pre_" ^ Kernel_function.get_name callee)
  in
  pre_stmt.labels <- [Label (pre_label_name, loc, false)];
  let pre_used = ref false in
  let pre_sid_z = Z.of_int pre_stmt.sid in
  let o = object(self)
    inherit Visitor.frama_c_refresh (Project.current ())

    (* #247: rebind callee's Pre label to the call-site pre-state label via
       Cil_transform_core_rocq.rebind so \at(e, Pre) does not refer to caller Pre. *)
    method! vlogic_label label =
      let al =
        match label with
        | BuiltinLabel Pre -> CT.APre
        | BuiltinLabel Here -> CT.AHere
        | _ -> CT.ALab Z.minus_one
      in
      match CT.rebind pre_sid_z al with
      | CT.ALab id when Z.equal id pre_sid_z && label = BuiltinLabel Pre ->
        pre_used := true;
        Cil.ChangeTo (StmtLabel (ref pre_stmt))
      | _ -> Cil.DoChildren

    method! vvdec _ =
      Cil.DoChildrenPost (fun vi -> Cil.refresh_local_name caller_fd vi; vi)

    method! vvrbl v =
      if v.vglob then
        Cil.ChangeTo (Visitor_behavior.Get_orig.varinfo self#behavior v)
      else Cil.DoChildren

    method! vterm_lval (host,offset) =
      match host, return with
      | TResult _, Some lv ->
        let tlv = Logic_utils.lval_to_term_lval lv in
        let offset = Visitor.visitFramacTermOffset self offset in
        Cil.ChangeToPost
          (Logic_const.addTermOffsetLval offset tlv, Fun.id)
      | TResult _, None ->
        Kernel.fatal
          "inlining non-void returning function without lval to store result"
      | _ -> Cil.DoChildren

    method! vfunc _ =
      self#set_current_kf caller;
      Cil.DoChildrenPost
        (fun fd ->
           List.iter (fun v -> v.vformal <- false) fd.sformals;
           caller_fd.slocals <-
             caller_fd.slocals @ fd.sformals @ fd.slocals;
           let add_init vi arg =
             vi.vdefined <- true;
             Cil.mkStmtOneInstr ~valid_sid:true ~ghost:vi.vghost
               (Local_init (vi,AssignInit (SingleInit arg),loc))
           in
           let inits = List.map2 add_init fd.sformals args in
           let spec = Annotations.funspec callee in
           if Cil.is_empty_funspec spec then begin
             let pre_stmts = if !pre_used then [pre_stmt] else [] in
             fd.sbody.blocals <- fd.sformals @ fd.sbody.blocals;
             fd.sbody.bstmts <- inits @ pre_stmts @ fd.sbody.bstmts;
           end else begin
             (* put a statement contract on top of the function's body,
                but only after we have assigned the formals. Note that there
                is no need to rename behaviors: they will only shadow behaviors
                of the caller within callee's body, just as we need.
             *)
             let body = Cil.mkStmt ~valid_sid:true (Block fd.sbody) in
             let spec' = Visitor.visitFramacFunspec self spec in
             (* #253: emit callee requires as checked assertions at the head of
                the inlined block via Cil_transform_core_rocq.inline_req_annot_fixed,
                so Eva and WP do not drop precondition obligations. *)
             let collected_reqs =
               List.concat_map
                 (fun bhv ->
                    let assumes_preds =
                      List.map (fun a -> a.ip_content.tp_statement) bhv.b_assumes
                    in
                    List.map
                      (fun req ->
                         let base_pred = req.ip_content.tp_statement in
                         let guarded =
                           match assumes_preds with
                           | [] -> base_pred
                           | _ ->
                             Logic_const.pimplies ~loc
                               (Logic_const.pands assumes_preds, base_pred)
                         in
                         (req.ip_content.tp_kind, guarded))
                      bhv.b_requires)
                 spec'.spec_behavior
             in
             let req_stmts =
               match collected_reqs with
               | [] -> []
               | _ ->
                 let apreds =
                   List.map (fun _ -> CT.AEq (CT.TAt (Z.zero, CT.APre), CT.TConst Z.zero))
                     collected_reqs
                 in
                 let inlined_annots = CT.inline_req_annot_fixed pre_sid_z apreds in
                 let req_stmt = Cil.mkEmptyStmt ~valid_sid:true ~loc () in
                 let added = ref false in
                 List.iter2
                   (fun (tp_kind, pred) ia ->
                      match ia with
                      | CT.IA_Assert _ ->
                        let tp = Logic_const.toplevel_predicate ~kind:tp_kind pred in
                        let ca =
                          Logic_const.refresh_code_annotation
                            (Logic_const.new_code_annotation (AAssert ([], tp)))
                        in
                        Annotations.add_code_annot Emitter.kernel ~kf:caller req_stmt ca;
                        added := true
                      | CT.IA_StmtContract _ -> ())
                   collected_reqs
                   inlined_annots;
                 if !added then [req_stmt] else []
             in
             let pre_stmts = if !pre_used then [pre_stmt] else [] in
             let ca = Logic_const.new_code_annotation (AStmtSpec([],spec')) in
             Annotations.add_code_annot Emitter.kernel ~kf:caller body ca;
             let new_body = Cil.mkBlock (inits @ pre_stmts @ req_stmts @ [ body ]) in
             new_body.blocals <- fd.sformals;
             fd.sbody <- new_body
           end;
           fd)

    method !vstmt_aux _ =
      Cil.DoChildrenPost
        (fun stmt ->
           stmt.labels <-
             List.map
               (function
                 | Label (s,l,f) -> Label (fresh_label s,l,f)
                 | (Case _ | Default _) as lab -> lab)
               stmt.labels;
           (* Replace return by an assignment; or remove it if useless *)
           (match stmt.skind with
            | Return(exp, loc) ->
              let skind =
                match return, exp with
                | None, None  -> Instr (Skip loc)
                | None, Some exp ->
                  (* Keep the expression in case it could lead to an alarm *)
                  (Cil.mkPureExpr ~valid_sid:true ~fundec:caller_fd exp).skind
                | Some ret, Some exp -> Instr (Set(ret, exp, loc))
                | Some _, None ->
                  Kernel.fatal
                    "trying to assign the result of a void returning function"
              in
              stmt.skind <- skind
            | _ -> ());
           stmt)

    (* local statics are still owned by the original function, not the
       inlined version. *)
    method! vblock b = b.bstatics <- []; Cil.DoChildren
  end
  in
  let callee_fd =
    Visitor.visitFramacFunction o (Kernel_function.get_definition callee)
  in
  callee_fd.sbody

let inliner functions_to_inline = object (self)
  inherit Visitor.frama_c_inplace

  val call_stack = Stack.create ()
  val mutable already_visited = Cil_datatype.Kf.Set.empty
  val mutable block_stack = Stack.create ()
  val mutable inlined_calls = Cil_datatype.Stmt.Set.empty
  method private add_inlined_call s =
    inlined_calls <- Cil_datatype.Stmt.Set.add s inlined_calls

  method private recursive_call_limit kf =
    let nb_calls =
      Stack.fold
        (fun res kf' -> if Cil_datatype.Kf.equal kf kf' then res + 1 else res)
        0 call_stack
    in
    nb_calls >= 1 (* TODO: be more flexible. *)

  method! vblock b =
    Stack.push b block_stack;
    Cil.DoChildrenPost (fun b -> ignore (Stack.pop block_stack); b)

  (* inline the given [stmt], which must be a call, in the given [caller] *)
  method private inline stmt init_kind return f args =
    let callee =
      try Globals.Functions.get f
      with Not_found ->
        Kernel.fatal
          ~current:true "Expecting a function, got %a" Printer.pp_varinfo f
    in
    if Kernel_function.Set.mem callee functions_to_inline &&
       not (self#recursive_call_limit callee)
    then begin
      if Ast_types.C.is_variadic f.vtype then begin
        Kernel.warning ~wkey:Kernel.wkey_inline ~current:true ~once:true
          "Ignoring inlining option for variadic function %a"
          Printer.pp_varinfo f;
        Cil.DoChildren
      end else
        begin
          Stack.push callee call_stack;
          let loc = Cil_datatype.Stmt.loc stmt in
          let needs_assign, return_aux, args =
            match init_kind, return with
            | None, Some _ -> false, return, args
            | None, None ->
              let rt, _, _,_ = Cil.splitFunctionTypeVI f in
              if Ast_types.C.is_void rt then false,return, args
              else begin
                let scope = Stack.top block_stack in
                let v =
                  Cil.makeLocalVar
                    (Option.get self#current_func)
                    ~scope ~temp:true "__inline_tmp" rt
                in
                true, Some (Cil.var v), args
              end
            | Some Plain_func, Some lv ->
              let t = Ast_types.C.remove_attributes ["const"] (Cil.typeOfLval lv) in
              let scope = Stack.top block_stack in
              let v =
                Cil.makeLocalVar
                  (Option.get self#current_func)
                  ~scope ~temp:true "__inline_tmp" t
              in
              true, Some (Cil.var v), args
            | Some Constructor, Some (Var r, NoOffset) ->
              (* Inlining will prevent r to be syntactically seen as initialized
                 or const: *)
              r.vdefined <- false;
              Cil.update_var_type
                r (Ast_types.C.remove_attributes ["const"] r.vtype);
              false, None, (Cil.mkAddrOf ~loc (Cil.var r)) :: args
            | Some _, _ ->
              Kernel.fatal "Attempt to initialize an inexistent varinfo"
          in
          let block =
            inline_call
              (Cil_datatype.Stmt.loc stmt)
              (Option.get self#current_kf)
              callee return_aux args
          in
          let fun_name = Kernel_function.get_name callee in
          let new_attribute = (Ast_attributes.frama_c_inlined, [AStr fun_name]) in
          block.battrs <- Ast_attributes.add new_attribute block.battrs;
          let skind =
            if needs_assign then begin
              match return_aux, return with
              | Some (Var aux, NoOffset), Some (Var r, NoOffset) ->
                let b =
                  Cil.mkBlockNonScoping [
                    Cil.mkStmt ~valid_sid:true (Block block);
                    Cil.mkStmtOneInstr ~valid_sid:true
                      (Local_init
                         (r, AssignInit (SingleInit (Cil.evar ~loc aux)),loc))]
                in
                Block b
              | Some (Var _, NoOffset), None ->
                (* the auxiliary variable is just here for translating
                   \result in case we have a function contract. However,
                   the result of the inlined function itself is ignored
                   by the caller.
                *)
                Block block
              | _ ->
                Kernel.fatal
                  "Unexpected lval while translating \
                   return instruction of inlined function "
            end else Block block
          in
          stmt.skind <- skind;
          self#add_inlined_call stmt;
          let do_after stmt = ignore (Stack.pop call_stack); stmt in
          (* Do not visit the body if the inlining has already been done in
             the current kf. Otherwise, each subsequent call to a recursive
             inlined function would be inlined once again. *)
          if Cil_datatype.Kf.Set.mem callee already_visited then
            Cil.ChangeToPost (stmt, do_after)
          else
            Cil.DoChildrenPost do_after
        end
    end else Cil.DoChildren

  method !vstmt_aux stmt =
    match stmt.skind with
    | UnspecifiedSequence _ ->
      Cil.DoChildrenPost
        (fun s ->
           s.skind <-
             (match s.skind with
              | UnspecifiedSequence l ->
                (* TODO: also adds writes/reads from inlined calls.
                   Probably requires a complete refactoring of unspecified
                   sequences though. *)
                UnspecifiedSequence
                  (List.map
                     (fun (s,w,r,t,stmts) ->
                        (s,w,r,t,
                         List.filter
                           (fun x ->
                              not (Cil_datatype.Stmt.Set.mem !x inlined_calls))
                           stmts))
                     l)
              | k -> k);
           s)
    | Instr(Call(return, f, args, _)) ->
      (match f with
       | Var vi ->
         self#inline stmt None return vi args
       | _ ->
         Kernel.warning ~wkey:Kernel.wkey_inline ~current:true ~once:true
           "Ignoring call via function pointer";
         Cil.DoChildren)
    | Instr(Local_init(v, ConsInit (f, args, kind), _)) ->
      self#inline stmt (Some kind) (Some (Cil.var v)) f args
    | _ -> Cil.DoChildren

  method! vfunc _ =
    Cil.DoChildrenPost
      (fun f ->
         let kf = Globals.Functions.get f.svar in
         already_visited <- Cil_datatype.Kf.Set.add kf already_visited; f)

  method! vexpr _ = Cil.SkipChildren
  method! vlval _ = Cil.SkipChildren
  method! vtype _ = Cil.SkipChildren
  method! vspec _ = Cil.SkipChildren
  method! vcode_annot _ = Cil.SkipChildren
end

let remove_local_statics = object
  inherit Visitor.frama_c_inplace
  method! vblock b =
    b.bstatics <- List.filter (fun v ->
        not (Ast_attributes.(contains fc_local_static v.vattr))
      ) b.bstatics;
    Cil.DoChildren
  method! vvrbl v =
    v.vattr <- Ast_attributes.(drop fc_local_static v.vattr);
    Cil.DoChildren
end

let remove_inlined_visitor fds_to_remove = object
  inherit Visitor.frama_c_inplace
  method! vglob_aux = function
    | GFun(fd, _) ->
      if Cil_datatype.Fundec.Set.mem fd fds_to_remove then begin
        List.iter (fun stmt ->
            Annotations.iter_code_annot
              (fun e annot -> Annotations.remove_code_annot e stmt annot) stmt
          ) fd.sallstmts;
        Globals.Functions.remove fd.svar;
        let kf = Globals.Functions.get fd.svar in
        List.iter (fun vi ->
            Globals.Vars.remove vi
          ) (Kernel_function.get_statics kf);
        Cil.ChangeTo []
      end
      else
        Cil.SkipChildren
    | _ -> Cil.SkipChildren
end

let inline_calls ast =
  if not (InlineCalls.is_empty ()) then begin
    let functions = InlineCalls.get() in
    Visitor.visitFramacFileFunctions (inliner functions) ast;
    Cil_datatype.Kf.Set.iter
      (fun kf -> ignore (Visitor.visitFramacKf remove_local_statics kf))
      functions;
    let fds_to_remove =
      Cil_datatype.Kf.Set.fold (fun kf acc ->
          if not (Cil_datatype.Kf.Set.mem kf functions) then begin
            Kernel.warning ~wkey:Kernel.wkey_cmdline
              "%s: function %a not given to %s, will not remove it"
              RemoveInlined.option_name Kernel_function.pretty kf
              InlineCalls.option_name;
            acc
          end else
            Cil_datatype.Fundec.Set.add (Kernel_function.get_definition kf) acc)
        (RemoveInlined.get ()) Cil_datatype.Fundec.Set.empty
    in
    File.reorder_custom_ast ast;
    Ast.mark_as_changed ();
    Cfg.clearFileCFG ~clear_id:false ast;
    Cfg.computeFileCFG ast;
    Visitor.visitFramacFile (remove_inlined_visitor fds_to_remove) ast;
    Ast.mark_as_changed ();
    Cfg.clearFileCFG ~clear_id:false ast;
    Cfg.computeFileCFG ast;
    Kernel.feedback ~dkey:Kernel.dkey_inline "inlining done"
  end

let inline_transform =
  Kernel_file.register_code_transformation_category "inlining"

let () =
  Kernel_file.add_code_transformation_after_cleanup
    ~deps:[(module InlineCalls.As_string:Parameter_sig.S)]
    inline_transform inline_calls

(* -------------------------------------------------------------------------- *)
(*                Inlining of predicates and logic functions                  *)
(* -------------------------------------------------------------------------- *)

open Cil_datatype

exception CannotInline

type inline_env = {
  inline: logic_info -> bool;
  (** Returns true for predicate and logic functions to be inlined. Other
      predicates and functions are left unchanged. *)

  map_param: (term * logic_label) Logic_var.Map.t;
  (** logic argument of the predicate -> term that replaces it, plus the label
      at which it must be evaluated. *)

  map_label: logic_label Logic_label.Map.t;
  (** logic label of the predicate -> label at call site *)

  already_seen: Logic_info.Set.t;
  (** predicates and functions already inlined once, to prevent loops on
      recursive definitions *)

  curr_label: logic_label;
  (** current default label, Here at the beginning *)
}

(* Specification of the following inliner: the resulting term/predicate
   contains only Papp or Tapp nodes for which [env.inline] does not hold.
   Hence, an evaluation engine that understands these functions and predicates
   can fully evaluate the inlined predicate/term.

   To implement this specification, we fail eagerly when encountering a
   recursive definition, or a fully unknown predicate/function without a body.*)

(**  Visitors for inlining defined predicates and logical function *)
class logic_inliner env = object (self)
  inherit Visitor.frama_c_copy(Project.current())

  method! vlogic_label label =
    match Logic_label.Map.find label env.map_label with
    | exception Not_found -> Cil.JustCopy
    | x -> Cil.ChangeTo x

  method private inline_label l =
    try Logic_label.Map.find l env.map_label with Not_found -> l

  method private inline_labels labels =
    List.map self#inline_label labels

  method private inline_args args =
    let one t = Visitor.visitFramacTerm (self :> Visitor.frama_c_copy) t in
    List.map one args

  (* Builds the environment to enter into the body of [li] with actual
     labels and arguments [labels] and [args] respectively. Assumes that
     both have already been inlined. *)
  method private new_env li args labels =
    let map_param =
      List.fold_left2
        (fun m v t -> Logic_var.Map.add v (t, env.curr_label) m)
        Logic_var.Map.empty li.l_profile args
    in
    let map_label =
      List.fold_left2
        (fun m l1 l2 -> Logic_label.Map.add l1 l2 m)
        Logic_label.Map.empty li.l_labels labels
    in {
      env with (* only inline and curr_label is kept *)
      map_param;
      map_label;
      already_seen = Logic_info.Set.add li env.already_seen;
    }

  (* 'Freeze' [off] so that its evaluation occurs at the given label.
      Does something only for [TIndex]. *)
  method private freeze_off off lbl =
    match off with
    | TNoOffset -> TNoOffset
    | TField (fi, o) -> TField (fi, self#freeze_off o lbl)
    | TModel (mi, o) -> TModel (mi, self#freeze_off o lbl)
    | TIndex (i, o) ->
      let i' = Logic_const.tat ~loc:i.term_loc (i, lbl) in
      TIndex (i', self#freeze_off o lbl)

  method private add_at t lbl =
    if Logic_label.equal lbl env.curr_label
    then t
    else Logic_const.tat ~loc:t.term_loc (t, lbl)

  method! vterm t =
    match t.term_node with
    | Tat (t', l) ->
      let l = self#inline_label l in
      let vis = new logic_inliner { env with curr_label = l } in
      let t' = Visitor.visitFramacTerm vis t' in
      Cil.ChangeTo (self#add_at t' l)
    | TLval (TVar v, TNoOffset) -> begin
        match Logic_var.Map.find v env.map_param with
        | exception Not_found -> Cil.JustCopy
        | (x, lbl)  ->
          (* Replace [v] by [x], making sure it is evaluated at [lbl] *)
          Cil.ChangeTo (self#add_at x lbl)
      end
    | TLval (TVar v, off) -> begin
        match Logic_var.Map.find v env.map_param with
        | exception Not_found -> Cil.DoChildren
        | (x, lbl)  ->
          match x.term_node with
          | TLval (h, offx) ->
            (* First, inline inside [off] *)
            let off =
              Visitor.visitFramacTermOffset (self :> Visitor.frama_c_copy) off
            in
            (* We need to compute [h ++ offx ++ off] with the proper labels.
               [h ++ offx] must be evaluated at [lbl], [off] at the current
               label. Thus, we build [\at (h ++ offx ++ \at(off, cur), lbl)]. *)
            let off' =
              if Logic_label.equal env.curr_label lbl then off
              else self#freeze_off off env.curr_label
            in
            let offx' = Logic_const.addTermOffset off' offx in
            let x' = {t with term_node = TLval(h, offx')} in
            Cil.ChangeTo (self#add_at x' lbl)
          | _ -> (* we cannot handle casts on aggregates, functions
                    returning aggregates, etc, because we cannot build
                    the corresponding term without a TLet *)
            raise CannotInline
      end
    | Tapp({ l_body = LBterm body } as li, labels, args) -> begin
        if Logic_info.Set.mem li env.already_seen then raise CannotInline;
        let args =   self#inline_args args in
        let labels = self#inline_labels labels in
        if env.inline li
        then
          let env = self#new_env li args labels in
          let vis = new logic_inliner env in
          Cil.ChangeTo (Visitor.visitFramacTerm vis body)
        else Cil.ChangeTo {t with term_node = Tapp(li, labels, args) }
      end
    | Tapp (li, _, _) when env.inline li ->
      raise CannotInline
    | _ -> Cil.DoChildren

  method! vpredicate p =
    match p.pred_content with
    | Pat (p', l) ->
      let l = self#inline_label l in
      let vis = new logic_inliner { env with curr_label = l } in
      let p' = Visitor.visitFramacPredicate vis p' in
      Cil.ChangeTo (Logic_const.pat ~loc:p.pred_loc (p', l))
    | Papp ({ l_body = LBpred body } as li, labels, args) -> begin
        if Logic_info.Set.mem li env.already_seen then raise CannotInline;
        let args =   self#inline_args args in
        let labels = self#inline_labels labels in
        if env.inline li
        then
          let env = self#new_env li args labels in
          let vis = new logic_inliner env in
          Cil.ChangeTo (Visitor.visitFramacPredicate vis body)
        else Cil.ChangeTo {p with pred_content = Papp(li, labels, args) }
      end
    | Papp (li, _, _) when env.inline li ->
      raise CannotInline
    | _ -> Cil.DoChildren

end

let inliner curr_label inline =
  new logic_inliner {
    inline;
    map_param = Logic_var.Map.empty;
    map_label = Logic_label.Map.empty;
    already_seen = Logic_info.Set.empty;
    curr_label = curr_label;
  }

let inline_term ~inline ?(current = BuiltinLabel Here) term =
  try Some (Visitor.visitFramacTerm (inliner current inline) term)
  with CannotInline -> None

let inline_predicate ~inline ?(current = BuiltinLabel Here) pred =
  try Some (Visitor.visitFramacPredicate (inliner current inline) pred)
  with CannotInline -> None
