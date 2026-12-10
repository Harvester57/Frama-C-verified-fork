(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
module Ksa = Frama_c_verified_v6_cores.Kernel_stdlib_aux_core_rocq

let add_destructor (_, l as acc) var =
  let loc = var.vdecl in
  match Ast_attributes.(find_params frama_c_destructor var.vattr) with
  | [] -> acc
  | [ attr ] ->
    let mk_call f e args =
      let kf =
        try Globals.Functions.find_by_name f
        with Not_found ->
          Kernel.fatal "Destructor function %s does not exist" f
      in
      let e =
        match Globals.Functions.get_params kf with
        | vi :: _ ->
          if Cil.need_cast (Cil.typeOf e) vi.vtype then
            Cil.mkCast ~newt:vi.vtype e
          else e
        | [] ->
          Kernel.fatal
            "Destructor function %a should take at least one argument"
            Kernel_function.pretty kf
      in
      let vf = Kernel_function.get_vi kf in
      vf.vreferenced <- true;
      let s =
        Cil.mkStmtOneInstr ~valid_sid:true
          (Call(None, Var vf,e::args,loc))
      in (true, s :: l)
    in
    let rec aux e a =
      match a with
      | AAddrOf a -> aux (Cil.mkAddrOfVi var) a
      | AStr f -> mk_call f e []
      | ACons (f, [n]) ->
        (match Cil.intOfAttrparam n with
         | Some n ->
           mk_call f e [Cil.kinteger ~loc (Machine.sizeof_kind ()) n]
         | None ->
           Kernel.fatal
             "unexpected argument of attribute %s: %a"
             Ast_attributes.frama_c_destructor
             Printer.pp_attrparam a)
      | _ ->
        Kernel.fatal
          "unexpected argument of attribute %s: %a"
          Ast_attributes.frama_c_destructor
          Printer.pp_attrparam a
    in aux (Cil.evar ~loc var) attr
  | _ ->
    Kernel.fatal
      "attribute %s expects exactly one argument" Ast_attributes.frama_c_destructor

(* we expect the variables from oldest to newest. Hence the fold_left will
   call the destructors in the reverse order, starting with the newest ones. *)
let add_destructors vars = List.fold_left add_destructor (false,[]) vars

(* insert the destructors before the given jump statement. *)
let insert_destructors destructors s stmts =
  let rec aux previous tl =
    match tl with
    | [] -> false, []
    | hd :: _ when Cil_datatype.Stmt.equal hd s ->
      true, List.rev_append previous destructors @ tl
    | { skind = UnspecifiedSequence l } as s :: tl ->
      let (has_inserted, res) = aux_seq [] l in
      if has_inserted then
        true,
        List.rev_append previous ({s with skind = UnspecifiedSequence res}:: tl)
      else
        aux (s::previous) tl
    | hd :: tl -> aux (hd :: previous) tl
  and aux_seq previous tl =
    match tl with
    | [] -> false, []
    | (s', _, _, _, _) :: _ when Cil_datatype.Stmt.equal s s' ->
      let destructors = List.map (fun s -> s,[],[],[],[]) destructors in
      true, List.rev_append previous destructors @ tl
    (* There can't be a block here, since we are by definition in the
       innermost block containing the statement. *)
    | hd :: tl -> aux_seq (hd :: previous) tl
  in
  let (has_inserted, res) = aux [] stmts in
  if  has_inserted then res
  else
    Kernel.fatal ~current:true
      "Statement %a not found in the current block" Printer.pp_stmt s

class vis flag = object(self)
  inherit Visitor.frama_c_inplace

  val blocks = Stack.create ()

  (* We sometimes move labels between statements. This table maps the old
     statements to the new ones. *)
  val moved_labels = Cil_datatype.Stmt.Hashtbl.create 17

  (* List of goto statements encountered in a function. If their target label
     has been moved, they need to be updated afterwards. *)
  val mutable gotos = []

  (* List of switch statements encountered in a function. If a case/default
     label was moved onto an inserted destructor, switch cases must be
     remapped too (#390). *)
  val mutable switches = []

  (* Updates goto and switch case targets whose labels were moved onto
     inserted vla destructors, routing case remapping through
     Kernel_stdlib_aux_core_rocq.api_ana_expand_destructors. *)
  method! vfunc _fundec =
    let update_target sref =
      try
        let new_target = Cil_datatype.Stmt.Hashtbl.find moved_labels !sref in
        sref := new_target
      with Not_found -> ()
    in
    let update_goto stmt = match stmt.skind with
      | Goto (sref, _loc) -> update_target sref
      | _ -> assert false
    in
    let update_switch stmt =
      match stmt.skind with
      | Switch (e, b, cases, loc) ->
        if Cil_datatype.Stmt.Hashtbl.length moved_labels > 0 then begin
          let sid_map = Hashtbl.create 17 in
          let next_key = ref 1 in
          let key_of_stmt s =
            match Hashtbl.find_opt sid_map s with
            | Some k -> k
            | None ->
              let k = !next_key in
              incr next_key;
              Hashtbl.add sid_map s k;
              k
          in
          let stmt_of_key = Hashtbl.create 17 in
          let reg s =
            let k = key_of_stmt s in
            Hashtbl.replace stmt_of_key k s;
            Z.of_int k
          in
          let case_ids = ref (List.map reg cases) in
          Cil_datatype.Stmt.Hashtbl.iter
            (fun old_s new_s ->
               let old_k = reg old_s in
               let new_k = reg new_s in
               let dummy_prog =
                 [ { Ksa.st_id = old_k; st_labels = [Ksa.LDefault]; st_kind = Ksa.SKJump old_k } ]
               in
               let _prog, remapped =
                 Ksa.api_ana_expand_destructors dummy_prog !case_ids old_k new_k Z.zero
               in
               case_ids := remapped)
            moved_labels;
          let new_cases =
            List.map (fun z -> Hashtbl.find stmt_of_key (Z.to_int z)) !case_ids
          in
          stmt.skind <- Switch (e, b, new_cases, loc)
        end
      | _ -> assert false
    in
    let post_goto_updater id =
      List.iter update_goto gotos;
      List.iter update_switch switches;
      gotos <- [];
      switches <- [];
      Cil_datatype.Stmt.Hashtbl.clear moved_labels;
      id
    in
    Cil.DoChildrenPost post_goto_updater

  method! vblock b =
    Stack.push b.bstmts blocks;
    let post b =
      let stmts = Stack.pop blocks in
      let has_destructors, my_destructors = add_destructors b.blocals in
      let stmts =
        if has_destructors then begin
          flag := true;
          if stmts = [] then my_destructors
          else begin
            let stmt = List.last stmts in
            if Cabs2cil.stmtFallsThrough stmt then stmts @ my_destructors
            else stmts
          end
        end
        else stmts
      in
      if stmts != b.bstmts then b.bstmts <- stmts;
      b
    in
    Cil.DoChildrenPost post

  method! vstmt_aux s =
    let insert_destructors vars =
      let has_destructors, stmts = add_destructors vars in
      if has_destructors then begin
        flag:=true;
        let curr_block = Stack.pop blocks in
        (* Moves the labels of [s] into the first destructor, as any goto
           jumping to [s] must also apply the destructors. *)
        let first_destructor = List.hd stmts in
        first_destructor.labels <- s.labels;
        s.labels <- [];
        (* Retains the move of labels to update later the gotos jumping to s. *)
        Cil_datatype.Stmt.Hashtbl.add moved_labels s first_destructor;
        let curr_block = insert_destructors stmts s curr_block in
        Stack.push curr_block blocks;
      end;
      Cil.SkipChildren
    in
    let vars_from_blocks s blocks =
      List.fold_left
        (fun acc b ->
           (List.filter (Kernel_function.var_is_in_scope s) b.blocals) @ acc)
        [] blocks
    in
    let vars_from_edge s succ =
      let closed_blocks = Kernel_function.blocks_closed_by_edge s succ in
      (* blocks are sorted from innermost to outermost. The fold_left
         will give us the list in appropriate order for add_destructors
         which expects variable from oldest to newest.
      *)
      let current_block = Kernel_function.common_block s succ in
      let vars = vars_from_blocks s closed_blocks in
      (* for the common block, we have to check whether we are backjumping
         over some definitions in the middle of the block, that is
         definitions that dominate s but not its successor.
      *)
      let is_backjump_var v =
        v.vdefined &&
        let def = Cil.find_def_stmt current_block v in
        Dominators.dominates def s && not (Dominators.dominates def succ)
      in
      let current_vars = List.filter is_backjump_var current_block.blocals in
      current_vars @ vars
    in
    let abort_if_non_trivial_type kind v =
      if Ast_attributes.(contains frama_c_destructor v.vattr) then
        Kernel.abort
          "%a, cannot jump from %s statement \
           bypassing initialization of variable %a, declared at %a"
          Fileloc.pretty (Cil_datatype.Stmt.loc s) kind
          Printer.pp_varinfo v Fileloc.pretty v.vdecl
    in
    let check_def_domination kind b s v =
      if v.vdefined then begin
        let def = Cil.find_def_stmt b v in
        if not (Dominators.dominates s def) then
          (* if the jump's target [s] dominates the definition [def],
             jumping to it from outside the block will not prevent the
             initialization, hence is permitted: technically, the scope only
             begins at the end of the declaration part of [def].
             See C11, 6.2.1§7 and C++11, stmt.dcl§3.
          *)
          abort_if_non_trivial_type kind v
      end else abort_if_non_trivial_type kind v
    in
    let inspect_local_vars kind b s lv =
      List.iter (check_def_domination kind b s) lv
    in
    let inspect_var_current_block kind b s succ v =
      if v.vdefined then begin
        let def = Cil.find_def_stmt b v in
        if Kernel_function.is_between b s def succ then
          (* we are forward-jumping over def *)
          abort_if_non_trivial_type kind v
      end else abort_if_non_trivial_type kind v
    in
    let treat_jump_close s =
      match s.succs with
      | [ succ ] -> insert_destructors (vars_from_edge s succ)
      | _ ->
        Kernel.fatal ~current:true
          "%a in function %a is expected to have a single successor"
          Printer.pp_stmt s
          Kernel_function.pretty (Option.get self#current_kf)
    in
    let treat_succ_open kind s succ =
      (* The jump must not bypass a vla initialization in the opened blocks. *)
      let blocks = Kernel_function.blocks_opened_by_edge s succ in
      let current_block = Kernel_function.common_block s succ in
      List.iter (fun b -> inspect_local_vars kind b succ b.blocals) blocks;
      List.iter
        (inspect_var_current_block kind current_block s succ)
        current_block.blocals
    in
    let treat_jump_open k s = List.iter (treat_succ_open k s) s.succs in
    match s.skind with
    (* jump to a statement inside the function.
    *)
    | Break _ | Continue _ -> treat_jump_close s
    (* For goto, we must verify in addition that we do not enter the scope
       of VLA or similar non trivial types (C++). See 6.8.6.1§1 of C11 and
       stmt.dcl§3 of C++11
    *)
    | Goto _ ->
      gotos <- s :: gotos;
      treat_jump_open "goto" s; treat_jump_close s
    (* Ensures that there's no VLA declared between the switch and the case
       label. See 6.8.4§2 of C11 and stmt.dcl§3 and footnote 88 of C++11. *)
    | Switch _ ->
      switches <- s :: switches;
      treat_jump_open "switch" s;
      Cil.DoChildren
    (* jump outside of the function: all currently opened blocks are closed. *)
    | Return _ | Throw _ ->
      insert_destructors
        (vars_from_blocks s (Kernel_function.find_all_enclosing_blocks s))
    (* no jump yet, visit children *)
    | _ -> Cil.DoChildren

end

let add_destructor file =
  let is_builtin fundec = Cil_builtins.is_builtin fundec.svar in
  let process_one_global has_grown = function
    | GFun (fundec, _) when not (is_builtin fundec) ->
      let flag = ref false in
      let visitor = new vis flag in
      ignore (Visitor.visitFramacFunction visitor fundec);
      if !flag then File.must_recompute_cfg fundec;
      has_grown || !flag
    | _ -> has_grown
  in
  let has_grown = Cil.foldGlobals file process_one_global false in
  if has_grown then Ast.mark_as_grown ()

let transform_category =
  File.register_code_transformation_category "expand_destructors"

let () =
  let after = [Exn_flow.transform_category] in
  File.add_code_transformation_after_cleanup
    ~after transform_category add_destructor
