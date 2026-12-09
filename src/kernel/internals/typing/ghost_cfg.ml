(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Visitor_behavior

module KS = Frama_c_verified_v4_cores.Kernel_spec_core_rocq
module Stmt = Cil_datatype.Stmt
module StmtSet = Stmt.Hptset

let error = Kernel.warning ~wkey:Kernel.wkey_ghost_bad_use


let annot_attr = "has_annot"

(* During the creation of the no ghost AST, when a stmt has some annotation,
   we add an attribute to its copy.
*)
let has_annot stmt =
  Annotations.code_annot stmt <> [] ||
  Ast_attributes.contains annot_attr stmt.sattr

let noGhostFD prj fd =
  let visitor = object (self)
    inherit Cil.genericCilVisitor (refresh prj)

    method private original = Get_orig.stmt self#behavior

    method! vstmt s =
      if s.ghost then begin
        s.skind <- Instr(Skip (Stmt.loc s)) ;
        s.labels <- [] ;
        s.ghost <- false ;
        Cil.SkipChildren
      end else
        begin match s.skind with
          | Switch(e, block, cases, loc) ->
            let cases = List.filter
                (fun s -> not (self#original s).ghost) cases
            in
            s.skind <- Switch(e, block, cases, loc) ;
            Cil.DoChildren
          | _ ->
            let o = self#original s in
            s.sattr <- if has_annot o then [(annot_attr, [])] else [] ;
            Cil.DoChildren
        end

    method! vblock b =
      if Cil.is_ghost_else b then begin
        b.bstmts <- [] ;
        b.battrs <- Ast_attributes.(drop frama_c_ghost_else b.battrs);
        Cil.SkipChildren
      end else
        Cil.DoChildren

    method getBehavior () = self#behavior
  end in
  (Cil.visitCilFunction (visitor :> Cil.cilVisitor) fd), (visitor#getBehavior ())

type follower =
  (* For a stmt, an "Infinite" follower means that following skip instructions
     we just go back to this stmt. *)
  | Infinite | Exit | Stmt of stmt

let sync stmt =
  match stmt.skind with
  (* We do not synchronize on a block: its successor is the first statement that
     it contains. Thus, we will synchronize later, on the first interesting stmt
     we can reach when we enter the block.
  *)
  (* Note that a stmt with an annotation is always interesting. *)
  | Instr(Skip(_)) | Block(_) | Continue(_) | Break(_) -> has_annot stmt
  | _ -> true

let nextSync stmt =
  let rec aux visited s =
    if StmtSet.mem s visited then Infinite
    else match sync s with
      | true -> Stmt s
      | false when s.succs = [] -> Exit
      | _ ->
        aux (StmtSet.add s visited) (List.as_singleton s.succs)
  in aux StmtSet.empty stmt

let nextNonGhostSync stmt =
  let rec do_find (res, visited) stmt =
    if StmtSet.mem stmt visited then res, visited
    else begin
      let visited = StmtSet.add stmt visited in
      if not (sync stmt) then
        do_find (res, visited) (List.as_singleton stmt.succs)
      else if not (stmt.ghost) then StmtSet.add stmt res, visited
      else List.fold_left do_find (res, visited) stmt.succs
    end
  in
  fst (do_find (StmtSet.empty, StmtSet.empty) stmt)

let alteredCFG stmt =
  error ~once:true ~loc:(Stmt.loc stmt)
    "Ghost code breaks CFG starting at:@.%a"
    Cil_printer.pp_stmt stmt

let checkGhostCFG bhv withGhostStart noGhost =
  let rec do_check visited withGhostStart noGhostStart =
    match (nextSync withGhostStart), (nextSync noGhostStart) with
    | Stmt withGhost, Stmt noGhost ->
      let is_visited = StmtSet.mem withGhost visited in
      let visited = StmtSet.add withGhost visited in
      let withGhost =
        StmtSet.contains_single_elt (nextNonGhostSync withGhost)
      in
      begin match withGhost, noGhost with
        | Some s1, s2 when not (Stmt.equal s1 (Get_orig.stmt bhv s2)) ->
          alteredCFG withGhostStart ; visited

        (* Note: this test is deferred so that bad stmts are detected above *)
        | Some _, _ when is_visited -> visited

        | Some ({ skind = If(_) } as withGhost), noGhost ->
          let wgThen, wgElse = Cil.separate_if_succs withGhost in
          let ngThen, ngElse = Cil.separate_if_succs noGhost in
          let visited = do_check visited wgThen ngThen in
          do_check visited wgElse ngElse

        | Some ({ skind = Switch(_) } as withGhost), noGhost ->
          let ngSuccs, ngDef = Cil.separate_switch_succs noGhost in
          let wgAllSuccs, wgDef = Cil.separate_switch_succs withGhost in
          let wgSuccsG, wgSuccsNG =
            List.partition (fun s -> s.ghost) wgAllSuccs
          in
          let mustDefault = wgDef :: wgSuccsG in
          assert(List.length ngSuccs = List.length wgSuccsNG) ;
          let visited = List.fold_left2 do_check visited wgSuccsNG ngSuccs in
          List.fold_left (fun v s -> do_check v s ngDef) visited mustDefault

        | Some ({ skind=Loop(_,wgb,_,_,_) }), { skind=Loop (_,ngb,_,_,_) } ->
          begin match wgb.bstmts, ngb.bstmts with
            | s1 :: _ , s2 :: _ -> do_check visited s1 s2
            | _, _ -> visited
          end

        | Some { succs = [wg] }, { succs = [ng] } -> do_check visited wg ng
        | Some { succs = [] }, { succs = [] } -> visited
        | _, _  -> alteredCFG withGhostStart ; visited
      end
    | Exit, Exit | Infinite, Infinite -> visited
    | _ , _ -> alteredCFG withGhostStart ; visited
  in
  ignore (do_check StmtSet.empty withGhostStart noGhost)

let check_ghost_function_termination all_ghost_funs fd =
  let gi = {
    KS.gi_ghost = (fun _ -> true);
    gi_ptr = (fun _ -> false);
    gi_pghost = (fun _ -> true);
  } in
  let has_cfg_cycle start_stmt =
    let done_set = ref StmtSet.empty in
    let rec dfs visiting stmt =
      if StmtSet.mem stmt visiting then true
      else if StmtSet.mem stmt !done_set then false
      else begin
        let visiting' = StmtSet.add stmt visiting in
        let cyc = List.exists (dfs visiting') stmt.succs in
        done_set := StmtSet.add stmt !done_set;
        cyc
      end
    in
    dfs StmtSet.empty start_stmt
  in
  let rec block_to_gstmt call_stack b =
    List.fold_left
      (fun acc s -> KS.SSeq (acc, stmt_to_gstmt call_stack s))
      KS.SSkip b.bstmts
  and stmt_to_gstmt call_stack s =
    match s.skind with
    | Loop (_, b, _, _, _) ->
      KS.SWhile (KS.GConst Z.one, block_to_gstmt call_stack b)
    | If (_, b1, b2, _) ->
      KS.SIf (KS.GConst Z.zero, block_to_gstmt call_stack b1, block_to_gstmt call_stack b2)
    | Block b | Switch (_, b, _, _) -> block_to_gstmt call_stack b
    | UnspecifiedSequence l ->
      List.fold_left
        (fun acc (st, _, _, _, _) -> KS.SSeq (acc, stmt_to_gstmt call_stack st))
        KS.SSkip l
    | Instr (Call (_, Var vi, _, _))
    | Instr (Local_init (_, ConsInit (vi, _, _), _)) when vi.vghost ->
      if List.exists (Cil_datatype.Varinfo.equal vi) call_stack then
        KS.SInstr (KS.ICall (Z.of_int vi.vid))
      else
        (match Cil_datatype.Varinfo.Hashtbl.find_opt all_ghost_funs vi with
         | Some callee_fd ->
           (match callee_fd.sbody.bstmts with
            | [] -> KS.SSkip
            | callee_first :: _ ->
              if has_cfg_cycle callee_first then
                KS.SWhile (KS.GConst Z.one, KS.SSkip)
              else
                block_to_gstmt (vi :: call_stack) callee_fd.sbody)
         | None -> KS.SSkip)
    | _ -> KS.SSkip
  in
  match fd.sbody.bstmts with
  | [] -> ()
  | first_stmt :: _ ->
    let body =
      if has_cfg_cycle first_stmt then
        KS.SWhile (KS.GConst Z.one, KS.SSkip)
      else
        block_to_gstmt [ fd.svar ] fd.sbody
    in
    let fid = Z.of_int fd.svar.vid in
    let fe = [ (fid, body) ] in
    if not (KS.api_ghost_check gi fe (KS.SGhost (KS.SInstr (KS.ICall fid)))) then
      alteredCFG first_stmt

let checkGhostCFGInFun all_ghost_funs prj fd =
  if fd.svar.vghost then check_ghost_function_termination all_ghost_funs fd
  else begin
    let noGhostFD, bhv = noGhostFD prj fd in
    Cfg.clearCFGinfo ~clear_id:false noGhostFD ;
    Cfg.cfgFun noGhostFD ;
    checkGhostCFG bhv (List.hd fd.sbody.bstmts) (List.hd noGhostFD.sbody.bstmts)
  end

let checkGhostCFGInFile (f : file) =
  let all_ghost_funs = Cil_datatype.Varinfo.Hashtbl.create 17 in
  Cil.iterGlobals f (function
      | GFun (fd, _) when fd.svar.vghost ->
        Cil_datatype.Varinfo.Hashtbl.replace all_ghost_funs fd.svar fd
      | _ -> ());
  let project = Project.create "NO_GHOST" in
  Cil.iterGlobals f (function
      | GFun (fd, _) -> checkGhostCFGInFun all_ghost_funs project fd
      | _ -> ()) ;
  Project.remove ~project ()

let transform_category =
  File.register_code_transformation_category "Ghost CFG checking"

let () =
  File.add_code_transformation_after_cleanup
    transform_category checkGhostCFGInFile
