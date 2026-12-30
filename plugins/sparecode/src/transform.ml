(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types

open Pdg_types

module Fps_rocq = Frama_c_verified_v4_cores.From_pdg_slicing_core_rocq

let fun_sig_flags kf =
  let vi = Kernel_function.get_vi kf in
  let is_entry =
    try Kernel_function.equal kf (fst (Globals.entry_point ()))
    with Globals.No_such_entry_point _ -> false
  in
  let is_main =
    is_entry && vi.vname = "main" &&
    match Kernel_function.get_formals kf with
    | [p1; p2] ->
      Ast_types.C.is_integral p1.vtype && Ast_types.C.is_ptr p2.vtype
    | _ -> false
  in
  Fps_rocq.{
    fsf_addr_taken = vi.vaddrof;
    fsf_is_extern = not (Kernel_function.is_definition kf);
    fsf_is_main = is_main;
    fsf_use_spec = Eva.Analysis.use_spec_instead_of_definition kf;
  }

module BoolInfo = struct
  type proj = Spare_marks.proj
  type fct = Spare_marks.fct option * Kernel_function.t

  exception EraseAssigns
  exception EraseAllocation

  let fct_info project kf =
    match Spare_marks.get_marks project kf with
    | None ->
      if Spare_marks.kf_visible project kf then [None, kf] else []
    | Some fm -> [Some fm, kf]

  let key_visible txt fm key =
    let visible = match fm with None -> true
                              | Some fm -> Spare_marks.key_visible fm key
    in
    Sparecode_params.debug ~level:3 "%s : %a -> %b"
      txt Pdg.Api.pretty_key key visible;
    visible

  let param_visible (fm, kf) n =
    let key = PdgIndex.Key.param_key n in
    let vis = key_visible "param_visible" fm key in
    Fps_rocq.api_prune_call_params (fun_sig_flags kf) [vis] [Z.of_int n] <> []

  let loc_var_visible (fm,_) var =
    let key = PdgIndex.Key.decl_var_key var in
    key_visible "loc_var_visible" fm key

  exception Invisible

  let annot_visitor (fm, kf) = object
    inherit Visitor.frama_c_inplace
    method! vlogic_var_use v =
      match v.lv_origin with
      | None -> Cil.DoChildren
      | Some v when v.vformal ->
        let n_param = Kernel_function.get_formal_position v kf + 1 in
        if not (param_visible (fm,kf) n_param)
        then raise Invisible
        else Cil.DoChildren
      | Some v when not v.vglob ->
        if not (loc_var_visible (fm, kf) v)
        then raise Invisible
        else Cil.DoChildren
      | Some _ -> Cil.DoChildren
  end

  let term_visible (fm,kf) t =
    try ignore (Visitor.visitFramacTerm (annot_visitor (fm,kf)) t); true
    with Invisible -> false

  let extended_visible (fm,kf) t =
    try ignore (Visitor.visitFramacExtended (annot_visitor (fm,kf)) t); true
    with Invisible -> false

  let body_visible (_, kf) =
    not (Eva.Analysis.use_spec_instead_of_definition kf)

  let label_visible (fm,_) stmt label =
    let lab_key = PdgIndex.Key.label_key stmt label in
    key_visible "label_visible" fm lab_key

  let annotation_visible _ stmt annot =
    let is_slice_dir =
      match annot.Cil_types.annot_content with
      | AExtended (_, _, ext) -> Logic_deps.is_slice_directive ext
      | _ -> false
    in
    let select_annot = is_slice_dir || Sparecode_params.Annot.get () in
    let deps_marked = Alarms.find annot = None in
    Fps_rocq.api_sparecode_annot_visible
      select_annot (Eva.Results.is_reachable stmt) deps_marked
  (* Keep annotations on reachable, but not alarms: they can be resynthesized,
     and the alarms table is not synchronized in the new project anyway *)
  (* TODO: does not seem really coherent with the fact that almost everything
     else in the logic is cleared... *)

  let fun_precond_visible _ _p =
    (* TODO : we say that they are removed in order to get correct results,
     * but in fact, we should select them ! *)
    false

  let fun_postcond_visible _ _p =
    (* TODO : we say that they are removed in order to get correct results,
     * but in fact, we should select them ! *)
    false

  let fun_variant_visible _ _p =
    (* TODO : we say that they are removed in order to get correct results,
     * but in fact, we should select them ! *)
    false

  let fun_frees_visible _ _b =
    (* TODO : we say that they are removed in order to get correct results,
     * but in fact, we should select them ! *)
    false
  let fun_allocates_visible _ _b =
    (* TODO : we say that they are removed in order to get correct results,
     * but in fact, we should select them ! *)
    false

  let fun_assign_visible fm_kf (b,_) =
    (* [VP 2011-02-01] Removing all assigns is incorrect! this would lead
       to say assigns \nothing for all functions. *)
    term_visible fm_kf b.it_content

  let fun_extended_visible = extended_visible

  let fun_deps_visible fm_kf t = term_visible fm_kf t.it_content

  let res_call_visible (fm,_) call_stmt =
    let key = PdgIndex.Key.call_outret_key call_stmt in
    key_visible "res_call_visible" fm key

  let called_info (project, _fm) call_stmt =
    match call_stmt.skind with
    | Instr (Call (_, _, _, _) | Local_init(_, ConsInit _, _)) ->
      let called_functions = Eva.Results.callee call_stmt in
      let call_info =
        match called_functions with
        | [] | _ :: _  :: _ -> None
        | [kf] ->
          match Spare_marks.get_marks project kf with
          | None ->
            if Spare_marks.kf_visible project kf
            then Some (kf, (None,kf))
            else None
          | Some fm -> Some (kf, (Some fm,kf))
      in call_info
    | _ -> Sparecode_params.fatal "this call is not a call"

  let inst_visible (fm,_) stmt =
    match stmt.Cil_types.skind with
    | Cil_types.Block _ -> (* block are always visible for syntactic reasons *)
      true
    | _ ->
      let stmt_key = PdgIndex.Key.stmt_key stmt in
      key_visible "inst_visible" fm stmt_key

  let fct_name v _fm = v.Cil_types.vname

  let result_visible kf fm_kf =
    if not (Fps_rocq.can_prune_params (fun_sig_flags kf)) then true
    else
      try inst_visible fm_kf (Kernel_function.find_return kf)
      with Kernel_function.No_Statement -> true

  let cond_edge_visible _ s =
    Eva.Results.condition_truth_value s
end

module Info = Filter.F (BoolInfo)
