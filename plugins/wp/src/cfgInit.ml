(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(* Compute Init WP *)

(* Verified drop-in (WpBackend_core, issue #310): filter main's global
   initializer assumptions by globals not written by any constructor function,
   routed via Wp_backend_core_rocq.{api_init_hyp,api_run_ctors}. *)
let check_global_unmodified_by_ctors ctor_writes vid =
  let module WB = Frama_c_verified_v4_cores.Wp_backend_core_rocq in
  let init_store = [ (vid, Z.one) ] in
  Z.equal (WB.api_run_ctors init_store ctor_writes vid) Z.one

let main_retained_global_inits () =
  let module WB = Frama_c_verified_v4_cores.Wp_backend_core_rocq in
  let has_ctor_attr (vi : Cil_types.varinfo) =
    Ast_attributes.contains "constructor" vi.vattr ||
    Ast_types.C.has_attribute "constructor" vi.vtype
  in
  let ctors = ref [] in
  Globals.Functions.iter (fun kf ->
    let vi = Kernel_function.get_vi kf in
    if has_ctor_attr vi then ctors := kf :: !ctors
  ) ;
  let non_extern_globals = ref [] in
  let mutable_globals = ref [] in
  Globals.Vars.iter_in_file_order (fun var _ ->
    if var.Cil_types.vstorage <> Cil_types.Extern then begin
      non_extern_globals := var.vid :: !non_extern_globals ;
      if not (Cil.isGlobalInitConst var) then
        mutable_globals := var.vid :: !mutable_globals
    end
  ) ;
  let all_globs = List.rev !non_extern_globals in
  let mut_globs = List.rev !mutable_globals in
  let ctor_writes =
    List.map (fun ctor_kf ->
      let visited = Kernel_function.Hashtbl.create 8 in
      let written = ref [] in
      let unknown = ref false in
      let add_write vid = written := (vid, Z.zero) :: !written in
      let rec scan_kf kf =
        if not (Kernel_function.Hashtbl.mem visited kf) then begin
          Kernel_function.Hashtbl.add visited kf () ;
          if not (Kernel_function.is_definition kf) then
            unknown := true
          else
            let fd = Kernel_function.get_definition kf in
            let vis = object
              inherit Visitor.frama_c_inplace
              method! vinst = function
                | Cil_types.Set ((Cil_types.Var vi, _), _, _) ->
                  if vi.vglob then add_write vi.vid ;
                  Cil.SkipChildren
                | Cil_types.Set ((Cil_types.Mem _, _), _, _) ->
                  unknown := true ;
                  Cil.SkipChildren
                | Cil_types.Call (lv_opt, fct, _, _) ->
                  (match lv_opt with
                   | Some (Cil_types.Var vi, _) -> if vi.vglob then add_write vi.vid
                   | Some (Cil_types.Mem _, _) -> unknown := true
                   | None -> ()) ;
                  (match fct with
                   | Cil_types.Var fvi ->
                     (try scan_kf (Globals.Functions.get fvi)
                      with Not_found -> unknown := true)
                   | Cil_types.Mem _ -> unknown := true) ;
                  Cil.SkipChildren
                | Cil_types.Asm _ ->
                  unknown := true ;
                  Cil.SkipChildren
                | Cil_types.Local_init (_, Cil_types.ConsInit (fvi, _, _), _) ->
                  (try scan_kf (Globals.Functions.get fvi)
                   with Not_found -> unknown := true) ;
                  Cil.SkipChildren
                | _ -> Cil.SkipChildren
            end in
            ignore (Visitor.visitFramacFunction vis fd)
        end
      in
      scan_kf ctor_kf ;
      if !unknown then List.map (fun vid -> (vid, Z.zero)) mut_globs
      else !written
    ) !ctors
  in
  let retained_ids = WB.api_init_hyp all_globs ctor_writes in
  let tbl = Hashtbl.create (max 16 (List.length retained_ids)) in
  List.iter (fun vid ->
    if check_global_unmodified_by_ctors ctor_writes vid then
      Hashtbl.replace tbl vid ()
  ) retained_ids ;
  tbl

module Make(W : Mcfg.S) =
struct

  let compute_global_init wenv filter obj =
    Globals.Vars.fold_in_file_rev_order
      (fun var initinfo obj ->

         if var.vstorage = Extern then obj else
           let do_init = match filter with
             | `All -> true
             | `InitConst -> Cil.isGlobalInitConst var
             | `Retained tbl -> Hashtbl.mem tbl var.vid
           in if not do_init then obj
           else
             Current_loc.with_loc var.vdecl
               (W.init wenv var initinfo.init) obj
      ) obj

  let process_global_const wenv obj =
    Globals.Vars.fold_in_file_rev_order
      (fun var _initinfo obj ->
         if Cil.isGlobalInitConst var
         then W.const wenv var obj
         else obj
      ) obj

  (* WP of global initializations. *)
  let process_global_init wenv kf obj =
    if CfgInfos.is_entry_point kf then
      begin
        let obj = W.label wenv None Clabels.init obj in
        let retained = main_retained_global_inits () in
        compute_global_init wenv (`Retained retained) obj
      end
    else if W.has_init wenv then
      begin
        let obj =
          if Wp_parameters.Init.get ()
          then process_global_const wenv obj else obj in
        let obj = W.use_assigns wenv None WpPropId.mk_init_assigns obj in
        let obj = W.label wenv None Clabels.init obj in
        compute_global_init wenv `All obj
      end
    else
    if Wp_parameters.Init.get ()
    then compute_global_init wenv `InitConst obj
    else obj

end
