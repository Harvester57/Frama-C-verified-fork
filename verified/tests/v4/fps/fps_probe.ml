(* Part D & Part B in-process Frama-C 35.0~~dev OCaml API probe for
 * FromPdgSlicing_core (Stage 43).
 *
 * Linked against:
 *   frama-c.kernel,frama-c-eva.core,frama-c-from.core,frama-c-pdg.core,
 *   frama-c-slicing.core,frama-c-impact.core,frama-c-scope.core
 *
 * Modes (via FPS_PROBE_MODE env var):
 *   - FPS10_block_after / FPS10_block_after_ctl
 *   - FPS11_merge_slices
 *   - FPS15_api_swap
 *   - FPS20_zones_compound / FPS20_zones_compound_ctl / FPS20_bw_scope
 *   - PARTD_SEEDED (runs From + Pdg + Scope.Defs + Scope.Zones + Slicing.Api.Mark
 *                   on a seeded program and writes JSONL to DIFF_D_OUT)
 *)

open Frama_c_kernel
open Cil_types

let stmt_line s = Fclib.Fileloc.line (Cil_datatype.Stmt.loc s)

let find_var kf name =
  let fundec = Kernel_function.get_definition kf in
  let all = fundec.sformals @ fundec.slocals in
  try List.find (fun v -> v.vname = name) all
  with Not_found ->
    let found = ref None in
    Globals.Vars.iter (fun v _ -> if v.vname = name then found := Some v);
    match !found with Some v -> v | None -> failwith ("no var " ^ name)

let find_stmt_pred kf pred =
  let found = ref None in
  let vis = object
    inherit Visitor.frama_c_inplace
    method! vstmt_aux s =
      if !found = None && pred s then found := Some s;
      Cil.DoChildren
  end in
  ignore (Visitor.visitFramacKf vis kf);
  match !found with Some s -> s | None -> failwith "matching stmt not found"

let find_block_stmt kf =
  let fundec = Kernel_function.get_definition kf in
  let rec scan stmts =
    match stmts with
    | [] -> failwith "no inner block stmt found"
    | s :: tl ->
      (match s.skind with
       | Block _ -> s
       | _ -> scan tl)
  in
  scan fundec.sbody.bstmts

let find_stmt_by_line kf target_line =
  find_stmt_pred kf (fun s -> stmt_line s = target_line)

let node_lines nodes =
  List.filter_map (fun (n, _) ->
    match Pdg.Api.node_key n with
    | Pdg_types.PdgIndex.Key.Stmt s -> Some (stmt_line s)
    | Pdg_types.PdgIndex.Key.VarDecl v -> Some (Fclib.Fileloc.line v.vdecl)
    | _ -> None
  ) nodes
  |> List.sort_uniq compare

let run_fps10 is_ctl =
  Eva.Analysis.compute ();
  let kf = Globals.Functions.find_by_name "main" in
  let pdg = Pdg.Api.get kf in
  let x = find_var kf "x" in
  let zone_x =
    Memory_zone.inject (Base.of_varinfo x) Int_Intervals.top
  in
  let target_stmt =
    if is_ctl then find_stmt_by_line kf 3
    else find_block_stmt kf
  in
  let (nodes, _undef) =
    Pdg.Api.find_location_nodes_at_stmt pdg target_stmt ~before:false zone_x
  in
  let lines = node_lines nodes in
  let inner_line = if is_ctl then 3 else 4 in
  let saw_inner = List.mem inner_line lines in
  Format.printf "FPS10_LINES=[%s]@."
    (String.concat "," (List.map string_of_int lines));
  Format.printf "FPS10_SAW_INNER_WRITE=%b@." saw_inner

let run_fps11 () =
  Eva.Analysis.compute ();
  Slicing.Api.Project.reset_slicing ();
  let kf_f = Globals.Functions.find_by_name "f" in
  let sel = Slicing.Api.Select.select_func_return ~spare:false Slicing.Api.Select.empty_selects kf_f in
  Slicing.Api.Request.add_selection sel;
  Slicing.Api.Request.apply_all ~propagate_to_callers:false;
  let ff1 =
    match Slicing.Api.Slice.get_all kf_f with
    | f :: _ -> f
    | [] -> Slicing.Api.Slice.create kf_f
  in
  let ff2 = Slicing.Api.Slice.create kf_f in
  try
    let _ = Slicing.Api.Request.merge_slices ff1 ff2 ~replace:false in
    Slicing.Api.Request.apply_all_internal ();
    Format.printf "FPS11_MERGE_OK=true@."
  with
  | Assert_failure (file, line, col) ->
    Format.printf "FPS11_CRASH=Assert_failure(%s:%d:%d)@." file line col
  | exn ->
    Format.printf "FPS11_CRASH=%s@." (Printexc.to_string exn)

let run_fps15 () =
  let m_data = Slicing.Api.Mark.make ~data:true ~addr:false ~ctrl:false in
  let m_addr = Slicing.Api.Mark.make ~data:false ~addr:true ~ctrl:false in
  let d_data = Slicing.Api.Mark.is_data m_data in
  let d_addr = Slicing.Api.Mark.is_addr m_data in
  let a_data = Slicing.Api.Mark.is_data m_addr in
  let a_addr = Slicing.Api.Mark.is_addr m_addr in
  let swapped = (not d_data) && d_addr && a_data && (not a_addr) in
  Format.printf "FPS15_DATA=(%b,%b) FPS15_ADDR=(%b,%b) FPS15_SWAPPED=%b@."
    d_data d_addr a_data a_addr swapped

let run_fps20_zones is_ctl =
  Eva.Analysis.compute ();
  let kf = Globals.Functions.find_by_name "main" in
  let s_ret = Kernel_function.find_return kf in
  let r = find_var kf "r" in
  let (stmts, _zones) = Scope.Zones.build_zones kf s_ret (Cil.var r) in
  let lines =
    Cil_datatype.Stmt.Hptset.fold (fun st acc -> stmt_line st :: acc) stmts []
    |> List.sort_uniq compare
  in
  let has_x = List.mem 2 lines in
  let _ = is_ctl in
  Format.printf "FPS20_ZONES_LINES=[%s] FPS20_ZONES_HAS_X=%b@."
    (String.concat "," (List.map string_of_int lines)) has_x

let run_fps20_bw () =
  Eva.Analysis.compute ();
  let kf = Globals.Functions.find_by_name "main" in
  let s_ret = Kernel_function.find_return kf in
  let x = find_var kf "x" in
  let (_fw, (both, bw_only)) =
    Scope.Datascope.get_data_scope_at_stmt kf s_ret (Cil.var x)
  in
  let collect ss =
    Cil_datatype.Stmt.Hptset.fold (fun st acc -> stmt_line st :: acc) ss []
    |> List.sort_uniq compare
  in
  let bl = collect both in
  let bwl = collect bw_only in
  (* Line 3 is int y = 0; before the if(c){x=2;} branch.
     Because BackwardScope swallows Modif on non-Instr (return x), line 3 appears in bw_only/both. *)
  let swallowed = List.mem 3 bl || List.mem 3 bwl in
  Format.printf "FPS20_BW_BOTH=[%s] FPS20_BW_ONLY=[%s] FPS20_BW_SWALLOWED=%b@."
    (String.concat "," (List.map string_of_int bl))
    (String.concat "," (List.map string_of_int bwl))
    swallowed

let run_partd_seeded () =
  Eva.Analysis.compute ();
  From.compute_all ();
  let name = match Sys.getenv_opt "DIFF_D_NAME" with Some s -> s | None -> "unknown" in
  let out_path = match Sys.getenv_opt "DIFF_D_OUT" with Some s -> s | None -> "" in
  let kf = Globals.Functions.find_by_name "compute" in
  let _deps = From.get kf in
  let full_str = Format.asprintf "%a" From.pretty kf in
  let ret_line =
    String.split_on_char '\n' full_str
    |> List.find_opt (fun l -> Str.string_match (Str.regexp ".*\\\\result FROM.*") l 0)
    |> Option.value ~default:full_str
  in
  let has_a = Str.string_match (Str.regexp ".*\\ba\\b.*") ret_line 0 in
  let has_b = Str.string_match (Str.regexp ".*\\bb\\b.*") ret_line 0 in
  let has_c = Str.string_match (Str.regexp ".*\\bc\\b.*") ret_line 0 in
  let pdg = Pdg.Api.get kf in
  let ret_node = Pdg.Api.find_ret_output_node pdg in
  let all_dpds = Pdg.Api.all_dpds pdg [ ret_node ] in
  let pdg_dpd_count = List.length all_dpds in
  let s_ret = Kernel_function.find_return kf in
  let out_v = find_var kf "out" in
  let defs_count =
    match Scope.Defs.get_defs kf s_ret (Cil.var out_v) with
    | Some (ss, _) -> Cil_datatype.Stmt.Hptset.cardinal ss
    | None -> -1
  in
  let (z_stmts, _) = Scope.Zones.build_zones kf s_ret (Cil.var out_v) in
  let zones_count = Cil_datatype.Stmt.Hptset.cardinal z_stmts in
  let m_d = Slicing.Api.Mark.make ~data:true ~addr:false ~ctrl:false in
  let mark_swapped = (not (Slicing.Api.Mark.is_data m_d)) && Slicing.Api.Mark.is_addr m_d in
  let line =
    Printf.sprintf
      "{\"name\":%S,\"from_has_a\":%b,\"from_has_b\":%b,\"from_has_c\":%b,\"pdg_dpd_count\":%d,\"defs_count\":%d,\"zones_count\":%d,\"mark_api_swapped\":%b}\n"
      name has_a has_b has_c pdg_dpd_count defs_count zones_count mark_swapped
  in
  if out_path <> "" then begin
    let oc = open_out out_path in
    output_string oc line;
    close_out oc
  end else
    print_string line

let run () =
  match Sys.getenv_opt "FPS_PROBE_MODE" with
  | Some "FPS10_block_after" -> run_fps10 false
  | Some "FPS10_block_after_ctl" -> run_fps10 true
  | Some "FPS11_merge_slices" -> run_fps11 ()
  | Some "FPS15_api_swap" -> run_fps15 ()
  | Some "FPS20_zones_compound" -> run_fps20_zones false
  | Some "FPS20_zones_compound_ctl" -> run_fps20_zones true
  | Some "FPS20_bw_scope" -> run_fps20_bw ()
  | Some "PARTD_SEEDED" -> run_partd_seeded ()
  | Some m -> failwith ("unknown FPS_PROBE_MODE: " ^ m)
  | None -> ()

let () = Boot.Main.extend run
