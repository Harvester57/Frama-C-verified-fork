(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Wpo

type script =
  | NoScript
  | Script of Filepath.t
  | Deprecated of Filepath.t

let files : (Filepath.t,script) Hashtbl.t = Hashtbl.create 32

let jsonfile (dir:Filepath.t) filename =
  Filepath.(dir / (filename ^ ".json"))

let get_script_dir ~force =
  Wp_parameters.Session.get_dir ~create_path:force "script"

let filename ~force wpo =
  let dscript = get_script_dir ~force in
  jsonfile dscript wpo.po_sid (* no model in name *)

let legacies wpo =
  let mid = WpContext.MODEL.id wpo.po_model in
  let dscript = Wp_parameters.Session.get_dir "script" in
  let dmodel = Wp_parameters.Session.get_dir mid in
  [
    jsonfile dscript wpo.po_gid ;
    jsonfile dmodel wpo.po_gid ;
  ]

let get wpo =
  let f = filename ~force:false wpo in
  try Hashtbl.find files f
  with Not_found ->
    let script =
      if Filesystem.exists f then Script f else
        try
          let f' = List.find Filesystem.exists (legacies wpo) in
          Wp_parameters.warning ~current:false
            "Deprecated script for '%s'" wpo.po_sid ;
          Deprecated f'
        with Not_found -> NoScript
    in Hashtbl.add files f script ; script

let pp_file fmt s = Filepath.pretty fmt s

let pp_script_for fmt wpo =
  match get wpo with
  | Script f -> Format.fprintf fmt "script '%a'" pp_file f
  | Deprecated f -> Format.fprintf fmt "(deprecated) script '%a'" pp_file f
  | _ -> Format.fprintf fmt "script '%a'" pp_file @@ filename ~force:false wpo

let exists wpo =
  match get wpo with NoScript -> false | Script _ | Deprecated _ -> true

(* Verified drop-in (WpBackend_core, issue #307): normalize Fclib.Json
   extensions (non-RFC backslash escapes inside strings such as WP "\F..."
   patterns and OCaml trailing-dot floats such as "1.") to RFC 8259 syntax,
   validate via Wp_backend_core_rocq.api_parse_json, and route malformed-script
   fallback through Wp_backend_core_rocq.api_load_script so Frama-C never aborts
   with an uncaught Fclib.Json.Error. *)
let normalize_fclib_json raw =
  let n = String.length raw in
  let buf = Buffer.create n in
  let is_digit c = c >= '0' && c <= '9' in
  let is_hex c =
    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
  in
  let is_rfc_escape = function
    | '"' | '\\' | '/' | 'b' | 'f' | 'n' | 'r' | 't' | 'u' -> true
    | _ -> false
  in
  let rec loop in_str i =
    if i >= n then Buffer.contents buf
    else
      let c = raw.[i] in
      if in_str then
        if c = '\\' && i + 1 < n then begin
          let next = raw.[i + 1] in
          if next = 'u' && i + 5 < n &&
             is_hex raw.[i + 2] && is_hex raw.[i + 3] &&
             is_hex raw.[i + 4] && is_hex raw.[i + 5] then begin
            Buffer.add_char buf 'u' ;
            loop true (i + 6)
          end else if is_rfc_escape next then begin
            Buffer.add_char buf '\\' ;
            Buffer.add_char buf next ;
            loop true (i + 2)
          end else begin
            Buffer.add_string buf "\\\\" ;
            Buffer.add_char buf next ;
            loop true (i + 2)
          end
        end else begin
          Buffer.add_char buf c ;
          loop (c <> '"') (i + 1)
        end
      else if c = '"' then begin
        Buffer.add_char buf c ;
        loop true (i + 1)
      end else if
        c = '.' && i > 0 && is_digit raw.[i - 1]
        && (i + 1 >= n || not (is_digit raw.[i + 1]))
      then begin
        Buffer.add_string buf ".0" ;
        loop false (i + 1)
      end else begin
        Buffer.add_char buf c ;
        loop false (i + 1)
      end
  in
  loop false 0

let validate_script_json_syntax raw =
  let module WB = Frama_c_verified_v4_cores.Wp_backend_core_rocq in
  String.length raw > 0 && WB.api_parse_json (normalize_fclib_json raw)

let read_raw_script f =
  try
    let ic = open_in_bin (Filepath.to_string_abs f) in
    Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () ->
      Some (really_input_string ic (in_channel_length ic)))
  with Sys_error _ -> None

let load wpo =
  match get wpo with
  | NoScript -> `Null
  | Script f | Deprecated f ->
    if Filesystem.exists f then
      (* Verified drop-in (WpBackend_core, issue #307): pre-validate session
         JSON via Wp_backend_core_rocq.api_parse_json and route malformed-script
         fallback through Wp_backend_core_rocq.api_load_script so Frama-C never
         aborts with an uncaught Fclib.Json.Error. *)
      let raw_opt = read_raw_script f in
      let json_ok =
        match raw_opt with
        | Some raw -> validate_script_json_syntax raw
        | None -> false
      in
      if not json_ok then begin
        let module WB = Frama_c_verified_v4_cores.Wp_backend_core_rocq in
        if WB.api_load_script raw_opt >= 0 then begin
          Wp_parameters.warning ~current:false
            "Malformed JSON in %a (line 1: invalid JSON syntax, ignored)" pp_file f ;
          `Null
        end else
          Wp_parameters.abort "Unexpected script loader error in %a" pp_file f
      end else
        try Json.load_file f
        with
        | Json.Error (_, line, msg) ->
          let module WB = Frama_c_verified_v4_cores.Wp_backend_core_rocq in
          if WB.api_load_script raw_opt >= 0 then begin
            Wp_parameters.warning ~current:false
              "Malformed JSON in %a (line %d: %s, ignored)" pp_file f line msg ;
            `Null
          end else
            Wp_parameters.abort "Unexpected script loader error in %a" pp_file f
        | Sys_error msg ->
          (* fix informed by a verified model (WpBackend_core, #307) *)
          Wp_parameters.warning ~current:false
            "Cannot read %a (%s, ignored)" pp_file f msg ;
          `Null
    else `Null

let remove wpo =
  match get wpo with
  | NoScript -> ()
  | Script f ->
    begin
      Filesystem.remove_file f ;
      Hashtbl.replace files f NoScript ;
    end
  | Deprecated f0 ->
    begin
      Wp_parameters.feedback
        "Removed deprecated script for '%s'" wpo.po_sid ;
      Filesystem.remove_file f0 ;
      let f = filename ~force:false wpo in
      Hashtbl.replace files f NoScript ;
    end

let save ~stdout wpo js =
  let empty =
    match js with
    | `Null | `List [] | `Assoc [] -> true
    | _ -> false in
  if stdout then
    Wp_parameters.result "Proof script for %s:@.%a"
      wpo.po_gid (Json.save_formatter ~pretty:true) js
  else
  if empty then remove wpo else
    match get wpo with
    | Script f ->
      Json.save_file f js
    | NoScript ->
      begin
        let f = filename ~force:true wpo in
        Json.save_file f js ;
        Hashtbl.replace files f (Script f) ;
      end
    | Deprecated f0 ->
      begin
        Wp_parameters.feedback
          "Upgraded script for '%s'" wpo.po_sid ;
        Filesystem.remove_file f0 ;
        let f = filename ~force:true wpo in
        Json.save_file f js ;
        Hashtbl.replace files f (Script f) ;
      end

let get_marks_dir ~force =
  let scripts = Wp_parameters.Session.get_dir ~create_path:force "script" in
  let path = Filepath.(scripts / ".marks") in
  if force then Wp_parameters.Output.mkdir path ;
  path

let remove_marks ~dry =
  let marks = get_marks_dir ~force:false in
  if Filesystem.dir_exists marks then
    if dry
    then Wp_parameters.feedback "[dry] remove marks"
    else Filesystem.remove_dir marks

let reset_marks () =
  remove_marks ~dry:false ;
  ignore @@ get_marks_dir ~force:true

let mark goal =
  let marks = get_marks_dir ~force:false in
  if Filesystem.dir_exists marks then
    let mark = Filepath.(marks / (goal.po_sid ^ ".json")) in
    if Filesystem.exists mark then ()
    else close_out @@ open_out (Filepath.to_string_abs mark)

module StringSet = Datatype.String.Set

let remove_unmarked_files ~dry =
  let dir = get_script_dir ~force:false in
  if Filesystem.dir_exists dir then
    let marks = get_marks_dir ~force:false in
    if Filesystem.dir_exists marks then
      begin
        let files = Filesystem.fold_dir StringSet.add dir StringSet.empty in
        let marks = Filesystem.fold_dir StringSet.add marks StringSet.empty in
        let orphans = StringSet.diff files marks in
        let orphans = StringSet.remove ".marks" orphans in
        let remove file =
          let path = Filepath.(dir / file) in
          if dry
          then Wp_parameters.feedback "[dry] rm %a" Filepath.pretty path
          else Filesystem.remove_file path
        in
        StringSet.iter remove orphans ;
        remove_marks ~dry
      end
