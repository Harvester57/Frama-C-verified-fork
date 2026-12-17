(******************************************************************************)
(*                                                                            *)
(*  SPDX-License-Identifier LGPL-2.1                                          *)
(*  Copyright (C)                                                             *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)      *)
(*  INRIA (Institut National de Recherche en Informatique et en Automatique)  *)
(*                                                                            *)
(******************************************************************************)

{
  open Lexing
  module PC = Frama_c_verified_v4_cores.Parser_core_rocq

  let bstring_of_string s =
    let n = String.length s in
    let rec loop i acc =
      if i < 0 then acc else loop (i - 1) (Z.of_int (Char.code s.[i]) :: acc)
    in
    loop (n - 1) []

  let string_of_bstring bs =
    let buf = Buffer.create (List.length bs) in
    List.iter (fun z -> Buffer.add_char buf (Char.chr (Z.to_int z))) bs;
    Buffer.contents buf

  type end_of_buffer = NEWLINE | SPACE | CHAR
  type annot_kind = Block | Block_nl | Oneline
  let preprocess_buffer = Buffer.create 1024

  let output_buffer = Buffer.create 1024
  (* Standard prohibits the predefined macros to be subject of a #define
     (or #undef) directive. We thus have to filter the definition of these
     macros from gcc's output (gcc emits a warning otherwise).
     The list of predefined macros is taken from C11 standard, in the order
     in which they are defined in Section 6.10.8
   *)
  let blacklisted_macros = [
    (* 6.10.8.1 mandatory macros. *)
    "__DATE__"; "__FILE__"; "__LINE__"; "__TIME__";

    (* each new standard adds more macros starting with __STDC_ *)
    "__STDC_.*";

    (* expanding assert, an ACSL keyword, is not a good idea. *)
    "assert";
    (* __nonnull is predefined by Clang on macOS. *)
    "__nonnull";
  ]
  let is_newline = ref CHAR
  let curr_file = ref ""
  let curr_line = ref 1
  let has_annot = ref false

  let reset () =
    Buffer.clear preprocess_buffer;
    Buffer.clear output_buffer;
    is_newline := CHAR;
    curr_file := "";
    curr_line := 1;
    has_annot := false

  let backslash = "__ANNOT_BACKSLASH__"
  let annot_content = "__ANNOT_CONTENT__"

  let encode_utf8 c =
    string_of_bstring (PC.api_pp_encode_utf8 [Z.of_int (Char.code c)])

  let re_backslash = Str.regexp_string backslash
  let re_annot_content = Str.regexp_string annot_content

  let decode_pp_utf8 fallback = function
    | PC.Ok bs -> string_of_bstring bs
    | PC.Err _ -> fallback

  let decode_utf8 s =
    decode_pp_utf8 s (PC.api_pp_decode_utf8 (bstring_of_string s))

  (* Delimiters for the various annotations in the preprocessing buffer.
     We have one delimiter for the beginning of an annotation (to discard
     #defines along the way), and delimiters for the various ways
     an annotation can end:
      - on a normal line (block)
      - with a newline (block)
      - with a newline inside a comment (block)
      - one-line //@ annotation (reconstructed as //@ via api_pp_emit_oneline)
  *)
  let annot_beg =         "////////////////__ANNOT_BEG__"
  let annot_end =         "////////////////__ANNOT_END__"
  let annot_end_nl  =     "////////////////__ANNOT_END_NL__"
  let annot_end_comment = "////////////////__ANNOT_END_COMMENT__"
  let annot_end_oneline = "////////////////__ANNOT_END_ONELINE__"

  let abort_preprocess reason =
    let path = Filepath.of_string !curr_file in
    let pos = Filepos.make ~path ~line:!curr_line () in
    let loc = Fileloc.of_pos pos in
    Kernel.error ~loc
      "Can't preprocess annotation: %s\nSome annotations will be kept as is"
      reason

  let pc_pp_strip_line_directive raw_lines =
    PC.api_pp_strip_line_directive (List.map bstring_of_string raw_lines)

  let next_preprocessed file =
    let rec ignore_content () =
      let s = input_line file in
      if not (String.starts_with ~prefix:annot_beg s) then ignore_content ()
    in
    let rec get_lines acc =
      let s = input_line file in
      if String.starts_with ~prefix:annot_end_oneline s then
        Oneline, List.rev acc
      else if String.starts_with ~prefix:annot_end_nl s then
        Block_nl, List.rev acc
      else if String.starts_with ~prefix:annot_end_comment s then
        Block, List.rev ("" :: acc)
      else if String.starts_with ~prefix:annot_end s then
        Block, List.rev acc
      else
        get_lines (s :: acc)
    in
    let replace_backslash s = Str.global_replace re_backslash "\\\\" s in
    try
      ignore_content ();
      let kind, raw_lines = get_lines [] in
      let stripped_bs =
        pc_pp_strip_line_directive raw_lines
      in
      let content =
        String.concat "\n" (List.map string_of_bstring stripped_bs)
      in
      kind, decode_utf8 @@ replace_backslash content
    with End_of_file ->
      Kernel.fatal
        "too few annotations in result file while preprocessing annotations"

  let pc_pp_emit_oneline s =
    string_of_bstring (PC.api_pp_emit_oneline (bstring_of_string s))

  let output_result outfile preprocessed content =
    let rec aux = function
      | [] -> ()
      | [s] -> output_string outfile s
      | content :: rem ->
          output_string outfile content;
          begin match next_preprocessed preprocessed with
          | Oneline, pp_content ->
            let emitted = pc_pp_emit_oneline pp_content in
            output_string outfile emitted
          | Block, pp_content ->
            output_string outfile "/*@";
            output_string outfile pp_content;
            output_string outfile "*/"
          | Block_nl, pp_content ->
            output_string outfile "/*@";
            output_string outfile pp_content;
            output_string outfile "*/\n"
          end;
          aux rem
    in aux content

  let preprocess_annots suffix cpp outfile =
    let open Filesystem.Operators in
    if !has_annot then begin
      let debug = Kernel.KeepTempFiles.get () in
      let ppname =
        try Temp_files.file ~prefix:"ppannot" ~suffix ()
        with Sys_error s ->
          Kernel.abort
            "Could not open temporary file for logic preprocessing: %s" s
      in
      let () =
        let$ ppfile = Filesystem.with_open_out_exn ppname in
        Buffer.output_buffer ppfile preprocess_buffer;
      in
      let cppname = Temp_files.file ~prefix:"cppannot" ~suffix () in
      let pp_cmd = cpp ppname cppname in
      Kernel.feedback ~dkey:Kernel.dkey_pp_logic
        "logic preprocessing with \"%s\"" pp_cmd;
      let res = Sys.command pp_cmd in
      let result_file =
        if res <> 0 then begin
          abort_preprocess "Preprocessor call exited with an error";
          if not debug then Filesystem.remove_file cppname;
          ppname
        end else cppname
      in
      let$ result = Filesystem.with_open_in_exn result_file in
      let content =
        Str.split_delim re_annot_content (Buffer.contents output_buffer)
      in
      output_result outfile result content
    end else begin
      Buffer.output_buffer outfile output_buffer
    end;
    flush outfile

  let add_preprocess_line_info () =
    Printf.bprintf
      preprocess_buffer "# %d %s \n" !curr_line !curr_file

  let make_newline () = incr curr_line

  let process_annot_start () =
    is_newline := CHAR;
    has_annot := true;
    Buffer.add_string output_buffer annot_content;
    Buffer.add_string preprocess_buffer annot_beg;
    Buffer.add_char preprocess_buffer '\n';
    add_preprocess_line_info()

  let pc_pp_close_annot_comment s =
    string_of_bstring (PC.api_pp_close_annot_comment (bstring_of_string s))
}

let utf8 = ['\128'-'\255']

rule main = parse
  | ("#define"|"#undef") [' ''\t']+ ((['a'-'z''A'-'Z''0'-'9''_'])* as m)
      {
        let m_matches macro =
          let re = Str.regexp ("^" ^ macro ^ "$") in
          Str.string_match re m 0
        in
        let blacklisted = List.exists m_matches blacklisted_macros in
        if not blacklisted then
          Buffer.add_string preprocess_buffer (lexeme lexbuf);
        macro blacklisted lexbuf
      }
  | "#"  [' ''\t']* "line"?  [' ''\t']+ (['0'-'9']+ as line)
    [' ''\t']* (('"' [^'"']+ '"') as file)  [^'\n']* "\n"
    { (try
        curr_line := (int_of_string line) -1
       with Failure _ -> curr_line:= -1);
      if file <> "" then curr_file := file;
      Buffer.add_string output_buffer (lexeme lexbuf);
      make_newline();
      main lexbuf
    }
  | "/*@" ('{' | '}' as c) { (* Skip special doxygen comments. Use of '@'
                                instead of !Clexer.annot_char is intentional *)
        Buffer.add_string output_buffer (lexeme lexbuf);
        comment c lexbuf;}
  | "/*"  (_ as c) {
      if c = !Clexer.annot_char then begin
        process_annot_start ();
        annot lexbuf
      end else begin
        if c = '\n' then make_newline();
        Buffer.add_string output_buffer (lexeme lexbuf);
        comment c lexbuf;
      end}
  | "//@" ('{' | '}') { (* See comments for "/*@{" above *)
        Buffer.add_string output_buffer (lexeme lexbuf);
        oneline_comment lexbuf;
      }
  | "//"  (_ as c) {
      if c = !Clexer.annot_char then begin
        process_annot_start ();
        oneline_annot lexbuf
      end
      else if c = '\n' then begin
        make_newline ();
        Buffer.add_string output_buffer (lexeme lexbuf);
        main lexbuf
      end
      else begin
        Buffer.add_string output_buffer (lexeme lexbuf);
        oneline_comment lexbuf;
      end}
  | '\n' {
      make_newline (); Buffer.add_char output_buffer '\n'; main lexbuf }
  | eof  { }
  | '"' {
      Buffer.add_char output_buffer '"';
      c_string lexbuf }
  | "'" {
      Buffer.add_char output_buffer '\'';
      c_char lexbuf }
  | _ as c {
      Buffer.add_char output_buffer c;
      main lexbuf }
and macro blacklisted = parse
| "\\\n" {
      make_newline ();
      Buffer.add_char output_buffer '\n';
      macro blacklisted lexbuf
    }
(* we ignore comments in macro definition, as their expansion
   in ACSL annotations would lead to ill-formed ACSL. *)
| "/*" { macro_comment blacklisted lexbuf }
| '"' {
  if not blacklisted then
    Buffer.add_char preprocess_buffer '"';
  macro_string blacklisted lexbuf
}
| "'" {
  if not blacklisted then
    Buffer.add_char preprocess_buffer '\'';
  macro_char blacklisted lexbuf
}
| "\n" {
      if not blacklisted then
        Buffer.add_char preprocess_buffer '\n';
      make_newline ();
      Buffer.add_char output_buffer '\n';
      main lexbuf
    }
| utf8 | '~' as c {
           if not blacklisted then
             Buffer.add_string preprocess_buffer (encode_utf8 c);
           macro blacklisted lexbuf
         }
| _ as c {
           if not blacklisted then
             Buffer.add_char preprocess_buffer c;
           macro blacklisted lexbuf
         }
and macro_comment blacklisted = parse
| '\n' {
      make_newline ();

      macro_comment blacklisted lexbuf
    }
| "*/" { macro blacklisted lexbuf }
| _  { macro_comment blacklisted lexbuf }

and macro_string blacklisted = parse
|  "\\\"" as s {
  if not blacklisted then Buffer.add_string preprocess_buffer s;
  macro_string blacklisted lexbuf
  }
| "\\\n" {
  make_newline();
  Buffer.add_char output_buffer '\n';
  macro_string blacklisted lexbuf
}
| "\\\\" as s {
    if not blacklisted then Buffer.add_string preprocess_buffer s;
    macro_string blacklisted lexbuf
  }
| "\n" { abort_preprocess "unterminated string in macro definition" }
| eof { abort_preprocess "unterminated string in macro definition" }
| '"' { if not blacklisted then Buffer.add_char preprocess_buffer '"';
        macro blacklisted lexbuf }
| utf8 | '~' as c { if not blacklisted then Buffer.add_string preprocess_buffer (encode_utf8 c);
           macro_string blacklisted lexbuf }
| _ as c { if not blacklisted then Buffer.add_char preprocess_buffer c;
           macro_string blacklisted lexbuf }
and macro_char blacklisted = parse
|  "\\'" as s {
  if not blacklisted then Buffer.add_string preprocess_buffer s;
  macro_char blacklisted lexbuf
  }
| "\\\n" {
  make_newline();
  Buffer.add_char output_buffer '\n';
  macro_char blacklisted lexbuf
}
| "\\\\" as s {
    if not blacklisted then Buffer.add_string preprocess_buffer s;
    macro_char blacklisted lexbuf
  }
| "\n" { abort_preprocess "unterminated char in macro definition" }
| eof { abort_preprocess "unterminated char in macro definition" }
| "'" { if not blacklisted then Buffer.add_char preprocess_buffer '\'';
        macro blacklisted lexbuf }
| utf8 | '~' as c { if not blacklisted then Buffer.add_string preprocess_buffer (encode_utf8 c);
           macro_char blacklisted lexbuf }
| _ as c { if not blacklisted then Buffer.add_char preprocess_buffer c;
           macro_char blacklisted lexbuf }
and c_string = parse
| eof { abort_preprocess "unterminated string" }
| "\\\"" { Buffer.add_string output_buffer (lexeme lexbuf); c_string lexbuf }
| "\"" { Buffer.add_char output_buffer '"'; main lexbuf }
| '\n' { make_newline ();
         Buffer.add_char output_buffer '\n';
         c_string lexbuf
       }
| "\\\\" { Buffer.add_string output_buffer (lexeme lexbuf); c_string lexbuf }
| _ as c { Buffer.add_char output_buffer c; c_string lexbuf }
(* C syntax allows for multiple char character constants *)
and c_char = parse
| eof { abort_preprocess "unterminated char" }
| "\\\'" { Buffer.add_string output_buffer (lexeme lexbuf);
           c_char lexbuf }
| "'" { Buffer.add_char output_buffer '\''; main lexbuf }
| '\n' { make_newline ();
         Buffer.add_char output_buffer '\n';
         c_char lexbuf
       }
| "\\\\" { Buffer.add_string output_buffer (lexeme lexbuf); c_char lexbuf }
| _ as c { Buffer.add_char output_buffer c; c_char lexbuf }

and annot = parse
    "*/"  {
      if !is_newline = NEWLINE then
        Buffer.add_string preprocess_buffer annot_end_nl
      else begin
        Buffer.add_char preprocess_buffer '\n';
        Buffer.add_string preprocess_buffer annot_end;
      end;
      Buffer.add_char preprocess_buffer '\n';
      main lexbuf }
  | '\n' { is_newline := NEWLINE;
           incr curr_line;
           Buffer.add_char preprocess_buffer '\n';
           annot lexbuf }
  | "//" { let cbuf = Buffer.create 64 in
           Buffer.add_string cbuf "//";
           annot_comment cbuf lexbuf }
  | '@' {
      if !is_newline = NEWLINE then is_newline:=SPACE;
      Buffer.add_char preprocess_buffer '@';
      annot lexbuf }
  | ' '  {
      if !is_newline = NEWLINE then is_newline:=SPACE;
      Buffer.add_char preprocess_buffer ' ';
      annot lexbuf }
  (* We're not respecting char count here. Maybe using '$' would do it,
     as cpp is likely to count it as part of an identifier, but this would
     imply that we can not speak about $ ident in annotations.
   *)
  | '\\' {
        is_newline := CHAR;
        Buffer.add_string preprocess_buffer backslash;
        annot lexbuf }
  | '\'' {
        is_newline := CHAR;
        Buffer.add_char preprocess_buffer '\'';
        char annot lexbuf }
  | '"'  {
        is_newline:=CHAR;
        Buffer.add_char preprocess_buffer '"';
        string annot lexbuf }
  | utf8 | '~' as c {
     is_newline := CHAR;
     Buffer.add_string preprocess_buffer (encode_utf8 c);
     annot lexbuf
    }
  | _ as c { is_newline := CHAR;
             Buffer.add_char preprocess_buffer c;
             annot lexbuf }

and annot_comment cbuf = parse
  | '\n' { incr curr_line; is_newline:=NEWLINE;
           let closed = pc_pp_close_annot_comment (Buffer.contents cbuf) in
           Buffer.add_string preprocess_buffer closed;
           annot lexbuf
         }
  | "*/" {
        let closed = pc_pp_close_annot_comment (Buffer.contents cbuf) in
        Buffer.add_string preprocess_buffer closed;
        Buffer.add_string preprocess_buffer annot_end;
        Buffer.add_char preprocess_buffer '\n';
        main lexbuf }
  | eof { abort_preprocess "eof in the middle of a comment" }
  | utf8 | '~' as c {
    Buffer.add_string cbuf (encode_utf8 c); annot_comment cbuf lexbuf }
  | _ as c {
    Buffer.add_char cbuf c; annot_comment cbuf lexbuf }

and char annot = parse

  | '\n' { incr curr_line; is_newline:=NEWLINE;
           Buffer.add_char preprocess_buffer '\n';
           char annot lexbuf
         }
  | '\'' { is_newline:=CHAR;
           Buffer.add_char preprocess_buffer '\'';
           annot lexbuf }
  | "\\'" { is_newline:=CHAR;
            Buffer.add_string preprocess_buffer "\\'";
            char annot lexbuf }
  | "\\\\" { is_newline:=CHAR;
            Buffer.add_string preprocess_buffer "\\\\";
            char annot lexbuf }
  | eof { abort_preprocess "eof while parsing a char literal" }
  | utf8 | '~' as c { is_newline:=CHAR;
             Buffer.add_string preprocess_buffer (encode_utf8 c);
             char annot lexbuf }
  | _ as c { is_newline:=CHAR;
             Buffer.add_char preprocess_buffer c;
             char annot lexbuf }

and string annot = parse
  | '\n' { incr curr_line; is_newline:=NEWLINE;
           Buffer.add_char preprocess_buffer '\n'; string annot lexbuf
         }
  | '"' { is_newline:=CHAR;
          Buffer.add_char preprocess_buffer '"'; annot lexbuf }
  | "\\\"" { is_newline:=CHAR;
             Buffer.add_string preprocess_buffer "\\\"";
             string annot lexbuf }
  | "\\\\" { is_newline:=CHAR;
             Buffer.add_string preprocess_buffer "\\\\";
             string annot lexbuf }
  | eof { abort_preprocess "eof while parsing a string literal" }
  | utf8 | '~' as c { is_newline:=CHAR;
             Buffer.add_string preprocess_buffer (encode_utf8 c);
             string annot lexbuf }
  | _ as c { is_newline:=CHAR;
             Buffer.add_char preprocess_buffer c;
             string annot lexbuf }

and comment c =
parse
    "/" {
      Buffer.add_char output_buffer  '/';
      if c = '*' then
        main lexbuf
      else
        comment '/' lexbuf
      }
  | '\n' { make_newline (); Buffer.add_char output_buffer '\n';
           comment '\n' lexbuf }
  | eof { abort_preprocess "eof while parsing C comment" }
  | _ as c { Buffer.add_char output_buffer c; comment c lexbuf }

and oneline_annot = parse
    "\n"|eof {
      incr curr_line;
      Buffer.add_char preprocess_buffer '\n';
      Buffer.add_string preprocess_buffer annot_end_oneline;
      Buffer.add_char preprocess_buffer '\n';
      main lexbuf }
  | '\\' { Buffer.add_string preprocess_buffer backslash;
           oneline_annot lexbuf }
  | '\'' { Buffer.add_char preprocess_buffer '\'';
           char oneline_annot lexbuf }
  | '"'  { Buffer.add_char preprocess_buffer '"';
           string oneline_annot lexbuf }
  | "//" { let cbuf = Buffer.create 64 in
           Buffer.add_string cbuf "//";
           oneline_annot_comment cbuf lexbuf }
  | utf8 | '~' as c {
           Buffer.add_string preprocess_buffer (encode_utf8 c);
           oneline_annot lexbuf }
  | _ as c { Buffer.add_char preprocess_buffer c;
             oneline_annot lexbuf }

and oneline_annot_comment cbuf = parse
    "\n"|eof {
       incr curr_line;
       let closed = pc_pp_close_annot_comment (Buffer.contents cbuf) in
       Buffer.add_string preprocess_buffer closed;
       Buffer.add_string preprocess_buffer annot_end_oneline;
       Buffer.add_char preprocess_buffer '\n';
       main lexbuf }
  | utf8 | '~' as c { Buffer.add_string cbuf (encode_utf8 c);
             oneline_annot_comment cbuf lexbuf }
  | _ as c { Buffer.add_char cbuf c;
             oneline_annot_comment cbuf lexbuf }

and oneline_comment =
parse
    "\n"|eof
      { make_newline();
        Buffer.add_string output_buffer (lexeme lexbuf);
        main lexbuf}
  | _ as c { Buffer.add_char output_buffer c;
             oneline_comment lexbuf}

{
  let file suffix cpp filepath =
    reset ();
    let scan_references = Kernel.EagerLoadSources.get () in
    match Parse_env.open_source ~scan_references filepath with
    | Error msg -> Kernel.abort "logic_preprocess: %s" msg
    | Ok source ->
      let lex = Lexing.from_string source in
      let prefix = Filepath.basename filepath in
      let ppname = Temp_files.file ~prefix ~suffix:".pp" () in
      let workdir_opt = Parse_env.get_workdir filepath in
      Option.iter
        (fun workdir -> Parse_env.set_workdir ppname workdir)
        workdir_opt;
      let open Filesystem.Operators in
      let$ ppfile = Filesystem.with_open_out_exn ppname in
      main lex;
      preprocess_annots suffix cpp ppfile;
      ppname
}
