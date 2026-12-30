(******************************************************************************)
(*                                                                            *)
(*  SPDX-License-Identifier LGPL-2.1                                          *)
(*  Copyright (C)                                                             *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)      *)
(*  INRIA (Institut National de Recherche en Informatique et en Automatique)  *)
(*                                                                            *)
(******************************************************************************)

{

  open Logic_parser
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

  let lex_state : PC.acsl_lex_state list ref = ref [PC.STNormal]
  let at_header : bool ref = ref true

  let reset_lex_state () =
    lex_state := [PC.STNormal];
    at_header := true

  let step_pc_state pc_tok =
    let (st', out_tok), hdr' = PC.step_state_verified !lex_state pc_tok in
    lex_state := st';
    at_header := hdr';
    out_tok

  let to_pc_tok = function
    | PLUS -> PC.ATokPlus
    | MINUS -> PC.ATokMinus
    | STAR -> PC.ATokStar
    | SLASH -> PC.ATokSlash
    | PERCENT -> PC.ATokPercent
    | LT -> PC.ATokLt
    | LE -> PC.ATokLe
    | GT -> PC.ATokGt
    | GE -> PC.ATokGe
    | EQ -> PC.ATokEqEq
    | NE -> PC.ATokNe
    | AND -> PC.ATokAmpAmp
    | HATHAT -> PC.ATokHatHat
    | OR -> PC.ATokPipePipe
    | IMPLIES -> PC.ATokImp
    | IFF -> PC.ATokIff
    | QUESTION -> PC.ATokQMark
    | RPAR -> PC.ATokRParen
    | SEMICOLON -> PC.ATokSemi
    | LPAR -> PC.ATokLParen
    | COLON -> PC.ATokColon
    | COLON2 -> PC.ATokColon2
    | CHECK -> PC.ATokCheck
    | ADMIT -> PC.ATokAdmit
    | REQUIRES -> PC.ATokRequires
    | ENSURES -> PC.ATokEnsures
    | ASSERT -> PC.ATokAssert
    | INVARIANT -> PC.ATokInvariant
    | NOT -> PC.ATokBang
    | TILDE -> PC.ATokTilde
    | FORALL -> PC.ATokForall
    | EXISTS -> PC.ATokExists
    | LET -> PC.ATokLet
    | EOF -> PC.ATokEOF
    | INT_CONSTANT _ -> PC.ATokInt Z.zero
    | _ -> PC.ATokIdent Z.zero

  exception Error of (int * int) * string

  let ext_acsl_spec = ref false

  let loc lexbuf = (lexeme_start lexbuf, lexeme_end lexbuf)

  let lex_error lexbuf s =
    raise (Error (loc lexbuf, "lexical error, " ^ s))

  let find_utf8 =
    let h = Hashtbl.create 97 in
    List.iter (fun (i,t) -> Hashtbl.add h i t)
      [ Utf8_logic.forall, FORALL;
        Utf8_logic.exists, EXISTS;
        Utf8_logic.eq, EQ;
        Utf8_logic.neq, NE;
        Utf8_logic.le, LE;
        Utf8_logic.ge, GE;
        Utf8_logic.implies,IMPLIES;
        Utf8_logic.iff, IFF;
        Utf8_logic.conj, AND;
        Utf8_logic.disj, OR;
        Utf8_logic.neg, NOT;
        Utf8_logic.x_or, HATHAT;
        Utf8_logic.minus, MINUS;
        Utf8_logic.boolean, BOOLEAN;
        Utf8_logic.integer, INTEGER;
        Utf8_logic.real, REAL;
        Utf8_logic.inset, IN;
        Utf8_logic.pi, PI;
      ];

    fun s -> try Hashtbl.find h s
    with Not_found -> IDENTIFIER s

  let all_digits s =
    let is_digit =
      function
      | '0'..'9' | 'a'..'f' | 'A'..'F' -> ()
      | _ -> raise Exit
    in
    try String.iter is_digit s; true with Exit -> false

  let is_ucn s =
    if String.length s <= 2 || s.[0] <> '\\' then false else begin
      match s.[1] with
      | 'U' -> String.length s = 10 && all_digits (String.sub s 2 8)
      | 'u' -> String.length s = 6 && all_digits (String.sub s 2 4)
      | _ -> false
    end

  let int_of_digit chr =
    match chr with
    | '0'..'9' -> (Char.code chr) - (Char.code '0')
    | 'a'..'f' -> (Char.code chr) - (Char.code 'a') + 10
    | 'A'..'F' -> (Char.code chr) - (Char.code 'A') + 10
    | _ -> assert false

  (* assumes is_ucn s *)
  let decode_acsl_ucn s =
    let code = ref 0 in
    let add_digit c = code := 16 * !code + int_of_digit c in
    String.iter add_digit (String.sub s 2 (String.length s - 2));
    let decode = function
      | PC.Err _ -> Result.Error ("invalid Unicode scalar value: " ^ s)
      | PC.Ok v ->
        let uchar = Uchar.of_int (Z.to_int v) in
        let buffer = Buffer.create (Uchar.utf_8_byte_length uchar) in
        Buffer.add_utf_8_uchar buffer uchar;
        Result.Ok (find_utf8 (Buffer.contents buffer))
    in
    decode (PC.api_lex_acsl_ucn (Z.of_int !code))

  let unicode_char lexbuf s =
    match decode_acsl_ucn s with
    | Result.Ok tok -> tok
    | Result.Error msg -> lex_error lexbuf msg

  let lex_utf8_token s =
    let decode = function
      | PC.Ok (tok_bs, rem_bs) ->
        Result.Ok (find_utf8 (string_of_bstring tok_bs), List.length rem_bs)
      | PC.Err _ -> Result.Error "invalid UTF-8 sequence"
    in
    decode (PC.api_lex_utf8_step (bstring_of_string s))

  let decode_acsl_hex_escape s is_wide =
    let digits = bstring_of_string (String.sub s 2 (String.length s - 2)) in
    let decode = function
      | PC.Ok vs -> Result.Ok vs
      | PC.Err PC.ErrHexOverflow ->
        Result.Error ("hex escape sequence out of range: " ^ s)
      | PC.Err _ ->
        Result.Error ("invalid hex escape sequence: " ^ s)
    in
    decode (PC.api_lex_acsl_hex_escape digits is_wide)

  let decode_acsl_oct_escape s =
    let digits = bstring_of_string (String.sub s 1 (String.length s - 1)) in
    let decode = function
      | PC.Ok v -> Result.Ok v
      | PC.Err PC.ErrOctalOverflow ->
        Result.Error ("octal escape sequence out of range: " ^ s)
      | PC.Err _ ->
        Result.Error ("invalid octal escape sequence: " ^ s)
    in
    decode (PC.api_lex_acsl_oct_escape digits)

  let decode_acsl_simple_escape c =
    let decode = function
      | PC.Ok v -> Result.Ok v
      | PC.Err _ -> Result.Error (Printf.sprintf "invalid escape sequence \\%c" c)
    in
    decode (PC.api_lex_acsl_simple_escape (Z.of_int (Char.code c)))

  let decode_acsl_wide_utf8 s =
    let decode = function
      | PC.Ok cps -> Result.Ok cps
      | PC.Err _ -> Result.Error "invalid UTF-8 sequence in wide char"
    in
    decode (PC.api_decode_utf8_codepoints (bstring_of_string s))

  let scan_linedir_filename_verified rest_of_line =
    let decode = function
      | PC.Ok (fname_bs, _rem) -> Some (string_of_bstring fname_bs)
      | PC.Err _ -> None
    in
    decode (PC.api_scan_linedir_filename (bstring_of_string rest_of_line))

  let decode_acsl_hex_code s =
    let digits = bstring_of_string (String.sub s 2 (String.length s - 2)) in
    let decode = function
      | PC.Ok v -> Result.Ok (Z.to_int64 v)
      | PC.Err PC.ErrHexOverflow ->
        Result.Error (Format.asprintf "hexadecimal escape sequence out of range: %s" s)
      | PC.Err _ ->
        Result.Error ("invalid hexadecimal escape sequence: " ^ s)
    in
    decode (PC.api_lex_acsl_hex_code digits (Z.of_int64 Int64.max_int))

  let decode_acsl_oct_code s =
    let digits = bstring_of_string (String.sub s 1 (String.length s - 1)) in
    let decode = function
      | PC.Ok v -> Result.Ok (Z.to_int64 v)
      | PC.Err _ ->
        Result.Error ("invalid octal escape sequence: " ^ s)
    in
    decode (PC.api_lex_acsl_oct_code digits (Z.of_int 511))


  let global_ext_token ~plugin clause = function
   | Logic_ptree.Esyntax_list -> EXT_GLOBAL_ELIST (clause, plugin)
   | Esyntax_default -> EXT_GLOBAL_EDEFAULT (clause, plugin)
   | Esyntax_behavior -> EXT_GLOBAL_EBEHAVIOR (clause, plugin)
   | Esyntax_value -> EXT_GLOBAL_EVALUE (clause, plugin)
   | Esyntax_block -> EXT_GLOBAL_EBLOCK (clause, plugin)
   | Esyntax_control -> EXT_GLOBAL_ECONTROL (clause, plugin)
   | Esyntax_function -> EXT_GLOBAL_EFUNCTION (clause, plugin)
   | Esyntax_predicate -> EXT_GLOBAL_EPREDICATE (clause, plugin)
   | Esyntax_typedef -> EXT_GLOBAL_ETYPEDEF (clause, plugin)

  let extension ~plugin clause =
    try
      (* extension_from will raise Not_found or fatal, if extension does not
         exist or if there are ambiguities between extension clauses and the
         plugin is not provided. *)
      let plugin = Logic_env.extension_from ?plugin clause in
      let syntax = Logic_env.extension_syntax ~plugin clause in
      match Logic_env.extension_category ~plugin clause with
      | Logic_ptree.Ext_contract ->
        begin match syntax with
          | Esyntax_list -> Some (EXT_CONTRACT_ELIST (clause, plugin))
          | Esyntax_block -> Some (EXT_CONTRACT_EBLOCK (clause, plugin))
          | _ -> None
        end
      | Logic_ptree.Ext_code_annot_stmt
      | Logic_ptree.Ext_code_annot_next_stmt
      | Logic_ptree.Ext_code_annot_loop
      | Logic_ptree.Ext_code_annot_loop_and_stmt ->
        begin match syntax with
          | Esyntax_list -> Some (EXT_CODE_ANNOT_ELIST (clause, plugin))
          | Esyntax_block -> Some (EXT_CODE_ANNOT_EBLOCK (clause, plugin))
          | _ -> None
        end
      | Logic_ptree.Ext_global -> Some (global_ext_token ~plugin clause syntax)
    with Not_found ->
      (* We need to distinguish here which token was parsed (with or without
         plugin) to help the parser (cf. ext_loader rule). *)
      match plugin with
      | None ->
        begin
          try
            (* importer_from will raise Not_found or fatal, if extension does not
              exist or if there are ambiguities between extension clauses and the
              plugin is not provided. *)
            let plugin = Logic_env.importer_from clause in
            Some (EXT_LOADER (clause, plugin))
          with Not_found -> None
        end
      | Some plugin ->
        if Logic_env.is_importer ~plugin clause then
          Some (EXT_LOADER_PLUGIN (clause, plugin))
        else None
  [@@alert "-acsl_extension_from"]

  let identifier, is_acsl_keyword =
    let all_kw = Hashtbl.create 37 in
    let type_kw = Hashtbl.create 3 in
    let ext_acsl_kw kw s _ = if !ext_acsl_spec then kw else IDENTIFIER s in
    List.iter
      (fun (i,t) -> Hashtbl.add all_kw i t;)
      [
        "admit", (fun _ -> ADMIT);
        "alignof", (fun _ -> ALIGNOF);
        "_Alignof", (fun _ -> ALIGNOF);
        "allocates", (fun _ -> ALLOCATES);
        "assert", (fun _ -> ASSERT);
        "assigns", (fun _ -> ASSIGNS);
        "assumes", (fun _ -> ASSUMES);
        "at", ext_acsl_kw EXT_SPEC_AT "at";
        "axiom", (fun _ -> AXIOM);
        "axiomatic", (fun _ -> AXIOMATIC);
        "behavior", (fun _ -> BEHAVIOR);
        "behaviors", (fun _ -> BEHAVIORS);
        "_Bool", (fun _ -> BOOL);
        "breaks", (fun _ -> BREAKS);
        "case", (fun _ -> CASE);
        "char", (fun _ -> CHAR);
        "check", (fun _ -> CHECK);
        "complete", (fun _ -> COMPLETE);
        "const", (fun _ -> CONST);
        "continues", (fun _ -> CONTINUES);
        "contract", ext_acsl_kw EXT_SPEC_CONTRACT "contract";
        "decreases", (fun _ -> DECREASES);
        "disjoint", (fun _ -> DISJOINT);
        "double", (fun _ -> DOUBLE);
        "else", (fun _ -> ELSE);
        "ensures", (fun _ -> ENSURES);
        "enum", (fun _ -> ENUM);
        "exits", (fun _ -> EXITS);
        "frees", (fun _ -> FREES);
        "function", ext_acsl_kw EXT_SPEC_FUNCTION "function";
        "float", (fun _ -> FLOAT);
        "_Float32", (fun _ -> FLOAT32);
        "_Float64", (fun _ -> FLOAT64);
        "for", (fun _ -> FOR);
        "global", (fun _ -> GLOBAL);
        "if", (fun _ -> IF);
        "import", (fun _ -> IMPORT);
        "inductive", (fun _ -> INDUCTIVE);
        "include", ext_acsl_kw EXT_SPEC_INCLUDE "include";
        "int", (fun _ -> INT);
        "invariant", (fun _ -> INVARIANT);
        "label", (fun _ -> LABEL);
        "lemma", (fun _ -> LEMMA);
        "let", ext_acsl_kw EXT_SPEC_LET "let";
        (* ACSL extension for external spec file *)
        "logic", (fun _ -> LOGIC);
        "long", (fun _ -> LONG);
        "loop", (fun _ -> LOOP);
        "model", (fun _ -> MODEL);
        (* ACSL extension for model fields *)
        "module", (fun _ -> if !ext_acsl_spec then EXT_SPEC_MODULE else MODULE);
        (* ACSL extension for external spec file *)
        "predicate", (fun _ -> PREDICATE);
        "reads", (fun _ -> READS);
        "requires", (fun _ -> REQUIRES);
        "returns", (fun _ -> RETURNS);
        "short", (fun _ -> SHORT);
        "signed", (fun _ -> SIGNED);
        "sizeof", (fun _ -> SIZEOF);
        "struct", (fun _ -> STRUCT);
        "terminates", (fun _ -> TERMINATES);
        "type", (fun _ -> TYPE);
        "union", (fun _ -> UNION);
        "unsigned", (fun _ -> UNSIGNED);
        "variant", (fun _ -> VARIANT);
        "void", (fun _ -> VOID);
        "volatile", (fun _ -> VOLATILE);
        "writes", (fun _ -> WRITES);
        "__FC_FILENAME__",
        (fun loc ->
           let filename = Fileloc.path loc |> Filepath.to_string in
           STRING_LITERAL (false,filename));
      ];
    List.iter (fun (x, y) -> Hashtbl.add type_kw x y)
      ["integer", INTEGER; "real", REAL; "boolean", BOOLEAN; ];
    (fun ~plugin s loc ->
      try
        let plugin, syntax = Logic_env.find_in_scope ~plugin s in
        global_ext_token ~plugin s syntax
      with Not_found ->
        try
          (Hashtbl.find all_kw s)
          loc
        with Not_found ->
          match extension ~plugin s with
          | None ->
            if Logic_env.typename_status s then TYPENAME s
            else
              (try Hashtbl.find type_kw s
               with Not_found -> IDENTIFIER s)
          | Some lex -> lex
    ),
    (fun s -> Hashtbl.mem all_kw s || Hashtbl.mem type_kw s)

  let bs_identifier =
    let h = Hashtbl.create 97 in
    List.iter (fun (i,t) -> Hashtbl.add h i t)
      [
        "\\allocation", ALLOCATION;
        "\\allocable", ALLOCABLE;
        "\\automatic", AUTOMATIC;
        "\\as", AS;
        "\\at", AT;
        "\\base_addr", BASE_ADDR;
        "\\block_length", BLOCK_LENGTH;
        "\\dynamic", DYNAMIC;
        "\\empty", EMPTY;
        "\\exists", EXISTS;
        "\\false", FALSE;
        "\\forall", FORALL;
        "\\freeable", FREEABLE;
        "\\fresh", FRESH;
        "\\from", FROM;
        "\\ghost", GHOST;
        "\\initialized", INITIALIZED;
        "\\dangling", DANGLING;
        "\\aligned", ALIGNED;
        "\\in", IN;
        "\\inter", INTER;
        "\\lambda", LAMBDA;
        "\\let", LET;
        "\\nothing", NOTHING;
        "\\null", NULL;
        "\\offset", OFFSET;
        "\\old", OLD;
        "\\pi", PI;
        "\\pointer_comparable", POINTER_COMPARABLE;
        "\\register", REGISTER;
        "\\result", RESULT;
        "\\separated", SEPARATED;
        "\\static", STATIC;
        "\\true", TRUE;
        "\\type", BSTYPE;
        "\\typeof", TYPEOF;
        "\\unallocated", UNALLOCATED;
        "\\union", BSUNION;
        "\\object_pointer", OBJECT_POINTER;
        "\\valid", VALID;
        "\\valid_read", VALID_READ;
        "\\valid_index", VALID_INDEX;
        "\\valid_range", VALID_RANGE;
        "\\valid_function", VALID_FUNCTION;
        "\\with", WITH;
      ];
    fun lexbuf ->
      let s = lexeme lexbuf in
      if is_ucn s then unicode_char lexbuf s else begin
        try Hashtbl.find h s with Not_found ->
          if Logic_env.typename_status s then TYPENAME s
          else IDENTIFIER s
      end

  let longident lexbuf =
    let s = lexeme lexbuf in LONGIDENT s

  (* Update lexer buffer. *)
  let update_line_pos lexbuf line =
    let pos = lexbuf.Lexing.lex_curr_p in
    lexbuf.Lexing.lex_curr_p <-
      { pos with
	Lexing.pos_lnum = line;
	Lexing.pos_bol = pos.Lexing.pos_cnum;
      }

  let update_file_pos lexbuf file =
   let pos = lexbuf.Lexing.lex_curr_p in
    lexbuf.Lexing.lex_curr_p <- { pos with Lexing.pos_fname = file }

  let hack_merge_tokens current next =
    match (current,next) with
    | CHECK, REQUIRES -> true, CHECK_REQUIRES
    | CHECK, ENSURES -> true, CHECK_ENSURES
    | CHECK, EXITS -> true, CHECK_EXITS
    | CHECK, RETURNS -> true, CHECK_RETURNS
    | CHECK, BREAKS -> true, CHECK_BREAKS
    | CHECK, CONTINUES -> true, CHECK_CONTINUES
    | CHECK, LOOP -> true, CHECK_LOOP
    | CHECK, INVARIANT -> true, CHECK_INVARIANT
    | CHECK, LEMMA -> true, CHECK_LEMMA
    | ADMIT, REQUIRES -> true, ADMIT_REQUIRES
    | ADMIT, ENSURES -> true, ADMIT_ENSURES
    | ADMIT, EXITS -> true, ADMIT_EXITS
    | ADMIT, RETURNS -> true, ADMIT_RETURNS
    | ADMIT, BREAKS -> true, ADMIT_BREAKS
    | ADMIT, CONTINUES -> true, ADMIT_CONTINUES
    | ADMIT, LOOP -> true, ADMIT_LOOP
    | ADMIT, INVARIANT -> true, ADMIT_INVARIANT
    | ADMIT, LEMMA -> true, ADMIT_LEMMA
    | _ -> false, current

  let check_ext_plugin loc plugin tok =
    match tok with
    | IDENTIFIER s ->
      if Plugin.is_present plugin then
        Kernel.warning ~once:true ~wkey:Kernel.wkey_extension_unknown ~loc
          "Ignoring unregistered extension '%s' of plug-in %s" s plugin
      else
        Kernel.warning ~once:true ~wkey:Kernel.wkey_plugin_not_loaded ~loc
          "Ignoring extension '%s' for unloaded plug-in %s" s plugin;
      IDENTIFIER_EXT s
    | EXT_CODE_ANNOT_ELIST (s, _)
    | EXT_CODE_ANNOT_EBLOCK (s, _)
    | EXT_GLOBAL_ELIST (s, _)
    | EXT_GLOBAL_EDEFAULT (s, _)
    | EXT_GLOBAL_EBEHAVIOR (s, _)
    | EXT_GLOBAL_EVALUE (s, _)
    | EXT_GLOBAL_EBLOCK (s, _)
    | EXT_GLOBAL_ECONTROL (s, _)
    | EXT_GLOBAL_EFUNCTION (s, _)
    | EXT_GLOBAL_EPREDICATE (s, _)
    | EXT_GLOBAL_ETYPEDEF (s, _)
    | EXT_CONTRACT_ELIST (s, _)
    | EXT_CONTRACT_EBLOCK (s, _) ->
      if String.equal plugin "kernel" then
        Kernel.abort ~loc
          "Extension '%s' from frama-c's kernel should not be used with the \
           syntax \\kernel::%s" s s;
      tok
    | _ -> raise Parsing.Parse_error

  let check_ext_importer loc plugin tok =
    match tok with
    | IDENTIFIER s ->
      if Plugin.is_present plugin then
        Kernel.warning ~once:true ~wkey:Kernel.wkey_extension_unknown ~loc
          "Ignoring unregistered module importer extension '%s' of plug-in %s"
          s plugin
      else
        Kernel.warning ~once:true ~wkey:Kernel.wkey_plugin_not_loaded ~loc
          "Ignoring module importer extension '%s' for unloaded plug-in %s" s plugin;
      IDENTIFIER_LOADER s
    | EXT_LOADER_PLUGIN (s, _) ->
      if String.equal plugin "kernel" then
        Kernel.abort ~loc
          "Module importer extension '%s' from frama-c's kernel should not be \
           used with the syntax \\kernel::%s" s s;
      tok
    | _ -> raise Parsing.Parse_error
}

let space = [' ' '\t' '\012' '\r' '@' ]

let rB = ['0' '1']
let rD = ['0'-'9']
let rO = ['0'-'7']
let rL = ['a'-'z' 'A'-'Z' '_']
let rH = ['a'-'f' 'A'-'F' '0'-'9']
let rE = ['E''e']['+''-']? rD+
let rP = ['P''p']['+''-']? rD+
let rFS	= ('f'|'F'|'l'|'L'|'d'|'D'|"f32"|"F32"|"f64"|"F64")
let rIS = ('u'|'U'|'l'|'L')*
let rOP = [
  '=' '<' '>' '~'
  '+' '-' '*' '/' '\\' '%'
  '!' '$' '&' '?' '@' '^' '.' ':' '|' '#'
  '_' '\''
  'a'-'z' 'A'-'Z' '0'-'9'
  '[' ']' '{' '}'
]
let comment_line = "//" [^'\n']*
let rIdentifier = rL (rL | rD)*
let xIdentifier = rL (rL | rD | "'")*
let opIdentifier = (rL | rD | rOP)+

(* Do not forget to update also the corresponding chr rule if you add
   a supported escape sequence here. *)
let escape = '\\'
   ('\'' | '"' | '?' | '\\' | 'a' | 'b' | 'f' | 'n' | 'r'
   | 't' | 'v')

let hex_escape = '\\' ['x' 'X'] rH+
let oct_escape = '\\' rO rO? rO?

let utf8_char = ['\128'-'\255']+

rule token = parse
  | space+ { token lexbuf }
  | '\n' { Lexing.new_line lexbuf; token lexbuf }
  | comment_line '\n' { Lexing.new_line lexbuf; token lexbuf }
  | comment_line eof { token lexbuf }
  | "*/" { lex_error lexbuf "unexpected block-comment closing" }
  | "/*" { if !ext_acsl_spec
           then comment lexbuf
           else lex_error lexbuf "unexpected block-comment opening"
         }
  | '\\' (rIdentifier as plugin) "::" (rIdentifier as clause) ":" {
     at_header := false;
     let loc = Lexing.(lexeme_start_p lexbuf, lexeme_end_p lexbuf) in
     let cabsloc = Errorloc.convert_loc loc in
     let tok = identifier ~plugin:(Some plugin) clause cabsloc in
     check_ext_importer cabsloc plugin tok
     }
  | '\\' (rIdentifier as plugin) "::" (rIdentifier as clause) {
     at_header := false;
     let loc = Lexing.(lexeme_start_p lexbuf, lexeme_end_p lexbuf) in
     let cabsloc = Errorloc.convert_loc loc in
     let tok = identifier ~plugin:(Some plugin) clause cabsloc in
     check_ext_plugin cabsloc plugin tok
     }
  | '\\' rIdentifier { at_header := false; bs_identifier lexbuf }
  | ( rIdentifier "::")+     xIdentifier      { at_header := false; longident lexbuf }
  | ( rIdentifier "::")+ "(" opIdentifier ")" { at_header := false; longident lexbuf }
  | rIdentifier       {
      let hdr_now = !at_header in
      let loc = Lexing.(lexeme_start_p lexbuf, lexeme_end_p lexbuf) in
      let cabsloc = Errorloc.convert_loc loc in
      let s = lexeme lexbuf in
      let curr_tok = identifier ~plugin:None s cabsloc in
      if curr_tok = CHECK || curr_tok = ADMIT then begin
        let saved_state = !lex_state in
        let lb1 = { lexbuf with refill_buff = lexbuf.refill_buff } in
        let next_tok = token lb1 in
        let (could_merge, merged_tok) = hack_merge_tokens curr_tok next_tok in
        let eat_next =
          if could_merge then begin
            let after_tok = token lb1 in
            PC.can_merge_polarity_requires hdr_now [to_pc_tok after_tok]
          end else false
        in
        lex_state := saved_state;
        at_header := false;
        if eat_next then begin
          ignore (token lexbuf);
          at_header := false;
          merged_tok
        end else curr_tok
      end else begin
        at_header := false;
        curr_tok
      end
    }

  | '0'['x''X'] rH+ rIS?    { at_header := false; INT_CONSTANT (lexeme lexbuf) }
  | '0'['b''B'] rB+ rIS?    { at_header := false; INT_CONSTANT (lexeme lexbuf) }
  | '0' rD+ rIS?            { at_header := false; INT_CONSTANT (lexeme lexbuf) }
  | rD+                     { at_header := false; INT_CONSTANT (lexeme lexbuf) }
  | rD+ rIS                 { at_header := false; INT_CONSTANT (lexeme lexbuf) }
  | 'L'? "'" ([^ '\\' '\'' '\n']|("\\"[^ '\n']))+ "'"
      {
        at_header := false;
        INT_CONSTANT (lexeme lexbuf)
      }
(* floating-point literals, both decimal and hexadecimal *)
  | rD+ rE rFS?
  | rD* "." rD+ (rE)? rFS?
  | rD+ "." rD* (rE)? rFS?
  | '0'['x''X'] rH+ '.' rH* rP rFS?
  | '0'['x''X'] rH* '.' rH+ rP rFS?
  | '0'['x''X'] rH+ rP rFS?
      { at_header := false; FLOAT_CONSTANT (lexeme lexbuf) }

 (* hack to lex 0..3 as 0 .. 3 and not as 0. .3 *)
  | (rD+ as n) ".."         { at_header := false;
                              lexbuf.lex_curr_pos <- lexbuf.lex_curr_pos - 2;
                              INT_CONSTANT n }

  | 'L'? '"' as prelude (([^ '\\' '"' '\n']|("\\"[^ '\n']))* as content) '"'
      { at_header := false; STRING_LITERAL (prelude.[0] = 'L',content) }
  | '#'                     { hash lexbuf }
  | "==>"                   { at_header := false; IMPLIES }
  | "<==>"                  { at_header := false; IFF }
  | "-->"                   { at_header := false; BIMPLIES }
  | "<-->"                  { at_header := false; BIFF }
  | "&&"                    { at_header := false; AND }
  | "||"                    { at_header := false; OR }
  | "!"                     { at_header := false; NOT }
  | "$"                     { at_header := false; DOLLAR }
  | ","                     { at_header := false; COMMA }
  | "->"                    { at_header := false; RARROW }
  | "<-"                    { at_header := false; LARROW }
  | "?"                     { ignore (step_pc_state PC.ATokQMark); QUESTION }
  | ";"                     { ignore (step_pc_state PC.ATokSemi); SEMICOLON }
  | ":"                     { match step_pc_state PC.ATokColon with
                                  | PC.ATokColon2 -> COLON2
                                  | _ -> COLON
                            }
  | "::"                    { at_header := false; COLONCOLON }
  | "."                     { at_header := false; DOT }
  | ".."                    { at_header := false; DOTDOT }
  | "..."                   { at_header := false; DOTDOTDOT }
  | "-"                     { at_header := false; MINUS }
  | "+"                     { at_header := false; PLUS }
  | "*"                     { at_header := false; STAR }
  | "*^"                    { at_header := false; STARHAT }
  | "&"                     { at_header := false; AMP }
  | "^^"                    { at_header := false; HATHAT }
  | "^"                     { at_header := false; HAT }
  | "|"                     { at_header := false; PIPE }
  | "~"                     { at_header := false; TILDE }
  | "/"                     { at_header := false; SLASH }
  | "%"                     { at_header := false; PERCENT }
  | "<"                     { at_header := false; LT }
  | ">"                     { at_header := false; GT }
  | "<="                    { at_header := false; LE }
  | ">="                    { at_header := false; GE }
  | "=="                    { at_header := false; EQ }
  | "="                     { at_header := false; EQUAL }
  | "!="                    { at_header := false; NE }
  | ":="                    { at_header := false; COLON_EQ }
  | "+="                    { at_header := false; PLUS_EQ }
  | "-="                    { at_header := false; MINUS_EQ }
  | "*="                    { at_header := false; STAR_EQ }
  | "/="                    { at_header := false; SLASH_EQ }
  | "%="                    { at_header := false; PERCENT_EQ }
  | "|="                    { at_header := false; PIPE_EQ }
  | "&="                    { at_header := false; AND_EQ }
  | "^="                    { at_header := false; CIRC_EQ }
  | "("                     { match step_pc_state PC.ATokLParen with PC.ATokLParen -> LPAR | _ -> LPAR }
  | ")"                     { match step_pc_state PC.ATokRParen with PC.ATokRParen -> RPAR | _ -> RPAR }
  | "{"                     { let tok = match step_pc_state PC.ATokLParen with PC.ATokLParen -> LBRACE | _ -> LBRACE in at_header := true; tok }
  | "}"                     { let tok = match step_pc_state PC.ATokRParen with PC.ATokRParen -> RBRACE | _ -> RBRACE in if List.length !lex_state <= 1 then at_header := true; tok }
  | "["                     { match step_pc_state PC.ATokLParen with PC.ATokLParen -> LSQUARE | _ -> LSQUARE }
  | "]"                     { match step_pc_state PC.ATokRParen with PC.ATokRParen -> RSQUARE | _ -> RSQUARE }
  | "[|"                    { match step_pc_state PC.ATokLParen with PC.ATokLParen -> LSQUAREPIPE | _ -> LSQUAREPIPE }
  | "|]"                    { match step_pc_state PC.ATokRParen with PC.ATokRParen -> RSQUAREPIPE | _ -> RSQUAREPIPE }
  | "<<"                    { at_header := false; LTLT }
  | ">>"                    { at_header := false; GTGT }
  | utf8_char as s          {
      at_header := false;
      match lex_utf8_token s with
      | Result.Ok (tok, rem_len) ->
        if rem_len > 0 then begin
          lexbuf.lex_curr_pos <- lexbuf.lex_curr_pos - rem_len;
          let p = lexbuf.lex_curr_p in
          lexbuf.lex_curr_p <- { p with pos_cnum = p.pos_cnum - rem_len }
        end;
        tok
      | Result.Error msg ->
        lex_error lexbuf msg
    }
  | eof                     { EOF }
  | _   { lex_error lexbuf ("illegal character " ^ lexeme lexbuf) }

and chr buffer = parse
  | hex_escape
      { let s = lexeme lexbuf in
        let real_s = String.sub s 2 (String.length s - 2) in
        let rec add_one_char s =
          let l = String.length s in
          if l = 0 then ()
          else
          let h = int_of_digit s.[0] in
          let c,s =
            if l = 1 then (h,"")
            else
              (16*h + int_of_digit s.[1],
               String.sub s 2 (String.length s - 2))
          in
          Buffer.add_char buffer (Char.chr c); add_one_char s
        in add_one_char real_s; chr buffer lexbuf
      }
  | oct_escape
      { let s = lexeme lexbuf in
        let real_s = String.sub s 1 (String.length s - 1) in
        let rec value i s =
          if s = "" then i
          else value (8*i+int_of_digit s.[0])
            (String.sub s 1 (String.length s -1))
        in let c = value 0 real_s in
        Buffer.add_char buffer (Char.chr c); chr buffer lexbuf
      }
  | escape
      { Buffer.add_char buffer
          (match (lexeme lexbuf).[1] with
               'a' -> '\007'
             | 'b' -> '\b'
             | 'f' -> '\012'
             | 'n' -> '\n'
             | 'r' -> '\r'
             | 't' -> '\t'
             | 'v' -> '\011' (* no '\v' in OCaml 😞 *)
             | '\'' -> '\''
             | '"' -> '"'
             | '?' -> '?'
             | '\\' -> '\\'
             | _ -> (* escape regex does not allow anything else *) assert false
          ); chr buffer lexbuf}
  | eof { Buffer.contents buffer }
  | _  { Buffer.add_string buffer (lexeme lexbuf); chr buffer lexbuf }


and chr_vals is_wide acc = parse
  | hex_escape
      { let s = lexeme lexbuf in
        if s.[1] <> 'x' then
          lex_error lexbuf ("invalid escape sequence " ^ s);
        match decode_acsl_hex_escape s is_wide with
        | Result.Ok vs -> chr_vals is_wide (List.rev_append vs acc) lexbuf
        | Result.Error msg -> lex_error lexbuf msg
      }
  | oct_escape
      { let s = lexeme lexbuf in
        match decode_acsl_oct_escape s with
        | Result.Ok v -> chr_vals is_wide (v :: acc) lexbuf
        | Result.Error msg -> lex_error lexbuf msg
      }
  | '\\' (_ as c)
      { match decode_acsl_simple_escape c with
        | Result.Ok v -> chr_vals is_wide (v :: acc) lexbuf
        | Result.Error msg -> lex_error lexbuf msg
      }
  | eof { List.rev acc }
  | [^ '\\']+ as s
      { if is_wide then
          match decode_acsl_wide_utf8 s with
          | Result.Ok cps -> chr_vals is_wide (List.rev_append cps acc) lexbuf
          | Result.Error msg -> lex_error lexbuf msg
        else
          chr_vals is_wide (List.rev_append (bstring_of_string s) acc) lexbuf
      }
  | _ as c
      { chr_vals is_wide (Z.of_int (Char.code c) :: acc) lexbuf }

and hash = parse
  '\n'		{ Lexing.new_line lexbuf; token lexbuf}
| [' ''\t']		{ hash lexbuf}
| rD+	        { (* We are seeing a line number. This is the number for the
                   * next line *)
                 let s = Lexing.lexeme lexbuf in
                 let lineno =
                   try
                     int_of_string s
                   with Failure _ ->
                     (* the int is too big. *)
                     let loc = Errorloc.convert_loc (lexbuf.lex_start_p, lexbuf.lex_start_p) in
                     Kernel.warning ~loc
                       "Bad line number in preprocessed file: %s"  s;
                     (-1)
                 in
                 update_line_pos lexbuf (lineno - 1);
                  (* A file name may follow *)
		  file lexbuf }
| "line"        { hash lexbuf } (* MSVC line number info *)
| _	        { endline lexbuf}

and file =  parse
        '\n'		        { Lexing.new_line lexbuf; token lexbuf}
|	[' ''\t''\r']			{ file lexbuf}
|	'"' [^ '\n']* as rest_of_line {
    Option.iter (update_file_pos lexbuf) (scan_linedir_filename_verified rest_of_line);
    endline lexbuf
  }

|	_			{ endline lexbuf}

and endline = parse
  '\n' { Lexing.new_line lexbuf; token lexbuf}
| eof  { EOF }
| _    { endline lexbuf}

and comment = parse
    '\n' { Lexing.new_line lexbuf; comment lexbuf}
  | "*/" { token lexbuf}
  | eof  { lex_error lexbuf "non-terminating block-comment" }
  | _    { comment lexbuf}

and chr_codes = parse
  | hex_escape
      { let s = lexeme lexbuf in
        if s.[1] <> 'x' then
          lex_error lexbuf ("invalid hexadecimal escape sequence: " ^ s);
        match decode_acsl_hex_code s with
        | Result.Ok v -> v :: chr_codes lexbuf
        | Result.Error msg -> lex_error lexbuf msg
      }
  | oct_escape
      { let s = lexeme lexbuf in
        match decode_acsl_oct_code s with
        | Result.Ok v -> v :: chr_codes lexbuf
        | Result.Error msg -> lex_error lexbuf msg
      }
  | '\\' (_ as c)
      { match decode_acsl_simple_escape c with
        | Result.Ok v -> Z.to_int64 v :: chr_codes lexbuf
        | Result.Error msg -> lex_error lexbuf msg
      }
  | eof { [] }
  | _ as c { let code = Int64.of_int (Char.code c) in code :: chr_codes lexbuf }

{
  (* When Ocaml 4.11+ becomes mandatory, we can probably replace this with
     Lexing.set_position. *)
  let set_initial_position dest_lexbuf src_pos =
    dest_lexbuf.Lexing.lex_curr_p <- src_pos;
    dest_lexbuf.lex_abs_pos <- src_pos.pos_cnum

  let parse_from_position f (pos, s : Filepos.t * string) =
    Logic_env.init_scope ();
    let open Current_loc.Operators in
    let lb = from_string s in
    let get_pos () = Errorloc.convert_pos lb.Lexing.lex_curr_p in
    let get_loc () = Errorloc.convert_pos_to_loc lb.Lexing.lex_curr_p in
    let<> UpdatedCurrentLoc = Fileloc.of_pos pos in
    let warn = Kernel.warning ~wkey:Kernel.wkey_annot_error in
    set_initial_position lb (Filepos.to_lexing_pos pos);
    reset_lex_state ();
    Fun.protect ~finally:reset_lex_state (fun () ->
    try
      let res = f token lb in
      Some (get_pos (), res)
    with
      | Failure s -> (* raised by the lexer itself, through [f] *)
          warn ~loc:(get_loc ()) "lexing error: %s" s; None
      | Parsing.Parse_error ->
        warn ~loc:(get_loc ()) "unexpected token '%s'" (Lexing.lexeme lb);
        None
      | Error (_, m) -> warn ~loc:(get_loc ()) "%s" m; None
      | Logic_utils.Not_well_formed (loc, m) ->
        warn ~loc "%s" m; None
      | Logic_utils.Unknown_ext -> None
      | Log.FeatureRequest(pos,_,msg) ->
        let loc = Option.fold ~none:(get_loc ()) ~some:Fileloc.of_pos pos in
        warn ~loc "unimplemented ACSL feature: %s" msg; None
      | Log.(AbortError _ | AbortFatal _) as exn -> raise exn
      | exn ->
        Kernel.fatal ~loc:(get_loc ()) "Unknown error (%s)"
          (Printexc.to_string exn))

  let lexpr = parse_from_position Logic_parser.lexpr_eof

  let annot = parse_from_position Logic_parser.annot

  let spec = parse_from_position Logic_parser.spec

  let ext_spec lexbuf =
    ext_acsl_spec:=true;
    reset_lex_state ();
    let finally() = ext_acsl_spec:=false; reset_lex_state () in
    let work () = Logic_parser.ext_spec token lexbuf in
    Fun.protect ~finally work

  type 'a parse = Filepos.t * string -> (Filepos.t * 'a) option

  let _legacy_chr = chr
  let chr lexbuf =
    let _ = _legacy_chr in
    string_of_bstring (chr_vals false [] lexbuf)
}
