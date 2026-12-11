(* Stock CompCert 3.18 -dclight (.light.c) lexer and strict fail-closed parser.
   Parses standard `ccomp -dclight` output into a typed intermediate AST
   ready for conversion into the Rocq-extracted CilClightBridge_core Clight
   representation (zero modifications to CompCert).
   Rejects malformed inputs, unbalanced delimiters, unclosed literals/comments,
   unknown attributes, and dropped constructs fail-closed via `failwith`. *)

type cl_signed = Signed | Unsigned
type cl_intsize = I8 | I16 | I32 | IBool
type cl_floatsize = F32 | F64

type cl_type =
  | TVoid
  | TInt of cl_intsize * cl_signed * bool
  | TLong of cl_signed * bool
  | TFloat of cl_floatsize * bool
  | TPtr of cl_type * bool
  | TArray of cl_type * Z.t * bool
  | TStruct of string * bool
  | TUnion of string * bool
  | TFunc of cl_type list * cl_type

type cl_field = {
  cf_name : string;
  cf_type : cl_type;
  cf_offset : int;
  cf_is_bitfield : bool;
}

type cl_comp = {
  cc_name : string;
  cc_is_struct : bool;
  cc_packed : bool;
  cc_sizeof : int;
  cc_alignof : int;
  cc_fields : cl_field list;
}

type cl_init =
  | CI_Int8 of Z.t
  | CI_Int16 of Z.t
  | CI_Int32 of Z.t
  | CI_Int64 of Z.t
  | CI_Float32 of Z.t
  | CI_Float64 of Z.t
  | CI_Space of int
  | CI_Addrof of string * int

type cl_global = {
  cg_name : string;
  cg_type : cl_type;
  cg_readonly : bool;
  cg_volatile : bool;
  cg_init : cl_init list;
}

type cl_unop = UNotbool | UNotint | UNeg | UAbsfloat

type cl_binop =
  | BAdd | BSub | BMul | BDiv | BMod
  | BAnd | BOr | BXor | BShl | BShr
  | BEq | BNe | BLt | BGt | BLe | BGe

type cl_expr =
  | EConstInt of Z.t * cl_type
  | EConstLong of Z.t * cl_type
  | EConstFloat32 of Z.t * cl_type
  | EConstFloat64 of Z.t * cl_type
  | EVar of string * cl_type
  | ETemp of int * cl_type
  | EDeref of cl_expr * cl_type
  | EAddrof of cl_expr * cl_type
  | EUnop of cl_unop * cl_expr * cl_type
  | EBinop of cl_binop * cl_expr * cl_expr * cl_type
  | ECast of cl_expr * cl_type
  | EField of cl_expr * string * cl_type
  | ESizeof of cl_type * cl_type
  | EAlignof of cl_type * cl_type

type cl_stmt =
  | SSkip
  | SAssign of cl_expr * cl_expr
  | SSet of int * cl_expr
  | SCall of (int option * string option) * cl_expr * cl_expr list
  | SVolatileLoad of int * cl_expr * cl_type
  | SVolatileStore of cl_expr * cl_expr * cl_type
  | SSeq of cl_stmt * cl_stmt
  | SIf of cl_expr * cl_stmt * cl_stmt
  | SLoop of cl_stmt * cl_stmt
  | SSwitch of cl_expr * (Z.t option * cl_stmt) list
  | SBreak
  | SContinue
  | SReturn of cl_expr option
  | SAsm of int
  | SGoto of int

type cl_func = {
  fn_name : string;
  fn_return : cl_type;
  fn_params : (string * cl_type) list;
  fn_vars : (string * cl_type) list;
  fn_temps : (int * cl_type) list;
  fn_body : cl_stmt;
}

type cl_extern = {
  ce_name : string;
  ce_is_func : bool;
  ce_type : cl_type;
  ce_readonly : bool;
  ce_volatile : bool;
}

type cl_prog = {
  pr_composites : cl_comp list;
  pr_globals : cl_global list;
  pr_functions : cl_func list;
  pr_externs : cl_extern list;
}

(* ========================================================================= *)
(* Lexer & delimiter balance check                                           *)
(* ========================================================================= *)

type token =
  | TIdent of string
  | TTemp of int
  | TIntLit of Z.t * bool * bool (* value, is_unsigned, is_long *)
  | TFloatLit of string * bool   (* raw text, is_float32 *)
  | TStrLit of string
  | TCharLit of int
  | TSym of string
  | TEof

let is_ident_start c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_digit c = c >= '0' && c <= '9'
let is_ident_char c = is_ident_start c || is_digit c
let is_hex c = is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

let parse_int_z (s : string) : Z.t =
  try
    let len = String.length s in
    if len >= 2 && s.[0] = '0' && (s.[1] = 'x' || s.[1] = 'X') then
      Z.of_string_base 16 (String.sub s 2 (len - 2))
    else if len >= 2 && s.[0] = '0' && is_digit s.[1] then
      Z.of_string_base 8 (String.sub s 1 (len - 1))
    else
      Z.of_string s
  with Invalid_argument _ ->
    failwith (Printf.sprintf "parse_clight: invalid integer literal '%s'" s)

let unescape_char = function
  | 'n' -> '\n' | 't' -> '\t' | 'r' -> '\r' | '0' -> '\000' | ch -> ch

let tokenize (src : string) : token array =
  let n = String.length src in
  let i = ref 0 in
  let acc = ref [] in
  let emit t = acc := t :: !acc in
  while !i < n do
    let c = src.[!i] in
    if c = ' ' || c = '\t' || c = '\n' || c = '\r' then
      incr i
    else if c = '/' && !i + 1 < n && src.[!i + 1] = '/' then begin
      i := !i + 2;
      while !i < n && src.[!i] <> '\n' do incr i done
    end else if c = '/' && !i + 1 < n && src.[!i + 1] = '*' then begin
      i := !i + 2;
      while !i + 1 < n && not (src.[!i] = '*' && src.[!i + 1] = '/') do incr i done;
      if !i + 1 >= n then failwith "parse_clight: unclosed block comment";
      i := !i + 2
    end else if c = '#' then begin
      while !i < n && src.[!i] <> '\n' do incr i done
    end else if c = '$' && !i + 1 < n && is_digit src.[!i + 1] then begin
      incr i;
      let start = !i in
      while !i < n && is_digit src.[!i] do incr i done;
      let raw = String.sub src start (!i - start) in
      let k =
        try int_of_string raw
        with Failure _ -> failwith (Printf.sprintf "parse_clight: invalid temporary identifier '$%s'" raw)
      in
      emit (TTemp k)
    end else if is_ident_start c then begin
      let start = !i in
      while !i < n && is_ident_char src.[!i] do incr i done;
      emit (TIdent (String.sub src start (!i - start)))
    end else if is_digit c || (c = '.' && !i + 1 < n && is_digit src.[!i + 1]) then begin
      let start = !i in
      let is_hex_num = c = '0' && !i + 1 < n && (src.[!i + 1] = 'x' || src.[!i + 1] = 'X') in
      let digit_pred = if is_hex_num then is_hex else is_digit in
      let exp_lo, exp_hi = if is_hex_num then ('p', 'P') else ('e', 'E') in
      let is_flt = ref false in
      if is_hex_num then i := !i + 2;
      while !i < n && digit_pred src.[!i] do incr i done;
      if !i < n && src.[!i] = '.' then begin
        is_flt := true;
        incr i;
        while !i < n && digit_pred src.[!i] do incr i done
      end;
      if !i < n && (src.[!i] = exp_lo || src.[!i] = exp_hi) then begin
        is_flt := true;
        incr i;
        if !i < n && (src.[!i] = '+' || src.[!i] = '-') then incr i;
        while !i < n && is_digit src.[!i] do incr i done
      end;
      let num_end = !i in
      let is_u = ref false and is_l = ref false and is_f = ref false in
      while !i < n && (match src.[!i] with
        | 'u' | 'U' -> is_u := true; true
        | 'l' | 'L' -> is_l := true; true
        | 'f' | 'F' -> is_f := true; is_flt := true; true
        | _ -> false) do
        incr i
      done;
      let raw = String.sub src start (num_end - start) in
      if !is_flt then emit (TFloatLit (raw, !is_f))
      else emit (TIntLit (parse_int_z raw, !is_u, !is_l))
    end else if c = '"' then begin
      incr i;
      let buf = Buffer.create 32 in
      while !i < n && src.[!i] <> '"' do
        if src.[!i] = '\\' then begin
          incr i;
          if !i >= n then failwith "parse_clight: unclosed escape in string literal";
          Buffer.add_char buf (unescape_char src.[!i]);
          incr i
        end else begin
          Buffer.add_char buf src.[!i];
          incr i
        end
      done;
      if !i >= n then failwith "parse_clight: unclosed string literal";
      incr i;
      emit (TStrLit (Buffer.contents buf))
    end else if c = '\'' then begin
      incr i;
      if !i >= n || src.[!i] = '\'' then failwith "parse_clight: empty or unclosed char literal";
      let ch =
        if src.[!i] = '\\' then begin
          incr i;
          if !i >= n then failwith "parse_clight: unclosed escape in char literal";
          let res = unescape_char src.[!i] in
          incr i;
          res
        end else begin
          let res = src.[!i] in
          incr i;
          res
        end
      in
      if !i >= n || src.[!i] <> '\'' then failwith "parse_clight: unclosed char literal";
      incr i;
      emit (TCharLit (Char.code ch))
    end else begin
      let s3 = if !i + 2 < n then String.sub src !i 3 else "" in
      let s2 = if !i + 1 < n then String.sub src !i 2 else "" in
      if s3 = "..." || s3 = "<<=" || s3 = ">>=" then begin
        emit (TSym s3); i := !i + 3
      end else if List.mem s2
          ["<<"; ">>"; "<="; ">="; "=="; "!="; "&&"; "||"; "->"; "++"; "--";
           "+="; "-="; "*="; "/="; "%="; "&="; "|="; "^="] then begin
        emit (TSym s2); i := !i + 2
      end else begin
        emit (TSym (String.make 1 c)); incr i
      end
    end
  done;
  emit TEof;
  Array.of_list (List.rev !acc)

let check_balanced_delimiters (toks : token array) : unit =
  let stack = ref [] in
  Array.iteri (fun idx tok ->
    match tok with
    | TSym ("(" | "{" | "[" as op) -> stack := (op, idx) :: !stack
    | TSym (")" | "}" | "]" as cl) ->
      let expected = match cl with ")" -> "(" | "}" -> "{" | _ -> "[" in
      (match !stack with
       | (op, _) :: rest when op = expected -> stack := rest
       | _ -> failwith (Printf.sprintf "parse_clight: unbalanced '%s' at token %d" cl idx))
    | _ -> ()
  ) toks;
  match !stack with
  | [] -> ()
  | (op, idx) :: _ ->
    failwith (Printf.sprintf "parse_clight: unclosed '%s' opened at token %d" op idx)

(* ========================================================================= *)
(* Parser state & helpers                                                    *)
(* ========================================================================= *)

type pstate = {
  toks : token array;
  mutable pos : int;
  ptr64 : bool;
  char_signed : bool;
  comps : (string, cl_comp) Hashtbl.t;
  comp_order : cl_comp list ref;
  globals : (string, cl_type) Hashtbl.t;
  global_list : cl_global list ref;
  fn_sigs : (string, cl_type) Hashtbl.t;
  fn_list : cl_func list ref;
  extern_list : cl_extern list ref;
  mutable vars : (string, cl_type) Hashtbl.t;
  mutable temps : (int, cl_type) Hashtbl.t;
  mutable cur_ret_ty : cl_type;
  mutable asm_counter : int;
  mutable goto_counter : int;
}

let peek st = if st.pos < Array.length st.toks then st.toks.(st.pos) else TEof
let peek_at st off =
  let p = st.pos + off in
  if p >= 0 && p < Array.length st.toks then st.toks.(p) else TEof
let next st = let t = peek st in st.pos <- st.pos + 1; t
let is_sym st s = peek st = TSym s
let is_kw st s = peek st = TIdent s
let eat_sym st s =
  if is_sym st s then ignore (next st)
  else failwith (Printf.sprintf "parse_clight: expected '%s' at token %d" s st.pos)
let try_sym st s = if is_sym st s then (ignore (next st); true) else false
let try_kw st s = if is_kw st s then (ignore (next st); true) else false

let typeof_expr = function
  | EConstInt (_, t) | EConstLong (_, t) | EConstFloat32 (_, t) | EConstFloat64 (_, t)
  | EVar (_, t) | ETemp (_, t) | EDeref (_, t) | EAddrof (_, t)
  | EUnop (_, _, t) | EBinop (_, _, _, t) | ECast (_, t)
  | EField (_, _, t) | ESizeof (_, t) | EAlignof (_, t) -> t

let is_volatile_ty = function
  | TInt (_, _, v) | TLong (_, v) | TFloat (_, v) | TPtr (_, v)
  | TArray (_, _, v) | TStruct (_, v) | TUnion (_, v) -> v
  | TVoid | TFunc _ -> false

let z_min_i8 = Z.of_int (-128)
let z_max_i8 = Z.of_int 127
let z_max_u8 = Z.of_int 255
let z_min_i16 = Z.of_int (-32768)
let z_max_i16 = Z.of_int 32767
let z_max_u16 = Z.of_int 65535
let z_min_i32 = Z.neg (Z.shift_left Z.one 31)
let z_max_i32 = Z.sub (Z.shift_left Z.one 31) Z.one
let z_max_u32 = Z.sub (Z.shift_left Z.one 32) Z.one
let z_min_i64 = Z.neg (Z.shift_left Z.one 63)
let z_max_i64 = Z.sub (Z.shift_left Z.one 63) Z.one
let z_max_u64 = Z.sub (Z.shift_left Z.one 64) Z.one

let int_in_range_of_cl_type (z : Z.t) (ty : cl_type) : bool =
  match ty with
  | TInt (IBool, _, _) -> Z.geq z Z.zero && Z.leq z Z.one
  | TInt (I8, Signed, _) -> Z.geq z z_min_i8 && Z.leq z z_max_i8
  | TInt (I8, Unsigned, _) -> Z.geq z Z.zero && Z.leq z z_max_u8
  | TInt (I16, Signed, _) -> Z.geq z z_min_i16 && Z.leq z z_max_i16
  | TInt (I16, Unsigned, _) -> Z.geq z Z.zero && Z.leq z z_max_u16
  | TInt (I32, Signed, _) -> Z.geq z z_min_i32 && Z.leq z z_max_i32
  | TInt (I32, Unsigned, _) -> Z.geq z Z.zero && Z.leq z z_max_u32
  | TLong (Signed, _) -> Z.geq z z_min_i64 && Z.leq z z_max_i64
  | TLong (Unsigned, _) -> Z.geq z Z.zero && Z.leq z z_max_u64
  | _ -> false

let checked_array_len (len : Z.t) (ctx : string) : int =
  if Z.lt len Z.zero || not (Z.fits_int len) then
    failwith (Printf.sprintf "parse_clight: invalid or overflowing array length %s in %s" (Z.to_string len) ctx)
  else
    Z.to_int len

let rec alignof_cl st = function
  | TVoid | TFunc _ | TInt ((I8 | IBool), _, _) -> 1
  | TInt (I16, _, _) -> 2
  | TInt (I32, _, _) | TFloat (F32, _) -> 4
  | TLong _ | TFloat (F64, _) -> 8
  | TPtr _ -> if st.ptr64 then 8 else 4
  | TArray (et, len, _) ->
    ignore (checked_array_len len "alignof");
    alignof_cl st et
  | TStruct (name, _) ->
    (match Hashtbl.find_opt st.comps name with
     | Some c when c.cc_is_struct ->
       if c.cc_alignof < 1 then
         failwith (Printf.sprintf "parse_clight: invalid alignment %d for struct '%s'" c.cc_alignof name)
       else c.cc_alignof
     | Some _ -> failwith (Printf.sprintf "parse_clight: composite '%s' is a union, expected struct in alignof" name)
     | None -> failwith (Printf.sprintf "parse_clight: unknown composite tag '%s' in alignof" name))
  | TUnion (name, _) ->
    (match Hashtbl.find_opt st.comps name with
     | Some c when not c.cc_is_struct ->
       if c.cc_alignof < 1 then
         failwith (Printf.sprintf "parse_clight: invalid alignment %d for union '%s'" c.cc_alignof name)
       else c.cc_alignof
     | Some _ -> failwith (Printf.sprintf "parse_clight: composite '%s' is a struct, expected union in alignof" name)
     | None -> failwith (Printf.sprintf "parse_clight: unknown composite tag '%s' in alignof" name))

let rec sizeof_cl st = function
  | TVoid | TFunc _ | TInt ((I8 | IBool), _, _) -> 1
  | TInt (I16, _, _) -> 2
  | TInt (I32, _, _) | TFloat (F32, _) -> 4
  | TLong _ | TFloat (F64, _) -> 8
  | TPtr _ -> if st.ptr64 then 8 else 4
  | TArray (et, len, _) ->
    let n = checked_array_len len "sizeof" in
    let esz = sizeof_cl st et in
    let total = Z.mul (Z.of_int n) (Z.of_int esz) in
    if Z.lt total Z.zero || not (Z.fits_int total) then
      failwith (Printf.sprintf "parse_clight: overflowing array size (%d * %d) in sizeof" n esz)
    else
      Z.to_int total
  | TStruct (name, _) ->
    (match Hashtbl.find_opt st.comps name with
     | Some c when c.cc_is_struct ->
       if c.cc_sizeof < 0 then
         failwith (Printf.sprintf "parse_clight: invalid size %d for struct '%s'" c.cc_sizeof name)
       else c.cc_sizeof
     | Some _ -> failwith (Printf.sprintf "parse_clight: composite '%s' is a union, expected struct in sizeof" name)
     | None -> failwith (Printf.sprintf "parse_clight: unknown composite tag '%s' in sizeof" name))
  | TUnion (name, _) ->
    (match Hashtbl.find_opt st.comps name with
     | Some c when not c.cc_is_struct ->
       if c.cc_sizeof < 0 then
         failwith (Printf.sprintf "parse_clight: invalid size %d for union '%s'" c.cc_sizeof name)
       else c.cc_sizeof
     | Some _ -> failwith (Printf.sprintf "parse_clight: composite '%s' is a struct, expected union in sizeof" name)
     | None -> failwith (Printf.sprintf "parse_clight: unknown composite tag '%s' in sizeof" name))

let align_up x a =
  if x < 0 || a < 1 then
    failwith (Printf.sprintf "parse_clight: invalid align_up arguments (%d, %d)" x a)
  else if a = 1 then x
  else
    let xz = Z.of_int x and az = Z.of_int a in
    let res = Z.mul (Z.div (Z.add xz (Z.sub az Z.one)) az) az in
    if not (Z.fits_int res) then
      failwith (Printf.sprintf "parse_clight: alignment overflow (%d, %d)" x a)
    else
      Z.to_int res

let is_type_start st =
  match peek st with
  | TIdent ("void" | "_Bool" | "char" | "short" | "int" | "long"
          | "signed" | "unsigned" | "float" | "double"
          | "const" | "volatile" | "restrict" | "__restrict"
          | "struct" | "union" | "enum" | "extern" | "static"
          | "register" | "inline" | "__attribute__" | "__attribute") -> true
  | _ -> false

(* Strict attribute parser: tracks packed/aligned, permits known benign GCC/CompCert
   attributes, and rejects unknown or malformed attributes fail-closed. *)
let parse_attributes st : bool * int option =
  let packed = ref false in
  let aligned = ref None in
  let is_benign = function
    | "unused" | "__unused__" | "noreturn" | "__noreturn__"
    | "const" | "__const__" | "pure" | "__pure__"
    | "always_inline" | "__always_inline__" | "noinline" | "__noinline__"
    | "malloc" | "__malloc__" | "nonnull" | "__nonnull__"
    | "format" | "__format__" | "deprecated" | "__deprecated__"
    | "weak" | "__weak__" | "may_alias" | "__may_alias__"
    | "cold" | "__cold__" | "hot" | "__hot__" -> true
    | _ -> false
  in
  while is_kw st "__attribute__" || is_kw st "__attribute" do
    ignore (next st);
    eat_sym st "(";
    eat_sym st "(";
    let first = ref true in
    while not (is_sym st ")") do
      if peek st = TEof then failwith "parse_clight: unclosed __attribute__";
      if not !first then eat_sym st ",";
      first := false;
      match next st with
      | TIdent ("packed" | "__packed__") -> packed := true
      | TIdent ("aligned" | "__aligned__") ->
        if try_sym st "(" then begin
          let a =
            match next st with
            | TIntLit (z, _, _) when Z.gt z Z.zero && Z.fits_int z -> Z.to_int z
            | _ -> failwith (Printf.sprintf "parse_clight: invalid aligned(...) argument at token %d" st.pos)
          in
          eat_sym st ")";
          aligned := Some a
        end else
          aligned := Some (if st.ptr64 then 16 else 8)
      | TIdent nm when is_benign nm ->
        if try_sym st "(" then begin
          let depth = ref 1 in
          while !depth > 0 do
            match next st with
            | TSym "(" -> incr depth
            | TSym ")" -> decr depth
            | TEof -> failwith "parse_clight: unclosed benign attribute arguments"
            | _ -> ()
          done
        end
      | TIdent other ->
        failwith (Printf.sprintf "parse_clight: unsupported attribute '%s' at token %d" other st.pos)
      | _ ->
        failwith (Printf.sprintf "parse_clight: malformed __attribute__ at token %d" st.pos)
    done;
    eat_sym st ")";
    eat_sym st ")"
  done;
  (!packed, !aligned)

let parse_base_type st : cl_type * bool * bool * bool =
  let is_extern = ref false and is_const = ref false and is_vol = ref false and is_reg = ref false in
  let signed_opt = ref None and long_cnt = ref 0 and saw_any = ref false in
  let kind = ref `None in
  let cont = ref true in
  while !cont do
    if is_kw st "__attribute__" || is_kw st "__attribute" then begin
      ignore (parse_attributes st);
      saw_any := true
    end else
      match peek st with
      | TIdent "extern" -> ignore (next st); is_extern := true; saw_any := true
      | TIdent ("static" | "inline" | "restrict" | "__restrict") -> ignore (next st); saw_any := true
      | TIdent "register" -> ignore (next st); is_reg := true; saw_any := true
      | TIdent "const" -> ignore (next st); is_const := true; saw_any := true
      | TIdent "volatile" -> ignore (next st); is_vol := true; saw_any := true
      | TIdent "signed" -> ignore (next st); signed_opt := Some Signed; saw_any := true
      | TIdent "unsigned" -> ignore (next st); signed_opt := Some Unsigned; saw_any := true
      | TIdent "void" -> ignore (next st); kind := `Void; saw_any := true
      | TIdent "_Bool" -> ignore (next st); kind := `Bool; saw_any := true
      | TIdent "char" -> ignore (next st); kind := `Char; saw_any := true
      | TIdent "short" -> ignore (next st); kind := `Short; saw_any := true
      | TIdent "int" -> ignore (next st); if !kind = `None then kind := `Int; saw_any := true
      | TIdent "long" -> ignore (next st); incr long_cnt; saw_any := true
      | TIdent "float" -> ignore (next st); kind := `Float; saw_any := true
      | TIdent "double" -> ignore (next st); kind := `Double; saw_any := true
      | TIdent ("struct" | "union" as kw) ->
        ignore (next st);
        ignore (parse_attributes st);
        let cname =
          match next st with
          | TIdent nm when nm <> "" -> nm
          | _ -> failwith (Printf.sprintf "parse_clight: expected %s tag name at token %d" kw st.pos)
        in
        kind := `Comp (kw = "struct", cname);
        saw_any := true
      | _ -> cont := false
  done;
  if not !saw_any then
    failwith (Printf.sprintf "parse_clight: expected type specifier at token %d" st.pos);
  let v = !is_vol in
  let sg () = Option.value ~default:Signed !signed_opt in
  let ty =
    match !kind with
    | `Comp (true, nm) -> TStruct (nm, v)
    | `Comp (false, nm) -> TUnion (nm, v)
    | `Void -> TVoid
    | `Bool -> TInt (IBool, Unsigned, v)
    | `Float -> TFloat (F32, v)
    | `Double -> TFloat (F64, v)
    | `Char ->
      let csg = match !signed_opt with Some s -> s | None -> if st.char_signed then Signed else Unsigned in
      TInt (I8, csg, v)
    | `Short -> TInt (I16, sg (), v)
    | `Int | `None ->
      if !long_cnt >= 2 || (!long_cnt = 1 && st.ptr64) then TLong (sg (), v)
      else TInt (I32, sg (), v)
  in
  (ty, !is_extern, !is_const, !is_reg)

let rec parse_ptr_quals st ty =
  if try_sym st "*" then begin
    let pv = ref false in
    let rec eat_q () =
      match peek st with
      | TIdent ("const" | "restrict" | "__restrict") -> ignore (next st); eat_q ()
      | TIdent "volatile" -> ignore (next st); pv := true; eat_q ()
      | _ -> ()
    in
    eat_q ();
    parse_ptr_quals st (TPtr (ty, !pv))
  end else ty

let rec parse_array_suffixes st ty =
  if try_sym st "[" then begin
    let len =
      match peek st with
      | TIntLit (z, _, _) ->
        ignore (next st);
        ignore (checked_array_len z "array declarator");
        z
      | TSym "]" -> Z.zero
      | _ -> failwith (Printf.sprintf "parse_clight: invalid array length at token %d" st.pos)
    in
    eat_sym st "]";
    TArray (parse_array_suffixes st ty, len, false)
  end else ty

let rec parse_declarator st base_ty =
  let ty = parse_ptr_quals st base_ty in
  let (name_opt, temp_opt, inner_fn_ptr) =
    if try_sym st "(" then begin
      let pty = parse_ptr_quals st ty in
      let (nm, tmp) =
        match peek st with
        | TIdent s -> ignore (next st); (Some s, None)
        | TTemp k -> ignore (next st); (None, Some k)
        | _ -> (None, None)
      in
      eat_sym st ")";
      (nm, tmp, Some pty)
    end else
      match peek st with
      | TIdent s -> ignore (next st); (Some s, None, None)
      | TTemp k -> ignore (next st); (None, Some k, None)
      | _ -> (None, None, None)
  in
  let ty_arr = parse_array_suffixes st (Option.value ~default:ty inner_fn_ptr) in
  if try_sym st "(" then begin
    let params = ref [] in
    if not (is_sym st ")") then begin
      if is_kw st "void" && peek_at st 1 = TSym ")" then
        ignore (next st)
      else begin
        let more = ref true in
        while !more do
          if try_sym st "..." then
            more := false
          else begin
            let (bt, _, _, _) = parse_base_type st in
            let (pnm, _, pty, _) = parse_declarator st bt in
            let pty' = match pty with TArray (et, _, v) -> TPtr (et, v) | other -> other in
            params := (Option.value ~default:"" pnm, pty') :: !params;
            more := try_sym st ","
          end
        done
      end
    end;
    eat_sym st ")";
    let ps = List.rev !params in
    match inner_fn_ptr with
    | Some _ -> (name_opt, temp_opt, TPtr (TFunc (List.map snd ps, ty), false), None)
    | None -> (name_opt, temp_opt, TFunc (List.map snd ps, ty_arr), Some ps)
  end else
    (name_opt, temp_opt, ty_arr, None)

and parse_type_name st : cl_type =
  let (bt, _, _, _) = parse_base_type st in
  let (_, _, full_ty, _) = parse_declarator st bt in
  full_ty

(* ========================================================================= *)
(* Expressions                                                               *)
(* ========================================================================= *)

let float_of_string_checked s =
  try float_of_string s
  with Failure _ -> failwith (Printf.sprintf "parse_clight: invalid float literal '%s'" s)

let float64_bits_of_string s =
  let mask = Z.sub (Z.shift_left Z.one 64) Z.one in
  Z.logand (Z.of_int64 (Int64.bits_of_float (float_of_string_checked s))) mask

let float32_bits_of_string s =
  Z.logand (Z.of_int32 (Int32.bits_of_float (float_of_string_checked s))) (Z.of_string "4294967295")

let float_const_of_int is_f32 neg z =
  let s =
    if neg && Z.equal z Z.zero then "-0.0"
    else Z.to_string (if neg then Z.neg z else z) ^ ".0"
  in
  if is_f32 then EConstFloat32 (float32_bits_of_string s, TFloat (F32, false))
  else EConstFloat64 (float64_bits_of_string s, TFloat (F64, false))

let lookup_field_type st base_ty fname =
  match base_ty with
  | TStruct (cn, _) | TUnion (cn, _) ->
    (match Hashtbl.find_opt st.comps cn with
     | Some comp ->
       (match List.find_opt (fun f -> f.cf_name = fname) comp.cc_fields with
        | Some f -> f.cf_type
        | None -> failwith (Printf.sprintf "parse_clight: unknown field '%s' in composite '%s'" fname cn))
     | None -> failwith (Printf.sprintf "parse_clight: unknown composite '%s' for field '%s'" cn fname))
  | _ -> failwith (Printf.sprintf "parse_clight: field access '.%s' on non-composite type" fname)

let is_scalar_arith_type = function
  | TInt _ | TLong _ | TFloat _ -> true
  | _ -> false

let is_int_or_long_type = function
  | TInt _ | TLong _ -> true
  | _ -> false

let promote_arith_type t1 t2 =
  match t1, t2 with
  | (TPtr (e, _) | TArray (e, _, _)), t when is_int_or_long_type t -> TPtr (e, false)
  | t, (TPtr (e, _) | TArray (e, _, _)) when is_int_or_long_type t -> TPtr (e, false)
  | t1, t2 when is_scalar_arith_type t1 && is_scalar_arith_type t2 ->
    (match t1, t2 with
     | TFloat (F64, _), _ | _, TFloat (F64, _) -> TFloat (F64, false)
     | TFloat (F32, _), _ | _, TFloat (F32, _) -> TFloat (F32, false)
     | TLong (Unsigned, _), _ | _, TLong (Unsigned, _) -> TLong (Unsigned, false)
     | TLong (Signed, _), _ | _, TLong (Signed, _) -> TLong (Signed, false)
     | TInt (I32, Unsigned, _), _ | _, TInt (I32, Unsigned, _) -> TInt (I32, Unsigned, false)
     | TInt _, TInt _ -> TInt (I32, Signed, false)
     | _ -> failwith "parse_clight: invalid scalar operand types in arithmetic promotion")
  | _ -> failwith "parse_clight: invalid operand types in binary expression"

let promote_int_type = function
  | TInt ((IBool | I8 | I16), _, _) -> TInt (I32, Signed, false)
  | t -> t

let coerce_rhs_for_type (dst_ty : cl_type) (e : cl_expr) : cl_expr =
  let src_ty = typeof_expr e in
  if src_ty = dst_ty then e
  else
    match dst_ty, e with
    | TInt ((I8 | I16 | I32 as sz), sg, false), EConstInt (z, c_ty)
      when int_in_range_of_cl_type z c_ty && int_in_range_of_cl_type z dst_ty ->
      EConstInt (z, TInt (sz, sg, false))
    | TLong (sg, false), EConstInt (z, c_ty)
      when int_in_range_of_cl_type z c_ty && int_in_range_of_cl_type z dst_ty ->
      EConstLong (z, TLong (sg, false))
    | TFloat (fsz, _), EConstInt (z, _) -> float_const_of_int (fsz = F32) false z
    | TFloat (fsz, _), EUnop (UNeg, EConstInt (z, _), _) -> float_const_of_int (fsz = F32) true z
    | (TInt (_, _, false) | TLong (_, false)), _ when is_scalar_arith_type src_ty -> ECast (e, dst_ty)
    | TPtr (_, false), EConstInt (z, _) when Z.equal z Z.zero -> ECast (e, dst_ty)
    | TPtr (TVoid, false), _ ->
      (match src_ty with TPtr _ | TArray _ -> ECast (e, dst_ty) | _ -> e)
    | TPtr (_, false), ECast (inner, TPtr (TVoid, false)) ->
      (match typeof_expr inner with
       | TPtr _ | TArray _ -> if typeof_expr inner = dst_ty then inner else ECast (inner, dst_ty)
       | _ -> ECast (e, dst_ty))
    | TPtr (_, false), _ ->
      (match src_ty with TPtr _ -> ECast (e, dst_ty) | _ -> e)
    | _ -> e

let coerce_binop_operands e1 e2 =
  match typeof_expr e1, typeof_expr e2 with
  | (TFloat _ as ft), _ -> (e1, coerce_rhs_for_type ft e2)
  | _, (TFloat _ as ft) -> (coerce_rhs_for_type ft e1, e2)
  | t1, t2 when is_scalar_arith_type t1 && is_scalar_arith_type t2 ->
    let common = promote_arith_type t1 t2 in
    (coerce_rhs_for_type common e1, coerce_rhs_for_type common e2)
  | _ -> (e1, e2)

let parse_binop_level st sub ops build =
  let lhs = ref (sub st) in
  let rec loop () =
    match List.find_opt (fun (sym, _) -> try_sym st sym) ops with
    | None -> !lhs
    | Some (_, op) ->
      let rhs = sub st in
      lhs := build op !lhs rhs;
      loop ()
  in
  loop ()

let build_arith_binop op l r =
  let (a, b) = coerce_binop_operands l r in
  EBinop (op, a, b, promote_arith_type (typeof_expr a) (typeof_expr b))

let build_cmp_binop op l r =
  let (a, b) = coerce_binop_operands l r in
  EBinop (op, a, b, TInt (I32, Signed, false))

let rec parse_expr st : cl_expr = parse_lor st

and parse_lor st =
  parse_binop_level st parse_land [ ("||", BOr) ]
    (fun op l r -> EBinop (op, l, r, TInt (I32, Signed, false)))

and parse_land st =
  parse_binop_level st parse_bor [ ("&&", BAnd) ]
    (fun op l r -> EBinop (op, l, r, TInt (I32, Signed, false)))

and parse_bor st = parse_binop_level st parse_bxor [ ("|", BOr) ] build_arith_binop
and parse_bxor st = parse_binop_level st parse_band [ ("^", BXor) ] build_arith_binop
and parse_band st = parse_binop_level st parse_eq [ ("&", BAnd) ] build_arith_binop
and parse_eq st = parse_binop_level st parse_rel [ ("==", BEq); ("!=", BNe) ] build_cmp_binop
and parse_rel st =
  parse_binop_level st parse_shift [ ("<", BLt); (">", BGt); ("<=", BLe); (">=", BGe) ] build_cmp_binop

and parse_shift st =
  parse_binop_level st parse_add [ ("<<", BShl); (">>", BShr) ] (fun op l r ->
    let lty = promote_int_type (typeof_expr l) in
    let rty = promote_int_type (typeof_expr r) in
    EBinop (op, coerce_rhs_for_type lty l, coerce_rhs_for_type rty r, lty))

and parse_add st =
  parse_binop_level st parse_mul [ ("+", BAdd); ("-", BSub) ] (fun op l r ->
    let (a, b) = coerce_binop_operands l r in
    let ty =
      match op, typeof_expr a, typeof_expr b with
      | BSub, (TPtr _ | TArray _), (TPtr _ | TArray _) ->
        if st.ptr64 then TLong (Signed, false) else TInt (I32, Signed, false)
      | _, t1, t2 -> promote_arith_type t1 t2
    in
    EBinop (op, a, b, ty))

and parse_mul st =
  parse_binop_level st parse_unary [ ("*", BMul); ("/", BDiv); ("%", BMod) ] build_arith_binop

and parse_unary st : cl_expr =
  if is_sym st "(" && (let saved = st.pos in
      st.pos <- st.pos + 1;
      let is_ty = is_type_start st in
      st.pos <- saved; is_ty) then begin
    eat_sym st "(";
    let ty = parse_type_name st in
    eat_sym st ")";
    let e = parse_unary st in
    match e, ty with
    | EConstInt (z, src_ty), TInt ((I8 | I16 | I32), _, false)
      when int_in_range_of_cl_type z src_ty && int_in_range_of_cl_type z ty ->
      EConstInt (z, ty)
    | EConstInt (z, src_ty), TLong (_, false)
      when int_in_range_of_cl_type z src_ty && int_in_range_of_cl_type z ty ->
      EConstLong (z, ty)
    | EConstInt (z, src_ty), _ ->
      if src_ty = ty && int_in_range_of_cl_type z src_ty then e
      else ECast (e, ty)
    | EConstLong (z, src_ty), _ ->
      if src_ty = ty && int_in_range_of_cl_type z src_ty then e
      else ECast (e, ty)
    | _ when typeof_expr e = ty -> e
    | _ -> ECast (e, ty)
  end else if try_sym st "*" then begin
    let e = parse_unary st in
    let elem_ty =
      match typeof_expr e with
      | TPtr (et, _) | TArray (et, _, _) -> et
      | _ -> failwith (Printf.sprintf "parse_clight: dereference '*' of non-pointer/array expression at token %d" st.pos)
    in
    EDeref (e, elem_ty)
  end else if try_sym st "&" then begin
    let e = parse_unary st in
    EAddrof (e, TPtr (typeof_expr e, false))
  end else if try_sym st "!" then
    EUnop (UNotbool, parse_unary st, TInt (I32, Signed, false))
  else if try_sym st "~" then begin
    let e = parse_unary st in
    EUnop (UNotint, e, typeof_expr e)
  end else if try_sym st "-" then begin
    match peek st with
    | TFloatLit (raw, is_f32) ->
      ignore (next st);
      if is_f32 then EConstFloat32 (float32_bits_of_string ("-" ^ raw), TFloat (F32, false))
      else EConstFloat64 (float64_bits_of_string ("-" ^ raw), TFloat (F64, false))
    | TIntLit (z, is_u, is_l) when Z.equal z Z.zero ->
      (* CompCert -dclight prints double -0.0 as -0 *)
      ignore (next st);
      if is_l then EConstLong (Z.zero, TLong ((if is_u then Unsigned else Signed), false))
      else if is_u then EConstInt (Z.zero, TInt (I32, Unsigned, false))
      else EUnop (UNeg, EConstInt (Z.zero, TInt (I32, Signed, false)), TInt (I32, Signed, false))
    | TIntLit (z, is_u, is_l) ->
      ignore (next st);
      if is_u then
        let inner =
          if Z.gt z z_max_u64 then
            failwith (Printf.sprintf "parse_clight: unsigned integer literal %s out of 64-bit range at token %d" (Z.to_string z) st.pos)
          else if is_l || Z.gt z z_max_u32 then
            EConstLong (z, TLong (Unsigned, false))
          else
            EConstInt (z, TInt (I32, Unsigned, false))
        in
        EUnop (UNeg, inner, typeof_expr inner)
      else begin
        let neg_z = Z.neg z in
        if is_l then begin
          if not (int_in_range_of_cl_type neg_z (TLong (Signed, false))) then
            failwith (Printf.sprintf "parse_clight: negative long literal %s out of 64-bit signed range at token %d" (Z.to_string neg_z) st.pos);
          EConstLong (neg_z, TLong (Signed, false))
        end else if int_in_range_of_cl_type neg_z (TInt (I32, Signed, false)) then
          EConstInt (neg_z, TInt (I32, Signed, false))
        else if int_in_range_of_cl_type neg_z (TLong (Signed, false)) then
          EConstLong (neg_z, TLong (Signed, false))
        else
          failwith (Printf.sprintf "parse_clight: negative integer literal %s out of 64-bit signed range at token %d" (Z.to_string neg_z) st.pos)
      end
    | _ ->
      let e = parse_unary st in
      EUnop (UNeg, e, typeof_expr e)
  end else if try_sym st "+" then
    parse_unary st
  else if try_kw st "sizeof" then begin
    eat_sym st "("; let ty = parse_type_name st in eat_sym st ")";
    ESizeof (ty, if st.ptr64 then TLong (Unsigned, false) else TInt (I32, Unsigned, false))
  end else if try_kw st "alignof" || try_kw st "_Alignof" || try_kw st "__alignof__" then begin
    eat_sym st "("; let ty = parse_type_name st in eat_sym st ")";
    EAlignof (ty, if st.ptr64 then TLong (Unsigned, false) else TInt (I32, Unsigned, false))
  end else
    parse_postfix st

and parse_postfix st : cl_expr =
  let e = ref (parse_primary st) in
  let cont = ref true in
  while !cont do
    if try_sym st "." then begin
      match next st with
      | TIdent fn -> e := EField (!e, fn, lookup_field_type st (typeof_expr !e) fn)
      | _ -> failwith "parse_clight: expected field name after '.'"
    end else if try_sym st "->" then begin
      match next st with
      | TIdent fn ->
        let base_ty =
          match typeof_expr !e with
          | TPtr (t, _) | TArray (t, _, _) -> t
          | _ -> failwith (Printf.sprintf "parse_clight: member access '->%s' on non-pointer/array expression at token %d" fn st.pos)
        in
        e := EField (EDeref (!e, base_ty), fn, lookup_field_type st base_ty fn)
      | _ -> failwith "parse_clight: expected field name after '->'"
    end else if try_sym st "[" then begin
      let idx = parse_expr st in
      eat_sym st "]";
      let elem_ty =
        match typeof_expr !e with
        | TPtr (et, _) | TArray (et, _, _) -> et
        | _ -> failwith (Printf.sprintf "parse_clight: subscript '[]' on non-pointer/array expression at token %d" st.pos)
      in
      e := EDeref (EBinop (BAdd, !e, idx, TPtr (elem_ty, false)), elem_ty)
    end else
      cont := false
  done;
  !e

and parse_primary st : cl_expr =
  match next st with
  | TIntLit (z, is_u, is_l) ->
    if Z.lt z Z.zero || Z.gt z z_max_u64 then
      failwith (Printf.sprintf "parse_clight: integer literal %s out of 64-bit range at token %d" (Z.to_string z) st.pos)
    else if is_l then begin
      let sg = if is_u then Unsigned else Signed in
      let ty = TLong (sg, false) in
      if not (int_in_range_of_cl_type z ty) then
        failwith (Printf.sprintf "parse_clight: long literal %s out of range at token %d" (Z.to_string z) st.pos);
      EConstLong (z, ty)
    end else if is_u then begin
      if int_in_range_of_cl_type z (TInt (I32, Unsigned, false)) then
        EConstInt (z, TInt (I32, Unsigned, false))
      else
        EConstLong (z, TLong (Unsigned, false))
    end else begin
      if int_in_range_of_cl_type z (TInt (I32, Signed, false)) then
        EConstInt (z, TInt (I32, Signed, false))
      else if int_in_range_of_cl_type z (TLong (Signed, false)) then
        EConstLong (z, TLong (Signed, false))
      else
        EConstLong (z, TLong (Unsigned, false))
    end
  | TFloatLit (raw, is_f32) ->
    if is_f32 then EConstFloat32 (float32_bits_of_string raw, TFloat (F32, false))
    else EConstFloat64 (float64_bits_of_string raw, TFloat (F64, false))
  | TCharLit c -> EConstInt (Z.of_int c, TInt (I32, Signed, false))
  | TTemp k ->
    (match Hashtbl.find_opt st.temps k with
     | Some ty -> ETemp (k, ty)
     | None -> failwith (Printf.sprintf "parse_clight: undeclared temporary '$%d' at token %d" k st.pos))
  | TIdent nm ->
    let ty =
      match Hashtbl.find_opt st.vars nm with
      | Some t -> t
      | None ->
        (match Hashtbl.find_opt st.globals nm with
         | Some t -> t
         | None ->
           (match Hashtbl.find_opt st.fn_sigs nm with
            | Some t -> t
            | None -> failwith (Printf.sprintf "parse_clight: undeclared identifier '%s' at token %d" nm st.pos)))
    in
    EVar (nm, ty)
  | TStrLit _ ->
    failwith (Printf.sprintf "parse_clight: unsupported string literal in expression at token %d" st.pos)
  | TSym "(" -> let e = parse_expr st in eat_sym st ")"; e
  | _ -> failwith (Printf.sprintf "parse_clight: unexpected token in expression at %d" st.pos)

let coerce_call_args st (fn_expr : cl_expr) (args : cl_expr list) : cl_expr list =
  let param_tys =
    match typeof_expr fn_expr with
    | TFunc (ps, _) | TPtr (TFunc (ps, _), _) -> ps
    | _ ->
      failwith (Printf.sprintf "parse_clight: call target is not a function or function pointer at token %d" st.pos)
  in
  let rec zip pts xs =
    match pts, xs with
    | pt :: pt_rest, x :: x_rest -> coerce_rhs_for_type pt x :: zip pt_rest x_rest
    | _, rest -> rest
  in
  zip param_tys args

(* ========================================================================= *)
(* Statements                                                                *)
(* ========================================================================= *)

let chunk_to_volatile_type = function
  | "int8signed" | "mint8signed" -> TInt (I8, Signed, true)
  | "int8unsigned" | "mint8unsigned" -> TInt (I8, Unsigned, true)
  | "int16signed" | "mint16signed" -> TInt (I16, Signed, true)
  | "int16unsigned" | "mint16unsigned" -> TInt (I16, Unsigned, true)
  | "int32" | "mint32" -> TInt (I32, Signed, true)
  | "int64" | "mint64" -> TLong (Signed, true)
  | "float32" | "mfloat32" -> TFloat (F32, true)
  | "float64" | "mfloat64" -> TFloat (F64, true)
  | "bool" -> TInt (IBool, Unsigned, true)
  | other -> failwith ("parse_clight: unsupported volatile memory chunk '" ^ other ^ "'")

let expect_volatile_chunk st =
  match next st with
  | TIdent s -> chunk_to_volatile_type s
  | _ -> failwith (Printf.sprintf "parse_clight: expected volatile memory chunk at token %d" st.pos)

let parse_call_args st : cl_expr list =
  eat_sym st "(";
  let args = ref [] in
  if not (is_sym st ")") then begin
    let more = ref true in
    while !more do
      args := parse_expr st :: !args;
      more := try_sym st ","
    done
  end;
  eat_sym st ")";
  List.rev !args

let seq_of_list = function
  | [] -> SSkip
  | [ s ] -> s
  | s :: rest -> List.fold_left (fun a b -> SSeq (a, b)) s rest

let consume_asm_stmt st =
  (* Consume optional volatile/goto qualifiers and balanced (...) of an inline asm stmt. *)
  while is_kw st "volatile" || is_kw st "__volatile__" || is_kw st "goto" do
    ignore (next st)
  done;
  eat_sym st "(";
  let depth = ref 1 in
  while !depth > 0 do
    match next st with
    | TSym "(" -> incr depth
    | TSym ")" -> decr depth
    | TEof -> failwith "parse_clight: unclosed asm statement"
    | _ -> ()
  done;
  st.asm_counter <- st.asm_counter + 1;
  SAsm st.asm_counter

let rec parse_block st : cl_stmt =
  eat_sym st "{";
  let stmts = ref [] in
  while not (is_sym st "}") && peek st <> TEof do
    stmts := parse_stmt st :: !stmts
  done;
  eat_sym st "}";
  seq_of_list (List.rev !stmts)

and parse_stmt st : cl_stmt =
  if is_sym st "{" then
    parse_block st
  else if try_sym st ";" then
    SSkip
  else if try_kw st "if" then begin
    eat_sym st "("; let c = parse_expr st in eat_sym st ")";
    let t = parse_stmt st in
    let e = if try_kw st "else" then parse_stmt st else SSkip in
    SIf (c, t, e)
  end else if try_kw st "for" then begin
    eat_sym st "(";
    let init_s = if is_sym st ";" then SSkip else parse_simple_stmt_list st in
    eat_sym st ";";
    let cond_opt =
      if is_sym st ";" then None
      else
        match parse_expr st with
        | EConstInt (z, _) when Z.equal z Z.one -> None
        | c -> Some c
    in
    eat_sym st ";";
    let incr_s = if is_sym st ")" then SSkip else parse_simple_stmt_list st in
    eat_sym st ")";
    let body_s = parse_stmt st in
    let full_body = match cond_opt with None -> body_s | Some c -> SSeq (SIf (c, SSkip, SBreak), body_s) in
    let lp = SLoop (full_body, incr_s) in
    if init_s = SSkip then lp else SSeq (init_s, lp)
  end else if try_kw st "while" then begin
    eat_sym st "("; let c = parse_expr st in eat_sym st ")";
    let body_s = parse_stmt st in
    let full_body =
      match c with
      | EConstInt (z, _) when Z.equal z Z.one -> body_s
      | _ -> SSeq (SIf (c, SSkip, SBreak), body_s)
    in
    SLoop (full_body, SSkip)
  end else if try_kw st "switch" then begin
    eat_sym st "(";
    let e0 = parse_expr st in
    let e = coerce_rhs_for_type (promote_int_type (typeof_expr e0)) e0 in
    eat_sym st ")";
    eat_sym st "{";
    let cases = ref [] in
    while not (is_sym st "}") && peek st <> TEof do
      let key =
        if try_kw st "case" then begin
          let v =
            match next st with
            | TIntLit (z, _, _) -> z
            | TSym "-" ->
              (match next st with
               | TIntLit (z, _, _) -> Z.neg z
               | _ -> failwith (Printf.sprintf "parse_clight: invalid negative case label at token %d" st.pos))
            | _ -> failwith (Printf.sprintf "parse_clight: expected integer case label at token %d" st.pos)
          in
          eat_sym st ":";
          Some v
        end else if try_kw st "default" then begin
          eat_sym st ":";
          None
        end else
          failwith (Printf.sprintf "parse_clight: expected case/default at token %d" st.pos)
      in
      let body = ref [] in
      while not (is_sym st "}") && not (is_kw st "case") && not (is_kw st "default") && peek st <> TEof do
        body := parse_stmt st :: !body
      done;
      cases := (key, seq_of_list (List.rev !body)) :: !cases
    done;
    eat_sym st "}";
    SSwitch (e, List.rev !cases)
  end else if try_kw st "break" then (eat_sym st ";"; SBreak)
  else if try_kw st "continue" then (eat_sym st ";"; SContinue)
  else if try_kw st "return" then begin
    if try_sym st ";" then SReturn None
    else begin
      let e = coerce_rhs_for_type st.cur_ret_ty (parse_expr st) in
      eat_sym st ";";
      SReturn (Some e)
    end
  end else if try_kw st "goto" then begin
    (match next st with
     | TIdent lbl when lbl <> "" -> ()
     | _ -> failwith (Printf.sprintf "parse_clight: expected label after goto at token %d" st.pos));
    eat_sym st ";";
    st.goto_counter <- st.goto_counter + 1;
    SGoto st.goto_counter
  end else if (match peek st, peek_at st 1 with TIdent _, TSym ":" -> true | _ -> false) then begin
    ignore (next st); eat_sym st ":"; parse_stmt st
  end else begin
    let s = parse_simple_stmt st in
    eat_sym st ";";
    s
  end

and parse_simple_stmt_list st : cl_stmt =
  let acc = ref [ parse_simple_stmt st ] in
  while try_sym st "," do acc := parse_simple_stmt st :: !acc done;
  seq_of_list (List.rev !acc)

and parse_simple_stmt st : cl_stmt =
  if try_kw st "builtin" then begin
    if try_kw st "volatile" then begin
      if try_kw st "store" then begin
        let vty = expect_volatile_chunk st in
        eat_sym st "("; let addr = parse_expr st in eat_sym st ",";
        let rhs = parse_expr st in eat_sym st ")";
        SVolatileStore (addr, rhs, vty)
      end else
        failwith (Printf.sprintf "parse_clight: unsupported/dropped volatile builtin at token %d" st.pos)
    end else if try_kw st "__builtin_asm" || is_kw st "asm" then begin
      ignore (try_kw st "asm");
      consume_asm_stmt st
    end else
      failwith (Printf.sprintf "parse_clight: unsupported/dropped builtin statement at token %d" st.pos)
  end else if try_kw st "asm" || try_kw st "__asm__" || try_kw st "__asm" then
    consume_asm_stmt st
  else
    match peek st, peek_at st 1 with
    | TTemp k, TSym "=" ->
      let tty =
        match Hashtbl.find_opt st.temps k with
        | Some t -> t
        | None -> failwith (Printf.sprintf "parse_clight: undeclared temporary '$%d' in assignment at token %d" k st.pos)
      in
      ignore (next st); eat_sym st "=";
      if try_kw st "builtin" then begin
        if try_kw st "volatile" && try_kw st "load" then begin
          let vty = expect_volatile_chunk st in
          eat_sym st "("; let addr = parse_expr st in eat_sym st ")";
          SVolatileLoad (k, addr, vty)
        end else if try_kw st "__builtin_asm" then
          consume_asm_stmt st
        else
          failwith (Printf.sprintf "parse_clight: unsupported/dropped builtin assignment at token %d" st.pos)
      end else begin
        let e = parse_expr st in
        if is_sym st "(" then
          SCall ((Some k, None), e, coerce_call_args st e (parse_call_args st))
        else begin
          let rhs = match e with
            | ECast (_, TInt (IBool, Unsigned, false)) -> e
            | _ -> coerce_rhs_for_type tty e
          in
          SSet (k, rhs)
        end
      end
    | _ ->
      let lhs = parse_expr st in
      if try_sym st "=" then begin
        let rhs = parse_expr st in
        if is_sym st "(" then begin
          let args = coerce_call_args st rhs (parse_call_args st) in
          let nm =
            match lhs with
            | EVar (s, _) -> s
            | _ -> failwith (Printf.sprintf "parse_clight: unsupported non-variable call-return target at token %d" st.pos)
          in
          SCall ((None, Some nm), rhs, args)
        end else
          SAssign (lhs, coerce_rhs_for_type (typeof_expr lhs) rhs)
      end else if is_sym st "(" then
        SCall ((None, None), lhs, coerce_call_args st lhs (parse_call_args st))
      else
        failwith (Printf.sprintf "parse_clight: unsupported/dropped statement at token %d" st.pos)

(* ========================================================================= *)
(* Top-level parsing (composites, globals, functions)                        *)
(* ========================================================================= *)

let coalesce_trailing_zero_inits (inits : cl_init list) : cl_init list =
  let zero_size = function
    | CI_Int8 z when Z.equal z Z.zero -> Some 1
    | CI_Int16 z when Z.equal z Z.zero -> Some 2
    | CI_Int32 z when Z.equal z Z.zero -> Some 4
    | CI_Int64 z when Z.equal z Z.zero -> Some 8
    | CI_Space n -> Some n
    | _ -> None
  in
  let rec strip_rev acc_zero = function
    | x :: tl ->
      (match zero_size x with
       | Some k -> strip_rev (acc_zero + k) tl
       | None -> (List.rev (x :: tl), acc_zero))
    | [] -> ([], acc_zero)
  in
  let (prefix, tz) = strip_rev 0 (List.rev inits) in
  if tz > 0 then prefix @ [ CI_Space tz ] else prefix

let rec parse_global_init st (ty : cl_type) : cl_init list =
  if try_sym st "{" then begin
    let items = ref [] in
    (match ty with
     | TArray (et, len, _) ->
       let n = checked_array_len len "array initializer" in
       let count = ref 0 in
       while not (is_sym st "}") && peek st <> TEof do
         items := !items @ parse_global_init st et;
         incr count;
         if not (try_sym st ",") && not (is_sym st "}") then
           failwith (Printf.sprintf "parse_clight: expected ',' or '}' in array initializer at token %d" st.pos)
       done;
       if n > 0 && !count > n then
         failwith (Printf.sprintf "parse_clight: excess elements in array initializer (%d > %d)" !count n);
       let esz = sizeof_cl st et in
       let rem_z = Z.mul (Z.of_int (n - !count)) (Z.of_int esz) in
       if Z.gt rem_z Z.zero then begin
         if not (Z.fits_int rem_z) then
           failwith "parse_clight: overflowing trailing space in array initializer";
         items := !items @ [ CI_Space (Z.to_int rem_z) ]
       end;
       items := coalesce_trailing_zero_inits !items
     | TStruct (nm, _) ->
       let comp =
         match Hashtbl.find_opt st.comps nm with
         | Some c when c.cc_is_struct -> c
         | Some _ -> failwith (Printf.sprintf "parse_clight: composite '%s' is a union, expected struct in initializer" nm)
         | None -> failwith (Printf.sprintf "parse_clight: initializer for undefined struct '%s'" nm)
       in
       List.iter (fun f ->
         if not (is_sym st "}") then begin
           items := !items @ parse_global_init st f.cf_type;
           if not (try_sym st ",") && not (is_sym st "}") then
             failwith (Printf.sprintf "parse_clight: expected ',' or '}' in struct initializer at token %d" st.pos)
         end else
           items := !items @ [ CI_Space (sizeof_cl st f.cf_type) ]
       ) comp.cc_fields;
       if not (is_sym st "}") then
         failwith (Printf.sprintf "parse_clight: excess tokens in struct '%s' initializer at token %d" nm st.pos)
     | _ ->
       failwith (Printf.sprintf "parse_clight: unsupported braced global initializer at token %d" st.pos));
    eat_sym st "}";
    !items
  end else begin
    let rec strip_cast = function ECast (inner, _) -> strip_cast inner | e -> e in
    let e = strip_cast (coerce_rhs_for_type ty (parse_expr st)) in
    match ty, e with
    | TInt ((I8 | IBool), _, _), (EConstInt (z, _) | EConstLong (z, _)) -> [ CI_Int8 z ]
    | TInt (I16, _, _), (EConstInt (z, _) | EConstLong (z, _)) -> [ CI_Int16 z ]
    | TInt (I32, _, _), (EConstInt (z, _) | EConstLong (z, _)) -> [ CI_Int32 z ]
    | TLong _, (EConstLong (z, _) | EConstInt (z, _)) -> [ CI_Int64 z ]
    | TFloat (F32, _), EConstFloat32 (b, _) -> [ CI_Float32 b ]
    | TFloat (F64, _), EConstFloat64 (b, _) -> [ CI_Float64 b ]
    | TPtr _, EAddrof (EVar (nm, _), _)
    | TPtr _, EVar (nm, TArray _) -> [ CI_Addrof (nm, 0) ]
    | TPtr _, (EConstInt (z, _) | EConstLong (z, _)) when Z.equal z Z.zero ->
      [ CI_Space (sizeof_cl st ty) ]
    | _ -> failwith (Printf.sprintf "parse_clight: unsupported scalar global initializer at token %d" st.pos)
  end

let parse_struct_def st (is_struct : bool) (cname : string) (pre_packed : bool) (pre_align : int option) =
  if cname = "" then failwith "parse_clight: empty struct/union name";
  eat_sym st "{";
  let raw_fields = ref [] in
  while not (is_sym st "}") && peek st <> TEof do
    let (bt, _, _, _) = parse_base_type st in
    let (fnm, _, fty, _) = parse_declarator st bt in
    let is_bf =
      if try_sym st ":" then begin
        (match next st with
         | TIntLit (z, _, _) when Z.geq z Z.zero && Z.fits_int z -> ()
         | _ -> failwith (Printf.sprintf "parse_clight: invalid bitfield width at token %d" st.pos));
        true
      end else false
    in
    ignore (parse_attributes st);
    eat_sym st ";";
    let fname =
      match fnm with
      | Some s when s <> "" -> s
      | _ when is_bf -> ""
      | _ -> failwith (Printf.sprintf "parse_clight: unnamed field in composite '%s'" cname)
    in
    raw_fields := (fname, fty, is_bf) :: !raw_fields
  done;
  eat_sym st "}";
  let (post_packed, post_align) = parse_attributes st in
  eat_sym st ";";
  let packed = pre_packed || post_packed in
  let explicit_align = match post_align with Some _ as a -> a | None -> pre_align in
  let cur_off = ref 0 and max_align = ref 1 and max_size = ref 0 in
  let fields =
    List.map (fun (fname, fty, is_bf) ->
      let fa = if packed then 1 else alignof_cl st fty in
      let fs = sizeof_cl st fty in
      if fa > !max_align then max_align := fa;
      let off =
        if is_struct then begin
          let o = align_up !cur_off fa in
          let next_off = Z.add (Z.of_int o) (Z.of_int fs) in
          if not (Z.fits_int next_off) then
            failwith (Printf.sprintf "parse_clight: struct '%s' layout size overflow" cname);
          cur_off := Z.to_int next_off;
          o
        end else begin
          if fs > !max_size then max_size := fs;
          0
        end
      in
      { cf_name = fname; cf_type = fty; cf_offset = off; cf_is_bitfield = is_bf }
    ) (List.rev !raw_fields)
  in
  (match explicit_align with Some a when a > !max_align -> max_align := a | _ -> ());
  let total_sz = align_up (if is_struct then !cur_off else !max_size) !max_align in
  let comp = {
    cc_name = cname; cc_is_struct = is_struct; cc_packed = packed;
    cc_sizeof = total_sz; cc_alignof = !max_align; cc_fields = fields;
  } in
  Hashtbl.replace st.comps cname comp;
  st.comp_order := comp :: !(st.comp_order)

let parse_function_body st (fn_name : string) (ret_ty : cl_type) (params : (string * cl_type) list) =
  if fn_name = "" then failwith "parse_clight: empty function name";
  eat_sym st "{";
  st.vars <- Hashtbl.create 32;
  st.temps <- Hashtbl.create 32;
  st.cur_ret_ty <- ret_ty;
  List.iter (fun (nm, ty) -> Hashtbl.replace st.vars nm ty) params;
  let locals = ref [] and temps = ref [] in
  while is_type_start st do
    let (bt, _, _, _) = parse_base_type st in
    let (nm_opt, tmp_opt, full_ty, _) = parse_declarator st bt in
    ignore (parse_attributes st);
    eat_sym st ";";
    match nm_opt, tmp_opt with
    | _, Some k ->
      Hashtbl.replace st.temps k full_ty;
      temps := (k, full_ty) :: !temps
    | Some nm, None when nm <> "" ->
      Hashtbl.replace st.vars nm full_ty;
      locals := (nm, full_ty) :: !locals
    | _ ->
      failwith (Printf.sprintf "parse_clight: malformed/unnamed local declaration in '%s' at token %d" fn_name st.pos)
  done;
  let stmts = ref [] in
  while not (is_sym st "}") && peek st <> TEof do
    stmts := parse_stmt st :: !stmts
  done;
  eat_sym st "}";
  st.fn_list := {
    fn_name; fn_return = ret_ty; fn_params = params;
    fn_vars = List.rev !locals; fn_temps = List.rev !temps;
    fn_body = seq_of_list (List.rev !stmts);
  } :: !(st.fn_list)

let is_compcert_builtin_name nm =
  String.starts_with ~prefix:"__compcert_" nm ||
  String.starts_with ~prefix:"__builtin_" nm

let try_parse_toplevel_struct st : bool =
  if not (is_kw st "struct" || is_kw st "union") then false
  else
    let saved = st.pos in
    let is_s = is_kw st "struct" in
    ignore (next st);
    let (pre_packed, pre_align) = parse_attributes st in
    match peek st with
    | TIdent cname ->
      ignore (next st);
      let (p2, a2) = parse_attributes st in
      let packed = pre_packed || p2 in
      let align = match a2 with Some _ -> a2 | None -> pre_align in
      if try_sym st ";" then true
      else if is_sym st "{" then (parse_struct_def st is_s cname packed align; true)
      else (st.pos <- saved; false)
    | _ -> st.pos <- saved; false

let verify_prog_completeness st (prog : cl_prog) : unit =
  if peek st <> TEof || st.pos <> Array.length st.toks - 1 then
    failwith (Printf.sprintf "parse_clight: trailing unparsed tokens at %d" st.pos);
  List.iter (fun c ->
    if c.cc_name = "" || c.cc_alignof < 1 || c.cc_sizeof < 0 then
      failwith (Printf.sprintf "parse_clight: invalid composite descriptor '%s'" c.cc_name)
  ) prog.pr_composites;
  List.iter (fun g ->
    if g.cg_name = "" then failwith "parse_clight: global variable with empty name"
  ) prog.pr_globals;
  List.iter (fun f ->
    if f.fn_name = "" then failwith "parse_clight: function with empty name"
  ) prog.pr_functions;
  List.iter (fun ex ->
    if ex.ce_name = "" then failwith "parse_clight: extern declaration with empty name"
  ) prog.pr_externs

let parse_file ?(ptr64 = true) ?(char_signed = true) (src : string) : cl_prog =
  let toks = tokenize src in
  check_balanced_delimiters toks;
  let st = {
    toks; pos = 0; ptr64; char_signed;
    comps = Hashtbl.create 16; comp_order = ref [];
    globals = Hashtbl.create 32; global_list = ref [];
    fn_sigs = Hashtbl.create 32; fn_list = ref [];
    extern_list = ref []; vars = Hashtbl.create 16; temps = Hashtbl.create 16;
    cur_ret_ty = TVoid; asm_counter = 0; goto_counter = 0;
  } in
  while peek st <> TEof do
    if try_sym st ";" then ()
    else if try_parse_toplevel_struct st then ()
    else begin
      let (bt, is_ext, is_const, _) = parse_base_type st in
      let (nm_opt, _, full_ty, params_opt) = parse_declarator st bt in
      let nm =
        match nm_opt with
        | Some s when s <> "" -> s
        | _ -> failwith (Printf.sprintf "parse_clight: unnamed top-level declaration at token %d" st.pos)
      in
      ignore (parse_attributes st);
      match params_opt with
      | Some params ->
        let ret_ty =
          match full_ty with
          | TFunc (_, r) -> r
          | _ -> failwith (Printf.sprintf "parse_clight: expected function type for '%s' at token %d" nm st.pos)
        in
        Hashtbl.replace st.fn_sigs nm full_ty;
        if is_sym st "{" then
          parse_function_body st nm ret_ty params
        else begin
          eat_sym st ";";
          if not (is_compcert_builtin_name nm) then
            st.extern_list := {
              ce_name = nm; ce_is_func = true; ce_type = full_ty;
              ce_readonly = false; ce_volatile = false;
            } :: !(st.extern_list)
        end
      | None ->
        if is_ext || is_compcert_builtin_name nm then begin
          eat_sym st ";";
          if is_ext && not (is_compcert_builtin_name nm) then begin
            Hashtbl.replace st.globals nm full_ty;
            st.extern_list := {
              ce_name = nm; ce_is_func = false; ce_type = full_ty;
              ce_readonly = is_const; ce_volatile = is_volatile_ty full_ty;
            } :: !(st.extern_list)
          end
        end else begin
          Hashtbl.replace st.globals nm full_ty;
          let init =
            if try_sym st "=" then parse_global_init st full_ty
            else [ CI_Space (sizeof_cl st full_ty) ]
          in
          eat_sym st ";";
          st.global_list := {
            cg_name = nm; cg_type = full_ty; cg_readonly = is_const;
            cg_volatile = is_volatile_ty full_ty; cg_init = init;
          } :: !(st.global_list)
        end
    end
  done;
  let defined_names = Hashtbl.create 32 in
  List.iter (fun f -> Hashtbl.replace defined_names f.fn_name ()) !(st.fn_list);
  List.iter (fun g -> Hashtbl.replace defined_names g.cg_name ()) !(st.global_list);
  let seen_ext = Hashtbl.create 16 in
  let externs =
    List.filter (fun ex ->
      if Hashtbl.mem defined_names ex.ce_name || Hashtbl.mem seen_ext ex.ce_name then false
      else (Hashtbl.replace seen_ext ex.ce_name (); true)
    ) (List.rev !(st.extern_list))
  in
  let prog = {
    pr_composites = List.rev !(st.comp_order);
    pr_globals = List.rev !(st.global_list);
    pr_functions = List.rev !(st.fn_list);
    pr_externs = externs;
  } in
  verify_prog_completeness st prog;
  prog
