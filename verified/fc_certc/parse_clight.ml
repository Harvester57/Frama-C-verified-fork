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
  | TFunc of cl_type list * cl_type * bool

type cl_field = {
  cf_name : string;
  cf_type : cl_type;
  cf_offset : int;
  cf_is_bitfield : bool;
  cf_bf_width : int;
  cf_bf_bit_offset : int;
  cf_bf_padding : bool;
  cf_alignas : int option;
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
  | CI_Addrof of string * Z.t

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
  | SLabel of string * cl_stmt
  | SGoto of string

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
  | TSkip of int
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

let is_octal c = c >= '0' && c <= '7'

let hex_val c =
  if c >= '0' && c <= '9' then Char.code c - Char.code '0'
  else if c >= 'a' && c <= 'f' then 10 + Char.code c - Char.code 'a'
  else 10 + Char.code c - Char.code 'A'

let decode_escape (src : string) (i : int ref) (n : int) (ctx : string) : char =
  if !i >= n then failwith ("parse_clight: unclosed escape in " ^ ctx);
  let c = src.[!i] in
  incr i;
  match c with
  | 'n' -> '\n'
  | 't' -> '\t'
  | 'r' -> '\r'
  | '\\' -> '\\'
  | '"' -> '"'
  | '\'' -> '\''
  | '?' -> '?'
  | 'a' -> '\007'
  | 'b' -> '\008'
  | 'f' -> '\012'
  | 'v' -> '\011'
  | 'x' ->
    let v = ref 0 and cnt = ref 0 in
    while !i < n && is_hex src.[!i] do
      v := !v * 16 + hex_val src.[!i];
      incr i;
      incr cnt;
      if !v > 255 then failwith ("parse_clight: hex escape out of byte range in " ^ ctx)
    done;
    if !cnt = 0 then failwith ("parse_clight: empty hex escape in " ^ ctx);
    Char.chr !v
  | d when is_octal d ->
    let v = ref (Char.code d - Char.code '0') in
    let cnt = ref 1 in
    while !cnt < 3 && !i < n && is_octal src.[!i] do
      v := !v * 8 + (Char.code src.[!i] - Char.code '0');
      incr i;
      incr cnt
    done;
    if !v > 255 then failwith ("parse_clight: octal escape out of byte range in " ^ ctx);
    Char.chr !v
  | other ->
    failwith (Printf.sprintf "parse_clight: unknown escape '\\%c' in %s" other ctx)

let parse_skip_comment (body : string) : int option =
  let s = String.trim body in
  if String.starts_with ~prefix:"skip" s && String.length s > 4 && (s.[4] = ' ' || s.[4] = '\t') then begin
    let rest = String.trim (String.sub s 4 (String.length s - 4)) in
    if rest <> "" && String.for_all is_digit rest then
      (try Some (int_of_string rest) with Failure _ -> None)
    else None
  end else None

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
      let start = !i in
      while !i + 1 < n && not (src.[!i] = '*' && src.[!i + 1] = '/') do incr i done;
      if !i + 1 >= n then failwith "parse_clight: unclosed block comment";
      let body = String.sub src start (!i - start) in
      i := !i + 2;
      (match parse_skip_comment body with
       | Some k -> emit (TSkip k)
       | None -> ())
    end else if c = '#' then begin
      while !i < n && src.[!i] <> '\n' do incr i done
    end else if (c = 'L' || c = 'u' || c = 'U') && !i + 1 < n && src.[!i + 1] = '"' then begin
      failwith "parse_clight: unsupported string literal (wide string)"
    end else if (c = 'L' || c = 'u' || c = 'U') && !i + 1 < n && src.[!i + 1] = '\'' then begin
      failwith "parse_clight: unsupported wide char literal"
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
          Buffer.add_char buf (decode_escape src i n "string literal")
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
          decode_escape src i n "char literal"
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

(* Strict attribute parser: tracks packed/aligned on composites, permits known
   benign non-ABI GCC/C11 attributes, and rejects ABI/layout/aliasing/unknown
   attributes fail-closed. *)
let parse_attributes st : bool * int option =
  let packed = ref false in
  let aligned = ref None in
  let is_benign = function
    | "unused" | "__unused__" | "noreturn" | "__noreturn__"
    | "const" | "__const__" | "pure" | "__pure__"
    | "always_inline" | "__always_inline__" | "noinline" | "__noinline__"
    | "malloc" | "__malloc__" | "nonnull" | "__nonnull__"
    | "format" | "__format__" | "format_arg" | "__format_arg__"
    | "deprecated" | "__deprecated__"
    | "cold" | "__cold__" | "hot" | "__hot__"
    | "warn_unused_result" | "__warn_unused_result__"
    | "artificial" | "__artificial__" | "leaf" | "__leaf__"
    | "nothrow" | "__nothrow__" | "returns_nonnull" | "__returns_nonnull__"
    | "fallthrough" | "__fallthrough__" | "gnu_inline" | "__gnu_inline__"
    | "used" | "__used__" | "returns_twice" | "__returns_twice__"
    | "alloc_size" | "__alloc_size__" | "access" | "__access__"
    | "sentinel" | "__sentinel__" | "flatten" | "__flatten__" -> true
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

let reject_non_comp_layout_attrs (ctx : string) (packed, aligned) =
  if packed then failwith ("parse_clight: unsupported attribute 'packed' on " ^ ctx);
  if aligned <> None then failwith ("parse_clight: unsupported attribute 'aligned' on " ^ ctx)

let parse_base_type st : cl_type * bool * bool * bool =
  let is_extern = ref false and is_const = ref false and is_vol = ref false and is_reg = ref false in
  let signed_opt = ref None and long_cnt = ref 0 and saw_any = ref false in
  let kind = ref `None in
  let cont = ref true in
  while !cont do
    if is_kw st "__attribute__" || is_kw st "__attribute" then begin
      reject_non_comp_layout_attrs "declaration" (parse_attributes st);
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

let rec parse_param_list st : (string * cl_type) list * bool =
  let params = ref [] in
  let is_vararg = ref false in
  if not (is_sym st ")") then begin
    if is_kw st "void" && peek_at st 1 = TSym ")" then
      ignore (next st)
    else begin
      let more = ref true in
      while !more do
        if try_sym st "..." then begin
          is_vararg := true;
          more := false
        end else begin
          let (bt, _, _, _) = parse_base_type st in
          let (pnm, _, pty, _) = parse_declarator st bt in
          let pty' =
            match pty with
            | TArray (et, _, v) -> TPtr (et, v)
            | TFunc _ as ft -> TPtr (ft, false)
            | other -> other
          in
          params := (Option.value ~default:"" pnm, pty') :: !params;
          more := try_sym st ","
        end
      done
    end
  end;
  (List.rev !params, !is_vararg)

and parse_declarator_core st : string option * int option * (cl_type -> cl_type) * bool * ((string * cl_type) list * bool) option * bool option =
  let rec parse_ptrs acc added last_const =
    if try_sym st "*" then begin
      let pv = ref false and pc = ref false in
      let rec eat_q () =
        if is_kw st "__attribute__" || is_kw st "__attribute" then begin
          reject_non_comp_layout_attrs "pointer" (parse_attributes st);
          eat_q ()
        end else
          match peek st with
          | TIdent "const" -> ignore (next st); pc := true; eat_q ()
          | TIdent ("restrict" | "__restrict") -> ignore (next st); eat_q ()
          | TIdent "volatile" -> ignore (next st); pv := true; eat_q ()
          | _ -> ()
      in
      eat_q ();
      parse_ptrs (fun t -> TPtr (acc t, !pv)) true (Some !pc)
    end else (acc, added, last_const)
  in
  let (ptr_wrap, ptr_added, ptr_const) = parse_ptrs (fun t -> t) false None in
  let is_grouped_decl () =
    if not (is_sym st "(") then false
    else
      let saved = st.pos in
      st.pos <- st.pos + 1;
      let is_param_or_empty = is_sym st ")" || is_type_start st || is_sym st "..." in
      st.pos <- saved;
      not is_param_or_empty
  in
  let (nm_opt, tmp_opt, inner_wrap, inner_has_layer, inner_params, inner_const) =
    if is_grouped_decl () then begin
      eat_sym st "(";
      let res = parse_declarator_core st in
      eat_sym st ")";
      res
    end else
      match peek st with
      | TIdent s -> ignore (next st); (Some s, None, (fun t -> t), false, None, None)
      | TTemp k -> ignore (next st); (None, Some k, (fun t -> t), false, None, None)
      | _ -> (None, None, (fun t -> t), false, None, None)
  in
  let rec parse_suffixes () =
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
      let (rest_wrap, _, _) = parse_suffixes () in
      ((fun t -> TArray (rest_wrap t, len, false)), true, None)
    end else if try_sym st "(" then begin
      let (ps, is_va) = parse_param_list st in
      eat_sym st ")";
      let (rest_wrap, _, _) = parse_suffixes () in
      ((fun t -> TFunc (List.map snd ps, rest_wrap t, is_va)), true, Some (ps, is_va))
    end else
      ((fun t -> t), false, None)
  in
  let (suf_wrap, suf_added, suf_params) = parse_suffixes () in
  let full_wrap base = inner_wrap (suf_wrap (ptr_wrap base)) in
  let top_params = if inner_has_layer then inner_params else suf_params in
  let has_layer = inner_has_layer || ptr_added || suf_added in
  let outer_const = match inner_const with Some _ -> inner_const | None -> ptr_const in
  (nm_opt, tmp_opt, full_wrap, has_layer, top_params, outer_const)

and parse_declarator_with_const st base_ty =
  let (nm_opt, tmp_opt, wrap, _, params_opt, outer_const) = parse_declarator_core st in
  (nm_opt, tmp_opt, wrap base_ty, params_opt, outer_const)

and parse_declarator st base_ty =
  let (nm_opt, tmp_opt, full_ty, params_opt, _) = parse_declarator_with_const st base_ty in
  (nm_opt, tmp_opt, full_ty, params_opt)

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

let set_volatile_cl = function
  | TInt (sz, sg, _) -> TInt (sz, sg, true)
  | TLong (sg, _) -> TLong (sg, true)
  | TFloat (fsz, _) -> TFloat (fsz, true)
  | TPtr (t, _) -> TPtr (t, true)
  | TArray (t, n, _) -> TArray (t, n, true)
  | TStruct (nm, _) -> TStruct (nm, true)
  | TUnion (nm, _) -> TUnion (nm, true)
  | (TVoid | TFunc _) as t -> t

let cl_bitsize_intsize = function
  | I8 -> 8 | I16 -> 16 | I32 -> 32 | IBool -> 1

let cl_carrier_bits_intsize = function
  | I8 | IBool -> 8 | I16 -> 16 | I32 -> 32

let bitfield_member_type (f : cl_field) (base_vol : bool) : cl_type =
  let raw_ty = if base_vol then set_volatile_cl f.cf_type else f.cf_type in
  if not f.cf_is_bitfield || f.cf_bf_padding then raw_ty
  else
    match raw_ty with
    | TInt (sz, sg, v) ->
      (* Matches CompCert 3.18 Ctypes.type_member / bmember_type *)
      let eff_sg = if f.cf_bf_width < cl_bitsize_intsize sz then Signed else sg in
      TInt (sz, eff_sg, v)
    | other -> other

let lookup_field_type st base_ty fname =
  match base_ty with
  | TStruct (cn, base_vol) | TUnion (cn, base_vol) ->
    (match Hashtbl.find_opt st.comps cn with
     | Some comp ->
       (match List.find_opt (fun f -> f.cf_name = fname && not f.cf_bf_padding) comp.cc_fields with
        | Some f -> bitfield_member_type f base_vol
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

let strip_volatile_cl = function
  | TInt (sz, sg, _) -> TInt (sz, sg, false)
  | TLong (sg, _) -> TLong (sg, false)
  | TFloat (fsz, _) -> TFloat (fsz, false)
  | TPtr (t, _) -> TPtr (t, false)
  | TArray (t, n, _) -> TArray (t, n, false)
  | TStruct (nm, _) -> TStruct (nm, false)
  | TUnion (nm, _) -> TUnion (nm, false)
  | (TVoid | TFunc _) as t -> t

let coerce_rhs_for_type (dst_ty : cl_type) (e : cl_expr) : cl_expr =
  let src_ty = typeof_expr e in
  if src_ty = dst_ty || strip_volatile_cl src_ty = strip_volatile_cl dst_ty then e
  else
    match dst_ty, e with
    | TInt ((I8 | I16 | I32 as sz), sg, false), EConstInt (z, c_ty)
      when int_in_range_of_cl_type z c_ty && int_in_range_of_cl_type z dst_ty ->
      EConstInt (z, TInt (sz, sg, false))
    | TLong (sg, false), EConstInt (z, c_ty)
      when int_in_range_of_cl_type z c_ty && int_in_range_of_cl_type z dst_ty ->
      EConstLong (z, TLong (sg, false))
    | TFloat (fsz, _), (EConstInt (z, _) | EConstLong (z, _)) -> float_const_of_int (fsz = F32) false z
    | TFloat (fsz, _), EUnop (UNeg, (EConstInt (z, _) | EConstLong (z, _)), _) -> float_const_of_int (fsz = F32) true z
    | (TInt (_, _, false) | TLong (_, false)), _ when is_scalar_arith_type src_ty -> ECast (e, dst_ty)
    | TPtr (_, false), EConstInt (z, _) when Z.equal z Z.zero -> ECast (e, dst_ty)
    | TPtr (TVoid, false), _ ->
      (match src_ty with TPtr _ | TArray _ -> ECast (e, dst_ty) | _ -> e)
    | TPtr (_, false), ECast (inner, TPtr (TVoid, false)) ->
      (match inner, typeof_expr inner with
       | EConstInt (z, _), _ when Z.equal z Z.zero -> ECast (inner, dst_ty)
       | _, (TPtr _ | TArray _) -> if typeof_expr inner = dst_ty then inner else ECast (inner, dst_ty)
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
      | TFunc _ as ft -> ft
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
  end else if try_sym st "--" then begin
    let e = parse_unary st in
    let t = typeof_expr e in
    EUnop (UNeg, EUnop (UNeg, e, t), t)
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
        | TPtr (et, _) -> et
        | TArray (et, _, base_vol) -> if base_vol then set_volatile_cl et else et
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
  let param_tys, _is_va =
    match typeof_expr fn_expr with
    | TFunc (ps, _, is_va) | TPtr (TFunc (ps, _, is_va), _) -> (ps, is_va)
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
  | "int8s" | "int8signed" | "mint8signed" -> TInt (I8, Signed, true)
  | "int8u" | "int8unsigned" | "mint8unsigned" -> TInt (I8, Unsigned, true)
  | "int16s" | "int16signed" | "mint16signed" -> TInt (I16, Signed, true)
  | "int16u" | "int16unsigned" | "mint16unsigned" -> TInt (I16, Unsigned, true)
  | "int32" | "mint32" -> TInt (I32, Signed, true)
  | "int64" | "mint64" -> TLong (Signed, true)
  | "float32" | "mfloat32" -> TFloat (F32, true)
  | "float64" | "mfloat64" -> TFloat (F64, true)
  | "bool" -> TInt (IBool, Unsigned, true)
  | other -> failwith ("parse_clight: unsupported volatile memory chunk '" ^ other ^ "'")

let refine_volatile_type st (chunk_ty : cl_type) (addr : cl_expr) : cl_type =
  match chunk_ty, typeof_expr addr with
  | TInt (I32, _, true), (TPtr (TInt (I32, sg, _), _) | TArray (TInt (I32, sg, _), _, _)) ->
    TInt (I32, sg, true)
  | TInt (I32, _, true), TPtr (TPtr (et, _), _) when not st.ptr64 ->
    TPtr (et, true)
  | TLong (_, true), (TPtr (TLong (sg, _), _) | TArray (TLong (sg, _), _, _)) ->
    TLong (sg, true)
  | TLong (_, true), TPtr (TPtr (et, _), _) when st.ptr64 ->
    TPtr (et, true)
  | _ -> chunk_ty

let rec stmt_has_unescaped_loop_ctrl = function
  | SBreak | SContinue -> true
  | SSeq (a, b) | SIf (_, a, b) -> stmt_has_unescaped_loop_ctrl a || stmt_has_unescaped_loop_ctrl b
  | SLabel (_, s) -> stmt_has_unescaped_loop_ctrl s
  | SLoop _ | SSwitch _ -> false
  | SSkip | SAssign _ | SSet _ | SCall _ | SVolatileLoad _ | SVolatileStore _
  | SReturn _ | SAsm _ | SGoto _ -> false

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
    let lp =
      match cond_opt, incr_s with
      | None, SBreak when not (stmt_has_unescaped_loop_ctrl body_s) -> body_s
      | None, _ -> SLoop (body_s, incr_s)
      | Some c, _ -> SLoop (SSeq (SIf (c, SSkip, SBreak), body_s), incr_s)
    in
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
          let v_norm =
            match typeof_expr e with
            | TInt ((I8 | I16 | I32), Signed, _)
              when Z.geq v (Z.shift_left Z.one 31) && Z.lt v (Z.shift_left Z.one 32) ->
              Z.sub v (Z.shift_left Z.one 32)
            | _ -> v
          in
          eat_sym st ":";
          Some v_norm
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
    let lbl =
      match next st with
      | TIdent lbl when lbl <> "" -> lbl
      | _ -> failwith (Printf.sprintf "parse_clight: expected label after goto at token %d" st.pos)
    in
    eat_sym st ";";
    SGoto lbl
  end else if (match peek st, peek_at st 1 with
               | TIdent lbl, TSym ":" when lbl <> "" && lbl <> "case" && lbl <> "default" -> true
               | _ -> false) then begin
    let lbl =
      match next st with
      | TIdent s -> s
      | _ -> failwith (Printf.sprintf "parse_clight: expected label name at token %d" st.pos)
    in
    eat_sym st ":";
    let body =
      if is_sym st "}" || is_kw st "case" || is_kw st "default" then SSkip
      else parse_stmt st
    in
    SLabel (lbl, body)
  end else begin
    let s = parse_simple_stmt st in
    eat_sym st ";";
    s
  end

and parse_simple_stmt_item st : cl_stmt =
  if is_sym st "(" && peek_at st 1 = TSym "{" then begin
    eat_sym st "(";
    let b = parse_block st in
    eat_sym st ")";
    b
  end else begin
    let s = parse_simple_stmt st in
    (* CompCert -dclight prints a trailing ';' after volatile builtins inside for clauses. *)
    (match s with
     | SVolatileLoad _ | SVolatileStore _ -> ignore (try_sym st ";")
     | _ -> ());
    s
  end

and parse_simple_stmt_list st : cl_stmt =
  let acc = ref [ parse_simple_stmt_item st ] in
  while try_sym st "," do acc := parse_simple_stmt_item st :: !acc done;
  seq_of_list (List.rev !acc)

and parse_simple_stmt st : cl_stmt =
  if try_kw st "builtin" then begin
    if try_kw st "volatile" then begin
      if try_kw st "store" then begin
        let chunk_ty = expect_volatile_chunk st in
        eat_sym st "("; let addr = parse_expr st in eat_sym st ",";
        let rhs = parse_expr st in eat_sym st ")";
        let vty = refine_volatile_type st chunk_ty addr in
        SVolatileStore (addr, coerce_rhs_for_type (strip_volatile_cl vty) rhs, vty)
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
          let chunk_ty = expect_volatile_chunk st in
          eat_sym st "("; let addr = parse_expr st in eat_sym st ")";
          let vty = refine_volatile_type st chunk_ty addr in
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
        match lhs with
        | ECast (EConstInt _, TVoid) -> SSkip
        | _ -> failwith (Printf.sprintf "parse_clight: unsupported/dropped statement at token %d" st.pos)

(* ========================================================================= *)
(* Top-level parsing (composites, globals, functions)                        *)
(* ========================================================================= *)

let coalesce_spaces_cl (inits : cl_init list) : cl_init list =
  let rec go acc = function
    | [] -> List.rev acc
    | CI_Space 0 :: tl -> go acc tl
    | CI_Space n2 :: tl ->
      (match acc with
       | CI_Space n1 :: rest -> go (CI_Space (n1 + n2) :: rest) tl
       | _ -> go (CI_Space n2 :: acc) tl)
    | x :: tl -> go (x :: acc) tl
  in
  go [] inits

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
  if tz > 0 then coalesce_spaces_cl (prefix @ [ CI_Space tz ]) else coalesce_spaces_cl prefix

let rec extract_addrof_offset st (e : cl_expr) : (string * Z.t) option =
  match e with
  | ECast (inner, _) -> extract_addrof_offset st inner
  | EAddrof (EVar (nm, _), _) -> Some (nm, Z.zero)
  | EVar (nm, (TArray _ | TFunc _)) -> Some (nm, Z.zero)
  | EAddrof (EDeref (ptr_e, _), _) -> extract_addrof_offset st ptr_e
  | EAddrof (EField (base_e, fname, _), _) ->
    (match extract_addrof_offset st (EAddrof (base_e, TPtr (typeof_expr base_e, false))), typeof_expr base_e with
     | Some (nm, base_ofs), (TStruct (cn, _) | TUnion (cn, _)) ->
       (match Hashtbl.find_opt st.comps cn with
        | Some comp ->
          (match List.find_opt (fun f -> f.cf_name = fname) comp.cc_fields with
           | Some f -> Some (nm, Z.add base_ofs (Z.of_int f.cf_offset))
           | None -> None)
        | None -> None)
     | _ -> None)
  | EBinop ((BAdd | BSub as op), base_e, idx_e, _) ->
    let idx_opt =
      match idx_e with
      | EConstInt (k, _) | EConstLong (k, _) -> Some k
      | EUnop (UNeg, (EConstInt (k, _) | EConstLong (k, _)), _) -> Some (Z.neg k)
      | _ -> None
    in
    (match extract_addrof_offset st base_e, idx_opt with
     | Some (nm, base_ofs), Some k ->
       let step =
         match typeof_expr base_e with
         | TPtr (et, _) | TArray (et, _, _) -> Z.of_int (sizeof_cl st et)
         | _ -> Z.one
       in
       let delta = Z.mul k step in
       Some (nm, if op = BAdd then Z.add base_ofs delta else Z.sub base_ofs delta)
     | _ -> None)
  | _ -> None

let parse_strlit_global_init (ty : cl_type) (s : string) : cl_init list =
  match ty with
  | TArray (TInt (I8, sg, false), len_z, false) ->
    let len = checked_array_len len_z "string literal global initializer" in
    let slen = String.length s in
    if len < slen + 1 then
      failwith (Printf.sprintf "parse_clight: string literal length %d + NUL exceeds array length %d" slen len);
    let bytes =
      List.init slen (fun i ->
        let c = Char.code s.[i] in
        CI_Int8 (Z.of_int (if sg = Signed && c >= 128 then c - 256 else c))
      )
      @ [ CI_Int8 Z.zero ]
    in
    if len > slen + 1 then bytes @ [ CI_Space (len - slen - 1) ] else bytes
  | _ ->
    failwith "parse_clight: unsupported string literal initializer for non-char-array global"

let normalize_init_int_for_type (ty : cl_type) (z : Z.t) : Z.t =
  (* CompCert PrintClight prints Init_int8/16/32/64 via signed decimal even for
     unsigned C element types; recover the exact modular 2's-complement value. *)
  match ty with
  | TInt (I8, Unsigned, _) when Z.lt z Z.zero && Z.geq z z_min_i8 -> Z.add z (Z.of_int 256)
  | TInt (I8, Signed, _) when Z.gt z z_max_i8 && Z.leq z z_max_u8 -> Z.sub z (Z.of_int 256)
  | TInt (I16, Unsigned, _) when Z.lt z Z.zero && Z.geq z z_min_i16 -> Z.add z (Z.of_int 65536)
  | TInt (I16, Signed, _) when Z.gt z z_max_i16 && Z.leq z z_max_u16 -> Z.sub z (Z.of_int 65536)
  | TInt (I32, Unsigned, _) when Z.lt z Z.zero && Z.geq z z_min_i32 -> Z.add z (Z.shift_left Z.one 32)
  | TInt (I32, Signed, _) when Z.gt z z_max_i32 && Z.leq z z_max_u32 -> Z.sub z (Z.shift_left Z.one 32)
  | TLong (Unsigned, _) when Z.lt z Z.zero && Z.geq z z_min_i64 -> Z.add z (Z.shift_left Z.one 64)
  | TLong (Signed, _) when Z.gt z z_max_i64 && Z.leq z z_max_u64 -> Z.sub z (Z.shift_left Z.one 64)
  | _ -> z

let parse_scalar_global_init st (ty : cl_type) : cl_init list =
  match ty, peek st, peek_at st 1 with
  | TFloat (F32, _), TFloatLit (raw, _), _ ->
    ignore (next st);
    [ CI_Float32 (float32_bits_of_string raw) ]
  | TFloat (F32, _), TSym "-", TFloatLit (raw, _) ->
    ignore (next st); ignore (next st);
    [ CI_Float32 (float32_bits_of_string ("-" ^ raw)) ]
  | _ ->
    let rec strip_cast = function ECast (inner, _) -> strip_cast inner | e -> e in
    let raw_e = parse_expr st in
    (match ty with
     | TPtr _ ->
       (match extract_addrof_offset st raw_e with
        | Some (nm, ofs) -> [ CI_Addrof (nm, ofs) ]
        | None ->
          (match strip_cast raw_e with
           | EConstInt (z, _) | EConstLong (z, _) when Z.equal z Z.zero ->
             [ CI_Space (sizeof_cl st ty) ]
           | _ ->
             failwith (Printf.sprintf "parse_clight: unsupported scalar global initializer at token %d" st.pos)))
     | _ ->
       let e = strip_cast (coerce_rhs_for_type ty raw_e) in
       (match ty, e with
        | TInt ((I8 | IBool), _, _), (EConstInt (z, _) | EConstLong (z, _)) ->
          [ CI_Int8 (normalize_init_int_for_type ty z) ]
        | TInt (I16, _, _), (EConstInt (z, _) | EConstLong (z, _)) ->
          [ CI_Int16 (normalize_init_int_for_type ty z) ]
        | TInt (I32, _, _), (EConstInt (z, _) | EConstLong (z, _)) ->
          [ CI_Int32 (normalize_init_int_for_type ty z) ]
        | TLong _, (EConstLong (z, _) | EConstInt (z, _)) ->
          [ CI_Int64 (normalize_init_int_for_type ty z) ]
        | TFloat (F32, _), EConstFloat32 (b, _) -> [ CI_Float32 b ]
        | TFloat (F64, _), EConstFloat64 (b, _) -> [ CI_Float64 b ]
        | _ -> failwith (Printf.sprintf "parse_clight: unsupported scalar global initializer at token %d" st.pos)))

let rec parse_global_init ?(preserve_zeros = false) st (ty : cl_type) : cl_init list =
  match peek st with
  | TStrLit s ->
    ignore (next st);
    parse_strlit_global_init ty s
  | TSym "{" ->
    eat_sym st "{";
    let pending_skip = ref 0 in
    let pull_skips () =
      let rec loop () =
        match peek st with
        | TSkip n ->
          if n < 0 then failwith "parse_clight: negative /* skip */ in global initializer";
          pending_skip := !pending_skip + n;
          ignore (next st);
          loop ()
        | _ -> ()
      in
      loop ()
    in
    let rec consume_flat (cur_ty : cl_type) : cl_init list =
      pull_skips ();
      let tsz = sizeof_cl st cur_ty in
      if !pending_skip >= tsz && tsz > 0 then begin
        pending_skip := !pending_skip - tsz;
        [ CI_Space tsz ]
      end else if is_sym st "}" then begin
        let used = min !pending_skip tsz in
        pending_skip := !pending_skip - used;
        [ CI_Space tsz ]
      end else
        match cur_ty with
        | TArray (et, len, _) ->
          if is_sym st "{" then begin
            let sub = parse_global_init ~preserve_zeros st cur_ty in
            ignore (try_sym st ",");
            sub
          end else begin
            let n = checked_array_len len "array initializer" in
            let esz = sizeof_cl st et in
            let acc_rev = ref [] in
            let emit_all xs = List.iter (fun x -> acc_rev := x :: !acc_rev) xs in
            let i = ref 0 in
            while !i < n do
              pull_skips ();
              if is_sym st "}" && !pending_skip = 0 then begin
                let rem = (n - !i) * esz in
                if rem > 0 then acc_rev := CI_Space rem :: !acc_rev;
                i := n
              end else if !pending_skip >= esz && esz > 0 then begin
                let skip_elems = min (n - !i) (!pending_skip / esz) in
                pending_skip := !pending_skip - (skip_elems * esz);
                acc_rev := CI_Space (skip_elems * esz) :: !acc_rev;
                i := !i + skip_elems
              end else begin
                emit_all (consume_flat et);
                incr i
              end
            done;
            let acc = List.rev !acc_rev in
            if preserve_zeros then coalesce_spaces_cl acc
            else coalesce_trailing_zero_inits acc
          end
        | TStruct (nm, _) ->
          if is_sym st "{" then begin
            let sub = parse_global_init st cur_ty in
            ignore (try_sym st ",");
            sub
          end else begin
            let comp =
              match Hashtbl.find_opt st.comps nm with
              | Some c when c.cc_is_struct -> c
              | Some _ -> failwith (Printf.sprintf "parse_clight: composite '%s' is a union, expected struct in initializer" nm)
              | None -> failwith (Printf.sprintf "parse_clight: initializer for undefined struct '%s'" nm)
            in
            let acc_rev = ref [] in
            let emit_all xs = List.iter (fun x -> acc_rev := x :: !acc_rev) xs in
            let cur_off = ref 0 in
            let last_bf_unit : (int * int) option ref = ref None in
            List.iter (fun f ->
              if f.cf_is_bitfield then begin
                if f.cf_bf_width = 0 then ()
                else begin
                  let u_sz, u_bytes =
                    match f.cf_type with
                    | TInt (sz, _, _) -> (sz, cl_carrier_bits_intsize sz / 8)
                    | _ -> failwith (Printf.sprintf "parse_clight: non-integer bitfield in struct '%s' initializer" nm)
                  in
                  match !last_bf_unit with
                  | Some (lo, lb) when lo = f.cf_offset && lb = u_bytes -> ()
                  | _ ->
                    if f.cf_offset > !cur_off then begin
                      let gap = f.cf_offset - !cur_off in
                      pull_skips ();
                      if !pending_skip >= gap then
                        pending_skip := !pending_skip - gap
                      else if !pending_skip > 0 then
                        failwith (Printf.sprintf "parse_clight: misaligned /* skip %d */ for struct '%s' bitfield gap %d at token %d"
                                    !pending_skip nm gap st.pos);
                      acc_rev := CI_Space gap :: !acc_rev;
                      cur_off := f.cf_offset
                    end;
                    emit_all (consume_flat (TInt (u_sz, Unsigned, false)));
                    last_bf_unit := Some (f.cf_offset, u_bytes);
                    cur_off := f.cf_offset + u_bytes
                end
              end else begin
                last_bf_unit := None;
                if f.cf_offset > !cur_off then begin
                  let gap = f.cf_offset - !cur_off in
                  pull_skips ();
                  if !pending_skip >= gap then
                    pending_skip := !pending_skip - gap
                  else if !pending_skip > 0 then
                    failwith (Printf.sprintf "parse_clight: misaligned /* skip %d */ for struct '%s' padding gap %d at token %d"
                                !pending_skip nm gap st.pos);
                  acc_rev := CI_Space gap :: !acc_rev;
                  cur_off := f.cf_offset
                end;
                emit_all (consume_flat f.cf_type);
                cur_off := f.cf_offset + sizeof_cl st f.cf_type
              end
            ) comp.cc_fields;
            if comp.cc_sizeof > !cur_off then begin
              let tail = comp.cc_sizeof - !cur_off in
              pull_skips ();
              if !pending_skip >= tail then
                pending_skip := !pending_skip - tail
              else if !pending_skip > 0 then
                failwith (Printf.sprintf "parse_clight: misaligned /* skip %d */ for struct '%s' tail padding %d at token %d"
                            !pending_skip nm tail st.pos);
              acc_rev := CI_Space tail :: !acc_rev
            end;
            coalesce_spaces_cl (List.rev !acc_rev)
          end
        | TUnion (nm, _) ->
          if is_sym st "{" then begin
            let sub = parse_global_init st cur_ty in
            ignore (try_sym st ",");
            sub
          end else begin
            let comp =
              match Hashtbl.find_opt st.comps nm with
              | Some c when not c.cc_is_struct -> c
              | Some _ -> failwith (Printf.sprintf "parse_clight: composite '%s' is a struct, expected union in initializer" nm)
              | None -> failwith (Printf.sprintf "parse_clight: initializer for undefined union '%s'" nm)
            in
            let usz = comp.cc_sizeof in
            if !pending_skip > 0 then
              failwith (Printf.sprintf "parse_clight: misaligned /* skip %d */ entering union '%s' at token %d" !pending_skip nm st.pos);
            let pos0 = st.pos in
            let has_field_sz sz = List.exists (fun f -> sizeof_cl st f.cf_type = sz) comp.cc_fields in
            let datum_and_sz_opt =
              match peek st, peek_at st 1 with
              | TFloatLit (raw, is_f32), _ ->
                ignore (next st);
                ignore (try_sym st ",");
                if is_f32 || (List.exists (fun f -> match f.cf_type with TFloat (F32, _) -> true | _ -> false) comp.cc_fields
                              && not (List.exists (fun f -> match f.cf_type with TFloat (F64, _) -> true | _ -> false) comp.cc_fields)) then
                  Some (CI_Float32 (float32_bits_of_string raw), 4)
                else
                  Some (CI_Float64 (float64_bits_of_string raw), 8)
              | TSym "-", TFloatLit (raw, is_f32) ->
                ignore (next st); ignore (next st);
                ignore (try_sym st ",");
                if is_f32 then Some (CI_Float32 (float32_bits_of_string ("-" ^ raw)), 4)
                else Some (CI_Float64 (float64_bits_of_string ("-" ^ raw)), 8)
              | _ ->
                let e = parse_expr st in
                ignore (try_sym st ",");
                pull_skips ();
                (match extract_addrof_offset st e with
                 | Some (snm, ofs) ->
                   Some (CI_Addrof (snm, ofs), if st.ptr64 then 8 else 4)
                 | None ->
                   (match e with
                    | EConstFloat32 (b, _) -> Some (CI_Float32 b, 4)
                    | EConstFloat64 (b, _) -> Some (CI_Float64 b, 8)
                    | EConstLong (z, _) -> Some (CI_Int64 z, 8)
                    | EConstInt (z, _) ->
                      let cand_exact = usz - !pending_skip in
                      let sz_opt =
                        if is_sym st "}" then
                          (match cand_exact with 1 | 2 | 4 | 8 -> Some cand_exact | _ -> None)
                        else if (cand_exact = 1 || cand_exact = 2 || cand_exact = 4 || cand_exact = 8) && has_field_sz cand_exact then
                          Some cand_exact
                        else
                          let scalar_szs =
                            List.filter_map (fun f ->
                              match f.cf_type with
                              | TInt ((I8 | IBool), _, _) -> Some 1
                              | TInt (I16, _, _) -> Some 2
                              | TInt (I32, _, _) -> Some 4
                              | TLong _ -> Some 8
                              | _ -> None
                            ) comp.cc_fields
                            |> List.sort compare
                          in
                          List.find_opt (fun s -> usz - s <= !pending_skip) scalar_szs
                      in
                      (match sz_opt with
                       | Some 1 -> Some (CI_Int8 z, 1)
                       | Some 2 -> Some (CI_Int16 z, 2)
                       | Some 4 -> Some (CI_Int32 z, 4)
                       | Some 8 -> Some (CI_Int64 z, 8)
                       | _ -> None)
                    | _ -> None))
            in
            match datum_and_sz_opt with
            | Some (d, dsz) when dsz <= usz ->
              pull_skips ();
              let pad = usz - dsz in
              if pad > 0 then begin
                if !pending_skip >= pad then
                  pending_skip := !pending_skip - pad
                else if not (is_sym st "}") then
                  failwith (Printf.sprintf "parse_clight: union '%s' initializer padding mismatch (need %d, skip %d) at token %d"
                              nm pad !pending_skip st.pos)
              end;
              let raw = if pad > 0 then [ d; CI_Space pad ] else [ d ] in
              coalesce_trailing_zero_inits raw
            | _ ->
              (* Try composite/array union member *)
              st.pos <- pos0;
              pending_skip := 0;
              let agg_fields =
                List.filter (fun f ->
                  match f.cf_type with TStruct _ | TArray _ | TUnion _ -> true | _ -> false
                ) comp.cc_fields
              in
              let rec try_fields = function
                | [] ->
                  failwith (Printf.sprintf "parse_clight: unsupported union '%s' initializer at token %d" nm st.pos)
                | f :: rest ->
                  let saved_p = st.pos in
                  let saved_s = !pending_skip in
                  (try
                     let sub = consume_flat f.cf_type in
                     let fsz = sizeof_cl st f.cf_type in
                     let pad = usz - fsz in
                     pull_skips ();
                     if pad > 0 then begin
                       if !pending_skip >= pad then pending_skip := !pending_skip - pad
                       else if not (is_sym st "}") then failwith "pad"
                     end;
                     coalesce_trailing_zero_inits (if pad > 0 then sub @ [ CI_Space pad ] else sub)
                   with Failure _ ->
                     st.pos <- saved_p;
                     pending_skip := saved_s;
                     try_fields rest)
              in
              try_fields agg_fields
          end
        | _ ->
          if !pending_skip > 0 then
            failwith (Printf.sprintf "parse_clight: misaligned /* skip %d */ before scalar global initializer at token %d"
                        !pending_skip st.pos);
          let res = parse_scalar_global_init st cur_ty in
          ignore (try_sym st ",");
          res
    in
    let res =
      match ty with
      | TArray _ | TStruct _ | TUnion _ -> consume_flat ty
      | _ -> failwith (Printf.sprintf "parse_clight: unsupported braced global initializer at token %d" st.pos)
    in
    pull_skips ();
    if !pending_skip <> 0 then
      failwith (Printf.sprintf "parse_clight: excess /* skip %d */ in global initializer at token %d" !pending_skip st.pos);
    if not (is_sym st "}") then
      failwith (Printf.sprintf "parse_clight: excess tokens in global initializer at token %d" st.pos);
    eat_sym st "}";
    coalesce_spaces_cl res
  | _ ->
    parse_scalar_global_init st ty

let parse_struct_def st (is_struct : bool) (cname : string) (pre_packed : bool) (pre_align : int option) =
  if cname = "" then failwith "parse_clight: empty struct/union name";
  eat_sym st "{";
  let raw_fields = ref [] in
  while not (is_sym st "}") && peek st <> TEof do
    let (bt, _, _, _) = parse_base_type st in
    let (fnm, _, fty, _) = parse_declarator st bt in
    let bf_width_opt =
      if try_sym st ":" then begin
        match next st with
        | TIntLit (z, _, _) when Z.geq z Z.zero && Z.fits_int z -> Some (Z.to_int z)
        | _ -> failwith (Printf.sprintf "parse_clight: invalid bitfield width at token %d" st.pos)
      end else None
    in
    let (f_packed, f_align) = parse_attributes st in
    eat_sym st ";";
    let is_bf = bf_width_opt <> None in
    let bf_w = Option.value ~default:0 bf_width_opt in
    let is_pad = is_bf && (fnm = None || bf_w = 0) in
    let fname =
      match fnm with
      | Some s when s <> "" -> s
      | _ when is_bf -> ""
      | _ -> failwith (Printf.sprintf "parse_clight: unnamed field in composite '%s'" cname)
    in
    raw_fields := (fname, fty, is_bf, bf_w, is_pad, f_packed, f_align) :: !raw_fields
  done;
  eat_sym st "}";
  let (post_packed, post_align) = parse_attributes st in
  eat_sym st ";";
  let packed = pre_packed || post_packed || List.exists (fun (_, _, _, _, _, fp, _) -> fp) !raw_fields in
  let explicit_align = match post_align with Some _ as a -> a | None -> pre_align in
  let cur_bit = ref 0 and max_align = ref 1 and max_size = ref 0 in
  let fields =
    List.map (fun (fname, fty, is_bf, bf_w, is_pad, _, f_align) ->
      if is_bf then begin
        let (u_bits, ua) =
          match fty with
          | TInt (sz, _, _) ->
            let cb = cl_carrier_bits_intsize sz in
            (cb, cb / 8)
          | _ -> failwith (Printf.sprintf "parse_clight: non-integer bitfield '%s' in composite '%s'" fname cname)
        in
        let fa =
          if packed then 1
          else match f_align with Some a -> max a ua | None -> ua
        in
        if (not is_pad || f_align <> None) && fa > !max_align then max_align := fa;
        if is_struct then begin
          if bf_w = 0 then begin
            let next_byte = align_up ((!cur_bit + 7) / 8) fa in
            cur_bit := next_byte * 8;
            { cf_name = ""; cf_type = fty; cf_offset = next_byte; cf_is_bitfield = true;
              cf_bf_width = 0; cf_bf_bit_offset = 0; cf_bf_padding = true; cf_alignas = f_align }
          end else begin
            let start_bit =
              if packed then !cur_bit
              else if (!cur_bit mod u_bits) + bf_w <= u_bits then !cur_bit
              else align_up !cur_bit u_bits
            in
            let u_byte, bit_in_u =
              if packed then (start_bit / 8, start_bit mod 8)
              else ((start_bit / u_bits) * (u_bits / 8), start_bit mod u_bits)
            in
            cur_bit := start_bit + bf_w;
            { cf_name = (if is_pad then "" else fname); cf_type = fty; cf_offset = u_byte;
              cf_is_bitfield = true; cf_bf_width = bf_w; cf_bf_bit_offset = bit_in_u;
              cf_bf_padding = is_pad; cf_alignas = f_align }
          end
        end else begin
          let ubytes = u_bits / 8 in
          if ubytes > !max_size then max_size := ubytes;
          { cf_name = (if is_pad then "" else fname); cf_type = fty; cf_offset = 0;
            cf_is_bitfield = true; cf_bf_width = bf_w; cf_bf_bit_offset = 0;
            cf_bf_padding = is_pad; cf_alignas = f_align }
        end
      end else begin
        let base_a = alignof_cl st fty in
        let fa =
          if packed then 1
          else match f_align with Some a -> max a base_a | None -> base_a
        in
        let fs = sizeof_cl st fty in
        if fa > !max_align then max_align := fa;
        let off =
          if is_struct then begin
            let cur_byte = (!cur_bit + 7) / 8 in
            let o = align_up cur_byte fa in
            let next_off = Z.add (Z.of_int o) (Z.of_int fs) in
            if not (Z.fits_int next_off) then
              failwith (Printf.sprintf "parse_clight: struct '%s' layout size overflow" cname);
            cur_bit := Z.to_int next_off * 8;
            o
          end else begin
            if fs > !max_size then max_size := fs;
            0
          end
        in
        { cf_name = fname; cf_type = fty; cf_offset = off; cf_is_bitfield = false;
          cf_bf_width = 0; cf_bf_bit_offset = 0; cf_bf_padding = false; cf_alignas = f_align }
      end
    ) (List.rev !raw_fields)
  in
  (match explicit_align with Some a when a > !max_align -> max_align := a | _ -> ());
  let total_bytes = if is_struct then (!cur_bit + 7) / 8 else !max_size in
  let total_sz = align_up total_bytes !max_align in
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
    reject_non_comp_layout_attrs ("local in " ^ fn_name) (parse_attributes st);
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

let skip_balanced_braces st : unit =
  eat_sym st "{";
  let depth = ref 1 in
  while !depth > 0 do
    match next st with
    | TSym "{" -> incr depth
    | TSym "}" -> decr depth
    | TEof -> failwith "parse_clight: unclosed '{' in function body"
    | _ -> ()
  done

let skip_init_to_semicolon st : unit =
  let depth = ref 0 in
  while not (!depth = 0 && is_sym st ";") && peek st <> TEof do
    match next st with
    | TSym ("(" | "{" | "[") -> incr depth
    | TSym (")" | "}" | "]") -> decr depth
    | _ -> ()
  done;
  eat_sym st ";"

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

(* ========================================================================= *)
(* Optional stock CompCert clightgen (.v) bit-exact IEEE-754 float overlay   *)
(* ========================================================================= *)

let z_mask32 = Z.of_string "4294967295"
let z_mask64 = Z.sub (Z.shift_left Z.one 64) Z.one
let z_sign32 = Z.shift_left Z.one 31
let z_sign64 = Z.shift_left Z.one 63
let z_pow32 = Z.shift_left Z.one 32
let z_pow64 = Z.shift_left Z.one 64

let z_to_int32_bits (b : Z.t) : int32 =
  let b32 = Z.logand b z_mask32 in
  if Z.geq b32 z_sign32 then Z.to_int32 (Z.sub b32 z_pow32) else Z.to_int32 b32

let z_to_int64_bits (b : Z.t) : int64 =
  let b64 = Z.logand b z_mask64 in
  if Z.geq b64 z_sign64 then Z.to_int64 (Z.sub b64 z_pow64) else Z.to_int64 b64

let float64_consistent (lc_bits : Z.t) (exact_bits : Z.t) : bool =
  if Z.equal lc_bits exact_bits then true
  else
    let f_exact = Int64.float_of_bits (z_to_int64_bits exact_bits) in
    let f_lc = Int64.float_of_bits (z_to_int64_bits lc_bits) in
    if Float.is_nan f_exact && Float.is_nan f_lc then true
    else if Float.is_infinite f_exact && Float.is_infinite f_lc then
      Float.sign_bit f_exact = Float.sign_bit f_lc
    else if Float.is_finite f_exact && Float.is_finite f_lc then
      let s_exact = Printf.sprintf "%.15g" f_exact in
      let s_lc = Printf.sprintf "%.15g" f_lc in
      Z.equal lc_bits (float64_bits_of_string s_exact) || s_lc = s_exact
    else false

let float32_consistent (lc_bits : Z.t) (exact_bits : Z.t) : bool =
  if Z.equal lc_bits exact_bits then true
  else
    let f_exact = Int32.float_of_bits (z_to_int32_bits exact_bits) in
    let f_lc = Int32.float_of_bits (z_to_int32_bits lc_bits) in
    if Float.is_nan f_exact && Float.is_nan f_lc then true
    else if Float.is_infinite f_exact && Float.is_infinite f_lc then
      Float.sign_bit f_exact = Float.sign_bit f_lc
    else if Float.is_finite f_exact && Float.is_finite f_lc then
      let s_exact = Printf.sprintf "%.15g" f_exact in
      let exact_u32 = Z.logand exact_bits z_mask32 in
      let subnormal_trunc = if Z.geq exact_u32 z_sign32 then z_sign32 else Z.zero in
      Z.equal lc_bits (float32_bits_of_string s_exact) || Z.equal lc_bits subnormal_trunc
    else false

let float64_matches_int (exact_bits : Z.t) (neg : bool) (z : Z.t) : bool =
  if neg && Z.equal z Z.zero then Z.equal exact_bits z_sign64
  else
    let signed_z = if neg then Z.neg z else z in
    let f_exact = Int64.float_of_bits (z_to_int64_bits exact_bits) in
    Float.is_finite f_exact && Float.trunc f_exact = f_exact &&
    Z.equal (float64_bits_of_string (Z.to_string signed_z ^ ".0")) exact_bits

let float32_matches_int (exact_bits : Z.t) (neg : bool) (z : Z.t) : bool =
  if neg && Z.equal z Z.zero then Z.equal exact_bits z_sign32
  else
    let signed_z = if neg then Z.neg z else z in
    let f_exact = Int32.float_of_bits (z_to_int32_bits exact_bits) in
    Float.is_finite f_exact && Float.trunc f_exact = f_exact &&
    Z.equal (float32_bits_of_string (Z.to_string signed_z ^ ".0")) exact_bits

let float64_matches_f32_coercion (lc_f32_bits : Z.t) (exact_f64_bits : Z.t) : bool =
  let f_exact = Int64.float_of_bits (z_to_int64_bits exact_f64_bits) in
  if not (Float.is_finite f_exact) then false
  else
    let expected_f32 = Z.logand (Z.of_int32 (Int32.bits_of_float f_exact)) z_mask32 in
    Z.equal lc_f32_bits expected_f32

let float32_matches_f64_coercion (lc_f64_bits : Z.t) (exact_f32_bits : Z.t) : bool =
  let f_exact = Int32.float_of_bits (z_to_int32_bits exact_f32_bits) in
  if not (Float.is_finite f_exact) then false
  else
    let expected_f64 = Z.logand (Z.of_int64 (Int64.bits_of_float f_exact)) z_mask64 in
    float64_consistent lc_f64_bits expected_f64

type cg_tok =
  | CGIdent of string
  | CGInt of Z.t
  | CGStr of string
  | CGSym of string
  | CGEof

type cg_init =
  | CGI_Bytes of int
  | CGI_Float32 of Z.t
  | CGI_Float64 of Z.t

type cg_expr =
  | CGE_Float32 of Z.t
  | CGE_Float64 of Z.t
  | CGE_Deref of cg_expr
  | CGE_Addrof of cg_expr
  | CGE_Unop of string * cg_expr
  | CGE_Binop of string * cg_expr * cg_expr
  | CGE_Cast of cg_expr
  | CGE_Field of cg_expr
  | CGE_Other

type cg_stmt =
  | CGS_Skip
  | CGS_Assign of cg_expr * cg_expr
  | CGS_Set of cg_expr
  | CGS_Call of cg_expr * cg_expr list
  | CGS_Builtin of cg_expr list
  | CGS_Seq of cg_stmt * cg_stmt
  | CGS_If of cg_expr * cg_stmt * cg_stmt
  | CGS_Loop of cg_stmt * cg_stmt
  | CGS_Switch of cg_expr * cg_stmt list
  | CGS_Break
  | CGS_Continue
  | CGS_Return of cg_expr option
  | CGS_Label of cg_stmt
  | CGS_Goto

let cg_tokenize (src : string) : cg_tok array =
  let n = String.length src in
  let i = ref 0 in
  let acc = ref [] in
  let emit t = acc := t :: !acc in
  while !i < n do
    let c = src.[!i] in
    if c = ' ' || c = '\t' || c = '\n' || c = '\r' then
      incr i
    else if c = '(' && !i + 1 < n && src.[!i + 1] = '*' then begin
      i := !i + 2;
      let depth = ref 1 in
      while !i + 1 < n && !depth > 0 do
        if src.[!i] = '(' && src.[!i + 1] = '*' then (incr depth; i := !i + 2)
        else if src.[!i] = '*' && src.[!i + 1] = ')' then (decr depth; i := !i + 2)
        else incr i
      done;
      if !depth > 0 then failwith "parse_clight: unclosed Coq comment in clightgen .v"
    end else if c = '"' then begin
      incr i;
      let buf = Buffer.create 16 in
      let done_str = ref false in
      while !i < n && not !done_str do
        if src.[!i] = '"' then begin
          if !i + 1 < n && src.[!i + 1] = '"' then (Buffer.add_char buf '"'; i := !i + 2)
          else (incr i; done_str := true)
        end else (Buffer.add_char buf src.[!i]; incr i)
      done;
      if not !done_str then failwith "parse_clight: unclosed string in clightgen .v";
      emit (CGStr (Buffer.contents buf))
    end else if is_ident_start c then begin
      let start = !i in
      while !i < n && (is_ident_char src.[!i] || src.[!i] = '\'') do incr i done;
      emit (CGIdent (String.sub src start (!i - start)))
    end else if is_digit c then begin
      let start = !i in
      while !i < n && is_digit src.[!i] do incr i done;
      emit (CGInt (Z.of_string (String.sub src start (!i - start))))
    end else begin
      let s2 = if !i + 1 < n then String.sub src !i 2 else "" in
      if s2 = "{|" || s2 = "|}" || s2 = ":=" || s2 = "::" then (emit (CGSym s2); i := !i + 2)
      else (emit (CGSym (String.make 1 c)); incr i)
    end
  done;
  emit CGEof;
  Array.of_list (List.rev !acc)

type cg_state = {
  cgt : cg_tok array;
  mutable cgp : int;
  cg_ptr_sz : int;
}

let cg_peek s = if s.cgp < Array.length s.cgt then s.cgt.(s.cgp) else CGEof
let cg_next s = let t = cg_peek s in if s.cgp < Array.length s.cgt then s.cgp <- s.cgp + 1; t
let cg_eat_sym s sym =
  match cg_next s with
  | CGSym k when k = sym -> ()
  | _ -> failwith (Printf.sprintf "parse_clight: clightgen .v expected '%s' at token %d" sym s.cgp)
let cg_try_sym s sym =
  match cg_peek s with
  | CGSym k when k = sym -> ignore (cg_next s); true
  | _ -> false
let cg_try_ident s nm =
  match cg_peek s with
  | CGIdent k when k = nm -> ignore (cg_next s); true
  | _ -> false

let cg_skip_balanced s open_s close_s =
  cg_eat_sym s open_s;
  let depth = ref 1 in
  while !depth > 0 do
    match cg_next s with
    | CGSym k when k = open_s -> incr depth
    | CGSym k when k = close_s -> decr depth
    | CGEof -> failwith ("parse_clight: unclosed '" ^ open_s ^ "' in clightgen .v")
    | _ -> ()
  done

let cg_skip_term s =
  match cg_peek s with
  | CGSym "(" -> cg_skip_balanced s "(" ")"
  | CGSym "{|" -> cg_skip_balanced s "{|" "|}"
  | CGIdent _ ->
    ignore (cg_next s);
    while cg_try_sym s "." do
      (match cg_peek s with CGIdent _ -> ignore (cg_next s) | _ -> ())
    done
  | CGInt _ | CGStr _ -> ignore (cg_next s)
  | CGSym "$" ->
    ignore (cg_next s);
    (match cg_peek s with CGStr _ -> ignore (cg_next s) | _ -> ())
  | _ -> failwith (Printf.sprintf "parse_clight: unexpected term in clightgen .v at token %d" s.cgp)

let rec cg_parse_signed_z s : Z.t =
  if cg_try_sym s "(" then begin
    let v = cg_parse_signed_z s in
    cg_eat_sym s ")";
    v
  end else if cg_try_sym s "-" then
    Z.neg (cg_parse_signed_z s)
  else
    match cg_next s with
    | CGInt z -> z
    | _ -> failwith (Printf.sprintf "parse_clight: expected integer in clightgen .v at token %d" s.cgp)

let cg_parse_float_bits s (is_f32 : bool) : Z.t =
  let rec unwrap_and_parse () =
    if cg_try_sym s "(" then begin
      let v = unwrap_and_parse () in
      cg_eat_sym s ")";
      v
    end else begin
      let mod_nm = if is_f32 then "Float32" else "Float" in
      let int_nm = if is_f32 then "Int" else "Int64" in
      if not (cg_try_ident s mod_nm) then
        failwith (Printf.sprintf "parse_clight: expected %s.of_bits in clightgen .v at token %d" mod_nm s.cgp);
      cg_eat_sym s ".";
      if not (cg_try_ident s "of_bits") then
        failwith (Printf.sprintf "parse_clight: expected of_bits in clightgen .v at token %d" s.cgp);
      cg_eat_sym s "(";
      if not (cg_try_ident s int_nm) then
        failwith (Printf.sprintf "parse_clight: expected %s.repr in clightgen .v at token %d" int_nm s.cgp);
      cg_eat_sym s ".";
      if not (cg_try_ident s "repr") then
        failwith (Printf.sprintf "parse_clight: expected repr in clightgen .v at token %d" s.cgp);
      let raw_z = cg_parse_signed_z s in
      cg_eat_sym s ")";
      if is_f32 then Z.logand raw_z z_mask32 else Z.logand raw_z z_mask64
    end
  in
  unwrap_and_parse ()

let cg_parse_init_list s : cg_init list =
  let had_paren = cg_try_sym s "(" in
  let acc = ref [] in
  let cont = ref true in
  while !cont do
    if cg_try_ident s "nil" then cont := false
    else begin
      let item =
        match cg_next s with
        | CGIdent "Init_int8" -> cg_skip_term s; CGI_Bytes 1
        | CGIdent "Init_int16" -> cg_skip_term s; CGI_Bytes 2
        | CGIdent "Init_int32" -> cg_skip_term s; CGI_Bytes 4
        | CGIdent "Init_int64" -> cg_skip_term s; CGI_Bytes 8
        | CGIdent "Init_float32" -> CGI_Float32 (cg_parse_float_bits s true)
        | CGIdent "Init_float64" -> CGI_Float64 (cg_parse_float_bits s false)
        | CGIdent "Init_space" ->
          let sz = cg_parse_signed_z s in
          CGI_Bytes (if Z.fits_int sz && Z.geq sz Z.zero then Z.to_int sz else 0)
        | CGIdent "Init_addrof" -> cg_skip_term s; cg_skip_term s; CGI_Bytes s.cg_ptr_sz
        | _ -> failwith (Printf.sprintf "parse_clight: unexpected Init_* datum in clightgen .v at token %d" s.cgp)
      in
      acc := item :: !acc;
      if not (cg_try_sym s "::") then cont := false
    end
  done;
  if had_paren then cg_eat_sym s ")";
  List.rev !acc

let rec cg_parse_expr s : cg_expr =
  if cg_try_sym s "(" then begin
    let e = cg_parse_expr s in
    cg_eat_sym s ")";
    e
  end else
    match cg_next s with
    | CGIdent "Econst_float" ->
      let bits = cg_parse_float_bits s false in
      cg_skip_term s;
      CGE_Float64 bits
    | CGIdent "Econst_single" ->
      let bits = cg_parse_float_bits s true in
      cg_skip_term s;
      CGE_Float32 bits
    | CGIdent ("Econst_int" | "Econst_long" | "Evar" | "Etempvar" | "Esizeof" | "Ealignof") ->
      cg_skip_term s; cg_skip_term s;
      CGE_Other
    | CGIdent "Ederef" ->
      let e1 = cg_parse_expr s in
      cg_skip_term s;
      CGE_Deref e1
    | CGIdent "Eaddrof" ->
      let e1 = cg_parse_expr s in
      cg_skip_term s;
      CGE_Addrof e1
    | CGIdent "Eunop" ->
      let op = match cg_next s with CGIdent nm -> nm | _ -> "" in
      let e1 = cg_parse_expr s in
      cg_skip_term s;
      CGE_Unop (op, e1)
    | CGIdent "Ebinop" ->
      let op = match cg_next s with CGIdent nm -> nm | _ -> "" in
      let e1 = cg_parse_expr s in
      let e2 = cg_parse_expr s in
      cg_skip_term s;
      CGE_Binop (op, e1, e2)
    | CGIdent "Ecast" ->
      let e1 = cg_parse_expr s in
      cg_skip_term s;
      CGE_Cast e1
    | CGIdent "Efield" ->
      let e1 = cg_parse_expr s in
      cg_skip_term s; cg_skip_term s;
      CGE_Field e1
    | _ -> failwith (Printf.sprintf "parse_clight: unexpected Clight expr in clightgen .v at token %d" s.cgp)

let cg_parse_expr_list s : cg_expr list =
  if cg_try_ident s "nil" then []
  else begin
    cg_eat_sym s "(";
    let acc = ref [] in
    let cont = ref true in
    while !cont do
      if cg_try_ident s "nil" then cont := false
      else begin
        acc := cg_parse_expr s :: !acc;
        if not (cg_try_sym s "::") then cont := false
      end
    done;
    cg_eat_sym s ")";
    List.rev !acc
  end

let rec cg_parse_stmt s : cg_stmt =
  if cg_try_sym s "(" then begin
    let st = cg_parse_stmt s in
    cg_eat_sym s ")";
    st
  end else
    match cg_next s with
    | CGIdent "Sskip" -> CGS_Skip
    | CGIdent "Sbreak" -> CGS_Break
    | CGIdent "Scontinue" -> CGS_Continue
    | CGIdent "Sgoto" -> cg_skip_term s; CGS_Goto
    | CGIdent "Slabel" -> cg_skip_term s; CGS_Label (cg_parse_stmt s)
    | CGIdent "Sassign" ->
      let e1 = cg_parse_expr s in
      let e2 = cg_parse_expr s in
      CGS_Assign (e1, e2)
    | CGIdent "Sset" ->
      cg_skip_term s;
      CGS_Set (cg_parse_expr s)
    | CGIdent "Scall" ->
      cg_skip_term s;
      let fn = cg_parse_expr s in
      let args = cg_parse_expr_list s in
      CGS_Call (fn, args)
    | CGIdent "Sbuiltin" ->
      cg_skip_term s; cg_skip_term s; cg_skip_term s;
      let args = cg_parse_expr_list s in
      CGS_Builtin args
    | CGIdent "Ssequence" ->
      let s1 = cg_parse_stmt s in
      let s2 = cg_parse_stmt s in
      CGS_Seq (s1, s2)
    | CGIdent "Sifthenelse" ->
      let c = cg_parse_expr s in
      let t = cg_parse_stmt s in
      let e = cg_parse_stmt s in
      CGS_If (c, t, e)
    | CGIdent "Sloop" ->
      let b = cg_parse_stmt s in
      let inc = cg_parse_stmt s in
      CGS_Loop (b, inc)
    | CGIdent "Swhile" ->
      let c = cg_parse_expr s in
      let b = cg_parse_stmt s in
      CGS_Loop (CGS_Seq (CGS_If (c, CGS_Skip, CGS_Break), b), CGS_Skip)
    | CGIdent "Sdowhile" ->
      let c = cg_parse_expr s in
      let b = cg_parse_stmt s in
      CGS_Loop (b, CGS_If (c, CGS_Skip, CGS_Break))
    | CGIdent "Sfor" ->
      let s1 = cg_parse_stmt s in
      let c = cg_parse_expr s in
      let s2 = cg_parse_stmt s in
      let s3 = cg_parse_stmt s in
      CGS_Seq (s1, CGS_Loop (CGS_Seq (CGS_If (c, CGS_Skip, CGS_Break), s2), s3))
    | CGIdent "Sreturn" ->
      if cg_try_ident s "None" then CGS_Return None
      else begin
        cg_eat_sym s "(";
        if not (cg_try_ident s "Some") then
          failwith (Printf.sprintf "parse_clight: expected Some in Sreturn in clightgen .v at token %d" s.cgp);
        let e = cg_parse_expr s in
        cg_eat_sym s ")";
        CGS_Return (Some e)
      end
    | CGIdent "Sswitch" ->
      let e = cg_parse_expr s in
      let rec parse_ls acc =
        if cg_try_sym s "(" then begin
          let res = parse_ls acc in
          cg_eat_sym s ")";
          res
        end else if cg_try_ident s "LSnil" then List.rev acc
        else if cg_try_ident s "LScons" then begin
          cg_skip_term s;
          let b = cg_parse_stmt s in
          parse_ls (b :: acc)
        end else
          failwith (Printf.sprintf "parse_clight: expected LScons/LSnil in clightgen .v at token %d" s.cgp)
      in
      CGS_Switch (e, parse_ls [])
    | _ -> failwith (Printf.sprintf "parse_clight: unexpected Clight stmt in clightgen .v at token %d" s.cgp)

type cg_member =
  | CGM_Plain of string
  | CGM_Bitfield of string * cl_intsize * cl_signed * bool * int option * int * bool

type cg_comp = {
  cgc_name : string;
  cgc_is_struct : bool;
  cgc_members : cg_member list;
}

let cg_skip_to_period s =
  while cg_peek s <> CGEof && cg_peek s <> CGSym "." do
    match cg_peek s with
    | CGSym "(" -> cg_skip_balanced s "(" ")"
    | CGSym "{|" -> cg_skip_balanced s "{|" "|}"
    | _ -> ignore (cg_next s)
  done;
  ignore (cg_try_sym s ".")

let cg_parse_attr s : bool * int option =
  let rec unwrap () =
    if cg_try_sym s "(" then (let r = unwrap () in cg_eat_sym s ")"; r)
    else if cg_try_ident s "noattr" then (false, None)
    else if cg_try_sym s "{|" then begin
      let vol = ref false and align = ref None in
      while cg_peek s <> CGEof && cg_peek s <> CGSym "|}" do
        if cg_try_ident s "attr_volatile" && cg_try_sym s ":=" then begin
          vol := cg_try_ident s "true";
          ignore (cg_try_ident s "false");
          ignore (cg_try_sym s ";")
        end else if cg_try_ident s "attr_alignas" && cg_try_sym s ":=" then begin
          let had_p = cg_try_sym s "(" in
          if cg_try_ident s "Some" then begin
            let z = cg_parse_signed_z s in
            if Z.geq z Z.zero && Z.lt z (Z.of_int 20) then
              align := Some (1 lsl Z.to_int z)
          end else ignore (cg_try_ident s "None");
          if had_p then cg_eat_sym s ")";
          ignore (cg_try_sym s ";")
        end else ignore (cg_next s)
      done;
      ignore (cg_try_sym s "|}");
      (!vol, !align)
    end else (cg_skip_term s; (false, None))
  in
  unwrap ()

let cg_parse_members (idents : (string, string) Hashtbl.t) s : cg_member list =
  let had_p = cg_try_sym s "(" in
  let acc = ref [] in
  let cont = ref true in
  while !cont do
    if cg_try_ident s "nil" then cont := false
    else begin
      let m =
        match cg_next s with
        | CGIdent "Member_plain" ->
          let id_nm = match cg_next s with CGIdent k -> k | _ -> "" in
          cg_skip_term s;
          let cname = Option.value ~default:id_nm (Hashtbl.find_opt idents id_nm) in
          CGM_Plain cname
        | CGIdent "Member_bitfield" ->
          let id_nm = match cg_next s with CGIdent k -> k | _ -> "" in
          let sz =
            match cg_next s with
            | CGIdent "I8" -> I8 | CGIdent "I16" -> I16 | CGIdent "I32" -> I32 | CGIdent "IBool" -> IBool
            | _ -> failwith (Printf.sprintf "parse_clight: unexpected Member_bitfield intsize in clightgen .v at token %d" s.cgp)
          in
          let sg =
            match cg_next s with
            | CGIdent "Signed" -> Signed | CGIdent "Unsigned" -> Unsigned
            | _ -> failwith (Printf.sprintf "parse_clight: unexpected Member_bitfield signedness in clightgen .v at token %d" s.cgp)
          in
          let (vol, align) = cg_parse_attr s in
          let w_z = cg_parse_signed_z s in
          let w = if Z.fits_int w_z then Z.to_int w_z else -1 in
          let pad =
            match cg_next s with
            | CGIdent "true" -> true | CGIdent "false" -> false
            | _ -> failwith (Printf.sprintf "parse_clight: unexpected Member_bitfield padding bool in clightgen .v at token %d" s.cgp)
          in
          let cname =
            if pad || id_nm = "empty_ident" then ""
            else Option.value ~default:id_nm (Hashtbl.find_opt idents id_nm)
          in
          CGM_Bitfield (cname, sz, sg, vol, align, w, pad)
        | _ -> failwith (Printf.sprintf "parse_clight: unexpected composite member in clightgen .v at token %d" s.cgp)
      in
      acc := m :: !acc;
      if not (cg_try_sym s "::") then cont := false
    end
  done;
  if had_p then cg_eat_sym s ")";
  List.rev !acc

let parse_clightgen_v (ptr64 : bool) (src : string)
    : (string, cg_init list) Hashtbl.t * (string, cg_stmt) Hashtbl.t * (string, cg_comp) Hashtbl.t =
  let s = { cgt = cg_tokenize src; cgp = 0; cg_ptr_sz = (if ptr64 then 8 else 4) } in
  let idents : (string, string) Hashtbl.t = Hashtbl.create 64 in
  let raw_vars : (string, cg_init list) Hashtbl.t = Hashtbl.create 32 in
  let raw_fns : (string, cg_stmt) Hashtbl.t = Hashtbl.create 32 in
  let globals_by_cname : (string, cg_init list) Hashtbl.t = Hashtbl.create 32 in
  let fns_by_cname : (string, cg_stmt) Hashtbl.t = Hashtbl.create 32 in
  let comps_by_cname : (string, cg_comp) Hashtbl.t = Hashtbl.create 16 in
  while cg_peek s <> CGEof do
    if cg_try_ident s "Definition" then begin
      match cg_peek s with
      | CGIdent def_nm ->
        ignore (cg_next s);
        if cg_try_sym s ":" && cg_try_ident s "ident" && cg_try_sym s ":=" then begin
          if cg_try_sym s "$" then begin
            (match cg_next s with
             | CGStr cname -> Hashtbl.replace idents def_nm cname
             | _ -> ());
          end;
          cg_skip_to_period s
        end else if def_nm = "composites" then begin
          while cg_peek s <> CGEof && cg_peek s <> CGSym ":=" do ignore (cg_next s) done;
          ignore (cg_try_sym s ":=");
          let had_p = cg_try_sym s "(" in
          let cont = ref true in
          while !cont && cg_peek s <> CGEof do
            if cg_try_ident s "nil" then cont := false
            else if cg_try_ident s "Composite" then begin
              let id_nm = match cg_next s with CGIdent k -> k | _ -> "" in
              let is_struct =
                match cg_next s with
                | CGIdent "Struct" -> true
                | CGIdent "Union" -> false
                | _ -> failwith (Printf.sprintf "parse_clight: expected Struct/Union in clightgen .v at token %d" s.cgp)
              in
              let members = cg_parse_members idents s in
              ignore (cg_parse_attr s);
              (match Hashtbl.find_opt idents id_nm with
               | Some cname -> Hashtbl.replace comps_by_cname cname { cgc_name = cname; cgc_is_struct = is_struct; cgc_members = members }
               | None -> ());
              if not (cg_try_sym s "::") then cont := false
            end else
              cont := false
          done;
          if had_p then ignore (cg_try_sym s ")");
          cg_skip_to_period s
        end else if def_nm = "global_definitions" then begin
          while cg_peek s <> CGEof && cg_peek s <> CGSym ":=" do ignore (cg_next s) done;
          ignore (cg_try_sym s ":=");
          (* Scan global_definitions list for (_id, Gvar v_x) and (_id, Gfun (Internal f_x)) *)
          let depth = ref 0 in
          let cont = ref true in
          while !cont && cg_peek s <> CGEof do
            match cg_peek s with
            | CGSym "(" ->
              ignore (cg_next s); incr depth;
              (match cg_peek s with
               | CGIdent id_nm ->
                 let saved = s.cgp in
                 ignore (cg_next s);
                 if cg_try_sym s "," then begin
                   if cg_try_ident s "Gvar" then begin
                     (match cg_peek s with
                      | CGIdent v_nm ->
                        ignore (cg_next s);
                        (match Hashtbl.find_opt idents id_nm, Hashtbl.find_opt raw_vars v_nm with
                         | Some cname, Some inits -> Hashtbl.replace globals_by_cname cname inits
                         | _ -> ())
                      | _ -> ())
                   end else if cg_try_ident s "Gfun" then begin
                     if cg_try_sym s "(" then begin
                       incr depth;
                       if cg_try_ident s "Internal" then begin
                         (match cg_peek s with
                          | CGIdent f_nm ->
                            ignore (cg_next s);
                            (match Hashtbl.find_opt idents id_nm, Hashtbl.find_opt raw_fns f_nm with
                             | Some cname, Some body -> Hashtbl.replace fns_by_cname cname body
                             | _ -> ())
                          | _ -> ())
                       end
                     end
                   end
                 end else
                   s.cgp <- saved
               | _ -> ())
            | CGSym ")" ->
              ignore (cg_next s); decr depth;
              if !depth <= 0 then cont := false
            | CGSym "." when !depth = 0 -> cont := false
            | _ -> ignore (cg_next s)
          done;
          cg_skip_to_period s
        end else if String.starts_with ~prefix:"v_" def_nm && cg_try_sym s ":=" && cg_try_sym s "{|" then begin
          let found = ref false in
          while cg_peek s <> CGEof && cg_peek s <> CGSym "|}" do
            if cg_try_ident s "gvar_init" && cg_try_sym s ":=" then begin
              let inits = cg_parse_init_list s in
              Hashtbl.replace raw_vars def_nm inits;
              found := true
            end else
              ignore (cg_next s)
          done;
          ignore !found;
          ignore (cg_try_sym s "|}");
          cg_skip_to_period s
        end else if String.starts_with ~prefix:"f_" def_nm && cg_try_sym s ":=" && cg_try_sym s "{|" then begin
          while cg_peek s <> CGEof && cg_peek s <> CGSym "|}" do
            if cg_try_ident s "fn_body" && cg_try_sym s ":=" then begin
              let body = cg_parse_stmt s in
              Hashtbl.replace raw_fns def_nm body
            end else
              ignore (cg_next s)
          done;
          ignore (cg_try_sym s "|}");
          cg_skip_to_period s
        end else
          cg_skip_to_period s
      | _ -> cg_skip_to_period s
    end else
      cg_skip_to_period s
  done;
  (globals_by_cname, fns_by_cname, comps_by_cname)

let verify_clightgen_comp (c : cl_comp) (cgc : cg_comp) : cl_comp =
  if c.cc_is_struct <> cgc.cgc_is_struct then
    failwith (Printf.sprintf "parse_clight: clightgen struct/union mismatch on '%s'" c.cc_name);
  if List.length c.cc_fields <> List.length cgc.cgc_members then
    failwith (Printf.sprintf "parse_clight: clightgen field count mismatch on '%s'" c.cc_name);
  let fields' =
    List.map2 (fun f m ->
      match m with
      | CGM_Plain mnm ->
        if f.cf_is_bitfield || f.cf_name <> mnm then
          failwith (Printf.sprintf "parse_clight: clightgen plain member mismatch '%s' vs '%s' in '%s'" f.cf_name mnm c.cc_name);
        f
      | CGM_Bitfield (mnm, sz, sg, vol, align, w, pad) ->
        if not f.cf_is_bitfield || f.cf_bf_width <> w || f.cf_bf_padding <> pad || f.cf_name <> mnm then
          failwith (Printf.sprintf "parse_clight: clightgen bitfield member mismatch '%s' in '%s'" f.cf_name c.cc_name);
        (match f.cf_type with
         | TInt (fsz, fsg, fvol) when fsz = sz && fsg = sg && fvol = vol ->
           { f with cf_alignas = (match align with Some _ -> align | None -> f.cf_alignas) }
         | _ ->
           failwith (Printf.sprintf "parse_clight: clightgen bitfield type mismatch '%s' in '%s'" f.cf_name c.cc_name))
    ) c.cc_fields cgc.cgc_members
  in
  { c with cc_fields = fields' }

let rec cg_expr_has_float = function
  | CGE_Float32 _ | CGE_Float64 _ -> true
  | CGE_Deref e | CGE_Addrof e | CGE_Unop (_, e) | CGE_Cast e | CGE_Field e -> cg_expr_has_float e
  | CGE_Binop (_, e1, e2) -> cg_expr_has_float e1 || cg_expr_has_float e2
  | CGE_Other -> false

let rec cg_stmt_has_float = function
  | CGS_Skip | CGS_Break | CGS_Continue | CGS_Goto | CGS_Return None -> false
  | CGS_Assign (l, r) -> cg_expr_has_float l || cg_expr_has_float r
  | CGS_Set r | CGS_Return (Some r) -> cg_expr_has_float r
  | CGS_Call (fn, args) -> cg_expr_has_float fn || List.exists cg_expr_has_float args
  | CGS_Builtin args -> List.exists cg_expr_has_float args
  | CGS_Seq (a, b) | CGS_Loop (a, b) -> cg_stmt_has_float a || cg_stmt_has_float b
  | CGS_If (c, t, e) -> cg_expr_has_float c || cg_stmt_has_float t || cg_stmt_has_float e
  | CGS_Switch (e, bs) -> cg_expr_has_float e || List.exists cg_stmt_has_float bs
  | CGS_Label s -> cg_stmt_has_float s

let merge_clightgen_global (ptr64 : bool) (g : cl_global) (cg_inits : cg_init list) : cl_global =
  let ptr_sz = if ptr64 then 8 else 4 in
  let float_at_ofs : (int, bool * Z.t) Hashtbl.t = Hashtbl.create 16 in
  let ofs = ref 0 in
  List.iter (function
    | CGI_Bytes n -> ofs := !ofs + n
    | CGI_Float32 b -> Hashtbl.replace float_at_ofs !ofs (true, b); ofs := !ofs + 4
    | CGI_Float64 b -> Hashtbl.replace float_at_ofs !ofs (false, b); ofs := !ofs + 8
  ) cg_inits;
  if Hashtbl.length float_at_ofs = 0 then g
  else
    let cur = ref 0 in
    let new_init =
      List.map (fun item ->
        let item_ofs = !cur in
        let item_sz =
          match item with
          | CI_Int8 _ -> 1 | CI_Int16 _ -> 2 | CI_Int32 _ | CI_Float32 _ -> 4
          | CI_Int64 _ | CI_Float64 _ -> 8 | CI_Space n -> n | CI_Addrof _ -> ptr_sz
        in
        cur := !cur + item_sz;
        match Hashtbl.find_opt float_at_ofs item_ofs with
        | None -> item
        | Some (true, exact_b) ->
          (match item with
           | CI_Float32 lc_b ->
             if float32_consistent lc_b exact_b then CI_Float32 exact_b
             else failwith (Printf.sprintf "parse_clight: clightgen float32 initializer mismatch on '%s' at offset %d" g.cg_name item_ofs)
           | CI_Int32 z when float32_matches_int exact_b false z -> CI_Float32 exact_b
           | CI_Space 4 when Z.equal exact_b Z.zero -> CI_Float32 Z.zero
           | _ -> failwith (Printf.sprintf "parse_clight: clightgen float32 initializer kind mismatch on '%s' at offset %d" g.cg_name item_ofs))
        | Some (false, exact_b) ->
          (match item with
           | CI_Float64 lc_b ->
             if float64_consistent lc_b exact_b then CI_Float64 exact_b
             else failwith (Printf.sprintf "parse_clight: clightgen float64 initializer mismatch on '%s' at offset %d" g.cg_name item_ofs)
           | CI_Int64 z when float64_matches_int exact_b false z -> CI_Float64 exact_b
           | CI_Space 8 when Z.equal exact_b Z.zero -> CI_Float64 Z.zero
           | _ -> failwith (Printf.sprintf "parse_clight: clightgen float64 initializer kind mismatch on '%s' at offset %d" g.cg_name item_ofs))
      ) g.cg_init
    in
    { g with cg_init = new_init }

let rec merge_clightgen_expr (fn_nm : string) (e : cl_expr) (cg : cg_expr) : cl_expr =
  match cg with
  | CGE_Other -> e
  | CGE_Float64 exact_b ->
    (match e with
     | EConstFloat64 (lc_b, _) ->
       if float64_consistent lc_b exact_b then EConstFloat64 (exact_b, TFloat (F64, false))
       else failwith (Printf.sprintf "parse_clight: clightgen float64 expression mismatch in '%s'" fn_nm)
     | EConstFloat32 (lc_b, _) ->
       if float64_matches_f32_coercion lc_b exact_b then EConstFloat64 (exact_b, TFloat (F64, false))
       else failwith (Printf.sprintf "parse_clight: clightgen float64/f32 expression mismatch in '%s'" fn_nm)
     | EConstInt (z, _) | EConstLong (z, _) ->
       if float64_matches_int exact_b false z then EConstFloat64 (exact_b, TFloat (F64, false))
       else failwith (Printf.sprintf "parse_clight: clightgen float64/int expression mismatch in '%s'" fn_nm)
     | EUnop (UNeg, (EConstInt (z, _) | EConstLong (z, _)), _) ->
       if float64_matches_int exact_b true z then EConstFloat64 (exact_b, TFloat (F64, false))
       else failwith (Printf.sprintf "parse_clight: clightgen float64/-int expression mismatch in '%s'" fn_nm)
     | ECast (inner, _) -> merge_clightgen_expr fn_nm inner cg
     | _ -> failwith (Printf.sprintf "parse_clight: clightgen float64 expression shape mismatch in '%s'" fn_nm))
  | CGE_Float32 exact_b ->
    (match e with
     | EConstFloat32 (lc_b, _) ->
       if float32_consistent lc_b exact_b then EConstFloat32 (exact_b, TFloat (F32, false))
       else failwith (Printf.sprintf "parse_clight: clightgen float32 expression mismatch in '%s'" fn_nm)
     | EConstFloat64 (lc_b, _) ->
       if float32_matches_f64_coercion lc_b exact_b then EConstFloat32 (exact_b, TFloat (F32, false))
       else failwith (Printf.sprintf "parse_clight: clightgen float32/f64 expression mismatch in '%s'" fn_nm)
     | EConstInt (z, _) | EConstLong (z, _) ->
       if float32_matches_int exact_b false z then EConstFloat32 (exact_b, TFloat (F32, false))
       else failwith (Printf.sprintf "parse_clight: clightgen float32/int expression mismatch in '%s'" fn_nm)
     | EUnop (UNeg, (EConstInt (z, _) | EConstLong (z, _)), _) ->
       if float32_matches_int exact_b true z then EConstFloat32 (exact_b, TFloat (F32, false))
       else failwith (Printf.sprintf "parse_clight: clightgen float32/-int expression mismatch in '%s'" fn_nm)
     | ECast (inner, _) -> merge_clightgen_expr fn_nm inner cg
     | _ -> failwith (Printf.sprintf "parse_clight: clightgen float32 expression shape mismatch in '%s'" fn_nm))
  | CGE_Unop ("Oneg", CGE_Float64 inner_b) ->
    let neg_b = Z.logxor inner_b z_sign64 in
    (match e with
     | EConstFloat64 (lc_b, _) when float64_consistent lc_b neg_b ->
       EConstFloat64 (neg_b, TFloat (F64, false))
     | EConstFloat32 (lc_b, _) when float64_matches_f32_coercion lc_b neg_b ->
       EConstFloat64 (neg_b, TFloat (F64, false))
     | EConstInt (z, _) | EConstLong (z, _) when float64_matches_int neg_b false z ->
       EConstFloat64 (neg_b, TFloat (F64, false))
     | EUnop (UNeg, inner, _) ->
       let inner' = merge_clightgen_expr fn_nm inner (CGE_Float64 inner_b) in
       EUnop (UNeg, inner', typeof_expr inner')
     | ECast (inner, _) -> merge_clightgen_expr fn_nm inner cg
     | _ -> failwith (Printf.sprintf "parse_clight: clightgen neg float64 mismatch in '%s'" fn_nm))
  | CGE_Unop ("Oneg", CGE_Float32 inner_b) ->
    let neg_b = Z.logxor inner_b z_sign32 in
    (match e with
     | EConstFloat32 (lc_b, _) when float32_consistent lc_b neg_b ->
       EConstFloat32 (neg_b, TFloat (F32, false))
     | EConstFloat64 (lc_b, _) when float32_matches_f64_coercion lc_b neg_b ->
       EConstFloat32 (neg_b, TFloat (F32, false))
     | EConstInt (z, _) | EConstLong (z, _) when float32_matches_int neg_b false z ->
       EConstFloat32 (neg_b, TFloat (F32, false))
     | EUnop (UNeg, inner, _) ->
       let inner' = merge_clightgen_expr fn_nm inner (CGE_Float32 inner_b) in
       EUnop (UNeg, inner', typeof_expr inner')
     | ECast (inner, _) -> merge_clightgen_expr fn_nm inner cg
     | _ -> failwith (Printf.sprintf "parse_clight: clightgen neg float32 mismatch in '%s'" fn_nm))
  | CGE_Unop (_, cg1) ->
    (match e with
     | EUnop (op, e1, t) ->
       let e1' = merge_clightgen_expr fn_nm e1 cg1 in
       let t' = match op with UNotbool -> t | _ -> if typeof_expr e1' <> typeof_expr e1 then typeof_expr e1' else t in
       EUnop (op, e1', t')
     | ECast (inner, ty) ->
       let inner' = merge_clightgen_expr fn_nm inner cg in
       if typeof_expr inner' = ty then inner' else ECast (inner', ty)
     | _ -> e)
  | CGE_Binop (_, cg1, cg2) ->
    (match e with
     | EBinop (op, e1, e2, t) ->
       let e1' = merge_clightgen_expr fn_nm e1 cg1 in
       let e2' = merge_clightgen_expr fn_nm e2 cg2 in
       let t' =
         match op with
         | BEq | BNe | BLt | BGt | BLe | BGe -> t
         | BAdd | BSub | BMul | BDiv | BMod ->
           if typeof_expr e1' <> typeof_expr e1 || typeof_expr e2' <> typeof_expr e2 then
             promote_arith_type (typeof_expr e1') (typeof_expr e2')
           else t
         | _ -> t
       in
       EBinop (op, e1', e2', t')
     | ECast (inner, ty) ->
       let inner' = merge_clightgen_expr fn_nm inner cg in
       if typeof_expr inner' = ty then inner' else ECast (inner', ty)
     | _ -> e)
  | CGE_Cast cg1 ->
    (match e with
     | ECast (e1, ty) -> ECast (merge_clightgen_expr fn_nm e1 cg1, ty)
     | _ -> merge_clightgen_expr fn_nm e cg1)
  | CGE_Deref cg1 ->
    (match e with EDeref (e1, ty) -> EDeref (merge_clightgen_expr fn_nm e1 cg1, ty) | _ -> e)
  | CGE_Addrof cg1 ->
    (match e with EAddrof (e1, ty) -> EAddrof (merge_clightgen_expr fn_nm e1 cg1, ty) | _ -> e)
  | CGE_Field cg1 ->
    (match e with EField (e1, f, ty) -> EField (merge_clightgen_expr fn_nm e1 cg1, f, ty) | _ -> e)

let rec flatten_cl_stmts acc = function
  | SSkip -> acc
  | SSeq (a, b) -> flatten_cl_stmts (flatten_cl_stmts acc a) b
  | s -> s :: acc

let rec flatten_cg_stmts acc = function
  | CGS_Skip -> acc
  | CGS_Seq (a, b) -> flatten_cg_stmts (flatten_cg_stmts acc a) b
  | s -> s :: acc

let rec merge_clightgen_stmt (fn_nm : string) (s : cl_stmt) (cg : cg_stmt) : cl_stmt =
  if not (cg_stmt_has_float cg) then s
  else
    let cl_list = List.rev (flatten_cl_stmts [] s) in
    let cg_list = List.rev (flatten_cg_stmts [] cg) in
    let rec walk_lists cls cgs acc =
      match cls, cgs with
      | [], [] -> seq_of_list (List.rev acc)
      | (cl_h :: cl_t), (CGS_Loop (cg_b, CGS_Break) :: cg_t) when (match cl_h with SLoop _ -> false | _ -> true) ->
        let unpacked = List.rev (flatten_cg_stmts [] cg_b) in
        walk_lists (cl_h :: cl_t) (unpacked @ cg_t) acc
      | (cl_h :: cl_t), (CGS_Set CGE_Other :: cg_t)
          when (match cl_h with SSet _ -> false | _ -> true)
            && List.length cg_t >= List.length (cl_h :: cl_t) ->
        walk_lists (cl_h :: cl_t) cg_t acc
      | cl_h :: cl_t, cg_h :: cg_t ->
        walk_lists cl_t cg_t (merge_one cl_h cg_h :: acc)
      | rest, [] -> seq_of_list (List.rev acc @ rest)
      | [], _ -> seq_of_list (List.rev acc)
    and merge_one cl_s cg_s =
      if not (cg_stmt_has_float cg_s) then cl_s
      else
        match cl_s, cg_s with
        | SAssign (l, r), CGS_Assign (cgl, cgr) ->
          SAssign (merge_clightgen_expr fn_nm l cgl, merge_clightgen_expr fn_nm r cgr)
        | SAssign (l, r), CGS_Set cgr ->
          SAssign (l, merge_clightgen_expr fn_nm r cgr)
        | SSet (k, r), CGS_Set cgr ->
          SSet (k, merge_clightgen_expr fn_nm r cgr)
        | SCall (ret, fn, args), CGS_Call (cgfn, cgargs) when List.length args = List.length cgargs ->
          SCall (ret, merge_clightgen_expr fn_nm fn cgfn, List.map2 (merge_clightgen_expr fn_nm) args cgargs)
        | SVolatileLoad (k, a, t), CGS_Builtin [ cga ] ->
          SVolatileLoad (k, merge_clightgen_expr fn_nm a cga, t)
        | SVolatileStore (a, r, t), CGS_Builtin [ cga; cgr ] ->
          SVolatileStore (merge_clightgen_expr fn_nm a cga, merge_clightgen_expr fn_nm r cgr, t)
        | SIf (c, t, e), CGS_If (cgc, cgt, cge) ->
          SIf (merge_clightgen_expr fn_nm c cgc, merge_clightgen_stmt fn_nm t cgt, merge_clightgen_stmt fn_nm e cge)
        | SLoop (b, inc), CGS_Loop (cgb, cginc) ->
          SLoop (merge_clightgen_stmt fn_nm b cgb, merge_clightgen_stmt fn_nm inc cginc)
        | SSwitch (e, cases), CGS_Switch (cge, cgbs) when List.length cases = List.length cgbs ->
          SSwitch (merge_clightgen_expr fn_nm e cge,
                   List.map2 (fun (k, b) cgb -> (k, merge_clightgen_stmt fn_nm b cgb)) cases cgbs)
        | SReturn (Some e), CGS_Return (Some cge) ->
          SReturn (Some (merge_clightgen_expr fn_nm e cge))
        | SLabel (lbl, b), CGS_Label cgb ->
          SLabel (lbl, merge_clightgen_stmt fn_nm b cgb)
        | _ -> cl_s
    in
    walk_lists cl_list cg_list []

let parse_file ?(ptr64 = true) ?(char_signed = true) ?(clightgen_v : string option) (src : string) : cl_prog =
  let toks = tokenize src in
  check_balanced_delimiters toks;
  let st = {
    toks; pos = 0; ptr64; char_signed;
    comps = Hashtbl.create 16; comp_order = ref [];
    globals = Hashtbl.create 32; global_list = ref [];
    fn_sigs = Hashtbl.create 32; fn_list = ref [];
    extern_list = ref []; vars = Hashtbl.create 16; temps = Hashtbl.create 16;
    cur_ret_ty = TVoid; asm_counter = 0;
  } in
  (* Pre-declare CompCert 3.18 non-variadic built-in intrinsics (strictly excluding
     variadic builtins such as __builtin_va_start). *)
  let t_i32s = TInt (I32, Signed, false) in
  let t_u16 = TInt (I16, Unsigned, false) in
  let t_u32 = TInt (I32, Unsigned, false) in
  let t_ulong = if ptr64 then TLong (Unsigned, false) else t_u32 in
  let t_u64 = TLong (Unsigned, false) in
  let t_f32 = TFloat (F32, false) in
  let t_f64 = TFloat (F64, false) in
  List.iter (fun (nm, ty) -> Hashtbl.replace st.fn_sigs nm ty) [
    ("__builtin_clz", TFunc ([ t_u32 ], t_i32s, false));
    ("__builtin_clzl", TFunc ([ t_ulong ], t_i32s, false));
    ("__builtin_clzll", TFunc ([ t_u64 ], t_i32s, false));
    ("__builtin_ctz", TFunc ([ t_u32 ], t_i32s, false));
    ("__builtin_ctzl", TFunc ([ t_ulong ], t_i32s, false));
    ("__builtin_ctzll", TFunc ([ t_u64 ], t_i32s, false));
    ("__builtin_bswap16", TFunc ([ t_u16 ], t_u16, false));
    ("__builtin_bswap32", TFunc ([ t_u32 ], t_u32, false));
    ("__builtin_bswap64", TFunc ([ t_u64 ], t_u64, false));
    ("__builtin_fabs", TFunc ([ t_f64 ], t_f64, false));
    ("__builtin_fabsf", TFunc ([ t_f32 ], t_f32, false));
    ("__builtin_fsqrt", TFunc ([ t_f64 ], t_f64, false));
  ];
  (* Pass 1: parse composites and collect all top-level global & function types
     so forward references to later globals/functions resolve cleanly. *)
  let pending_globals = ref [] in
  let pending_fns = ref [] in
  while peek st <> TEof do
    if try_sym st ";" then ()
    else if try_parse_toplevel_struct st then ()
    else begin
      let (bt, is_ext, base_is_const, _) = parse_base_type st in
      let (nm_opt, _, full_ty, params_opt, decl_const_opt) = parse_declarator_with_const st bt in
      let is_const =
        let raw_const = match decl_const_opt with Some c -> c | None -> base_is_const in
        raw_const && not (is_volatile_ty full_ty)
      in
      let nm =
        match nm_opt with
        | Some s when s <> "" -> s
        | _ -> failwith (Printf.sprintf "parse_clight: unnamed top-level declaration at token %d" st.pos)
      in
      reject_non_comp_layout_attrs ("top-level " ^ nm) (parse_attributes st);
      match params_opt with
      | Some (params, is_va) ->
        let ret_ty =
          match full_ty with
          | TFunc (_, r, _) -> r
          | _ -> failwith (Printf.sprintf "parse_clight: expected function type for '%s' at token %d" nm st.pos)
        in
        Hashtbl.replace st.fn_sigs nm full_ty;
        if is_sym st "{" then begin
          if is_va then
            failwith (Printf.sprintf "parse_clight: unsupported variadic function definition '%s'" nm);
          let body_pos = st.pos in
          skip_balanced_braces st;
          pending_fns := (nm, ret_ty, params, body_pos) :: !pending_fns
        end else begin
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
          let init_pos_opt =
            if try_sym st "=" then begin
              let p = st.pos in
              skip_init_to_semicolon st;
              Some p
            end else begin
              eat_sym st ";";
              None
            end
          in
          pending_globals := (nm, full_ty, is_const, init_pos_opt) :: !pending_globals
        end
    end
  done;
  let eof_pos = st.pos in
  (* Pass 2: parse deferred global initializers and function bodies in declaration order. *)
  let expand_wstrlit_spaces (inits : cl_init list) : cl_init list =
    List.concat_map (function
      | CI_Space n when n >= 0 && n mod 4 = 0 -> List.init (n / 4) (fun _ -> CI_Int32 Z.zero)
      | other -> [ other ]
    ) inits
  in
  let expand_func_strlit_spaces (inits : cl_init list) : cl_init list =
    List.concat_map (function
      | CI_Space n when n >= 0 -> List.init n (fun _ -> CI_Int8 Z.zero)
      | other -> [ other ]
    ) inits
  in
  let normalize_byte_array_inits (inits : cl_init list) : cl_init list =
    let rec strip_rev acc_z = function
      | CI_Space n :: tl when n >= 0 -> strip_rev (acc_z + n) tl
      | CI_Int8 z :: tl when Z.equal z Z.zero -> strip_rev (acc_z + 1) tl
      | rest -> (List.rev rest, acc_z)
    in
    let (prefix, trailing_z) = strip_rev 0 (List.rev inits) in
    let expanded_prefix =
      List.concat_map (function
        | CI_Space n when n >= 0 -> List.init n (fun _ -> CI_Int8 Z.zero)
        | other -> [ other ]
      ) prefix
    in
    if trailing_z > 0 then expanded_prefix @ [ CI_Space trailing_z ]
    else expanded_prefix
  in
  List.iter (fun (nm, full_ty, is_const, init_pos_opt) ->
    let is_byte_array =
      match full_ty with
      | TArray (TInt (I8, _, false), _, false) -> true
      | _ -> false
    in
    let is_hoisted_wstr =
      String.starts_with ~prefix:"__stringlit_" nm &&
      (match full_ty with
       | TArray (TInt (I32, _, false), _, false) -> true
       | _ -> false)
    in
    let is_hoisted_str =
      String.starts_with ~prefix:"__stringlit_" nm && is_byte_array
    in
    let is_func_strlit =
      is_const &&
      (nm = "__func__" || String.starts_with ~prefix:"__func____" nm ||
       nm = "__PRETTY_FUNCTION__" || String.starts_with ~prefix:"__PRETTY_FUNCTION____" nm ||
       nm = "__FUNCTION__" || String.starts_with ~prefix:"__FUNCTION____" nm) &&
      is_byte_array
    in
    let init =
      match init_pos_opt with
      | Some p ->
        st.pos <- p;
        let res = parse_global_init ~preserve_zeros:(is_hoisted_wstr || is_hoisted_str || is_func_strlit) st full_ty in
        eat_sym st ";";
        if is_hoisted_wstr then expand_wstrlit_spaces res
        else if is_hoisted_str || is_func_strlit then expand_func_strlit_spaces res
        else if is_byte_array then normalize_byte_array_inits res
        else res
      | None ->
        let raw = [ CI_Space (sizeof_cl st full_ty) ] in
        if is_hoisted_wstr then expand_wstrlit_spaces raw
        else if is_hoisted_str || is_func_strlit then expand_func_strlit_spaces raw
        else raw
    in
    st.global_list := {
      cg_name = nm; cg_type = full_ty; cg_readonly = is_const;
      cg_volatile = is_volatile_ty full_ty; cg_init = init;
    } :: !(st.global_list)
  ) (List.rev !pending_globals);
  List.iter (fun (nm, ret_ty, params, body_pos) ->
    st.pos <- body_pos;
    parse_function_body st nm ret_ty params
  ) (List.rev !pending_fns);
  st.pos <- eof_pos;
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
  let referenced_comps : (string, unit) Hashtbl.t = Hashtbl.create 16 in
  let rec mark_cl_value_type = function
    | TStruct (nm, _) | TUnion (nm, _) ->
      if not (Hashtbl.mem referenced_comps nm) then begin
        Hashtbl.replace referenced_comps nm ();
        match Hashtbl.find_opt st.comps nm with
        | Some comp -> List.iter (fun f -> mark_cl_value_type f.cf_type) comp.cc_fields
        | None -> ()
      end
    | TArray (et, _, _) -> mark_cl_value_type et
    | TFunc (args, ret, _) ->
      List.iter mark_cl_value_type args;
      mark_cl_value_type ret
    | TPtr (TFunc _ as ft, _) -> mark_cl_value_type ft
    | _ -> ()
  in
  let rec mark_cl_expr = function
    | EConstInt (_, t) | EConstLong (_, t) | EConstFloat32 (_, t) | EConstFloat64 (_, t)
    | EVar (_, t) | ETemp (_, t) -> mark_cl_value_type t
    | EDeref (e1, t) -> mark_cl_expr e1; mark_cl_value_type t
    | EAddrof (e1, t) -> mark_cl_expr e1; mark_cl_value_type t
    | EUnop (_, e1, t) -> mark_cl_expr e1; mark_cl_value_type t
    | EBinop (_, e1, e2, t) -> mark_cl_expr e1; mark_cl_expr e2; mark_cl_value_type t
    | ECast (e1, t) -> mark_cl_expr e1; mark_cl_value_type t
    | EField (base, _, t) ->
      mark_cl_expr base;
      mark_cl_value_type t
    | ESizeof (a, t) | EAlignof (a, t) -> mark_cl_value_type a; mark_cl_value_type t
  in
  let rec mark_cl_stmt = function
    | SSkip | SBreak | SContinue | SReturn None | SAsm _ | SGoto _ -> ()
    | SLabel (_, s) -> mark_cl_stmt s
    | SAssign (l, r) -> mark_cl_expr l; mark_cl_expr r
    | SSet (_, r) -> mark_cl_expr r
    | SCall (_, fn, args) -> mark_cl_expr fn; List.iter mark_cl_expr args
    | SVolatileLoad (_, a, t) -> mark_cl_expr a; mark_cl_value_type t
    | SVolatileStore (a, r, t) -> mark_cl_expr a; mark_cl_expr r; mark_cl_value_type t
    | SSeq (SSet (k, EConstInt (z, _)), SIf (ETemp (k2, _), t, e)) when k = k2 ->
      if Z.equal z Z.zero then mark_cl_stmt e else mark_cl_stmt t
    | SSeq (SSet (k, EConstInt (z, _)), SSeq (SIf (ETemp (k2, _), t, e), rest)) when k = k2 ->
      (if Z.equal z Z.zero then mark_cl_stmt e else mark_cl_stmt t);
      mark_cl_stmt rest
    | SSeq (a, b) -> mark_cl_stmt a; mark_cl_stmt b
    | SIf (c, t, e) -> mark_cl_expr c; mark_cl_stmt t; mark_cl_stmt e
    | SLoop (b, inc) -> mark_cl_stmt b; mark_cl_stmt inc
    | SSwitch (e, cs) -> mark_cl_expr e; List.iter (fun (_, b) -> mark_cl_stmt b) cs
    | SReturn (Some e) -> mark_cl_expr e
  in
  let globals_rev = List.rev !(st.global_list) in
  let fns_rev = List.rev !(st.fn_list) in
  List.iter (fun g -> mark_cl_value_type g.cg_type) globals_rev;
  List.iter (fun ex -> if ex.ce_is_func then mark_cl_value_type ex.ce_type) externs;
  List.iter (fun f ->
    mark_cl_value_type f.fn_return;
    List.iter (fun (_, ty) -> mark_cl_value_type ty) f.fn_params;
    List.iter (fun (_, ty) -> mark_cl_value_type ty) f.fn_vars;
    List.iter (fun (_, ty) -> mark_cl_value_type ty) f.fn_temps;
    mark_cl_stmt f.fn_body
  ) fns_rev;
  let comps_used =
    List.filter (fun c -> Hashtbl.mem referenced_comps c.cc_name) (List.rev !(st.comp_order))
  in
  let comps_final, globals_final, fns_final =
    match clightgen_v with
    | None -> (comps_used, globals_rev, fns_rev)
    | Some cg_src ->
      let (cg_globals, cg_fns, cg_comps) = parse_clightgen_v ptr64 cg_src in
      let cs =
        List.map (fun c ->
          match Hashtbl.find_opt cg_comps c.cc_name with
          | Some cgc -> verify_clightgen_comp c cgc
          | None -> c
        ) comps_used
      in
      let gs =
        List.map (fun g ->
          match Hashtbl.find_opt cg_globals g.cg_name with
          | Some cg_inits -> merge_clightgen_global ptr64 g cg_inits
          | None -> g
        ) globals_rev
      in
      let fs =
        List.map (fun f ->
          match Hashtbl.find_opt cg_fns f.fn_name with
          | Some cg_body -> { f with fn_body = merge_clightgen_stmt f.fn_name f.fn_body cg_body }
          | None -> f
        ) fns_rev
      in
      (cs, gs, fs)
  in
  let prog = {
    pr_composites = comps_final;
    pr_globals = globals_final;
    pr_functions = fns_final;
    pr_externs = externs;
  } in
  verify_prog_completeness st prog;
  prog
