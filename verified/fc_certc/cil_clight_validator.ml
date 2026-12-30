(* Native CLI wrapper around the Rocq-extracted CilClightBridge_core v3
   translation validator, machdep lockstep checker, checked Multi-TU linker
   (ID bijection + audited extern-spec table), and CertifiedEvaChecker. *)

module BigZ = Z
open Cil_clight_bridge_core_rocq
module J = Yojson.Safe
module JU = Yojson.Safe.Util
module P = Parse_clight

let z = BigZ.of_int
let zs = BigZ.of_string

let name_to_zlist (s : string) : BigZ.t list =
  List.init (String.length s) (fun i -> z (Char.code s.[i]))

(* ========================================================================= *)
(* Shared deterministic symbol tables (positive Z IDs)                       *)
(* ========================================================================= *)

type cil_anon_full_sig =
  bool * int * int * bool * int * (string * int * bool * int * int * bool * int option * string) list

type id_tables = {
  syms : (string, BigZ.t) Hashtbl.t;
  next_sym : int ref;
  comps : (string, BigZ.t) Hashtbl.t;
  canonical_comps : (string, BigZ.t) Hashtbl.t;
  anon_cil_comps : (string, (string * cil_anon_full_sig * BigZ.t) list) Hashtbl.t;
  next_comp : int ref;
  fields : (string, BigZ.t) Hashtbl.t;
  next_field : int ref;
  cil_temps : (string, BigZ.t) Hashtbl.t;
  next_cil_temp : int ref;
  labels : (string, BigZ.t) Hashtbl.t;
  next_label : int ref;
}

let create_tables () = {
  syms = Hashtbl.create 64;
  next_sym = ref 1;
  comps = Hashtbl.create 16;
  canonical_comps = Hashtbl.create 16;
  anon_cil_comps = Hashtbl.create 16;
  next_comp = ref 1;
  fields = Hashtbl.create 32;
  next_field = ref 1;
  cil_temps = Hashtbl.create 32;
  next_cil_temp = ref 1;
  labels = Hashtbl.create 16;
  next_label = ref 1;
}

let intern tbl counter name =
  match Hashtbl.find_opt tbl name with
  | Some id -> id
  | None ->
    let id = z !counter in
    incr counter;
    Hashtbl.replace tbl name id;
    id

let sym_id t name = intern t.syms t.next_sym name
let field_id t name = intern t.fields t.next_field name
let cil_temp_id t name = intern t.cil_temps t.next_cil_temp name
let label_id t name = intern t.labels t.next_label name

let comp_id t name =
  match Hashtbl.find_opt t.comps name with
  | Some id -> id
  | None ->
    let id = z !(t.next_comp) in
    incr t.next_comp;
    Hashtbl.replace t.comps name id;
    Hashtbl.replace t.canonical_comps name id;
    id

let fresh_cil_temp t =
  let id = z !(t.next_cil_temp) in
  incr t.next_cil_temp;
  id

let bindings_of_hashtbl (ht : (string, BigZ.t) Hashtbl.t) : id_binding list =
  Hashtbl.fold (fun nm id acc -> Mk_id_binding (name_to_zlist nm, id) :: acc) ht []
  |> List.sort (fun a b -> BigZ.compare (ib_id a) (ib_id b))

let error_name = function
  | MachdepMismatch _ -> "MachdepMismatch"
  | TypeOrSignednessMismatch _ -> "TypeOrSignednessMismatch"
  | ImplicitCastMismatch _ -> "ImplicitCastMismatch"
  | VolatileMismatch _ -> "VolatileMismatch"
  | BitfieldUnsupported _ -> "BitfieldUnsupported"
  | EvalOrderSideEffectHazard _ -> "EvalOrderSideEffectHazard"
  | FloatLiteralMismatch _ -> "FloatLiteralMismatch"
  | UnsupportedAsmOrGnuExt _ -> "UnsupportedAsmOrGnuExt"
  | ControlFlowMismatch _ -> "ControlFlowMismatch"
  | GlobalInitMismatch _ -> "GlobalInitMismatch"
  | DuplicateStrongSymbol _ -> "DuplicateStrongSymbol"
  | CrossTuInterfaceMismatch _ -> "CrossTuInterfaceMismatch"
  | UnresolvedExtern _ -> "UnresolvedExtern"
  | CrossTuCompositeMismatch _ -> "CrossTuCompositeMismatch"

(* ========================================================================= *)
(* Target configuration & audited Stage 48 libc extern-spec catalogue        *)
(* ========================================================================= *)

let target_cfg_of_name = function
  | "x86_64-linux" -> (api_x86_64_compcert_cfg, true, true, true)
  | "aarch64-linux" -> (api_aarch64_compcert_cfg, true, false, false)
  | "riscv64-linux" -> (api_riscv64_compcert_cfg, true, false, true)
  | "x86_32-linux" -> (Mk_compcert_target_cfg (false, false, true, z 4, z 4), false, true, true)
  | "powerpc-linux" -> (Mk_compcert_target_cfg (false, true, false, z 8, z 8), false, false, true)
  | other -> failwith ("Unknown target: " ^ other)

let audited_extern_catalogue (ptr64 : bool) (char_signed : bool)
    : (string * btype * extern_effect_class * string) list =
  let t_void = BTvoid in
  let t_i32s = BTint (BI32, BSigned, false) in
  let t_u16 = BTint (BI16, BUnsigned, false) in
  let t_u32 = BTint (BI32, BUnsigned, false) in
  let t_long_s = if ptr64 then BTlong (BSigned, false) else t_i32s in
  let t_ulong = if ptr64 then BTlong (BUnsigned, false) else BTint (BI32, BUnsigned, false) in
  let t_ll_s = BTlong (BSigned, false) in
  let t_size = t_ulong in
  let t_f32 = BTfloat (BF32, false) in
  let t_f64 = BTfloat (BF64, false) in
  let t_char = BTint (BI8, (if char_signed then BSigned else BUnsigned), false) in
  let t_void_p = BTpointer (BTvoid, false) in
  let t_char_p = BTpointer (t_char, false) in
  let t_char_pp = BTpointer (t_char_p, false) in
  [
    (* ExtIoPure *)
    ("putchar", BTfunction ([ t_i32s ], t_i32s), ExtIoPure, "putchar(int) -> int");
    ("puts", BTfunction ([ t_char_p ], t_i32s), ExtIoPure, "puts(const char*) -> int");
    ("exit", BTfunction ([ t_i32s ], t_void), ExtIoPure, "exit(int) -> void");
    ("abort", BTfunction ([], t_void), ExtIoPure, "abort(void) -> void");
    (* ExtPure *)
    ("abs", BTfunction ([ t_i32s ], t_i32s), ExtPure, "abs(int) -> int");
    ("labs", BTfunction ([ t_long_s ], t_long_s), ExtPure, "labs(long) -> long");
    ("llabs", BTfunction ([ t_ll_s ], t_ll_s), ExtPure, "llabs(long long) -> long long");
    ("tolower", BTfunction ([ t_i32s ], t_i32s), ExtPure, "tolower(int) -> int");
    ("toupper", BTfunction ([ t_i32s ], t_i32s), ExtPure, "toupper(int) -> int");
    ("fabs", BTfunction ([ t_f64 ], t_f64), ExtPure, "fabs(double) -> double");
    ("sqrt", BTfunction ([ t_f64 ], t_f64), ExtPure, "sqrt(double) -> double");
    ("exp", BTfunction ([ t_f64 ], t_f64), ExtPure, "exp(double) -> double");
    ("pow", BTfunction ([ t_f64; t_f64 ], t_f64), ExtPure, "pow(double, double) -> double");
    ("ldexp", BTfunction ([ t_f64; t_i32s ], t_f64), ExtPure, "ldexp(double, int) -> double");
    ("floor", BTfunction ([ t_f64 ], t_f64), ExtPure, "floor(double) -> double");
    ("ceil", BTfunction ([ t_f64 ], t_f64), ExtPure, "ceil(double) -> double");
    ("rint", BTfunction ([ t_f64 ], t_f64), ExtPure, "rint(double) -> double");
    ("copysign", BTfunction ([ t_f64; t_f64 ], t_f64), ExtPure, "copysign(double, double) -> double");
    ("scalbn", BTfunction ([ t_f64; t_i32s ], t_f64), ExtPure, "scalbn(double, int) -> double");
    ("sin", BTfunction ([ t_f64 ], t_f64), ExtPure, "sin(double) -> double");
    ("cos", BTfunction ([ t_f64 ], t_f64), ExtPure, "cos(double) -> double");
    ("log", BTfunction ([ t_f64 ], t_f64), ExtPure, "log(double) -> double");
    ("atan2", BTfunction ([ t_f64; t_f64 ], t_f64), ExtPure, "atan2(double, double) -> double");
    ("fmod", BTfunction ([ t_f64; t_f64 ], t_f64), ExtPure, "fmod(double, double) -> double");
    ("fabsf", BTfunction ([ t_f32 ], t_f32), ExtPure, "fabsf(float) -> float");
    ("sqrtf", BTfunction ([ t_f32 ], t_f32), ExtPure, "sqrtf(float) -> float");
    ("cbrtf", BTfunction ([ t_f32 ], t_f32), ExtPure, "cbrtf(float) -> float");
    ("ntohl", BTfunction ([ t_u32 ], t_u32), ExtPure, "ntohl(uint32_t) -> uint32_t");
    ("htonl", BTfunction ([ t_u32 ], t_u32), ExtPure, "htonl(uint32_t) -> uint32_t");
    ("ntohs", BTfunction ([ t_u16 ], t_u16), ExtPure, "ntohs(uint16_t) -> uint16_t");
    ("htons", BTfunction ([ t_u16 ], t_u16), ExtPure, "htons(uint16_t) -> uint16_t");
    ("getpid", BTfunction ([], t_i32s), ExtIoPure, "getpid(void) -> int");
    (* ExtReadOnlyMem *)
    ("memcmp", BTfunction ([ t_void_p; t_void_p; t_size ], t_i32s), ExtReadOnlyMem, "memcmp(const void*, const void*, size_t) -> int");
    ("memchr", BTfunction ([ t_void_p; t_i32s; t_size ], t_void_p), ExtReadOnlyMem, "memchr(const void*, int, size_t) -> void*");
    ("strcmp", BTfunction ([ t_char_p; t_char_p ], t_i32s), ExtReadOnlyMem, "strcmp(const char*, const char*) -> int");
    ("strncmp", BTfunction ([ t_char_p; t_char_p; t_size ], t_i32s), ExtReadOnlyMem, "strncmp(const char*, const char*, size_t) -> int");
    ("strlen", BTfunction ([ t_char_p ], t_size), ExtReadOnlyMem, "strlen(const char*) -> size_t");
    ("strnlen", BTfunction ([ t_char_p; t_size ], t_size), ExtReadOnlyMem, "strnlen(const char*, size_t) -> size_t");
    ("strchr", BTfunction ([ t_char_p; t_i32s ], t_char_p), ExtReadOnlyMem, "strchr(const char*, int) -> char*");
    ("strrchr", BTfunction ([ t_char_p; t_i32s ], t_char_p), ExtReadOnlyMem, "strrchr(const char*, int) -> char*");
    ("strstr", BTfunction ([ t_char_p; t_char_p ], t_char_p), ExtReadOnlyMem, "strstr(const char*, const char*) -> char*");
    ("atoi", BTfunction ([ t_char_p ], t_i32s), ExtReadOnlyMem, "atoi(const char*) -> int");
    ("strtol", BTfunction ([ t_char_p; t_char_pp; t_i32s ], t_long_s), ExtReadOnlyMem, "strtol(const char*, char**, int) -> long");
    ("strtoul", BTfunction ([ t_char_p; t_char_pp; t_i32s ], t_ulong), ExtReadOnlyMem, "strtoul(const char*, char**, int) -> unsigned long");
    (* ExtBoundedWriteDst *)
    ("memcpy", BTfunction ([ t_void_p; t_void_p; t_size ], t_void_p), ExtBoundedWriteDst, "memcpy(void*, const void*, size_t) -> void*");
    ("memmove", BTfunction ([ t_void_p; t_void_p; t_size ], t_void_p), ExtBoundedWriteDst, "memmove(void*, const void*, size_t) -> void*");
    ("memset", BTfunction ([ t_void_p; t_i32s; t_size ], t_void_p), ExtBoundedWriteDst, "memset(void*, int, size_t) -> void*");
    ("strcpy", BTfunction ([ t_char_p; t_char_p ], t_char_p), ExtBoundedWriteDst, "strcpy(char*, const char*) -> char*");
    ("strncpy", BTfunction ([ t_char_p; t_char_p; t_size ], t_char_p), ExtBoundedWriteDst, "strncpy(char*, const char*, size_t) -> char*");
    ("strcat", BTfunction ([ t_char_p; t_char_p ], t_char_p), ExtBoundedWriteDst, "strcat(char*, const char*) -> char*");
    ("strncat", BTfunction ([ t_char_p; t_char_p; t_size ], t_char_p), ExtBoundedWriteDst, "strncat(char*, const char*, size_t) -> char*");
    ("malloc", BTfunction ([ t_size ], t_void_p), ExtBoundedWriteDst, "malloc(size_t) -> void*");
    ("calloc", BTfunction ([ t_size; t_size ], t_void_p), ExtBoundedWriteDst, "calloc(size_t, size_t) -> void*");
    ("realloc", BTfunction ([ t_void_p; t_size ], t_void_p), ExtBoundedWriteDst, "realloc(void*, size_t) -> void*");
    ("free", BTfunction ([ t_void_p ], t_void), ExtBoundedWriteDst, "free(void*) -> void");
  ]

(* ========================================================================= *)
(* Strict JSON helpers & exact integer-range representability checks         *)
(* ========================================================================= *)

let parse_z (ctx : string) (s : string) : BigZ.t =
  try BigZ.of_string s
  with Invalid_argument _ ->
    failwith (Printf.sprintf "validate_glue: invalid integer literal in %s: %S" ctx s)

let opt_bool_field (ctx : string) (j : J.t) (field : string) (default : bool) : bool =
  match JU.(j |> member field) with
  | `Bool b -> b
  | `Null -> default
  | other ->
    failwith (Printf.sprintf "validate_glue: expected bool or null for %s.%s, got %s" ctx field (J.to_string other))

let opt_string_field (ctx : string) (j : J.t) (field : string) (default : string) : string =
  match JU.(j |> member field) with
  | `String s -> s
  | `Null -> default
  | other ->
    failwith (Printf.sprintf "validate_glue: expected string or null for %s.%s, got %s" ctx field (J.to_string other))

let opt_int_field (ctx : string) (j : J.t) (field : string) (default : int) : int =
  match JU.(j |> member field) with
  | `Int n -> n
  | `Null -> default
  | other ->
    failwith (Printf.sprintf "validate_glue: expected int or null for %s.%s, got %s" ctx field (J.to_string other))

let opt_z_field (ctx : string) (j : J.t) (field : string) (default : BigZ.t) : BigZ.t =
  match JU.(j |> member field) with
  | `String s -> parse_z (ctx ^ "." ^ field) s
  | `Null -> default
  | other ->
    failwith (Printf.sprintf "validate_glue: expected integer string or null for %s.%s, got %s" ctx field (J.to_string other))

let opt_list_field (ctx : string) (j : J.t) (field : string) : J.t list =
  match JU.(j |> member field) with
  | `List xs -> xs
  | `Null -> []
  | other ->
    failwith (Printf.sprintf "validate_glue: expected list or null for %s.%s, got %s" ctx field (J.to_string other))

let z_in_bits_range (v : BigZ.t) (bits : int) (sg : bsignedness) : bool =
  match sg with
  | BSigned ->
    let half = BigZ.shift_left BigZ.one (bits - 1) in
    BigZ.geq v (BigZ.neg half) && BigZ.leq v (BigZ.pred half)
  | BUnsigned ->
    let hi = BigZ.pred (BigZ.shift_left BigZ.one bits) in
    BigZ.geq v BigZ.zero && BigZ.leq v hi

let z_in_btype_range (v : BigZ.t) (ty : btype) : bool =
  match ty with
  | BTint (BIBool, _, false) -> BigZ.geq v BigZ.zero && BigZ.leq v BigZ.one
  | BTint (BI8, sg, false) -> z_in_bits_range v 8 sg
  | BTint (BI16, sg, false) -> z_in_bits_range v 16 sg
  | BTint (BI32, sg, false) -> z_in_bits_range v 32 sg
  | BTlong (sg, false) -> z_in_bits_range v 64 sg
  | _ -> false

(* ========================================================================= *)
(* JSON -> Rocq CIL AST conversion                                           *)
(* ========================================================================= *)

let parse_signed = function
  | "signed" -> BSigned
  | "unsigned" -> BUnsigned
  | other -> failwith ("validate_glue: unknown signedness: " ^ other)

let rec btype_of_json tbl (j : J.t) : btype =
  let k = JU.(j |> member "kind" |> to_string) in
  let vol = opt_bool_field "btype" j "volatile" false in
  match k with
  | "void" ->
    if vol then failwith "validate_glue: volatile void type unsupported"
    else BTvoid
  | "int" ->
    let sz = JU.(j |> member "size" |> to_string) in
    let sg = parse_signed JU.(j |> member "signed" |> to_string) in
    (match sz with
     | "bool" ->
       if sg <> BUnsigned then failwith "validate_glue: signed bool type unsupported"
       else BTint (BIBool, BUnsigned, vol)
     | "i8" -> BTint (BI8, sg, vol)
     | "i16" -> BTint (BI16, sg, vol)
     | "i32" -> BTint (BI32, sg, vol)
     | "i64" -> BTlong (sg, vol)
     | other -> failwith ("validate_glue: unknown int size: " ^ other))
  | "float" ->
    let fsz =
      match JU.(j |> member "size" |> to_string) with
      | "f32" -> BF32
      | "f64" -> BF64
      | other -> failwith ("validate_glue: unknown float size: " ^ other)
    in
    BTfloat (fsz, vol)
  | "pointer" -> BTpointer (btype_of_json tbl JU.(j |> member "elem"), vol)
  | "array" ->
    let len = parse_z "array.len" JU.(j |> member "len" |> to_string) in
    if BigZ.lt len BigZ.zero then
      failwith ("validate_glue: negative array length: " ^ BigZ.to_string len)
    else
      BTarray (btype_of_json tbl JU.(j |> member "elem"), len, vol)
  | "struct" -> BTstruct (comp_id tbl JU.(j |> member "name" |> to_string), vol)
  | "union" -> BTunion (comp_id tbl JU.(j |> member "name" |> to_string), vol)
  | "function" ->
    if vol then failwith "validate_glue: volatile function type unsupported"
    else
      BTfunction (List.map (btype_of_json tbl) JU.(j |> member "args" |> to_list),
                  btype_of_json tbl JU.(j |> member "ret"))
  | other -> failwith ("validate_glue: unknown btype kind: " ^ other)

let machdep_of_json (j : J.t) : cil_machdep =
  let gi k = z JU.(j |> member k |> to_int) in
  let gb k = JU.(j |> member k |> to_bool) in
  Mk_cil_machdep (
    gi "ptr_size", gb "big_endian", gb "char_signed",
    gi "sizeof_short", gi "sizeof_int", gi "sizeof_long", gi "sizeof_longlong",
    gi "sizeof_float", gi "sizeof_double",
    gi "alignof_short", gi "alignof_int", gi "alignof_long", gi "alignof_longlong",
    gi "alignof_float", gi "alignof_double", gi "alignof_ptr"
  )

let comp_of_json tbl (j : J.t) : comp_desc =
  let fields =
    List.map (fun fj ->
      Mk_field_desc (
        field_id tbl JU.(fj |> member "name" |> to_string),
        btype_of_json tbl JU.(fj |> member "type"),
        z JU.(fj |> member "offset" |> to_int),
        JU.(fj |> member "is_bitfield" |> to_bool)
      )
    ) JU.(j |> member "fields" |> to_list)
  in
  Mk_comp_desc (
    comp_id tbl JU.(j |> member "name" |> to_string),
    JU.(j |> member "is_struct" |> to_bool),
    JU.(j |> member "packed" |> to_bool),
    z JU.(j |> member "sizeof" |> to_int),
    z JU.(j |> member "alignof" |> to_int),
    fields
  )

let bf_comp_of_json tbl (j : J.t) : bf_comp_desc =
  let cname = JU.(j |> member "name" |> to_string) in
  let members =
    List.map (fun fj ->
      let fname = JU.(fj |> member "name" |> to_string) in
      let bty = btype_of_json tbl JU.(fj |> member "type") in
      let off = z JU.(fj |> member "offset" |> to_int) in
      let is_bf = opt_bool_field "field" fj "is_bitfield" false in
      if not is_bf then
        Mk_bf_member_desc (BMember_plain (field_id tbl fname, bty), off, z 0)
      else
        let w = opt_int_field "field" fj "bit_width" 0 in
        let bo = opt_int_field "field" fj "bit_offset" 0 in
        let pad = opt_bool_field "field" fj "padding" (fname = "" || w = 0) in
        let alignas =
          match JU.(fj |> member "alignas") with
          | `Int a -> Some (z a)
          | `Null -> None
          | other -> failwith ("validate_glue: invalid field.alignas: " ^ J.to_string other)
        in
        let (sz, sg, vol) =
          match bty with
          | BTint (sz, sg, vol) -> (sz, sg, vol)
          | _ -> failwith (Printf.sprintf "validate_glue: non-integer bitfield type on %s.%s" cname fname)
        in
        let fid = if pad then z 0 else field_id tbl fname in
        Mk_bf_member_desc (BMember_bitfield (fid, sz, sg, Mk_battr (vol, alignas), z w, pad), off, z bo)
    ) JU.(j |> member "fields" |> to_list)
  in
  Mk_bf_comp_desc (
    comp_id tbl cname,
    JU.(j |> member "is_struct" |> to_bool),
    JU.(j |> member "packed" |> to_bool),
    z JU.(j |> member "sizeof" |> to_int),
    z JU.(j |> member "alignof" |> to_int),
    members
  )

let comp_has_bitfield (c : comp_desc) : bool =
  List.exists (fun f -> fd_is_bitfield f) (cd_fields c)

let build_bf_field_type_map (bf_comps : bf_comp_desc list) : (string, btype) Hashtbl.t =
  let ht = Hashtbl.create 16 in
  List.iter (fun bc ->
    let cid = bcd_id bc in
    List.iter (fun md ->
      match bm_member md with
      | BMember_bitfield (fid, _, _, _, _, false) as mem ->
        let k = BigZ.to_string cid ^ ":" ^ BigZ.to_string fid in
        Hashtbl.replace ht k (bmember_type mem)
      | _ -> ()
    ) (bcd_members bc)
  ) bf_comps;
  ht

let resolve_bf_access_type (bf_types : (string, btype) Hashtbl.t) (base_ty : btype) (fid : BigZ.t) (fallback_ty : btype) : btype =
  match base_ty with
  | BTstruct (cid, bvol) | BTunion (cid, bvol) ->
    let k = BigZ.to_string cid ^ ":" ^ BigZ.to_string fid in
    (match Hashtbl.find_opt bf_types k with
     | Some (BTint (sz, sg, mvol)) -> BTint (sz, sg, mvol || bvol || btype_volatile fallback_ty)
     | Some t -> t
     | None -> fallback_ty)
  | _ -> fallback_ty

let init_of_json tbl (j : J.t) : init_datum =
  match JU.(j |> member "kind" |> to_string) with
  | "int8" -> IDInt8 (parse_z "init.int8" JU.(j |> member "value" |> to_string))
  | "int16" -> IDInt16 (parse_z "init.int16" JU.(j |> member "value" |> to_string))
  | "int32" -> IDInt32 (parse_z "init.int32" JU.(j |> member "value" |> to_string))
  | "int64" -> IDInt64 (parse_z "init.int64" JU.(j |> member "value" |> to_string))
  | "float32" -> IDFloat32 (parse_z "init.float32" JU.(j |> member "bits" |> to_string))
  | "float64" -> IDFloat64 (parse_z "init.float64" JU.(j |> member "bits" |> to_string))
  | "space" ->
    let sz = JU.(j |> member "size" |> to_int) in
    if sz < 0 then failwith (Printf.sprintf "validate_glue: negative init space size: %d" sz)
    else IDSpace (z sz)
  | "addrof" ->
    let ofs =
      match JU.(j |> member "offset") with
      | `Int n -> z n
      | `String s -> parse_z "init.addrof.offset" s
      | other -> failwith ("validate_glue: invalid init.addrof.offset: " ^ J.to_string other)
    in
    IDAddrof (sym_id tbl JU.(j |> member "name" |> to_string), ofs)
  | other -> failwith ("validate_glue: unknown init datum kind: " ^ other)

let global_of_json tbl (j : J.t) : global_var_desc =
  Mk_global_var_desc (
    sym_id tbl JU.(j |> member "name" |> to_string),
    btype_of_json tbl JU.(j |> member "type"),
    JU.(j |> member "readonly" |> to_bool),
    JU.(j |> member "volatile" |> to_bool),
    List.map (init_of_json tbl) JU.(j |> member "init" |> to_list)
  )

let unop_of_str = function
  | "notbool" -> BNotbool
  | "notint" -> BNotint
  | "neg" -> BNeg
  | "absfloat" -> BAbsfloat
  | other -> failwith ("validate_glue: unknown unary operator: " ^ other)

let binop_of_str = function
  | "add" -> BAdd | "sub" -> BSub | "mul" -> BMul | "div" -> BDiv | "mod" -> BMod
  | "and" -> BAnd | "or" -> BOr | "xor" -> BXor | "shl" -> BShl | "shr" -> BShr
  | "eq" -> BEq | "ne" -> BNe | "lt" -> BLt | "gt" -> BGt | "le" -> BLe | "ge" -> BGe
  | other -> failwith ("validate_glue: unknown binary operator: " ^ other)

let cil_expr_type = function
  | CEConstInt (_, t) | CEConstLong (_, t) | CEConstFloat32 (_, t) | CEConstFloat64 (_, t)
  | CEVar (_, t) | CETemp (_, t) | CEDeref (_, t) | CEAddrof (_, t)
  | CEUnop (_, _, t) | CEBinop (_, _, _, t) | CECast (_, t)
  | CEField (_, _, t) | CESizeof (_, t) | CEAlignof (_, t)
  | CECond (_, _, _, t) | CEBitfield (_, _, t) | CESideEffectHazard (_, t) -> t

let hoist_volatile_read tbl hoisted e ty =
  if not (btype_volatile ty) then e
  else begin
    let tid = fresh_cil_temp tbl in
    let ptr_ty = BTpointer (ty, false) in
    let addr =
      match e with
      | CEDeref (ptr_e, _) when btype_eqb (cil_expr_type ptr_e) ptr_ty -> ptr_e
      | _ -> CEAddrof (e, ptr_ty)
    in
    hoisted := CSVolatileLoad (tid, addr, ty) :: !hoisted;
    CETemp (tid, ty)
  end

let rec cil_expr_of_json tbl bf_types (hoisted : cil_stmt list ref) (j : J.t) : cil_expr =
  let ty = btype_of_json tbl JU.(j |> member "type") in
  match JU.(j |> member "kind" |> to_string) with
  | "const_int" -> CEConstInt (parse_z "const_int" JU.(j |> member "value" |> to_string), ty)
  | "const_long" -> CEConstLong (parse_z "const_long" JU.(j |> member "value" |> to_string), ty)
  | "const_float32" -> CEConstFloat32 (parse_z "const_float32" JU.(j |> member "bits" |> to_string), ty)
  | "const_float64" -> CEConstFloat64 (parse_z "const_float64" JU.(j |> member "bits" |> to_string), ty)
  | "var" -> hoist_volatile_read tbl hoisted (CEVar (sym_id tbl JU.(j |> member "name" |> to_string), ty)) ty
  | "temp" -> CETemp (cil_temp_id tbl JU.(j |> member "name" |> to_string), ty)
  | "deref" -> hoist_volatile_read tbl hoisted (CEDeref (cil_expr_of_json tbl bf_types hoisted JU.(j |> member "expr"), ty)) ty
  | "addrof" ->
    let inner = cil_lval_expr_raw tbl bf_types hoisted JU.(j |> member "expr") in
    (match inner with
     | CEDeref (ptr_e, _) when btype_eqb (cil_expr_type ptr_e) ty -> ptr_e
     | _ -> CEAddrof (inner, ty))
  | "unop" -> CEUnop (unop_of_str JU.(j |> member "op" |> to_string), cil_expr_of_json tbl bf_types hoisted JU.(j |> member "expr"), ty)
  | "binop" ->
    let op = binop_of_str JU.(j |> member "op" |> to_string) in
    let lhs = cil_expr_of_json tbl bf_types hoisted JU.(j |> member "lhs") in
    let rhs = cil_expr_of_json tbl bf_types hoisted JU.(j |> member "rhs") in
    CEBinop (op, lhs, rhs, ty)
  | "cast" ->
    let e1 = cil_expr_of_json tbl bf_types hoisted JU.(j |> member "expr") in
    let t1 = cil_expr_type e1 in
    if btype_eqb (btype_strip_volatile t1) (btype_strip_volatile ty) && btype_volatile t1 = btype_volatile ty then e1
    else
      (match e1, t1, ty with
       | _, BTarray (et1, _, false), BTpointer (et2, false) when btype_eqb et1 et2 -> e1
       | CEConstInt (v, _), _, BTint ((BI8 | BI16 | BI32), _, false)
         when z_in_btype_range v t1 && z_in_btype_range v ty ->
         CEConstInt (v, ty)
       | CEConstInt (v, _), _, BTlong (_, false)
         when z_in_btype_range v t1 && z_in_btype_range v ty ->
         CEConstLong (v, ty)
       | _ -> CECast (e1, ty))
  | "field" ->
    let b = cil_lval_expr_raw tbl bf_types hoisted JU.(j |> member "base") in
    hoist_volatile_read tbl hoisted (CEField (b, field_id tbl JU.(j |> member "field" |> to_string), ty)) ty
  | "bitfield" ->
    let b = cil_lval_expr_raw tbl bf_types hoisted JU.(j |> member "base") in
    let fid = field_id tbl JU.(j |> member "field" |> to_string) in
    let bfty = resolve_bf_access_type bf_types (cil_expr_type b) fid ty in
    CEBitfield (b, fid, bfty)
  | "sizeof" -> CESizeof (btype_of_json tbl JU.(j |> member "arg_type"), ty)
  | "alignof" -> CEAlignof (btype_of_json tbl JU.(j |> member "arg_type"), ty)
  | other -> failwith ("validate_glue: unknown CIL expression kind: " ^ other)

and cil_lval_expr_raw tbl bf_types hoisted (j : J.t) : cil_expr =
  let ty = btype_of_json tbl JU.(j |> member "type") in
  match JU.(j |> member "kind" |> to_string) with
  | "var" -> CEVar (sym_id tbl JU.(j |> member "name" |> to_string), ty)
  | "temp" -> CETemp (cil_temp_id tbl JU.(j |> member "name" |> to_string), ty)
  | "deref" -> CEDeref (cil_expr_of_json tbl bf_types hoisted JU.(j |> member "expr"), ty)
  | "field" -> CEField (cil_lval_expr_raw tbl bf_types hoisted JU.(j |> member "base"), field_id tbl JU.(j |> member "field" |> to_string), ty)
  | "bitfield" ->
    let b = cil_lval_expr_raw tbl bf_types hoisted JU.(j |> member "base") in
    let fid = field_id tbl JU.(j |> member "field" |> to_string) in
    let bfty = resolve_bf_access_type bf_types (cil_expr_type b) fid ty in
    CEBitfield (b, fid, bfty)
  | other -> failwith ("validate_glue: non-lval CIL expression kind in lval context: " ^ other)

let rec cil_lval_of_json tbl bf_types hoisted (j : J.t) : cil_lval =
  let ty = btype_of_json tbl JU.(j |> member "type") in
  match JU.(j |> member "kind" |> to_string) with
  | "var" -> CLVar (sym_id tbl JU.(j |> member "name" |> to_string), ty)
  | "temp" -> CLVar (cil_temp_id tbl JU.(j |> member "name" |> to_string), ty)
  | "deref" -> CLDeref (cil_expr_of_json tbl bf_types hoisted JU.(j |> member "expr"), ty)
  | "field" -> CLField (cil_lval_of_json tbl bf_types hoisted JU.(j |> member "base"), field_id tbl JU.(j |> member "field" |> to_string), ty)
  | "bitfield" ->
    let b = cil_lval_of_json tbl bf_types hoisted JU.(j |> member "base") in
    let fid = field_id tbl JU.(j |> member "field" |> to_string) in
    let bfty = resolve_bf_access_type bf_types (cil_lval_typeof b) fid ty in
    CLBitfield (b, fid, bfty)
  | other -> failwith ("validate_glue: unknown CIL lval kind: " ^ other)

let rec cil_expr_of_lval = function
  | CLVar (id, t) -> CEVar (id, t)
  | CLDeref (e, t) -> CEDeref (e, t)
  | CLField (b, f, t) -> CEField (cil_expr_of_lval b, f, t)
  | CLBitfield (b, f, t) -> CEBitfield (cil_expr_of_lval b, f, t)

let addr_of_cil_lval lv lty =
  let ptr_ty = BTpointer (lty, false) in
  match cil_expr_of_lval lv with
  | CEDeref (ptr_e, _) when btype_eqb (cil_expr_type ptr_e) ptr_ty -> ptr_e
  | e -> CEAddrof (e, ptr_ty)

let seq_cil stmts =
  match List.filter (fun s -> s <> CSSkip) stmts with
  | [] -> CSSkip
  | [ s ] -> s
  | s :: rest -> List.fold_left (fun a b -> CSSeq (a, b)) s rest

let with_hoisted hoisted s =
  match List.rev !hoisted with [] -> s | hs -> seq_cil (hs @ [ s ])

let rec cil_stmt_of_json tbl bf_types (j : J.t) : cil_stmt =
  let hoisted = ref [] in
  match JU.(j |> member "kind" |> to_string) with
  | "skip" -> CSSkip
  | "assign" ->
    let lv = cil_lval_of_json tbl bf_types hoisted JU.(j |> member "lhs") in
    with_hoisted hoisted (CSAssign (lv, cil_expr_of_json tbl bf_types hoisted JU.(j |> member "rhs")))
  | "set_temp" ->
    with_hoisted hoisted (CSSetTemp (cil_temp_id tbl JU.(j |> member "dst" |> to_string),
                                     cil_expr_of_json tbl bf_types hoisted JU.(j |> member "rhs")))
  | "volatile_load" ->
    with_hoisted hoisted (CSVolatileLoad (cil_temp_id tbl JU.(j |> member "dst" |> to_string),
                                          cil_expr_of_json tbl bf_types hoisted JU.(j |> member "addr"),
                                          btype_of_json tbl JU.(j |> member "type")))
  | "volatile_store" ->
    let addr = cil_expr_of_json tbl bf_types hoisted JU.(j |> member "addr") in
    let rhs = cil_expr_of_json tbl bf_types hoisted JU.(j |> member "rhs") in
    let vty = btype_of_json tbl JU.(j |> member "type") in
    with_hoisted hoisted (CSVolatileStore (addr, rhs, vty))
  | "call" ->
    let fn_j = JU.(j |> member "fn") in
    let fn_e =
      match JU.(fn_j |> member "kind" |> to_string) with
      | "var" | "temp" | "deref" | "field" | "bitfield" -> cil_lval_expr_raw tbl bf_types hoisted fn_j
      | _ -> cil_expr_of_json tbl bf_types hoisted fn_j
    in
    let args = List.map (cil_expr_of_json tbl bf_types hoisted) JU.(j |> member "args" |> to_list) in
    let stmt =
      match JU.(j |> member "ret") with
      | `Null -> CSCall (None, fn_e, args)
      | (`Assoc _ as ret_j) ->
        (match JU.(ret_j |> member "lval") with
          | `Null ->
            let nm = JU.(ret_j |> member "name" |> to_string) in
            let rty = btype_of_json tbl JU.(ret_j |> member "type") in
            let call_ret_ty =
              match cil_typeof fn_e with
              | BTfunction (_, rt) -> rt
              | BTpointer (BTfunction (_, rt), _) -> rt
              | _ -> rty
            in
            if JU.(ret_j |> member "temp" |> to_bool) then CSCall (Some (cil_temp_id tbl nm), fn_e, args)
            else
              let tid = fresh_cil_temp tbl in
              let lv = CLVar (sym_id tbl nm, rty) in
              let store_s =
                if btype_volatile rty then
                  CSVolatileStore (addr_of_cil_lval lv rty, CETemp (tid, call_ret_ty), rty)
                else
                  CSAssign (lv, CETemp (tid, call_ret_ty))
              in
              CSSeq (CSCall (Some tid, fn_e, args), store_s)
          | (`Assoc _ as lv_j) ->
            let lv = cil_lval_of_json tbl bf_types hoisted lv_j in
            let lty = cil_lval_typeof lv in
            let call_ret_ty =
              match cil_typeof fn_e with
              | BTfunction (_, rt) -> rt
              | BTpointer (BTfunction (_, rt), _) -> rt
              | _ -> lty
            in
            let tid = fresh_cil_temp tbl in
            let store_s =
              if btype_volatile lty then
                CSVolatileStore (addr_of_cil_lval lv lty, CETemp (tid, call_ret_ty), lty)
              else
                CSAssign (lv, CETemp (tid, call_ret_ty))
            in
            CSSeq (CSCall (Some tid, fn_e, args), store_s)
         | other -> failwith ("validate_glue: invalid call ret.lval: " ^ J.to_string other))
      | other -> failwith ("validate_glue: invalid call ret: " ^ J.to_string other)
    in
    with_hoisted hoisted stmt
  | "seq" -> seq_cil (List.map (cil_stmt_of_json tbl bf_types) JU.(j |> member "stmts" |> to_list))
  | "if" ->
    let c = cil_expr_of_json tbl bf_types hoisted JU.(j |> member "cond") in
    with_hoisted hoisted (CSIf (c, cil_stmt_of_json tbl bf_types JU.(j |> member "then"), cil_stmt_of_json tbl bf_types JU.(j |> member "else")))
  | "loop" -> CSLoop (cil_stmt_of_json tbl bf_types JU.(j |> member "body"), cil_stmt_of_json tbl bf_types JU.(j |> member "incr"))
  | "switch" ->
    let e = cil_expr_of_json tbl bf_types hoisted JU.(j |> member "expr") in
    let cases =
      List.map (fun cj ->
        let k =
          match JU.(cj |> member "case") with
          | `String s -> Some (parse_z "switch.case" s)
          | `Null -> None
          | other -> failwith ("validate_glue: invalid switch case label: " ^ J.to_string other)
        in
        (k, cil_stmt_of_json tbl bf_types JU.(cj |> member "body"))
      ) JU.(j |> member "cases" |> to_list)
    in
    with_hoisted hoisted (CSSwitch (e, cases))
  | "break" -> CSBreak
  | "continue" -> CSContinue
  | "return" ->
    (match JU.(j |> member "expr") with
     | `Null -> CSReturn None
     | (`Assoc _ as ej) -> with_hoisted hoisted (CSReturn (Some (cil_expr_of_json tbl bf_types hoisted ej)))
     | other -> failwith ("validate_glue: invalid return expr: " ^ J.to_string other))
  | "asm" -> CSAsm (z JU.(j |> member "id" |> to_int))
  | "label" ->
    let lbl = JU.(j |> member "label" |> to_string) in
    if lbl = "" then failwith "validate_glue: empty CIL label name"
    else CSLabel (label_id tbl lbl, cil_stmt_of_json tbl bf_types JU.(j |> member "stmt"))
  | "goto" ->
    (match JU.(j |> member "label") with
     | `String nm when nm <> "" -> CSGoto (label_id tbl nm)
     | `Null -> CSGoto (z JU.(j |> member "id" |> to_int))
     | other -> failwith ("validate_glue: invalid goto label: " ^ J.to_string other))
  | "gnu_ext" -> CSGnuExt (z JU.(j |> member "id" |> to_int))
  | "side_effect_hazard" ->
    let t = BTint (BI32, BSigned, false) in
    CSAssign (CLVar (z 0, t), CESideEffectHazard (z JU.(j |> member "id" |> to_int), t))
  | other -> failwith ("validate_glue: unknown CIL statement kind: " ^ other)

let rec find_side_effect_hazard = function
  | CSAssign (_, (CESideEffectHazard _ as hz)) -> Some hz
  | CSLabel (_, s) -> find_side_effect_hazard s
  | CSSeq (a, b) | CSIf (_, a, b) | CSLoop (a, b) ->
    (match find_side_effect_hazard a with Some _ as r -> r | None -> find_side_effect_hazard b)
  | CSSwitch (_, cs) -> List.find_map (fun (_, b) -> find_side_effect_hazard b) cs
  | _ -> None

(* ========================================================================= *)
(* Parse_clight AST -> Rocq Clight AST conversion                            *)
(* ========================================================================= *)

let rec btype_of_cl tbl = function
  | P.TVoid -> BTvoid
  | P.TInt (sz, sg, v) ->
    let bsz = match sz with P.I8 -> BI8 | P.I16 -> BI16 | P.I32 -> BI32 | P.IBool -> BIBool in
    BTint (bsz, (if sg = P.Signed then BSigned else BUnsigned), v)
  | P.TLong (sg, v) -> BTlong ((if sg = P.Signed then BSigned else BUnsigned), v)
  | P.TFloat (P.F32, v) -> BTfloat (BF32, v)
  | P.TFloat (P.F64, v) -> BTfloat (BF64, v)
  | P.TPtr (t, v) -> BTpointer (btype_of_cl tbl t, v)
  | P.TArray (t, n, v) -> BTarray (btype_of_cl tbl t, n, v)
  | P.TStruct (nm, v) -> BTstruct (comp_id tbl nm, v)
  | P.TUnion (nm, v) -> BTunion (comp_id tbl nm, v)
  | P.TFunc (args, ret, _) -> BTfunction (List.map (btype_of_cl tbl) args, btype_of_cl tbl ret)

let comp_of_cl tbl (c : P.cl_comp) : comp_desc =
  Mk_comp_desc (
    comp_id tbl c.P.cc_name, c.P.cc_is_struct, c.P.cc_packed, z c.P.cc_sizeof, z c.P.cc_alignof,
    List.map (fun f ->
      Mk_field_desc (field_id tbl f.P.cf_name, btype_of_cl tbl f.P.cf_type, z f.P.cf_offset, f.P.cf_is_bitfield)
    ) c.P.cc_fields
  )

let bf_comp_of_cl tbl (c : P.cl_comp) : bf_comp_desc =
  Mk_bf_comp_desc (
    comp_id tbl c.P.cc_name, c.P.cc_is_struct, c.P.cc_packed, z c.P.cc_sizeof, z c.P.cc_alignof,
    List.map (fun f ->
      let bty = btype_of_cl tbl f.P.cf_type in
      if not f.P.cf_is_bitfield then
        Mk_bf_member_desc (BMember_plain (field_id tbl f.P.cf_name, bty), z f.P.cf_offset, z 0)
      else
        let pad = f.P.cf_bf_padding in
        let fid = if pad then z 0 else field_id tbl f.P.cf_name in
        let (sz, sg, vol) =
          match bty with
          | BTint (sz, sg, vol) -> (sz, sg, vol)
          | _ -> failwith (Printf.sprintf "validate_glue: non-integer Clight bitfield type on %s.%s" c.P.cc_name f.P.cf_name)
        in
        let alignas = Option.map z f.P.cf_alignas in
        Mk_bf_member_desc (
          BMember_bitfield (fid, sz, sg, Mk_battr (vol, alignas), z f.P.cf_bf_width, pad),
          z f.P.cf_offset, z f.P.cf_bf_bit_offset
        )
    ) c.P.cc_fields
  )

let init_of_cl tbl (cl_sym_name : string -> string) = function
  | P.CI_Int8 v -> IDInt8 v | P.CI_Int16 v -> IDInt16 v
  | P.CI_Int32 v -> IDInt32 v | P.CI_Int64 v -> IDInt64 v
  | P.CI_Float32 b -> IDFloat32 b | P.CI_Float64 b -> IDFloat64 b
  | P.CI_Space n -> IDSpace (z n)
  | P.CI_Addrof (nm, off) -> IDAddrof (sym_id tbl (cl_sym_name nm), off)

let global_of_cl tbl (cl_sym_name : string -> string) (g : P.cl_global) : global_var_desc =
  Mk_global_var_desc (sym_id tbl (cl_sym_name g.P.cg_name), btype_of_cl tbl g.P.cg_type,
                      g.P.cg_readonly, g.P.cg_volatile, List.map (init_of_cl tbl cl_sym_name) g.P.cg_init)

let bunop_of_cl = function
  | P.UNotbool -> BNotbool | P.UNotint -> BNotint | P.UNeg -> BNeg | P.UAbsfloat -> BAbsfloat

let bbinop_of_cl = function
  | P.BAdd -> BAdd | P.BSub -> BSub | P.BMul -> BMul | P.BDiv -> BDiv | P.BMod -> BMod
  | P.BAnd -> BAnd | P.BOr -> BOr | P.BXor -> BXor | P.BShl -> BShl | P.BShr -> BShr
  | P.BEq -> BEq | P.BNe -> BNe | P.BLt -> BLt | P.BGt -> BGt | P.BLe -> BLe | P.BGe -> BGe

let rec kexpr_of_cl tbl (cl_sym_name : string -> string) = function
  | P.EConstInt (v, t) -> KEConstInt (v, btype_of_cl tbl t)
  | P.EConstLong (v, t) -> KEConstLong (v, btype_of_cl tbl t)
  | P.EConstFloat32 (b, t) -> KEConstFloat32 (b, btype_of_cl tbl t)
  | P.EConstFloat64 (b, t) -> KEConstFloat64 (b, btype_of_cl tbl t)
  | P.EVar (nm, t) -> KEVar (sym_id tbl (cl_sym_name nm), btype_of_cl tbl t)
  | P.ETemp (k, t) -> KETemp (z k, btype_of_cl tbl t)
  | P.EDeref (e, t) -> KEDeref (kexpr_of_cl tbl cl_sym_name e, btype_of_cl tbl t)
  | P.EAddrof (e, t) ->
    let ke = kexpr_of_cl tbl cl_sym_name e and kt = btype_of_cl tbl t in
    (match ke with
     | KEDeref (ptr_e, _) when btype_eqb (clight_typeof ptr_e) kt -> ptr_e
     | _ -> KEAddrof (ke, kt))
  | P.EUnop (op, e, t) -> KEUnop (bunop_of_cl op, kexpr_of_cl tbl cl_sym_name e, btype_of_cl tbl t)
  | P.EBinop (op, e1, e2, t) ->
    KEBinop (bbinop_of_cl op, kexpr_of_cl tbl cl_sym_name e1, kexpr_of_cl tbl cl_sym_name e2, btype_of_cl tbl t)
  | P.ECast (e, t) ->
    let ke = kexpr_of_cl tbl cl_sym_name e and kt = btype_of_cl tbl t in
    let kt1 = clight_typeof ke in
    if btype_eqb (btype_strip_volatile kt1) (btype_strip_volatile kt) && btype_volatile kt1 = btype_volatile kt then ke
    else
      (match ke, kt1, kt with
       | _, BTarray (et1, _, false), BTpointer (et2, false) when btype_eqb et1 et2 -> ke
       | KEConstInt (v, _), _, BTint ((BI8 | BI16 | BI32), _, false)
         when z_in_btype_range v kt1 && z_in_btype_range v kt ->
         KEConstInt (v, kt)
       | KEConstInt (v, _), _, BTlong (_, false)
         when z_in_btype_range v kt1 && z_in_btype_range v kt ->
         KEConstLong (v, kt)
       | _ -> KECast (ke, kt))
  | P.EField (e, fn, t) -> KEField (kexpr_of_cl tbl cl_sym_name e, field_id tbl fn, btype_of_cl tbl t)
  | P.ESizeof (a, t) -> KESizeof (btype_of_cl tbl a, btype_of_cl tbl t)
  | P.EAlignof (a, t) -> KEAlignof (btype_of_cl tbl a, btype_of_cl tbl t)

type cl_fn_conv_ctx = {
  cf_tbl : id_tables;
  cf_sym_name : string -> string;
  cf_fn_name : string;
  cf_var_types : (string, btype) Hashtbl.t;
  cf_next_temp : BigZ.t ref;
  cf_extra_temps_rev : (BigZ.t * btype) list ref;
}

let max_temp_in_cl_func (f : P.cl_func) : int =
  let m = ref 0 in
  let bump k = if k > !m then m := k in
  List.iter (fun (k, _) -> bump k) f.P.fn_temps;
  let rec scan_expr = function
    | P.ETemp (k, _) -> bump k
    | P.EDeref (e, _) | P.EAddrof (e, _) | P.EUnop (_, e, _)
    | P.ECast (e, _) | P.EField (e, _, _) -> scan_expr e
    | P.EBinop (_, e1, e2, _) -> scan_expr e1; scan_expr e2
    | P.EConstInt _ | P.EConstLong _ | P.EConstFloat32 _ | P.EConstFloat64 _
    | P.EVar _ | P.ESizeof _ | P.EAlignof _ -> ()
  in
  let rec scan_stmt = function
    | P.SSkip | P.SBreak | P.SContinue | P.SAsm _ | P.SGoto _ | P.SReturn None -> ()
    | P.SLabel (_, s) -> scan_stmt s
    | P.SReturn (Some e) -> scan_expr e
    | P.SAssign (l, r) -> scan_expr l; scan_expr r
    | P.SSet (k, r) -> bump k; scan_expr r
    | P.SCall ((tmp_opt, _), fn, args) ->
      Option.iter bump tmp_opt;
      scan_expr fn;
      List.iter scan_expr args
    | P.SVolatileLoad (k, a, _) -> bump k; scan_expr a
    | P.SVolatileStore (a, r, _) -> scan_expr a; scan_expr r
    | P.SSeq (a, b) | P.SLoop (a, b) -> scan_stmt a; scan_stmt b
    | P.SIf (c, t, e) -> scan_expr c; scan_stmt t; scan_stmt e
    | P.SSwitch (e, cs) -> scan_expr e; List.iter (fun (_, b) -> scan_stmt b) cs
  in
  scan_stmt f.P.fn_body;
  !m

let alloc_cl_fresh_temp (fctx : cl_fn_conv_ctx) (ty : btype) : BigZ.t =
  let tid = !(fctx.cf_next_temp) in
  fctx.cf_next_temp := BigZ.succ tid;
  fctx.cf_extra_temps_rev := (tid, ty) :: !(fctx.cf_extra_temps_rev);
  tid

let lookup_cl_var_type (fctx : cl_fn_conv_ctx) (vnm : string) : btype =
  match Hashtbl.find_opt fctx.cf_var_types vnm with
  | Some ty -> ty
  | None ->
    failwith (Printf.sprintf "validate_glue: undeclared call return variable %S in function %S"
                vnm fctx.cf_fn_name)

let rec kstmt_of_cl (fctx : cl_fn_conv_ctx) =
  let tbl = fctx.cf_tbl in
  let snm = fctx.cf_sym_name in
  function
  | P.SSkip -> KSSkip
  | P.SAssign (l, r) ->
    let kl = kexpr_of_cl tbl snm l and kr = kexpr_of_cl tbl snm r in
    let kr' =
      match clight_typeof kl, kr with
      | (BTint ((BI8 | BI16 | BI32), _, false) as lt), KEConstInt (v, rt) ->
        if btype_eqb lt rt then kr
        else if z_in_btype_range v rt && z_in_btype_range v lt then KEConstInt (v, lt)
        else KECast (kr, lt)
      | (BTlong (_, false) as lt), KEConstInt (v, rt) ->
        if z_in_btype_range v rt && z_in_btype_range v lt then KEConstLong (v, lt)
        else KECast (kr, lt)
      | _ -> kr
    in
    KSAssign (kl, kr')
  | P.SSet (k, r) -> KSSet (z k, kexpr_of_cl tbl snm r)
  | P.SCall ((tmp_opt, var_opt), fn, args) ->
    let kfn = kexpr_of_cl tbl snm fn and kargs = List.map (kexpr_of_cl tbl snm) args in
    (match tmp_opt, var_opt with
     | Some k, None -> KSCall (Some (z k), kfn, kargs)
     | None, Some vnm ->
       let vt = lookup_cl_var_type fctx vnm in
       let fresh = alloc_cl_fresh_temp fctx vt in
       KSSeq (KSCall (Some fresh, kfn, kargs), KSAssign (KEVar (sym_id tbl (snm vnm), vt), KETemp (fresh, vt)))
     | None, None -> KSCall (None, kfn, kargs)
     | Some _, Some vnm ->
       failwith (Printf.sprintf "validate_glue: ambiguous call return targeting both temp and variable %S in function %S"
                   vnm fctx.cf_fn_name))
  | P.SVolatileLoad (k, a, t) -> KSVolatileLoad (z k, kexpr_of_cl tbl snm a, btype_of_cl tbl t)
  | P.SVolatileStore (a, r, t) -> KSVolatileStore (kexpr_of_cl tbl snm a, kexpr_of_cl tbl snm r, btype_of_cl tbl t)
  | P.SSeq (a, b) -> KSSeq (kstmt_of_cl fctx a, kstmt_of_cl fctx b)
  | P.SIf (c, t, e) -> KSIf (kexpr_of_cl tbl snm c, kstmt_of_cl fctx t, kstmt_of_cl fctx e)
  | P.SLoop (b, inc) -> KSLoop (kstmt_of_cl fctx b, kstmt_of_cl fctx inc)
  | P.SSwitch (e, cs) -> KSSwitch (kexpr_of_cl tbl snm e, List.map (fun (k, b) -> (k, kstmt_of_cl fctx b)) cs)
  | P.SBreak -> KSBreak
  | P.SContinue -> KSContinue
  | P.SReturn None -> KSReturn None
  | P.SReturn (Some e) -> KSReturn (Some (kexpr_of_cl tbl snm e))
  | P.SAsm id -> KSAsm (z id)
  | P.SLabel (lbl, s) -> KSLabel (label_id tbl lbl, kstmt_of_cl fctx s)
  | P.SGoto lbl -> KSGoto (label_id tbl lbl)

let parse_cl_shadow_name (nm : string) : (string * int) option =
  let len = String.length nm in
  let rec find_sep i =
    if i < 1 then None
    else if nm.[i] = '_' && nm.[i - 1] = '_' then Some (i - 1)
    else find_sep (i - 1)
  in
  match find_sep (len - 1) with
  | None -> None
  | Some idx ->
    let suf_start = idx + 2 in
    if suf_start >= len then None
    else
      let suf = String.sub nm suf_start (len - suf_start) in
      if String.for_all (fun c -> c >= '0' && c <= '9') suf then
        (match int_of_string_opt suf with
         | Some k when k >= 1 -> Some (String.sub nm 0 idx, k)
         | _ -> None)
      else None

let parse_cil_shadow_name (nm : string) : (string * int) option =
  let len = String.length nm in
  match String.rindex_opt nm '_' with
  | None -> None
  | Some idx when idx > 0 && idx + 1 < len ->
    let suf = String.sub nm (idx + 1) (len - idx - 1) in
    if String.for_all (fun c -> c >= '0' && c <= '9') suf then
      (match int_of_string_opt suf with
       | Some k when k >= 0 -> Some (String.sub nm 0 idx, k)
       | _ -> None)
    else None
  | _ -> None

let kfn_of_cl (tbl : id_tables) (cl_sym_name : string -> string)
    (cil_fn_vars_opt : ((string * btype) list * (string * btype) list) option)
    (prog : P.cl_prog) (f : P.cl_func) : clight_function =
  let var_types : (string, btype) Hashtbl.t = Hashtbl.create 32 in
  List.iter (fun (ex : P.cl_extern) ->
    if not ex.P.ce_is_func then
      Hashtbl.replace var_types ex.P.ce_name (btype_of_cl tbl ex.P.ce_type)
  ) prog.P.pr_externs;
  List.iter (fun (g : P.cl_global) ->
    Hashtbl.replace var_types g.P.cg_name (btype_of_cl tbl g.P.cg_type)
  ) prog.P.pr_globals;
  let local_alias : (string, string) Hashtbl.t = Hashtbl.create 8 in
  (match cil_fn_vars_opt with
   | None -> ()
   | Some (cil_params, cil_locals) ->
     (* 1. Shadowed parameter alignment (e.g. Clight msg__1 vs CIL msg when shadowing a global/typedef). *)
     let cl_params_for_align =
       match f.P.fn_params with
       | ("_res", P.TPtr (P.TStruct _, false)) :: rest when List.length rest = List.length cil_params -> rest
       | ps -> ps
     in
     if List.length cil_params = List.length cl_params_for_align then
       List.iter2 (fun (cnm, cty) (knm, kty) ->
         if knm <> cnm then
           let kbty = btype_of_cl tbl kty in
           if btype_eqb cty kbty then
             let kbase = match parse_cl_shadow_name knm with Some (b, _) -> b | None -> knm in
             let cbase = match parse_cil_shadow_name cnm with Some (b, _) -> b | None -> cnm in
             if kbase = cnm || kbase = cbase then
               Hashtbl.replace local_alias knm cnm
       ) cil_params cl_params_for_align;
     (* 2. Shadowed local variable alignment (exact match -> k-1 suffix -> base-grouped 1-to-1 declaration order). *)
     let cil_loc_tbl = Hashtbl.create 16 in
     List.iter (fun (cnm, cty) -> Hashtbl.replace cil_loc_tbl cnm cty) cil_locals;
     let used_cil = Hashtbl.create 16 and matched_cl = Hashtbl.create 16 in
     List.iter (fun (knm, kty) ->
       let kbty = btype_of_cl tbl kty in
       match Hashtbl.find_opt cil_loc_tbl knm with
       | Some cty when btype_eqb cty kbty ->
         Hashtbl.replace used_cil knm ();
         Hashtbl.replace matched_cl knm ()
       | _ -> ()
     ) f.P.fn_vars;
     List.iter (fun (knm, kty) ->
       if not (Hashtbl.mem matched_cl knm) then
         match parse_cl_shadow_name knm with
         | Some (base, k) ->
           let kbty = btype_of_cl tbl kty in
           let cands = [ Printf.sprintf "%s_%d" base (k - 1); base ] in
           let rec try_cands = function
             | [] -> ()
             | cand :: rest ->
               (match Hashtbl.find_opt cil_loc_tbl cand with
                | Some cty when btype_eqb cty kbty && not (Hashtbl.mem used_cil cand) ->
                  Hashtbl.replace used_cil cand ();
                  Hashtbl.replace matched_cl knm ();
                  Hashtbl.replace local_alias knm cand
                | _ -> try_cands rest)
           in
           try_cands cands
         | None -> ()
     ) f.P.fn_vars;
     let rem_cil = List.filter (fun (cnm, _) -> not (Hashtbl.mem used_cil cnm)) cil_locals in
     let rem_cl =
       List.filter_map (fun (knm, kty) ->
         if Hashtbl.mem matched_cl knm then None else Some (knm, btype_of_cl tbl kty)
       ) f.P.fn_vars
     in
     if rem_cil <> [] && rem_cl <> [] then begin
       let cil_by_base : (string, (string * btype) list) Hashtbl.t = Hashtbl.create 8 in
       let cl_by_base : (string, (string * btype) list) Hashtbl.t = Hashtbl.create 8 in
       let add_grp tbl_g base item =
         let cur = Option.value ~default:[] (Hashtbl.find_opt tbl_g base) in
         Hashtbl.replace tbl_g base (cur @ [ item ])
       in
       let is_cil_compound nm = String.starts_with ~prefix:"__constr_expr_" nm in
       let is_cl_compound nm = nm = "__compound" || String.starts_with ~prefix:"__compound__" nm in
       List.iter (fun (cnm, cty) ->
         let base =
           if is_cil_compound cnm then "\000compound_lit"
           else match parse_cil_shadow_name cnm with Some (b, _) -> b | None -> cnm
         in
         add_grp cil_by_base base (cnm, cty)
       ) rem_cil;
       List.iter (fun (knm, kbty) ->
         let base =
           if is_cl_compound knm then "\000compound_lit"
           else match parse_cl_shadow_name knm with Some (b, _) -> b | None -> knm
         in
         add_grp cl_by_base base (knm, kbty)
       ) rem_cl;
       Hashtbl.iter (fun base cl_grp ->
         match Hashtbl.find_opt cil_by_base base with
         | Some cil_grp when List.length cil_grp = List.length cl_grp
                          && List.for_all2 (fun (_, cty) (_, kbty) -> btype_eqb cty kbty) cil_grp cl_grp ->
           List.iter2 (fun (cnm, _) (knm, _) ->
             Hashtbl.replace local_alias knm cnm
           ) cil_grp cl_grp
         | _ -> ()
       ) cl_by_base
     end);
  let fn_sym_name nm =
    match Hashtbl.find_opt local_alias nm with
    | Some c -> c
    | None -> cl_sym_name nm
  in
  let params = List.map (fun (nm, ty) ->
    let bty = btype_of_cl tbl ty in
    Hashtbl.replace var_types nm bty;
    (sym_id tbl (fn_sym_name nm), bty)
  ) f.P.fn_params in
  let vars = List.map (fun (nm, ty) ->
    let bty = btype_of_cl tbl ty in
    Hashtbl.replace var_types nm bty;
    (sym_id tbl (fn_sym_name nm), bty)
  ) f.P.fn_vars in
  let base_temps = List.map (fun (k, ty) -> (z k, btype_of_cl tbl ty)) f.P.fn_temps in
  let start_temp = BigZ.max BigZ.one (BigZ.succ (z (max_temp_in_cl_func f))) in
  let fctx = {
    cf_tbl = tbl;
    cf_sym_name = fn_sym_name;
    cf_fn_name = f.P.fn_name;
    cf_var_types = var_types;
    cf_next_temp = ref start_temp;
    cf_extra_temps_rev = ref [];
  } in
  let body = kstmt_of_cl fctx f.P.fn_body in
  let all_temps = base_temps @ List.rev !(fctx.cf_extra_temps_rev) in
  Mk_clight_function (sym_id tbl f.P.fn_name, btype_of_cl tbl f.P.fn_return, params, vars, all_temps, body)

(* ========================================================================= *)
(* CertifiedEvaChecker CFG extraction & interprocedural DAG verification     *)
(* (Clight -> CFG lowering and address-taken collection run in Rocq via      *)
(*  api_lower_clight_function and api_collect_addr_taken_stmt.)              *)
(* ========================================================================= *)

let rec z_gcd (a : BigZ.t) (b : BigZ.t) : BigZ.t =
  let a = BigZ.abs a and b = BigZ.abs b in
  if BigZ.equal b BigZ.zero then a else z_gcd b (BigZ.erem a b)

let empty_rb : rel_bundle = Mk_rel_bundle ([], [], [], [], [], [], [])

let pow2_align_z (v : BigZ.t) : BigZ.t =
  if BigZ.equal (BigZ.erem v (z 8)) BigZ.zero then z 8
  else if BigZ.equal (BigZ.erem v (z 4)) BigZ.zero then z 4
  else if BigZ.equal (BigZ.erem v (z 2)) BigZ.zero then z 2
  else z 1

let av_join (v1 : abs_val) (v2 : abs_val) : abs_val =
  match v1, v2 with
  | AVBot, v | v, AVBot -> v
  | AVTop, _ | _, AVTop -> AVTop
  | AVNull, AVNull -> AVNull
  | AVFloat32, AVFloat32 | AVFloat32, AVFloat32Fin _ | AVFloat32Fin _, AVFloat32 -> AVFloat32
  | AVFloat32Fin (l1, h1), AVFloat32Fin (l2, h2) -> AVFloat32Fin (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVFloat64, AVFloat64 | AVFloat64, AVFloat64Fin _ | AVFloat64Fin _, AVFloat64 -> AVFloat64
  | AVFloat64Fin (l1, h1), AVFloat64Fin (l2, h2) -> AVFloat64Fin (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVInt (l1, h1), AVInt (l2, h2) -> AVInt (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVUInt (l1, h1), AVUInt (l2, h2) -> AVUInt (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVI64 (l1, h1), AVI64 (l2, h2) -> AVI64 (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVU64 (l1, h1), AVU64 (l2, h2) -> AVU64 (BigZ.min l1 l2, BigZ.max h1 h2)
  | AVPtr (b1, l1, h1, s1), AVPtr (b2, l2, h2, s2) ->
    if BigZ.equal b1 b2 && BigZ.equal s1 s2 then AVPtr (b1, BigZ.min l1 l2, BigZ.max h1 h2, s1)
    else
      let rem = BigZ.min (BigZ.sub s1 h1) (BigZ.sub s2 h2) in
      let al1 = if BigZ.equal l1 h1 then pow2_align_z l1 else z 1 in
      let al2 = if BigZ.equal l2 h2 then pow2_align_z l2 else z 1 in
      if BigZ.geq rem BigZ.zero then AVPtrBound (BigZ.min l1 l2, BigZ.max h1 h2, rem, z_gcd al1 al2) else AVTop
  | AVPtr (_, l1, h1, s1), AVPtrBound (l2, h2, r2, a2)
  | AVPtrBound (l2, h2, r2, a2), AVPtr (_, l1, h1, s1) ->
    let rem = BigZ.min (BigZ.sub s1 h1) r2 in
    let al1 = if BigZ.equal l1 h1 then pow2_align_z l1 else z 1 in
    let al = z_gcd al1 a2 in
    if BigZ.geq rem BigZ.zero && BigZ.gt al BigZ.zero then AVPtrBound (BigZ.min l1 l2, BigZ.max h1 h2, rem, al) else AVTop
  | AVPtrBound (l1, h1, r1, a1), AVPtrBound (l2, h2, r2, a2) ->
    let rem = BigZ.min r1 r2 and al = z_gcd a1 a2 in
    if BigZ.geq rem BigZ.zero && BigZ.gt al BigZ.zero then AVPtrBound (BigZ.min l1 l2, BigZ.max h1 h2, rem, al)
    else AVTop
  | AVNull, AVPtr (_, l, h, s) | AVPtr (_, l, h, s), AVNull ->
    let rem = BigZ.sub s h and al = if BigZ.equal l h then pow2_align_z l else z 1 in
    if BigZ.geq rem BigZ.zero then AVPtrOpt (l, h, rem, al) else AVTop
  | AVNull, AVPtrBound (l, h, r, a) | AVPtrBound (l, h, r, a), AVNull
  | AVNull, AVPtrOpt (l, h, r, a) | AVPtrOpt (l, h, r, a), AVNull ->
    if BigZ.geq r BigZ.zero && BigZ.gt a BigZ.zero then AVPtrOpt (l, h, r, a) else AVTop
  | AVPtrOpt (l1, h1, r1, a1), AVPtrOpt (l2, h2, r2, a2)
  | AVPtrOpt (l1, h1, r1, a1), AVPtrBound (l2, h2, r2, a2)
  | AVPtrBound (l2, h2, r2, a2), AVPtrOpt (l1, h1, r1, a1) ->
    let rem = BigZ.min r1 r2 and al = z_gcd a1 a2 in
    if BigZ.geq rem BigZ.zero && BigZ.gt al BigZ.zero then AVPtrOpt (BigZ.min l1 l2, BigZ.max h1 h2, rem, al) else AVTop
  | AVPtrOpt (l1, h1, r1, a1), AVPtr (_, l2, h2, s2)
  | AVPtr (_, l2, h2, s2), AVPtrOpt (l1, h1, r1, a1) ->
    let rem = BigZ.min r1 (BigZ.sub s2 h2) in
    let al2 = if BigZ.equal l2 h2 then pow2_align_z l2 else z 1 in
    let al = z_gcd a1 al2 in
    if BigZ.geq rem BigZ.zero && BigZ.gt al BigZ.zero then AVPtrOpt (BigZ.min l1 l2, BigZ.max h1 h2, rem, al) else AVTop
  | _, _ -> AVTop

let av_widen (eva_hint : abs_val option) (thresholds : BigZ.t list) (old_v : abs_val) (new_v : abs_val) : abs_val =
  let j = av_join old_v new_v in
  if av_le j old_v then old_v
  else
    let wb lo hi old_lo old_hi =
      let lo' =
        if BigZ.lt lo old_lo then
          match List.filter (fun t -> BigZ.leq t lo) thresholds with
          | [] -> lo | h :: tl -> List.fold_left BigZ.max h tl
        else lo
      and hi' =
        if BigZ.gt hi old_hi then
          match List.filter (fun t -> BigZ.geq t hi) thresholds with
          | [] -> hi | h :: tl -> List.fold_left BigZ.min h tl
        else hi
      in
      (lo', hi')
    in
    let th_cand =
      if thresholds = [] then None
      else
        let has_hi hi old_hi = BigZ.gt hi old_hi && List.exists (fun t -> BigZ.geq t hi) thresholds in
        let has_lo lo old_lo = BigZ.lt lo old_lo && List.exists (fun t -> BigZ.leq t lo) thresholds in
        match old_v, j with
        | AVInt (ol, oh), AVInt (l, h) ->
          let (l', h') = wb l h ol oh in if has_lo l ol || has_hi h oh then Some (AVInt (l', h')) else None
        | AVUInt (ol, oh), AVUInt (l, h) ->
          let (l', h') = wb l h ol oh in if has_lo l ol || has_hi h oh then Some (AVUInt (l', h')) else None
        | AVI64 (ol, oh), AVI64 (l, h) ->
          let (l', h') = wb l h ol oh in if has_lo l ol || has_hi h oh then Some (AVI64 (l', h')) else None
        | AVU64 (ol, oh), AVU64 (l, h) ->
          let (l', h') = wb l h ol oh in if has_lo l ol || has_hi h oh then Some (AVU64 (l', h')) else None
        | _ -> None
    in
    match th_cand, eva_hint with
    | Some tv, Some hv when av_le tv hv -> tv
    | Some tv, None -> tv
    | _, Some hv when av_le j hv -> hv
    | _ ->
      (match old_v, j with
       | AVInt (ol, oh), AVInt (l, h) -> let (l', h') = wb l h ol oh in AVInt (l', h')
       | AVUInt (ol, oh), AVUInt (l, h) -> let (l', h') = wb l h ol oh in AVUInt (l', h')
       | AVI64 (ol, oh), AVI64 (l, h) -> let (l', h') = wb l h ol oh in AVI64 (l', h')
       | AVU64 (ol, oh), AVU64 (l, h) -> let (l', h') = wb l h ol oh in AVU64 (l', h')
       | AVPtrBound (_, _, _, _), AVPtrBound (l, h, r, a) ->
         AVPtrBound (BigZ.min (z 0) l, BigZ.max u64_max h, BigZ.min (z 0) r, a)
       | AVPtrOpt (_, _, _, _), AVPtrOpt (l, h, r, a) ->
         AVPtrOpt (BigZ.min (z 0) l, BigZ.max u64_max h, BigZ.min (z 0) r, a)
       | _ -> j)

let ae_keys (ae : abs_env) : BigZ.t list =
  let seen = Hashtbl.create 16 in
  List.filter_map (fun (k, _) ->
    let ks = BigZ.to_string k in
    if Hashtbl.mem seen ks then None else (Hashtbl.replace seen ks (); Some k)
  ) ae

let ae_canonical (ae : abs_env) : abs_env = List.map (fun k -> (k, ae_get ae k)) (ae_keys ae)

let ae_join_map widen_hints (ae1 : abs_env) (ae2 : abs_env) : abs_env =
  List.filter_map (fun k ->
    let v1 = ae_get ae1 k and v2 = ae_get ae2 k in
    let v =
      match widen_hints with
      | None -> av_join v1 v2
      | Some (ht, th_tbl) ->
        let ks = BigZ.to_string k in
        let ths = Option.value ~default:[] (Hashtbl.find_opt th_tbl ks) in
        av_widen (Hashtbl.find_opt ht ks) ths v1 v2
    in
    match v with AVTop -> None | _ -> Some (k, v)
  ) (ae_keys (ae1 @ ae2))

let av_of_eva_bound_json ?(prefer_ptr = false) base_ids next_base slot_bases (bj : J.t) : (string * abs_val) option =
  let vname = JU.(bj |> member "var" |> to_string) in
  let kind = opt_string_field "eva_bound" bj "kind" "int" in
  let get_base_id bn =
    match Hashtbl.find_opt base_ids bn with
    | Some id -> id
    | None -> let id = z !next_base in incr next_base; Hashtbl.replace base_ids bn id; id
  in
  match kind with
  | "int" ->
    let mn = parse_z "eva_bound.min" JU.(bj |> member "min" |> to_string)
    and mx = parse_z "eva_bound.max" JU.(bj |> member "max" |> to_string) in
    let sg = opt_bool_field "eva_bound" bj "signed" true in
    let bits = opt_int_field "eva_bound" bj "bits" 32 in
    let av = if bits = 64 then (if sg then AVI64 (mn, mx) else AVU64 (mn, mx)) else (if sg then AVInt (mn, mx) else AVUInt (mn, mx)) in
    Some (vname, av)
  | "float" ->
    let mn = parse_z "eva_bound.min_scaled" JU.(bj |> member "min_scaled" |> to_string)
    and mx = parse_z "eva_bound.max_scaled" JU.(bj |> member "max_scaled" |> to_string) in
    let bits = opt_int_field "eva_bound" bj "bits" 64 in
    Some (vname, if bits = 32 then AVFloat32Fin (mn, mx) else AVFloat64Fin (mn, mx))
  | "null" -> Some (vname, AVNull)
  | "ptr" ->
    let bname = JU.(bj |> member "base" |> to_string) in
    let mn = parse_z "eva_bound.min_off" JU.(bj |> member "min_off" |> to_string)
    and mx = parse_z "eva_bound.max_off" JU.(bj |> member "max_off" |> to_string) in
    let bsz = parse_z "eva_bound.buf_size" JU.(bj |> member "buf_size" |> to_string) in
    let al = opt_z_field "eva_bound" bj "align" (z 1) in
    if Hashtbl.mem slot_bases bname || (prefer_ptr && BigZ.equal mn mx) then
      Some (vname, AVPtr (get_base_id bname, mn, mx, bsz))
    else
      let rem = BigZ.sub bsz mx in
      if BigZ.geq rem BigZ.zero && BigZ.gt al BigZ.zero then Some (vname, AVPtrBound (mn, mx, rem, al))
      else Some (vname, AVPtr (get_base_id bname, mn, mx, bsz))
  | "ptr_bound" ->
    Some (vname, AVPtrBound (parse_z "eva_bound.min_off" JU.(bj |> member "min_off" |> to_string),
                             parse_z "eva_bound.max_off" JU.(bj |> member "max_off" |> to_string),
                             parse_z "eva_bound.min_rem" JU.(bj |> member "min_rem" |> to_string),
                             parse_z "eva_bound.align" JU.(bj |> member "align" |> to_string)))
  | "ptr_opt" ->
    Some (vname, AVPtrOpt (parse_z "eva_bound.min_off" JU.(bj |> member "min_off" |> to_string),
                           parse_z "eva_bound.max_off" JU.(bj |> member "max_off" |> to_string),
                           parse_z "eva_bound.min_rem" JU.(bj |> member "min_rem" |> to_string),
                           parse_z "eva_bound.align" JU.(bj |> member "align" |> to_string)))
  | other -> failwith ("validate_glue: unknown eva bound kind: " ^ other)

let rec collect_callees_stmt id_to_name acc = function
  | KSSkip | KSBreak | KSContinue | KSAsm _ | KSGoto _ | KSReturn _ | KSSet _
  | KSAssign _ | KSVolatileLoad _ | KSVolatileStore _ -> ()
  | KSLabel (_, s) -> collect_callees_stmt id_to_name acc s
  | KSSeq (a, b) | KSLoop (a, b) | KSIf (_, a, b) ->
    collect_callees_stmt id_to_name acc a; collect_callees_stmt id_to_name acc b
  | KSSwitch (_, cs) -> List.iter (fun (_, b) -> collect_callees_stmt id_to_name acc b) cs
  | KSCall (_, KEVar (fid, _), _) ->
    Option.iter (fun nm -> Hashtbl.replace acc nm ()) (Hashtbl.find_opt id_to_name (BigZ.to_string fid))
  | KSCall _ -> ()

let topo_sort_fns id_to_name fn_list =
  let fn_tbl = Hashtbl.create 16 and state = Hashtbl.create 16 and order = ref [] in
  List.iter (fun (nm, kf) -> Hashtbl.replace fn_tbl nm kf) fn_list;
  let rec visit nm =
    if not (Hashtbl.mem state nm) then begin
      Hashtbl.replace state nm 1;
      Option.iter (fun kf ->
        let deps = Hashtbl.create 8 in
        collect_callees_stmt id_to_name deps (kf_body kf);
        Hashtbl.iter (fun dep () -> if Hashtbl.mem fn_tbl dep then visit dep) deps;
        order := (nm, kf) :: !order
      ) (Hashtbl.find_opt fn_tbl nm);
      Hashtbl.replace state nm 2
    end
  in
  List.iter (fun (nm, _) -> visit nm) fn_list;
  List.rev !order

let instr_succs = function
  | CISkip n | CISet (_, _, n) | CIBoundsCheck (_, _, n) | CILoad (_, _, _, n)
  | CIStore (_, _, _, n) | CIAlloc (_, _, _, _, n) | CIExternPure (_, n) | CICall (_, _, _, n) -> [ n ]
  | CIBranchLt (_, _, t, f) | CIBranchCmp (_, _, _, t, f) | CIBranchBool (_, t, f) -> [ t; f ]
  | CISwitch (_, cs, d) -> List.map Stdlib.snd cs @ [ d ]
  | CIReturn _ | CIReturnVoid -> []

let find_loop_headers (entry_pc : BigZ.t) (nodes : cfg_node list) : (string, unit) Hashtbl.t =
  let node_tbl = Hashtbl.create 32 in
  List.iter (fun nd -> Hashtbl.replace node_tbl (BigZ.to_string (cn_pc nd)) nd) nodes;
  let color = Hashtbl.create 32 in
  let headers = Hashtbl.create 16 in
  let rec dfs pc =
    let k = BigZ.to_string pc in
    match Hashtbl.find_opt color k with
    | Some 1 -> Hashtbl.replace headers k ()
    | Some _ -> ()
    | None ->
      Hashtbl.replace color k 1;
      Option.iter (fun nd -> List.iter dfs (instr_succs (cn_instr nd))) (Hashtbl.find_opt node_tbl k);
      Hashtbl.replace color k 2
  in
  dfs entry_pc;
  headers

let widen_int_av = function
  | AVUInt _ -> AVUInt (z 0, u32_max)
  | AVU64 _ -> AVU64 (z 0, u64_max)
  | AVInt (l, _) -> if BigZ.geq l BigZ.zero then AVInt (z 0, i32_max) else AVInt (i32_min, i32_max)
  | AVI64 (l, _) -> if BigZ.geq l BigZ.zero then AVI64 (z 0, i64_max) else AVI64 (i64_min, i64_max)
  | AVFloat32Fin _ -> AVFloat32Fin (BigZ.of_string "-1024000000000", BigZ.of_string "1024000000000")
  | AVFloat64Fin _ -> AVFloat64Fin (BigZ.of_string "-1024000000000", BigZ.of_string "1024000000000")
  | AVPtrBound (_, _, _, a) -> AVPtrBound (z 0, u64_max, z 0, a)
  | AVPtrOpt (_, _, _, a) -> AVPtrOpt (z 0, u64_max, z 0, a)
  | v -> v

let flow_slots_join ~(widen_mode : int) (old_fs : flow_slot list) (new_fs : flow_slot list) : flow_slot list =
  List.filter_map (fun s1 ->
    match lookup_flow_slot new_fs (fs_base s1) (fs_off s1) (fs_ty s1) with
    | None -> None
    | Some s2 ->
      let av_j = av_join (fs_av s1) (fs_av s2) in
      let alias = if fs_alias s1 = fs_alias s2 then fs_alias s1 else None in
      if widen_mode >= 2 && not (av_le av_j (fs_av s1)) then None
      else
        let av' = if widen_mode = 1 && not (av_le av_j (fs_av s1)) then widen_int_av av_j else av_j in
        Some (Mk_flow_slot (fs_base s1, fs_off s1, fs_ty s1, av', alias))
  ) old_fs

let z_list_union (a : BigZ.t list) (b : BigZ.t list) : BigZ.t list =
  List.fold_left (fun acc x -> if z_in_list x acc then acc else acc @ [ x ]) a b

let dedup_exact_rels (rels : ptr_rel list) : ptr_rel list =
  let acc = ref [] in
  List.iter (fun r -> if not (List.exists (ptr_rel_eqb r) !acc) then acc := r :: !acc) rels;
  List.rev !acc

let dedup_diff_tight (rels : ptr_rel list) : ptr_rel list =
  let diff_tbl : (string, ptr_rel * BigZ.t) Hashtbl.t = Hashtbl.create 16 in
  let others = ref [] in
  let ir_s = function IRI32 -> "i32" | IRU32 -> "u32" | IRI64 -> "i64" | IRU64 -> "u64" in
  List.iter (fun r ->
    match r with
    | PRDiffLe (l, lir, r_, rir, d) ->
      let k = Printf.sprintf "%s:%s:%s:%s" (BigZ.to_string l) (ir_s lir) (BigZ.to_string r_) (ir_s rir) in
      (match Hashtbl.find_opt diff_tbl k with
       | None -> Hashtbl.replace diff_tbl k (r, d)
       | Some (_, d0) -> if BigZ.lt d d0 then Hashtbl.replace diff_tbl k (r, d))
    | _ ->
      if not (List.exists (ptr_rel_eqb r) !others) then others := r :: !others
  ) rels;
  let diffs = Hashtbl.fold (fun _ (r, _) acc -> r :: acc) diff_tbl [] in
  diffs @ List.rev !others

let rb_dedup (rb : rel_bundle) : rel_bundle =
  Mk_rel_bundle (dedup_exact_rels (rb_rels rb), rb_cstrs rb, rb_cbnds rb, rb_cals rb, rb_cps rb, rb_bias rb, rb_dbs rb)

let rb_join ?(widen = false) (ae1 : abs_env) (r1 : rel_bundle) (ae2 : abs_env) (r2 : rel_bundle) : rel_bundle =
  let rels1 = List.filter (fun r -> ptr_rel_entailed ae2 (rb_rels r2) r) (rb_rels r1) in
  let rels2 = List.filter (fun r -> ptr_rel_entailed ae1 (rb_rels r1) r && not (List.exists (ptr_rel_eqb r) rels1)) (rb_rels r2) in
  let rels = dedup_diff_tight (rels1 @ rels2) in
  let rels =
    if not widen then rels
    else
      List.filter (function
        | PRDiffLe (l, lir, r_, rir, d) when BigZ.gt d BigZ.zero ->
          (* Drop strictly growing PRDiffLe bounds on widening so inner loops converge immediately *)
          List.exists (function
            | PRDiffLe (l1, lir1, r1_, rir1, d1) ->
              BigZ.equal l l1 && int_repr_eqb lir lir1 && BigZ.equal r_ r1_ && int_repr_eqb rir rir1 && BigZ.geq d1 d
            | _ -> false) (rb_rels r1)
        | _ -> true
      ) rels
  in
  let cstrs = List.filter (fun p -> z_in_list p (rb_cstrs r2)) (rb_cstrs r1) in
  let cbnds = List.filter (fun (p, k) -> List.exists (fun (p2, k2) -> BigZ.equal p p2 && BigZ.equal k k2) (rb_cbnds r2)) (rb_cbnds r1) in
  let cals = List.filter (fun a -> List.exists (cba_eqb a) (rb_cals r2)) (rb_cals r1) in
  let cps = List.filter (fun cp -> copy_prefix_entailed ae2 r2 cp) (rb_cps r1) in
  let bias = List.filter (fun b -> List.exists (bia_eqb b) (rb_bias r2)) (rb_bias r1) in
  let dbs = List.filter (fun (a, b) -> List.exists (fun (c, d) -> BigZ.equal a c && BigZ.equal b d) (rb_dbs r2)) (rb_dbs r1) in
  Mk_rel_bundle (rels, cstrs, cbnds, cals, cps, bias, dbs)

let dlist_join ~(widen : bool) (d1 : dlist_state) (d2 : dlist_state) : dlist_state =
  let lists =
    List.filter_map (fun e1 ->
      match List.find_opt (fun e2 -> BigZ.equal (dle_id e1) (dle_id e2) && BigZ.equal (dle_var e1) (dle_var e2) && BigZ.equal (dle_off e1) (dle_off e2)) (dl_lists d2) with
      | None -> None
      | Some e2 ->
        let hi_raw = BigZ.max (dle_hi e1) (dle_hi e2) in
        let hi = if widen && BigZ.gt hi_raw (dle_hi e1) then u32_max else hi_raw in
        Some (Mk_dl_list_entry (dle_id e1, dle_var e1, dle_off e1, hi, dle_nonempty e1 && dle_nonempty e2))
    ) (dl_lists d1)
  in
  let aliases =
    List.filter_map (fun a1 ->
      match find_dla (dla_var a1) (dl_aliases d2) with
      | None -> None
      | Some a2 -> Some (Mk_dl_list_alias (dla_var a1, z_list_union (dla_lids a1) (dla_lids a2), dla_nonempty a1 && dla_nonempty a2))
    ) (dl_aliases d1)
  in
  let raws = List.filter (fun r1 -> List.exists (fun r2 -> BigZ.equal (dre_id r1) (dre_id r2) && BigZ.equal (dre_var r1) (dre_var r2) && BigZ.equal (dre_off r1) (dre_off r2)) (dl_raws d2)) (dl_raws d1) in
  let frees = List.filter (fun f1 -> List.exists (fun f2 -> BigZ.equal (dfe_id f1) (dfe_id f2) && BigZ.equal (dfe_var f1) (dfe_var f2) && BigZ.equal (dfe_off f1) (dfe_off f2)) (dl_frees d2)) (dl_frees d1) in
  let nodes =
    List.filter_map (fun n1 ->
      match find_dnv (dnv_var n1) (dl_nodes d2) with
      | None -> None
      | Some n2 ->
        let al = if BigZ.equal (dnv_alias_var n1) (dnv_alias_var n2) then dnv_alias_var n1 else z 0 in
        Some (Mk_dl_node_var (dnv_var n1, z_list_union (dnv_lids n1) (dnv_lids n2), dnv_non_sent n1 && dnv_non_sent n2, al))
    ) (dl_nodes d1)
  in
  let eq_triple ((a1, b1), c1) ((a2, b2), c2) = BigZ.equal a1 a2 && BigZ.equal b1 b2 && BigZ.equal c1 c2 in
  let eq_pair (a1, b1) (a2, b2) = BigZ.equal a1 a2 && BigZ.equal b1 b2 in
  let adj = List.filter (fun x -> List.exists (eq_triple x) (dl_adj d2)) (dl_adj d1) in
  let idx_vars = List.filter (fun x -> List.exists (eq_pair x) (dl_idx_vars d2)) (dl_idx_vars d1) in
  let num_vars = List.filter (fun x -> List.exists (eq_triple x) (dl_num_vars d2)) (dl_num_vars d1) in
  let num_alias = List.filter (fun x -> List.exists (eq_pair x) (dl_num_alias d2)) (dl_num_alias d1) in
  let frames = List.filter (fun x -> List.exists (eq_triple x) (dl_frames d2)) (dl_frames d1) in
  let z_list_inter a b = List.filter (fun x -> z_in_list x b) a in
  let phase =
    if dlist_phase_le (dl_phase d2) (dl_phase d1) then dl_phase d1
    else if dlist_phase_le (dl_phase d1) (dl_phase d2) then dl_phase d2
    else
      match dl_phase d1, dl_phase d2 with
      | DPInit (r1, a1, b1, c1, d1'), DPInit (r2, a2, b2, c2, d2') when BigZ.equal r1 r2 ->
        DPInit (r1, a1 && a2, b1 && b2, c1 && c2, d1' && d2')
      | DPInsert (l1, f1, pv1, nv1, a1, b1, c1, d1', e1), DPInsert (l2, f2, pv2, nv2, a2, b2, c2, d2', e2)
        when BigZ.equal l1 l2 && BigZ.equal f1 f2 && c1 = c2 && d1' = d2' && e1 = e2 ->
        DPInsert (l1, f1, z_list_inter pv1 pv2, z_list_inter nv1 nv2, a1 && a2, b1 && b2, c1, d1', e1)
      | DPRemove (l1, iv1, pv1, nv1, a1, b1, c1, d1', e1), DPRemove (l2, iv2, pv2, nv2, a2, b2, c2, d2', e2)
        when BigZ.equal l1 l2 && a1 = a2 && b1 = b2 && e1 = e2 ->
        DPRemove (l1, z_list_inter iv1 iv2, z_list_inter pv1 pv2, z_list_inter nv1 nv2, a1, b1, c1 && c2, d1' || d2', e1)
      | _ -> DPNone
  in
  Mk_dlist_state (lists, aliases, raws, frees, nodes, adj, idx_vars, num_vars, num_alias, frames, phase)

let ae_is_bot (ae : abs_env) : bool =
  List.exists (fun (_, v) -> match v with AVBot -> true | _ -> false) ae

(* Unified relational + flow + dlist worklist fixpoint solver *)
let compute_rel_inv_map (entry_pc : BigZ.t) (init_st : rel_state) (plans : alloc_plan_map)
    (nodes : cfg_node list) (loop_headers : (string, unit) Hashtbl.t)
    (callees : rel_callee_summary list) (eva_hints : (string, abs_val) Hashtbl.t) : rel_inv_map =
  let node_tbl = Hashtbl.create 32 in
  List.iter (fun nd -> Hashtbl.replace node_tbl (BigZ.to_string (cn_pc nd)) nd) nodes;
  let inv_tbl : (string, BigZ.t * rel_state) Hashtbl.t = Hashtbl.create 32 in
  let visit_cnt : (string, int) Hashtbl.t = Hashtbl.create 32 in
  let th_tbl : (string, BigZ.t list) Hashtbl.t = Hashtbl.create 16 in
  let add_th vid v =
    let k = BigZ.to_string vid in
    let cur = Option.value ~default:[] (Hashtbl.find_opt th_tbl k) in
    if not (List.exists (BigZ.equal v) cur) then Hashtbl.replace th_tbl k (v :: cur)
  in
  let add_th_from_av vid = function
    | AVInt (l, h) | AVUInt (l, h) | AVI64 (l, h) | AVU64 (l, h) ->
      add_th vid l; add_th vid h; add_th vid (BigZ.sub l BigZ.one); add_th vid (BigZ.add h BigZ.one)
    | _ -> ()
  in
  let copy_cands =
    let load_tbl : (string, BigZ.t * BigZ.t * int_repr) Hashtbl.t = Hashtbl.create 8 in
    List.iter (fun nd ->
      match cn_instr nd with
      | CILoad (tmp, KEBinop (BAdd, p_src, idx_e, _), BTint (BI8, _, false), _) ->
        (match strip_ptr_casts_var p_src, unwrap_int_temp idx_e with
         | Some sv, Some (iv, iir) -> Hashtbl.replace load_tbl (BigZ.to_string tmp) (sv, iv, iir)
         | _ -> ())
      | _ -> ()
    ) nodes;
    List.filter_map (fun nd ->
      match cn_instr nd with
      | CIStore (KEBinop (BAdd, p_dst, idx_e, _), rhs_e, BTint (BI8, _, false), _) ->
        let tmp_opt =
          match rhs_e with
          | KETemp (tmp, BTint (BI8, _, false)) -> Some tmp
          | KECast (KETemp (tmp, BTint (BI8, _, false)), BTint (BI8, _, false)) -> Some tmp
          | _ -> None
        in
        (match tmp_opt with
         | Some tmp ->
           (match Hashtbl.find_opt load_tbl (BigZ.to_string tmp), strip_ptr_casts_var p_dst, unwrap_int_temp idx_e with
            | Some (sv, iv, iir), Some dv, Some (iv2, iir2) when BigZ.equal iv iv2 && int_repr_eqb iir iir2 ->
              Some (dv, sv, iv, iir)
            | _ -> None)
         | None -> None)
      | _ -> None
    ) nodes
  in
  let inc_cnt_vars =
    let tbl = Hashtbl.create 8 in
    List.iter (fun nd ->
      match cn_instr nd with
      | CISet (d, KEBinop (BAdd, KETemp (a, BTint (BI32, BSigned, false)), KEConstInt (k, BTint (BI32, BSigned, false)), BTint (BI32, BSigned, false)), _)
        when BigZ.equal d a && BigZ.equal k BigZ.one ->
        Hashtbl.replace tbl (BigZ.to_string d) ()
      | _ -> ()
    ) nodes;
    tbl
  in
  let ret_lin_vars =
    let tmp_lin = Hashtbl.create 8 and pos_tbl = Hashtbl.create 8 in
    List.iter (fun nd ->
      match cn_instr nd with
      | CICall (Some d, cid, _, _) ->
        (match lookup_rel_callee_summary callees cid with
         | Some cs when rcs_ret_lin cs <> None -> Hashtbl.replace tmp_lin (BigZ.to_string d) ()
         | _ -> ())
      | _ -> ()
    ) nodes;
    List.iter (fun nd ->
      match cn_instr nd with
      | CISet (d, KETemp (s, _), _) when Hashtbl.mem tmp_lin (BigZ.to_string s) ->
        Hashtbl.replace pos_tbl (BigZ.to_string d) ()
      | _ -> ()
    ) nodes;
    pos_tbl
  in
  let seed_loop_rels ae rb =
    let rb1 =
      if copy_cands = [] || rb_cbnds rb = [] then rb
      else
        let extra =
          List.filter_map (fun (dv, sv, iv, iir) ->
            match List.find_opt (fun (p, _) -> BigZ.equal p sv) (rb_cbnds rb), ae_get ae dv with
            | Some (_, bnd), (AVPtr (_, l, h, len) | AVPtrBound (l, h, len, _))
              when BigZ.equal l BigZ.zero && BigZ.equal h BigZ.zero && BigZ.leq bnd len ->
              let cp = Mk_copy_prefix_ext (dv, sv, iv, iir, len, z 0) in
              if not (List.exists (cpe_eqb cp) (rb_cps rb)) && copy_prefix_entailed ae rb cp then Some cp else None
            | _ -> None
          ) copy_cands
        in
        if extra = [] then rb
        else Mk_rel_bundle (rb_rels rb, rb_cstrs rb, rb_cbnds rb, rb_cals rb, extra @ rb_cps rb, rb_bias rb, rb_dbs rb)
    in
    (* Seed vacuous PRDiffLe cnt IRI32 pos IRI32 0 for incremented int32 counter vs ret_lin-advanced cursor *)
    if Hashtbl.length inc_cnt_vars = 0 || Hashtbl.length ret_lin_vars = 0 then rb1
    else
      let cnts =
        List.filter_map (fun (vk, vv) ->
          match vv with
          | AVInt (l, h) when BigZ.equal l BigZ.zero && BigZ.equal h BigZ.zero && Hashtbl.mem inc_cnt_vars (BigZ.to_string vk) -> Some vk
          | _ -> None
        ) ae
      and poss =
        List.filter_map (fun (vk, vv) ->
          match vv with
          | AVInt (l, h) when BigZ.equal l BigZ.zero && BigZ.equal h BigZ.zero && Hashtbl.mem ret_lin_vars (BigZ.to_string vk) -> Some vk
          | _ -> None
        ) ae
      in
      let extra_diffs =
        List.concat_map (fun a ->
          List.filter_map (fun b ->
            if BigZ.equal a b then None
            else
              let r = PRDiffLe (a, IRI32, b, IRI32, z 0) in
              if List.exists (ptr_rel_eqb r) (rb_rels rb1) then None
              else if ptr_rel_entailed ae (rb_rels rb1) r then Some r else None
          ) poss
        ) cnts
      in
      if extra_diffs = [] then rb1
      else Mk_rel_bundle (extra_diffs @ rb_rels rb1, rb_cstrs rb1, rb_cbnds rb1, rb_cals rb1, rb_cps rb1, rb_bias rb1, rb_dbs rb1)
  in
  let q = Queue.create () and in_q = Hashtbl.create 32 in
  let push_state dst st =
    let ae = ae_canonical (rs_env st) in
    if ae_is_bot ae then ()
    else
      let k = BigZ.to_string dst in
      let rb0 = rb_dedup (if Hashtbl.mem loop_headers k then seed_loop_rels ae (rs_rel st) else rs_rel st) in
      let st = Mk_rel_state (ae, rs_slots st, rb0, rs_dl st) in
      match Hashtbl.find_opt inv_tbl k with
      | None ->
        Hashtbl.replace inv_tbl k (dst, st);
        if not (Hashtbl.mem in_q k) then (Hashtbl.replace in_q k (); Queue.add dst q)
      | Some (_, old_st) ->
        if not (rel_state_le st old_st) then begin
          let vc = Option.value ~default:0 (Hashtbl.find_opt visit_cnt k) in
          Hashtbl.replace visit_cnt k (vc + 1);
          let is_hdr = Hashtbl.mem loop_headers k in
          let hints = if is_hdr && vc >= 2 then Some (eva_hints, th_tbl) else None in
          let old_ae = rs_env old_st in
          let merged_ae = ae_join_map hints old_ae ae in
          let widen_var_with_th vk vv =
            let k_s = BigZ.to_string vk in
            let th_try =
              match vv, Hashtbl.find_opt th_tbl k_s with
              | AVInt (l, h), Some ths ->
                let up = List.fold_left (fun acc t -> if BigZ.geq t h && (match acc with None -> true | Some a -> BigZ.lt t a) then Some t else acc) None ths in
                (match up with Some u -> Some (AVInt (l, u)) | None -> None)
              | AVUInt (l, h), Some ths ->
                let up = List.fold_left (fun acc t -> if BigZ.geq t h && (match acc with None -> true | Some a -> BigZ.lt t a) then Some t else acc) None ths in
                (match up with Some u -> Some (AVUInt (l, u)) | None -> None)
              | _ -> None
            in
            match th_try with
            | Some tv -> tv
            | None ->
              match Hashtbl.find_opt eva_hints k_s with
              | Some hv when av_le vv hv -> hv
              | _ -> widen_int_av vv
          in
          let merged_ae =
            if is_hdr && vc >= 24 then
              List.map (fun (vk, vv) ->
                if av_le vv (ae_get old_ae vk) then (vk, vv)
                else
                  match vv with
                  | AVPtr _ | AVPtrBound _ | AVPtrOpt _ -> (vk, widen_int_av vv)
                  | _ -> (vk, widen_var_with_th vk vv)
              ) merged_ae
            else if is_hdr && vc >= 8 then
              List.map (fun (vk, vv) ->
                if av_le vv (ae_get old_ae vk) then (vk, vv)
                else (vk, widen_var_with_th vk vv)
              ) merged_ae
            else merged_ae
          in
          let widen_mode = if is_hdr && vc >= 24 then 2 else if is_hdr && vc >= 8 then 1 else 0 in
          let merged_fs = flow_slots_join ~widen_mode (rs_slots old_st) (rs_slots st) in
          let merged_rb = rb_join ~widen:(is_hdr && vc >= 4) old_ae (rs_rel old_st) ae (rs_rel st) in
          let merged_dl = dlist_join ~widen:(is_hdr && vc >= 4) (rs_dl old_st) (rs_dl st) in
          let merged_st = Mk_rel_state (merged_ae, merged_fs, merged_rb, merged_dl) in
          if not (rel_state_le merged_st old_st) then begin
            Hashtbl.replace inv_tbl k (dst, merged_st);
            if not (Hashtbl.mem in_q k) then (Hashtbl.replace in_q k (); Queue.add dst q)
          end
        end
  in
  push_state entry_pc init_st;
  let steps = ref 0 in
  while not (Queue.is_empty q) && !steps < 8000 do
    incr steps;
    let pc = Queue.take q in
    let k = BigZ.to_string pc in
    Hashtbl.remove in_q k;
    match Hashtbl.find_opt inv_tbl k, Hashtbl.find_opt node_tbl k with
    | Some (_, st), Some nd ->
      let ae = rs_env st and fs = rs_slots st and rb = rs_rel st and dls = rs_dl st in
      (match cn_instr nd with
       | CISkip next | CIBoundsCheck (_, _, next) | CIExternPure (_, next) -> push_state next st
       | CISet (dst, rhs, next) ->
         let v = rel_expr_eval_av ae rb rhs in
         let ae' = ae_set ae dst v in
         let fs' = clear_flow_alias dst fs in
         let rb' = rel_transfer_set ae rb dst rhs in
         let dls' = dlist_transfer_set dls dst rhs in
         push_state next (Mk_rel_state (ae', fs', rb', dls'))
       | CIBranchLt (vid, bound, t_next, f_next) ->
         let v = ae_get ae vid in
         let ae_t = ae_set ae vid (refine_lt_true v bound) and ae_f = ae_set ae vid (refine_lt_false v bound) in
         push_state t_next (Mk_rel_state (ae_t, refine_flow_slots_from_env ae_t fs, rb, dls));
         push_state f_next (Mk_rel_state (ae_f, refine_flow_slots_from_env ae_f fs, rb, dls))
       | CIBranchCmp (op, lhs, rhs, t_next, f_next) ->
         (match lhs with KETemp (vid, _) -> add_th_from_av vid (api_abs_eval_expr ae rhs) | _ -> ());
         (match rhs with KETemp (vid, _) -> add_th_from_av vid (api_abs_eval_expr ae lhs) | _ -> ());
         let cr = rel_branch_cmp_can_refine ae lhs rhs in
         let ae_t = if cr then refine_env_cmp ae op lhs rhs else ae in
         let ae_f = if cr then refine_env_cmp ae (negate_cmp_op op) lhs rhs else ae in
         let fs_t = refine_flow_slots_from_env ae_t fs and fs_f = refine_flow_slots_from_env ae_f fs in
         let rb_t = rel_transfer_branch_cmp ae_t rb op lhs rhs in
         let rb_f = rel_transfer_branch_cmp ae_f rb (negate_cmp_op op) lhs rhs in
         let dls_t = dlist_transfer_branch_cmp dls op lhs rhs true in
         let dls_f = dlist_transfer_branch_cmp dls op lhs rhs false in
         push_state t_next (Mk_rel_state (ae_t, fs_t, rb_t, dls_t));
         push_state f_next (Mk_rel_state (ae_f, fs_f, rb_f, dls_f))
       | CIBranchBool (cond, t_next, f_next) ->
         let ae_t = rel_branch_bool_env ae cond true and ae_f = rel_branch_bool_env ae cond false in
         let fs_t = refine_flow_slots_from_env ae_t fs and fs_f = refine_flow_slots_from_env ae_f fs in
         let rb_t = rel_transfer_branch_bool_cond ae_t rb cond true and rb_f = rel_transfer_branch_bool_cond ae_f rb cond false in
         push_state t_next (Mk_rel_state (ae_t, fs_t, rb_t, dls));
         push_state f_next (Mk_rel_state (ae_f, fs_f, rb_f, dls))
       | CISwitch (scrut, cases, def_pc) ->
         List.iter (fun (ck, t_pc) ->
           let ae_k = refine_switch_case ae scrut ck in
           push_state t_pc (Mk_rel_state (ae_k, refine_flow_slots_from_env ae_k fs, rb, dls))
         ) cases;
         let ae_d = refine_switch_default ae scrut cases in
         push_state def_pc (Mk_rel_state (ae_d, refine_flow_slots_from_env ae_d fs, rb, dls))
       | CILoad (dst, ptr, elem_ty, next) ->
         let ptr_av = rel_expr_eval_av ae rb ptr in
         let dls' = dlist_transfer_load dls dst ptr elem_ty in
         let res_av = rel_load_result_av fs dls dls' dst ptr_av ptr elem_ty in
         let fs' = record_flow_load_alias dst ptr_av elem_ty fs in
         let rb' = rel_transfer_load ae rb dst ptr elem_ty in
         push_state next (Mk_rel_state (ae_set ae dst res_av, fs', rb', dls'))
       | CIStore (ptr, rhs, elem_ty, next) ->
         let ptr_av = rel_expr_eval_av ae rb ptr and rhs_av = rel_expr_eval_av ae rb rhs in
         let rb' = rel_transfer_store ae rb ptr rhs elem_ty in
         (match dlist_transfer_store dls ptr rhs elem_ty with
          | Some dls' ->
            let fs' = if store_in_frame dls ptr elem_ty || dlist_is_raw_only dls then update_flow_slots_by_store fs ptr_av rhs_av elem_ty
                      else preserve_frame_slots ae (dl_frames dls) fs in
            push_state next (Mk_rel_state (ae, fs', rb', dls'))
          | None ->
            let fs' = update_flow_slots_by_store fs ptr_av rhs_av elem_ty in
            push_state next (Mk_rel_state (ae, fs', rb', empty_dlist_state)))
       | CIAlloc (vid, bid, bsz, al, next) ->
         let av = if BigZ.gt bid BigZ.zero then AVPtr (bid, z 0, z 0, bsz) else AVPtrBound (z 0, z 0, bsz, al) in
         let ae' = ae_set ae vid av in
         let fs' = clear_flow_alias vid fs in
         let rb' = rel_transfer_alloc ae rb vid in
         let dls' = dlist_transfer_alloc dls vid bsz (alloc_plan_lookup plans (cn_pc nd)) in
         push_state next (Mk_rel_state (ae', fs', rb', dls'))
       | CICall (ret_opt, cid, args, next) ->
         (match lookup_rel_callee_summary callees cid with
          | Some cs ->
            let dls_call = Option.value ~default:empty_dlist_state (check_and_apply_call_dlist dls args cs) in
            let fs_call = call_post_slots ae rb fs dls args cs in
            let rb_call = call_post_rel rb args cs in
            (match ret_opt, rcs_ret_av cs with
             | Some d, Some rav ->
               let ae' = ae_set ae d rav in
               let fs' = clear_flow_alias d fs_call in
               let rb_k = kill_rel_bundle d rb_call in
               let lin_rels = apply_ret_lin ae rb d args (rcs_ret_lin cs) in
               let rb' = Mk_rel_bundle (lin_rels @ rb_rels rb_k, rb_cstrs rb_k, rb_cbnds rb_k, rb_cals rb_k, rb_cps rb_k, rb_bias rb_k, rb_dbs rb_k) in
               let dls' = kill_dlist_var d dls_call in
               push_state next (Mk_rel_state (ae', fs', rb', dls'))
             | _ -> push_state next (Mk_rel_state (ae, fs_call, rb_call, dls_call)))
          | None -> push_state next (Mk_rel_state (ae, [], empty_rb, empty_dlist_state)))
       | CIReturn _ | CIReturnVoid -> ())
    | _ -> ()
  done;
  let bot_env = (z 1, AVBot) :: List.map (fun k -> (k, AVBot)) (ae_keys (rs_env init_st)) in
  let bot_st = Mk_rel_state (bot_env, [], empty_rb, empty_dlist_state) in
  let reach_ret_states =
    List.filter_map (fun nd ->
      match cn_instr nd, Hashtbl.find_opt inv_tbl (BigZ.to_string (cn_pc nd)) with
      | (CIReturn _ | CIReturnVoid), Some (_, st) when not (ae_is_bot (rs_env st)) -> Some st
      | _ -> None
    ) nodes
  in
  let dead_retvoid_st =
    match reach_ret_states with
    | [] -> bot_st
    | st0 :: rest ->
      let common_fs = List.fold_left (fun acc st -> flow_slots_join ~widen_mode:0 acc (rs_slots st)) (rs_slots st0) rest in
      let common_dl = List.fold_left (fun acc st -> dlist_join ~widen:false acc (rs_dl st)) (rs_dl st0) rest in
      Mk_rel_state (bot_env, common_fs, empty_rb, common_dl)
  in
  List.iter (fun nd ->
    let pc = cn_pc nd in
    let k = BigZ.to_string pc in
    if not (Hashtbl.mem inv_tbl k) then
      let st_dead = match cn_instr nd with CIReturnVoid -> dead_retvoid_st | _ -> bot_st in
      Hashtbl.replace inv_tbl k (pc, st_dead)
  ) nodes;
  Hashtbl.fold (fun _ (pc, st) acc -> (pc, st) :: acc) inv_tbl []

let param_widening_candidates (slots_empty : bool) (pty : btype) (cur_av : abs_val) : abs_val list =
  let cands =
    match pty, cur_av with
    | BTint (BIBool, _, false), _ -> [ AVUInt (z 0, z 1) ]
    | BTint (BI8, BSigned, false), _ -> [ AVInt (i8_min, i8_max) ]
    | BTint (BI8, BUnsigned, false), _ -> [ AVUInt (z 0, u8_max) ]
    | BTint (BI16, BSigned, false), _ -> [ AVInt (i16_min, i16_max) ]
    | BTint (BI16, BUnsigned, false), _ -> [ AVUInt (z 0, u16_max) ]
    | BTint (BI32, BSigned, false), _ ->
      [ AVInt (i32_min, i32_max); AVInt (z 0, i32_max); AVInt (z 0, z 65536); AVInt (z 1, z 31); AVInt (z 0, z 31); AVInt (z (-1000000), z 1000000); AVInt (z (-500), z 500) ]
    | BTint (BI32, BUnsigned, false), _ ->
      [ AVUInt (z 0, u32_max); AVUInt (z 1, z 31); AVUInt (z 0, z 31) ]
    | BTlong (BSigned, false), _ ->
      [ AVI64 (i64_min, i64_max); AVI64 (z 0, i64_max); AVI64 (z 1, z 63); AVI64 (z 0, z 63) ]
    | BTlong (BUnsigned, false), _ ->
      [ AVU64 (z 0, u64_max); AVU64 (z 1, z 63); AVU64 (z 0, z 63) ]
    | BTfloat (BF64, false), AVFloat64Fin _ ->
      [ AVFloat64Fin (BigZ.of_string "-512000", BigZ.of_string "512000");
        AVFloat64Fin (BigZ.of_string "-1024000000", BigZ.of_string "1024000000");
        AVFloat64Fin (BigZ.of_string "-1024000000000000000", BigZ.of_string "1024000000000000000");
        AVFloat64Fin (BigZ.of_string "-1024000000000000000000000", BigZ.of_string "1024000000000000000000000") ]
    | BTfloat (BF32, false), AVFloat32Fin _ ->
      [ AVFloat32Fin (BigZ.of_string "-512000", BigZ.of_string "512000");
        AVFloat32Fin (BigZ.of_string "-1024000000", BigZ.of_string "1024000000") ]
    | BTpointer (et, false), AVPtrBound (_, _, rem, al) when slots_empty ->
      let eal = btype_elem_align et in
      let als = List.filter (fun a -> BigZ.gt a BigZ.zero && BigZ.equal (BigZ.erem al a) BigZ.zero) [ z 1; z 2; eal; z 4; al ] in
      let rems = List.filter (fun r -> BigZ.leq r rem) [ z 0; z 1; z 2; z 4; z 8; z 16; z 32; z 40; z 48; z 64; rem ] in
      List.concat_map (fun a -> List.concat_map (fun r ->
        [ AVPtrBound (z 0, u64_max, r, a); AVPtrBound (z 0, BigZ.sub u64_max r, r, a) ]) rems) als
    | BTpointer (et, false), AVPtr (_, l, h, sz) when slots_empty && BigZ.equal l h ->
      let rem = BigZ.sub sz h in
      let eal = btype_elem_align et in
      let als = List.filter (fun a -> BigZ.gt a BigZ.zero && BigZ.equal (BigZ.erem l a) BigZ.zero) [ z 1; z 2; eal; z 4; z 8 ] in
      let rems = List.filter (fun r -> BigZ.leq r rem) [ z 0; z 1; z 2; z 4; z 8; z 16; z 32; z 40; z 48; z 64; rem ] in
      List.concat_map (fun a -> List.concat_map (fun r ->
        [ AVPtrBound (z 0, u64_max, r, a); AVPtrBound (z 0, BigZ.sub u64_max r, r, a) ]) rems) als
    | BTpointer (et, false), AVPtrOpt (_, _, rem, al) when slots_empty ->
      let eal = btype_elem_align et in
      let als = List.filter (fun a -> BigZ.gt a BigZ.zero && BigZ.equal (BigZ.erem al a) BigZ.zero) [ z 1; eal; al ] in
      let rems = List.filter (fun r -> BigZ.leq r rem) [ z 0; z 1; rem ] in
      List.concat_map (fun a -> List.map (fun r -> AVPtrOpt (z 0, u64_max, r, a)) rems) als
    | _ -> []
  in
  List.filter (fun c -> av_le cur_av c && not (av_le c cur_av)) cands

let widen_entry_params (kfn : clight_function) (slots_empty : bool)
    (try_check : abs_env -> 'inv option) (entry_env0 : abs_env) (inv0 : 'inv) : abs_env * 'inv =
  let is_ptr_ty = function BTpointer _ -> true | _ -> false in
  let ordered_params =
    List.filter (fun (_, pty) -> not (is_ptr_ty pty)) (kf_params kfn) @
    List.filter (fun (_, pty) -> is_ptr_ty pty) (kf_params kfn)
  in
  List.fold_left (fun (cur_env, cur_inv) (pid, pty) ->
    let pcid = var_cfg_id pid in
    let cands = param_widening_candidates slots_empty pty (ae_get cur_env pcid) in
    let rec try_cands = function
      | [] -> (cur_env, cur_inv)
      | cand :: rest ->
        let env' = ae_canonical (ae_set cur_env pcid cand) in
        (match try_check env' with Some inv' -> (env', inv') | None -> try_cands rest)
    in
    try_cands cands
  ) (entry_env0, inv0) ordered_params

(* Structural classifiers for dlist structs (checked fail-closed by Rocq) *)
let is_list_item_comp (comps : comp_desc list) (cid : BigZ.t) : bool =
  match List.find_opt (fun c -> BigZ.equal (cd_id c) cid) comps with
  | Some c when cd_is_struct c && BigZ.equal (cd_sizeof c) list_item_size ->
    (match cd_fields c with
     | [ f0; f1; f2; f3 ] ->
       BigZ.equal (fd_offset f0) (z 0) && btype_eqb (fd_type f0) (BTint (BI32, BUnsigned, false)) &&
       BigZ.equal (fd_offset f1) (z 8) && (match fd_type f1 with BTpointer (BTstruct (c1, false), false) -> BigZ.equal c1 cid | _ -> false) &&
       BigZ.equal (fd_offset f2) (z 16) && (match fd_type f2 with BTpointer (BTstruct (c2, false), false) -> BigZ.equal c2 cid | _ -> false) &&
       BigZ.equal (fd_offset f3) (z 24) && btype_eqb (fd_type f3) (BTint (BI32, BUnsigned, false))
     | _ -> false)
  | _ -> false

let is_list_comp (comps : comp_desc list) (cid : BigZ.t) : bool =
  match List.find_opt (fun c -> BigZ.equal (cd_id c) cid) comps with
  | Some c when cd_is_struct c && BigZ.equal (cd_sizeof c) list_hdr_size ->
    (match cd_fields c with
     | [ f0; f1; f2 ] ->
       BigZ.equal (fd_offset f0) (z 0) && btype_eqb (fd_type f0) (BTint (BI32, BUnsigned, false)) &&
       BigZ.equal (fd_offset f1) (z 8) && (match fd_type f1 with BTpointer (BTstruct (ic, false), false) -> is_list_item_comp comps ic | _ -> false) &&
       BigZ.equal (fd_offset f2) (z 16) && (match fd_type f2 with BTstruct (ic, false) -> is_list_item_comp comps ic | _ -> false)
     | _ -> false)
  | _ -> false

let embedded_list_offsets (comps : comp_desc list) (cid : BigZ.t) : BigZ.t list =
  if is_list_comp comps cid then [ z 0 ]
  else
    match List.find_opt (fun c -> BigZ.equal (cd_id c) cid) comps with
    | Some c when cd_is_struct c ->
      List.filter_map (fun f ->
        match fd_type f with
        | BTstruct (fc, false) when is_list_comp comps fc -> Some (fd_offset f)
        | _ -> None
      ) (cd_fields c)
    | _ -> []

let const_byte_array_nul_pos (g : global_var_desc) : BigZ.t option =
  if not (gv_readonly g) then None
  else
    match gv_type g with
    | BTarray (BTint (BI8, _, false), len, false) when BigZ.gt len BigZ.zero ->
      let rec scan off = function
        | [] -> None
        | IDInt8 v :: tl ->
          if BigZ.equal v BigZ.zero && BigZ.lt off len then Some (BigZ.add off BigZ.one)
          else scan (BigZ.add off BigZ.one) tl
        | IDSpace n :: _ ->
          if BigZ.gt n BigZ.zero && BigZ.lt off len then Some (BigZ.add off BigZ.one) else None
        | _ -> None
      in
      scan BigZ.zero (gv_init g)
    | _ -> None

let run_certified_eva_module tbl (cil_md : cil_machdep) (cil_comps : comp_desc list)
    (cil_globals : global_var_desc list) (eva_invs : J.t list)
    (cl_fn_map : (string, clight_function) Hashtbl.t) : J.t list =
  let inv_by_fn = Hashtbl.create 16 in
  List.iter (fun inv_j -> Hashtbl.replace inv_by_fn JU.(inv_j |> member "function" |> to_string) inv_j) eva_invs;
  let id_to_name = Hashtbl.create 64 in
  Hashtbl.iter (fun nm id -> Hashtbl.replace id_to_name (BigZ.to_string id) nm) tbl.syms;
  let global_mem = Hashtbl.create 16 in
  let global_cbnds = ref [] and global_cstrs = ref [] and global_var_ids = ref [] in
  List.iter (fun g ->
    let ty = gv_type g in
    let track =
      match ty with
      | BTarray (_, _, false) | BTstruct (_, false) | BTunion (_, false) -> true
      | _ -> is_supported_mem_btype ty
    in
    if track then begin
      let bsz = api_cil_sizeof cil_md cil_comps ty and al = api_cil_alignof cil_md cil_comps ty in
      if BigZ.gt bsz BigZ.zero && BigZ.gt al BigZ.zero then begin
        let gcid = var_cfg_id (gv_id g) in
        Hashtbl.replace global_mem (BigZ.to_string (gv_id g)) (bsz, al);
        global_var_ids := gcid :: !global_var_ids;
        Option.iter (fun k ->
          global_cbnds := (gcid, k) :: !global_cbnds;
          global_cstrs := gcid :: !global_cstrs
        ) (const_byte_array_nul_pos g)
      end
    end
  ) cil_globals;
  let global_dbs =
    let rec pairs = function
      | [] -> []
      | x :: tl -> List.map (fun y -> (x, y)) tl @ pairs tl
    in
    pairs !global_var_ids
  in
  let fn_pairs =
    List.filter_map (fun inv_j ->
      let fn_name = JU.(inv_j |> member "function" |> to_string) in
      Option.map (fun kf -> (fn_name, kf)) (Hashtbl.find_opt cl_fn_map fn_name)
    ) eva_invs
  in
  let sorted_fns = topo_sort_fns id_to_name fn_pairs in
  let verified_callees : (string, rel_callee_summary) Hashtbl.t = Hashtbl.create 16 in
  let verified_summaries_rev : rel_callee_summary list ref = ref [] in
  let verified_rel_entries_rev : cfg_rel_module_entry list ref = ref [] in
  let results_by_fn : (string, J.t) Hashtbl.t = Hashtbl.create 16 in
  let base_ids : (string, BigZ.t) Hashtbl.t = Hashtbl.create 32 and next_base = ref 1 in
  let get_base_id bn =
    match Hashtbl.find_opt base_ids bn with
    | Some id -> id
    | None -> let id = z !next_base in incr next_base; Hashtbl.replace base_ids bn id; id
  in
  List.iter (fun (fn_name, kfn) ->
    let inv_j = Hashtbl.find inv_by_fn fn_name in
    let slot_bases = Hashtbl.create 8 in
    let raw_slots = opt_list_field "eva_invariant" inv_j "entry_slots" in
    List.iter (fun sj -> Hashtbl.replace slot_bases JU.(sj |> member "base" |> to_string) ()) raw_slots;
    let init_fslots0 : flow_slot list =
      List.filter_map (fun sj ->
        let ty = btype_of_json tbl JU.(sj |> member "type") in
        let kind = opt_string_field "eva_slot" sj "kind" "int" in
        let av_opt =
          match kind with
          | "float" ->
            let mn = parse_z "eva_slot.min_scaled" JU.(sj |> member "min_scaled" |> to_string)
            and mx = parse_z "eva_slot.max_scaled" JU.(sj |> member "max_scaled" |> to_string) in
            let bits = opt_int_field "eva_slot" sj "bits" 64 in
            Some (if bits = 32 then AVFloat32Fin (mn, mx) else AVFloat64Fin (mn, mx))
          | "int" ->
            let sg = JU.(sj |> member "signed" |> to_bool) and bits = JU.(sj |> member "bits" |> to_int) in
            let mn = parse_z "eva_slot.min" JU.(sj |> member "min" |> to_string)
            and mx = parse_z "eva_slot.max" JU.(sj |> member "max" |> to_string) in
            Some (if bits = 64 then (if sg then AVI64 (mn, mx) else AVU64 (mn, mx)) else (if sg then AVInt (mn, mx) else AVUInt (mn, mx)))
          | other -> failwith ("validate_glue: unknown eva entry_slot kind: " ^ other)
        in
        match av_opt with
        | Some av when is_supported_mem_btype ty ->
          Some (Mk_flow_slot (get_base_id JU.(sj |> member "base" |> to_string), z JU.(sj |> member "offset" |> to_int), ty, av, None))
        | _ -> None
      ) raw_slots
    in
    let entry_bounds_raw =
      List.filter_map (av_of_eva_bound_json base_ids next_base slot_bases)
        (opt_list_field "eva_invariant" inv_j "entry_bounds")
    in
    let eva_hints : (string, abs_val) Hashtbl.t = Hashtbl.create 32 in
    let add_hint vname av =
      let k = BigZ.to_string (var_cfg_id (sym_id tbl vname)) in
      match Hashtbl.find_opt eva_hints k with
      | None -> Hashtbl.replace eva_hints k av
      | Some old_av -> Hashtbl.replace eva_hints k (av_join old_av av)
    in
    List.iter (fun (vn, av) -> add_hint vn av) entry_bounds_raw;
    List.iter (fun sb ->
      List.iter (fun bj ->
        Option.iter (fun (vn, av) -> add_hint vn av) (av_of_eva_bound_json base_ids next_base slot_bases bj)
      ) (opt_list_field "eva_stmt_bound" sb "bounds")
    ) (opt_list_field "eva_invariant" inv_j "stmt_bounds");
    let eva_vars_exported = Hashtbl.length eva_hints in
    let param_tys = Hashtbl.create 8 in
    List.iter (fun (pid, pty) -> Hashtbl.replace param_tys (BigZ.to_string pid) pty) (kf_params kfn);
    let fallback_float_env (eb : (string * abs_val) list) : abs_env =
      let present = Hashtbl.create 8 in
      List.iter (fun (vn, _) -> Hashtbl.replace present vn ()) eb;
      List.filter_map (fun (pid, pty) ->
        let vn = Option.value ~default:"" (Hashtbl.find_opt id_to_name (BigZ.to_string pid)) in
        if Hashtbl.mem present vn then None
        else match pty with
          | BTfloat (BF64, false) -> Some (var_cfg_id pid, AVFloat64)
          | BTfloat (BF32, false) -> Some (var_cfg_id pid, AVFloat32)
          | _ -> None
      ) (kf_params kfn)
    in
    let map_entry_bounds e_raw : abs_env =
      List.map (fun (vn, av) ->
        let pid = sym_id tbl vn in
        let av' =
          match av, Hashtbl.find_opt param_tys (BigZ.to_string pid) with
          | AVPtrBound (mn, mx, rem, al), Some (BTpointer (et, false)) ->
            let eal = api_cil_alignof cil_md cil_comps et in
            AVPtrBound (mn, mx, rem, if BigZ.gt eal BigZ.zero then z_gcd al eal else al)
          | AVPtrOpt (mn, mx, rem, al), Some (BTpointer (et, false)) ->
            let eal = api_cil_alignof cil_md cil_comps et in
            AVPtrOpt (mn, mx, rem, if BigZ.gt eal BigZ.zero then z_gcd al eal else al)
          | _ -> av
        in
        (var_cfg_id pid, av')
      ) e_raw
    in
    let entry_env_globals : abs_env =
      Hashtbl.fold (fun ks (bsz, al) acc -> (var_cfg_id (zs ks), AVPtrBound (z 0, z 0, bsz, al)) :: acc) global_mem []
    in
    let entry_env0 = map_entry_bounds entry_bounds_raw @ fallback_float_env entry_bounds_raw @ entry_env_globals in
    let norm_body = api_norm_clight_body (kf_body kfn) in
    let kfn_norm =
      let Mk_clight_function (id, ret, ps, vs, ts, _) = kfn in
      Mk_clight_function (id, ret, ps, vs, ts, norm_body)
    in
    let taken_set = Hashtbl.create 16 in
    List.iter (fun vid -> Hashtbl.replace taken_set (BigZ.to_string vid) ()) (api_collect_addr_taken_stmt norm_body);
    let alloc_vars =
      List.filter (fun (vid, ty) ->
        is_agg_btype ty || Hashtbl.mem taken_set (BigZ.to_string vid)
      ) (kf_vars kfn_norm)
    in
    let global_raw_ids =
      Hashtbl.fold (fun ks _ acc -> parse_z "global_mem.id" ks :: acc) global_mem []
    in
    let pure_extern_ids =
      match Hashtbl.find_opt tbl.syms "putchar" with
      | Some pid -> [ pid ]
      | None -> []
    in
    let verified_callee_ids = List.map rcs_id !verified_summaries_rev in
    let lower_cfg =
      Mk_lower_config (cil_md, cil_comps, global_raw_ids, pure_extern_ids, verified_callee_ids)
    in
    let lowered_res =
      match api_lower_clight_function lower_cfg entry_env0 kfn_norm with
      | VErr err ->
        Error (Printf.sprintf "CertifiedEvaLower declined (%s code=%d detail=%d)"
          (error_name err) (BigZ.to_int (api_error_code err)) (BigZ.to_int (api_error_detail err)))
      | VOk lowered_cfg ->
        let body_entry_pc = cg_entry lowered_cfg in
        let body_nodes = cg_nodes lowered_cfg in
        let alloc_plans_rev : (BigZ.t * ((BigZ.t * BigZ.t) * dlist_alloc_part) list) list ref = ref [] in
        let next_dl_id = ref 10 in
        let fresh_dl_id () = let d = z !next_dl_id in incr next_dl_id; d in
        let has_dlist_alloc =
          List.exists (fun (_, ty) ->
            match ty with
            | BTstruct (cid, false) ->
              is_list_item_comp cil_comps cid || is_list_comp cil_comps cid || embedded_list_offsets cil_comps cid <> []
            | _ -> false
          ) alloc_vars
        in
        let max_body_pc =
          List.fold_left (fun acc nd -> BigZ.max acc (cn_pc nd)) body_entry_pc body_nodes
        in
        let next_prologue_pc = ref (BigZ.succ max_body_pc) in
        let alloc_prologue_pc () =
          let p = !next_prologue_pc in
          next_prologue_pc := BigZ.succ p;
          p
        in
        let rec build_prologue = function
          | [] -> Ok (body_entry_pc, [])
          | (vid, ty) :: rest ->
            let bsz = api_cil_sizeof cil_md cil_comps ty and al = api_cil_alignof cil_md cil_comps ty in
            if BigZ.gt bsz BigZ.zero && BigZ.gt al BigZ.zero then
              let cur_pc = alloc_prologue_pc () in
              let bid =
                let vname = Option.value ~default:"" (Hashtbl.find_opt id_to_name (BigZ.to_string vid)) in
                match ty with
                | BTstruct _ | BTunion _ ->
                  if vname <> "" then get_base_id vname else (let b = z !next_base in incr next_base; b)
                | _ ->
                  if vname <> "" && Hashtbl.mem base_ids vname then get_base_id vname else z 0
              in
              let planned =
                match ty with
                | BTstruct (cid, false) ->
                  if is_list_item_comp cil_comps cid then
                    (alloc_plans_rev := (cur_pc, [ ((z 0, list_item_size), DAPFreeItem (fresh_dl_id ())) ]) :: !alloc_plans_rev; true)
                  else if is_list_comp cil_comps cid then
                    (alloc_plans_rev := (cur_pc, [ ((z 0, list_hdr_size), DAPRawList (fresh_dl_id ())) ]) :: !alloc_plans_rev; true)
                  else begin
                    let loffs = embedded_list_offsets cil_comps cid in
                    if loffs <> [] then begin
                      let sorted_offs = List.sort BigZ.compare loffs in
                      let rec build_parts cur = function
                        | [] -> if BigZ.lt cur bsz then [ ((cur, bsz), DAPFrame) ] else []
                        | off :: r_offs ->
                          let pre = if BigZ.lt cur off then [ ((cur, off), DAPFrame) ] else [] in
                          let end_off = BigZ.add off list_hdr_size in
                          pre @ (((off, end_off), DAPRawList (fresh_dl_id ())) :: build_parts end_off r_offs)
                      in
                      alloc_plans_rev := (cur_pc, build_parts (z 0) sorted_offs) :: !alloc_plans_rev;
                      true
                    end else false
                  end
                | _ -> false
              in
              if (not planned) && has_dlist_alloc then
                alloc_plans_rev := (cur_pc, [ ((z 0, bsz), DAPFrame) ]) :: !alloc_plans_rev;
              (match build_prologue rest with
               | Error msg -> Error msg
               | Ok (nxt, rest_nodes) ->
                 Ok (cur_pc, Mk_cfg_node (cur_pc, CIAlloc (var_cfg_id vid, bid, bsz, al, nxt)) :: rest_nodes))
            else Error "zero-size stack local"
        in
        match build_prologue alloc_vars with
        | Error reason -> Error reason
        | Ok (entry_pc, prologue_nodes) ->
          let nodes = prologue_nodes @ body_nodes in
          let alloc_plans = List.rev !alloc_plans_rev in
          let loop_headers = find_loop_headers entry_pc nodes in
          Ok (entry_pc, nodes, alloc_plans, loop_headers)
    in
    match lowered_res with
    | Error reason ->
      Hashtbl.replace results_by_fn fn_name (`Assoc [
        ("function", `String fn_name); ("status", `String "outside_fragment");
        ("reason", `String reason); ("rocq_lowered", `Bool true);
        ("eva_vars_exported", `Int eva_vars_exported);
      ])
    | Ok (entry_pc, nodes, alloc_plans, loop_headers) ->
      let callees_list = !verified_summaries_rev in
      let is_main = fn_name = "main" in
      let param_list = kf_params kfn in
      let param_cfg_ids = List.map (fun (pid, _) -> var_cfg_id pid) param_list in
      let main_init_rb =
        if is_main then Mk_rel_bundle ([], !global_cstrs, !global_cbnds, [], [], [], global_dbs)
        else empty_rb
      in
      let build_entry_env_for_slots ?(prefer_ptr = false) active_slot_bases =
        let e_raw =
          List.filter_map (av_of_eva_bound_json ~prefer_ptr base_ids next_base active_slot_bases)
            (opt_list_field "eva_invariant" inv_j "entry_bounds")
        in
        map_entry_bounds e_raw @ fallback_float_env e_raw @ entry_env_globals
      in
      let try_rel cur_env cur_fslots cur_rb cur_dl =
        let cur_env = ae_canonical cur_env in
        let init_st = Mk_rel_state (cur_env, cur_fslots, cur_rb, cur_dl) in
        let cfg_c = Mk_cfg_func (entry_pc, cur_env, nodes) in
        let rinv = compute_rel_inv_map entry_pc init_st alloc_plans nodes loop_headers callees_list eva_hints in
        match api_check_cfg_fixpoint_rel cfg_c init_st alloc_plans callees_list rinv with
        | VOk () -> Ok (cur_env, cur_fslots, cur_rb, cur_dl, rinv)
        | VErr err -> Error err
      in
      let widen_rel cur_fslots cur_rb cur_dl cur_env cur_rinv =
        widen_entry_params kfn (cur_fslots = []) (fun env' ->
          match try_rel env' cur_fslots cur_rb cur_dl with
          | Ok (_, _, _, _, rinv') -> Some rinv'
          | Error _ -> None
        ) cur_env cur_rinv
      in
      (* Build candidate dlist specs for functions operating on List / ListItem / Queue *)
      let build_dlist_candidates () : (dlist_state * dlist_callee_spec) list =
        if is_main then []
        else
          let list_params = ref [] and item_params = ref [] and embedded_params = ref [] in
          List.iteri (fun idx (pid, pty) ->
            match pty with
            | BTpointer (BTstruct (cid, false), false) ->
              if is_list_comp cil_comps cid then list_params := (idx, var_cfg_id pid) :: !list_params
              else if is_list_item_comp cil_comps cid then item_params := (idx, var_cfg_id pid) :: !item_params
              else begin
                let loffs = embedded_list_offsets cil_comps cid in
                if loffs <> [] then embedded_params := (idx, var_cfg_id pid, loffs) :: !embedded_params
              end
            | _ -> ()
          ) param_list;
          let lp = List.rev !list_params and ip = List.rev !item_params and ep = List.rev !embedded_params in
          let mk_dl lists raws frees dnodes =
            Mk_dlist_state (lists, [], raws, frees, dnodes, [], [], [], [], [], DPNone)
          in
          let cands = ref [] in
          (match lp, ip with
           | [ (li, lv) ], [] ->
             (* e.g. vListInitialise(List *list) *)
             let dl_raw = mk_dl [] [ Mk_dl_raw_entry (z 1, lv, z 0) ] [] [] in
             let spec_raw = Mk_dlist_callee_spec ([], [ (z li, z 0) ], [], None, [ ((z li, z 0), z 0) ], None, [ (z li, z 0) ], true) in
             cands := (dl_raw, spec_raw) :: !cands
           | [], [ (ii, iv) ] ->
             (* e.g. vListInitialiseItem(ListItem *item, ...) *)
             let dl_free = mk_dl [] [] [ Mk_dl_free_entry (z 1, iv, z 0) ] [] in
             let spec_free = Mk_dlist_callee_spec ([], [], [ (z ii, z 0) ], None, [], None, [], true) in
             cands := (dl_free, spec_free) :: !cands
           | [ (li, lv) ], [ (ii, iv) ] ->
             (* Insert: List + FreeItem -> hi_delta=1, consumes free *)
             let hi_ins = BigZ.sub u32_max BigZ.one in
             let dl_ins = mk_dl [ Mk_dl_list_entry (z 1, lv, z 0, hi_ins, false) ] [] [ Mk_dl_free_entry (z 2, iv, z 0) ] [] in
             let spec_ins = Mk_dlist_callee_spec ([ (((z li, z 0), hi_ins), false) ], [], [ (z ii, z 0) ], None, [ ((z li, z 0), z 1) ], Some (z ii, z 0), [], true) in
             cands := (dl_ins, spec_ins) :: !cands;
             (* Remove: List + Non-sentinel node -> hi_delta=0 *)
             let dl_rem = mk_dl [ Mk_dl_list_entry (z 1, lv, z 0, u32_max, false) ] [] [] [ Mk_dl_node_var (iv, [ z 1 ], true, z 0) ] in
             let spec_rem = Mk_dlist_callee_spec ([ (((z li, z 0), u32_max), false) ], [], [], Some ((z ii, z li), true), [ ((z li, z 0), z 0) ], None, [], true) in
             cands := (dl_rem, spec_rem) :: !cands
           | _ -> ());
          (match ep, ip with
           | [ (qi, qv, loffs) ], [] ->
             (* e.g. xQueueInit (raw lists promoted) and xQueueWakeNextWaiter (existing lists) *)
             let hi_max = u32_max in
             let lists_ex = List.mapi (fun k off -> Mk_dl_list_entry (z (k + 1), qv, off, hi_max, false)) loffs in
             let in_ls = List.map (fun off -> (((z qi, off), hi_max), false)) loffs in
             let out_ls0 = List.map (fun off -> ((z qi, off), z 0)) loffs in
             cands := (mk_dl lists_ex [] [] [], Mk_dlist_callee_spec (in_ls, [], [], None, out_ls0, None, [], true)) :: !cands;
             let raws_init = List.mapi (fun k off -> Mk_dl_raw_entry (z (k + 1), qv, off)) loffs in
             let in_rs = List.map (fun off -> (z qi, off)) loffs in
             cands := (mk_dl [] raws_init [] [], Mk_dlist_callee_spec ([], in_rs, [], None, out_ls0, None, in_rs, false)) :: !cands
           | [ (qi, qv, loffs) ], [ (ii, iv) ] ->
             (* e.g. xQueueRegisterWaiter(Queue *q, ListItem *waiter, int is_rx) *)
             let hi_ins = BigZ.sub u32_max BigZ.one in
             let lists_ex = List.mapi (fun k off -> Mk_dl_list_entry (z (k + 1), qv, off, hi_ins, false)) loffs in
             let frees_ex = [ Mk_dl_free_entry (z (List.length loffs + 1), iv, z 0) ] in
             let in_ls = List.map (fun off -> (((z qi, off), hi_ins), false)) loffs in
             let out_ls1 = List.map (fun off -> ((z qi, off), z 1)) loffs in
             cands := (mk_dl lists_ex [] frees_ex [], Mk_dlist_callee_spec (in_ls, [], [ (z ii, z 0) ], None, out_ls1, Some (z ii, z 0), [], true)) :: !cands
           | _ -> ());
          List.rev !cands
      in
      (* Build candidate relational preconditions (in_rels, in_cstrs) *)
      let build_rel_candidates (base_env : abs_env) : (abs_env * ptr_rel list * BigZ.t list) list =
        if is_main then []
        else
          let ptr_ps = ref [] and int_ps = ref [] and char_ps = ref [] in
          List.iteri (fun idx (pid, pty) ->
            let pcid = var_cfg_id pid in
            match pty with
            | BTpointer (et, false) ->
              ptr_ps := (idx, pcid, et) :: !ptr_ps;
              (match et with BTint (BI8, _, false) -> char_ps := (idx, pcid) :: !char_ps | _ -> ())
            | _ ->
              Option.iter (fun ir -> int_ps := (idx, pcid, ir) :: !int_ps) (btype_int_repr pty)
          ) param_list;
          let pps = List.rev !ptr_ps and ips = List.rev !int_ps and cps = List.rev !char_ps in
          let cands = ref [] in
          (* 1. PRRemGe p 1 n ir 0 for pointer + length pairs *)
          List.iter (fun (ni, ncid, nir) ->
            let rels_all = List.map (fun (pi, _, _) -> PRRemGe (z pi, z 1, z ni, nir, z 0)) pps in
            if rels_all <> [] then begin
              let env_gen =
                List.fold_left (fun ae (_, pcid, _) ->
                  match ae_get ae pcid with
                  | AVPtrOpt (_, _, _, al) -> ae_set ae pcid (AVPtrOpt (z 0, u64_max, z 0, al))
                  | AVPtr (_, _, _, _) | AVPtrBound _ -> ae_set ae pcid (AVPtrBound (z 0, u64_max, z 0, z 1))
                  | _ -> ae
                ) base_env pps
              in
              let widen_n_hi hi_i32 ae =
                match nir, ae_get ae ncid with
                | IRU64, _ -> ae_set ae ncid (AVU64 (z 0, u64_max))
                | IRU32, _ -> ae_set ae ncid (AVUInt (z 0, u32_max))
                | IRI32, AVInt (l, h) when BigZ.geq l BigZ.zero && BigZ.leq h hi_i32 -> ae_set ae ncid (AVInt (z 0, hi_i32))
                | _ -> ae
              in
              let add_n_cands ae rels =
                cands := (widen_n_hi i32_max ae, rels, []) :: !cands;
                if nir = IRI32 then cands := (widen_n_hi (z 65536) ae, rels, []) :: !cands
              in
              add_n_cands env_gen rels_all;
              (* Also try with only the first pointer param or first 2 pointer params (e.g. parse_tlv_stream(buf, len, out), crypto_stream(c, m, b, n, k)) *)
              (match pps with
               | (p0, p0c, _) :: rest when rest <> [] ->
                 let env1 =
                   match ae_get base_env p0c with
                   | AVPtrOpt (_, _, _, al) -> ae_set base_env p0c (AVPtrOpt (z 0, u64_max, z 0, al))
                   | _ -> ae_set base_env p0c (AVPtrBound (z 0, u64_max, z 0, z 1))
                 in
                 add_n_cands env1 [ PRRemGe (z p0, z 1, z ni, nir, z 0) ];
                 (match rest with
                  | (p1, p1c, _) :: _ ->
                    let env2 =
                      match ae_get env1 p1c with
                      | AVPtrOpt (_, _, _, al) -> ae_set env1 p1c (AVPtrOpt (z 0, u64_max, z 0, al))
                      | _ -> ae_set env1 p1c (AVPtrBound (z 0, u64_max, z 0, z 1))
                    in
                    add_n_cands env2 [ PRRemGe (z p0, z 1, z ni, nir, z 0); PRRemGe (z p1, z 1, z ni, nir, z 0) ]
                  | [] -> ())
               | _ -> ())
            end;
            (* 2. Flag-dependent remaining length: PRRemGe p0 (-32) h IRI32 64 (e.g. tweetnacl::core) *)
            (match pps, nir, ae_get base_env ncid with
             | (p0, _, _) :: _, IRI32, AVInt (l, h) when BigZ.geq l BigZ.zero && BigZ.leq h BigZ.one ->
               cands := (base_env, [ PRRemGe (z p0, z (-32), z ni, IRI32, z 64) ], []) :: !cands
             | _ -> ())
          ) ips;
          (* 3. NUL-terminated C-string params (e.g. musl_strcmp(l, r)) *)
          if cps <> [] then begin
            let env_cs =
              List.fold_left (fun ae (_, pcid) -> ae_set ae pcid (AVPtrBound (z 0, u64_max, z 1, z 1))) base_env cps
            in
            cands := (env_cs, [], List.map (fun (i, _) -> z i) cps) :: !cands
          end;
          List.rev !cands
      in
      let instantiate_rb in_rels in_cstrs =
        let rels = List.filter_map (instantiate_param_ptr_rel param_cfg_ids) in_rels in
        let cstrs = List.filter_map (nth_z_opt param_cfg_ids) in_cstrs in
        Mk_rel_bundle (rels, cstrs, [], [], [], [], [])
      in
      let rec try_list f = function
        | [] -> None
        | x :: xs -> (match f x with Some r -> Some r | None -> try_list f xs)
      in
      let check_res =
        let dlist_cands = build_dlist_candidates () in
        let try_dlist_all prefer_ptr with_slots =
          let env_d = if with_slots then entry_env0 else build_entry_env_for_slots ~prefer_ptr (Hashtbl.create 1) in
          let fs_d = if with_slots then init_fslots0 else [] in
          try_list (fun (dl0, dcs) ->
            let env_use =
              if (not prefer_ptr) && dcs_in_raws dcs <> [] then build_entry_env_for_slots ~prefer_ptr:true (Hashtbl.create 1)
              else env_d
            in
            match try_rel env_use fs_d empty_rb dl0 with
            | Ok (ok_env, ok_fs, ok_rb, ok_dl, ok_rinv) ->
              let (w_env, w_rinv) =
                if dcs_in_raws dcs <> [] then (ok_env, ok_rinv)
                else widen_rel ok_fs ok_rb ok_dl ok_env ok_rinv
              in
              if check_dcs_mod_only_dlists callees_list w_rinv (Some dcs) nodes &&
                 List.for_all (fun nd ->
                   match cn_instr nd, rel_inv_lookup w_rinv (cn_pc nd) with
                   | (CIReturn _ | CIReturnVoid), Some st -> check_return_dlist param_cfg_ids ok_dl st (Some dcs)
                   | _ -> true
                 ) nodes then
                Some (w_env, ok_fs, ok_rb, ok_dl, w_rinv, [], [], Some dcs)
              else None
            | Error _ -> None
          ) dlist_cands
        in
        let has_struct_ptr_param =
          List.exists (function (_, BTpointer (BTstruct _, false)) -> true | _ -> false) param_list
        in
        (* Priority 1: dlist specs (try without slots first so AVPtrBound list params pass check_entry_in_slots) *)
        match try_dlist_all false false with
        | Some r -> Ok r
        | None ->
          match try_dlist_all true false with
          | Some r -> Ok r
          | None ->
            let empty_sb = Hashtbl.create 1 in
            let upgrade_singleton_ulen w_env ok_fs ok_rb ok_dl w_rinv =
              let has_singleton_ulen =
                (not is_main) && ok_fs = [] &&
                List.exists (fun pcid ->
                  match ae_get w_env pcid with
                  | AVUInt (l, h) when BigZ.equal l h && BigZ.gt l BigZ.zero -> true
                  | _ -> false
                ) param_cfg_ids
              in
              if not has_singleton_ulen then (w_env, ok_fs, ok_rb, ok_dl, w_rinv, [], [], None)
              else
                let env_ns0 = build_entry_env_for_slots ~prefer_ptr:false empty_sb in
                match try_list (fun (cand_env, in_rels, in_cstrs) ->
                  if in_rels = [] then None
                  else
                    let rb0 = instantiate_rb in_rels in_cstrs in
                    match try_rel cand_env [] rb0 empty_dlist_state with
                    | Ok (r_env, _, r_rb, r_dl, r_rinv) ->
                      let (rw_env, rw_rinv) = widen_rel [] r_rb r_dl r_env r_rinv in
                      Some (rw_env, [], r_rb, r_dl, rw_rinv, in_rels, in_cstrs, None)
                    | Error _ -> None
                ) (build_rel_candidates env_ns0) with
                | Some r -> r
                | None -> (w_env, ok_fs, ok_rb, ok_dl, w_rinv, [], [], None)
            in
            let try_noslots prefer_ptr =
              let env_ns = build_entry_env_for_slots ~prefer_ptr empty_sb in
              match try_rel env_ns [] main_init_rb empty_dlist_state with
              | Ok (ok_env, _, ok_rb, ok_dl, ok_rinv) ->
                let (w_env, w_rinv) =
                  if prefer_ptr && has_struct_ptr_param then (ok_env, ok_rinv)
                  else widen_rel [] ok_rb ok_dl ok_env ok_rinv
                in
                Some (upgrade_singleton_ulen w_env [] ok_rb ok_dl w_rinv)
              | Error _ -> None
            in
            (* Priority 2: single-struct-ptr initializer/mutator (e.g. ring_init, powerwindow_debounce_Start) -> prefer AVPtr to emit out_slots *)
            match (if (not is_main) && has_struct_ptr_param && (List.length param_cfg_ids = 1 || (init_fslots0 = [] && List.length param_cfg_ids <= 2)) && not (cfg_rel_is_slot_preserving callees_list nodes)
                   then try_noslots true else None) with
            | Some r -> Ok r
            | None ->
              (* Priority 3: standard + flow slots (only if all init_fslots belong to AVPtr(0,0) params, or main) *)
              let slots_match_params =
                is_main || init_fslots0 = [] ||
                let pbids = Hashtbl.create 4 in
                List.iter (fun pcid ->
                  match ae_get entry_env0 pcid with
                  | AVPtr (bid, l, h, _) when BigZ.equal l BigZ.zero && BigZ.equal h BigZ.zero ->
                    Hashtbl.replace pbids (BigZ.to_string bid) ()
                  | _ -> ()
                ) param_cfg_ids;
                List.for_all (fun s -> Hashtbl.mem pbids (BigZ.to_string (fs_base s))) init_fslots0
              in
              (* Priority 3: for non-main callees, try noslots(AVPtrBound) BEFORE rigid in_slots so summaries stay general *)
              let noslots_first = if (not is_main) && init_fslots0 <> [] then try_noslots false else None in
              match noslots_first with
              | Some r -> Ok r
              | None ->
              let std_res =
                if slots_match_params then
                  let e_std =
                    if (not is_main) && init_fslots0 <> [] &&
                       (List.length param_cfg_ids >= 4 ||
                        List.length (List.filter (function (_, BTpointer _) -> true | _ -> false) param_list) >= 2) then
                      build_entry_env_for_slots ~prefer_ptr:true slot_bases
                    else entry_env0
                  in
                  try_rel e_std init_fslots0 main_init_rb empty_dlist_state
                else Error (ControlFlowMismatch (z 525))
              in
              match std_res with
              | Ok (ok_env, ok_fs, ok_rb, ok_dl, ok_rinv) ->
                (* Prune unneeded in_slots (for multi-struct callees) & widen float64 in_slots for general callee summaries *)
                let (ok_fs, ok_rinv) =
                  if is_main || ok_fs = [] then (ok_fs, ok_rinv)
                  else
                    let same_slot s1 s2 =
                      BigZ.equal (fs_base s1) (fs_base s2) && BigZ.equal (fs_off s1) (fs_off s2) && btype_eqb (fs_ty s1) (fs_ty s2)
                    in
                    let (pruned_fs, cur_rinv) =
                      if List.length param_cfg_ids < 4 then (ok_fs, ok_rinv)
                      else
                        List.fold_left (fun (acc_fs, acc_rinv) s ->
                          let cand_fs = List.filter (fun s2 -> not (same_slot s2 s)) acc_fs in
                          match try_rel ok_env cand_fs ok_rb ok_dl with
                          | Ok (_, _, _, _, rinv') -> (cand_fs, rinv')
                          | Error _ -> (acc_fs, acc_rinv)
                        ) (ok_fs, ok_rinv) ok_fs
                    in
                    let f64_wide = AVFloat64Fin (BigZ.of_string "-10240000000000", BigZ.of_string "10240000000000") in
                    let base_is_written bid =
                      List.exists (fun nd ->
                        match cn_instr nd, rel_inv_lookup cur_rinv (cn_pc nd) with
                        | CIStore (ptr, _, _, _), Some st when not (ae_is_bot (rs_env st)) ->
                          (match rel_expr_eval_av (rs_env st) (rs_rel st) ptr with
                           | AVPtr (b2, _, _, _) -> BigZ.equal b2 bid
                           | _ -> true)
                        | _ -> false
                      ) nodes
                    in
                    let widen_slot_cands s =
                      match fs_av s with
                      | AVFloat64Fin _ -> [ f64_wide ]
                      | AVUInt (l, h) when (not (base_is_written (fs_base s))) && BigZ.equal l h && BigZ.leq h (z 16) ->
                        [ AVUInt (z 0, z 16); AVUInt (z 0, z 15); AVUInt (z 0, z 8); AVUInt (z 0, z 7) ]
                      | AVUInt (l, h) when BigZ.equal l BigZ.zero && BigZ.lt h (z 7) ->
                        [ AVUInt (z 0, z 7) ]
                      | _ -> []
                    in
                    List.fold_left (fun (acc_fs, acc_rinv) s ->
                      let cands =
                        List.filter (fun c -> av_le (fs_av s) c && not (av_le c (fs_av s))) (widen_slot_cands s)
                      in
                      let rec try_w = function
                        | [] -> (acc_fs, acc_rinv)
                        | c :: rest ->
                          let s' = Mk_flow_slot (fs_base s, fs_off s, fs_ty s, c, fs_alias s) in
                          let cand_fs = List.map (fun x -> if same_slot x s then s' else x) acc_fs in
                          (match try_rel ok_env cand_fs ok_rb ok_dl with
                           | Ok (_, _, _, _, rinv') -> (cand_fs, rinv')
                           | Error _ -> try_w rest)
                      in
                      try_w cands
                    ) (pruned_fs, cur_rinv) pruned_fs
                in
                let (w_env, w_rinv) = widen_rel ok_fs ok_rb ok_dl ok_env ok_rinv in
                Ok (upgrade_singleton_ulen w_env ok_fs ok_rb ok_dl w_rinv)
              | Error first_err ->
                match (if is_main && init_fslots0 <> [] then try_noslots false else None) with
                | Some r -> Ok r
                | None ->
                  match try_noslots true with
                  | Some r -> Ok r
                  | None ->
                    (* Priority 4: relational pointer/length & C-string candidates *)
                    let env_ns0 = build_entry_env_for_slots ~prefer_ptr:false empty_sb in
                    let rel_cands = build_rel_candidates env_ns0 in
                    match try_list (fun (cand_env, in_rels, in_cstrs) ->
                      let rb0 = instantiate_rb in_rels in_cstrs in
                      match try_rel cand_env [] rb0 empty_dlist_state with
                      | Ok (ok_env, _, ok_rb, ok_dl, ok_rinv) ->
                        let (w_env, w_rinv) = widen_rel [] ok_rb ok_dl ok_env ok_rinv in
                        Some (w_env, [], ok_rb, ok_dl, w_rinv, in_rels, in_cstrs, None)
                      | Error _ -> None
                    ) rel_cands with
                    | Some r -> Ok r
                    | None -> Error first_err
      in
      match check_res with
      | Ok (final_env, final_fslots, final_rb, final_dl, final_rinv, in_rels, in_cstrs, dcs_opt) ->
        let final_env = ae_canonical final_env in
        let final_cfg = Mk_cfg_func (entry_pc, final_env, nodes) in
        let final_init_st = Mk_rel_state (final_env, final_fslots, final_rb, final_dl) in
        let all_ret_states =
          List.filter_map (fun nd ->
            match cn_instr nd, rel_inv_lookup final_rinv (cn_pc nd) with
            | (CIReturn _ | CIReturnVoid), Some st -> Some (nd, st)
            | _ -> None
          ) nodes
        in
        let reachable_ret_states =
          List.filter (fun (_, st) -> not (ae_is_bot (rs_env st))) all_ret_states
        in
        let ret_av_opt =
          List.fold_left (fun acc (nd, st) ->
            match cn_instr nd with
            | CIReturn expr ->
              let v = rel_expr_eval_av (rs_env st) (rs_rel st) expr in
              (match acc with None -> Some v | Some v0 -> Some (av_join v0 v))
            | _ -> acc
          ) None all_ret_states
        in
        (* Infer linear return relation p_i + p_j + k if present at all CIReturn nodes *)
        let ret_lin_opt =
          if is_main then None
          else
            match List.find_opt (fun (nd, _) -> match cn_instr nd with CIReturn _ -> true | _ -> false) reachable_ret_states with
            | Some (nd, st) ->
              (match cn_instr nd with
               | CIReturn expr ->
                 (match unwrap_int_temp expr with
                  | Some (rv, rir) ->
                    List.find_map (function
                      | PRAddDef (d, dir, a, air, b, bir, sb)
                        when BigZ.equal d rv && int_repr_eqb dir rir && int_repr_eqb air rir && int_repr_eqb bir rir ->
                        let find_pidx v =
                          let rec go i = function
                            | [] -> None
                            | pv :: tl -> if BigZ.equal pv v then Some (z i) else go (i + 1) tl
                          in
                          go 0 param_cfg_ids
                        in
                        (match find_pidx a, find_pidx b with
                         | Some i1, Some i2 ->
                           let cand = Some (((i1, i2), sb), rir) in
                           if List.for_all (fun (nd2, st2) ->
                             match cn_instr nd2 with CIReturn e2 -> check_return_lin_at_node st2 param_cfg_ids e2 cand | _ -> true
                           ) reachable_ret_states then cand else None
                         | _ -> None)
                      | _ -> None
                    ) (rb_rels (rs_rel st))
                  | None -> None)
               | _ -> None)
            | None -> None
        in
        (* Map entry and return flow slots to param-indexed summaries *)
        let pbid_to_idx = Hashtbl.create 8 in
        List.iteri (fun idx pcid ->
          match ae_get final_env pcid with
          | AVPtr (bid, l, h, _) when BigZ.equal l BigZ.zero && BigZ.equal h BigZ.zero ->
            Hashtbl.replace pbid_to_idx (BigZ.to_string bid) (z idx)
          | _ -> ()
        ) param_cfg_ids;
        let in_slots =
          if is_main then []
          else
            List.filter_map (fun s ->
              match fs_alias s, Hashtbl.find_opt pbid_to_idx (BigZ.to_string (fs_base s)) with
              | None, Some pidx -> Some (((pidx, fs_off s), fs_ty s), fs_av s)
              | _ -> None
            ) final_fslots
        in
        let pres = cfg_rel_is_slot_preserving callees_list nodes in
        (* Infer rcs_mod_params if every store/callee writes only to local allocs or pointer params *)
        let mod_params =
          if is_main || pres then []
          else
            let all_pidxs = List.init (List.length param_cfg_ids) z in
            let ptr_pidxs =
              List.filter (fun idx ->
                match nth_z_opt param_cfg_ids idx with
                | Some pv -> (match ae_get final_env pv with AVPtr (_, l, h, _) -> BigZ.equal l BigZ.zero && BigZ.equal h BigZ.zero | _ -> false)
                | None -> false
              ) all_pidxs
            in
            let written_pidxs =
              List.filter (fun idx ->
                match nth_z_opt param_cfg_ids idx with
                | Some pv ->
                  (match ae_get final_env pv with
                   | AVPtr (bid, _, _, _) ->
                     List.exists (fun nd ->
                       match cn_instr nd, rel_inv_lookup final_rinv (cn_pc nd) with
                       | CIStore (ptr, _, _, _), Some st when not (ae_is_bot (rs_env st)) ->
                         (match rel_expr_eval_av (rs_env st) (rs_rel st) ptr with AVPtr (b2, _, _, _) -> BigZ.equal b2 bid | _ -> true)
                       | CICall (_, _, _, _), _ -> true
                       | _ -> false
                     ) nodes
                   | _ -> false)
                | None -> false
              ) ptr_pidxs
            in
            if written_pidxs <> [] && check_mod_params_ok final_env param_cfg_ids callees_list final_rinv written_pidxs nodes then written_pidxs
            else if ptr_pidxs <> [] && check_mod_params_ok final_env param_cfg_ids callees_list final_rinv ptr_pidxs nodes then ptr_pidxs
            else []
        in
        let out_slots =
          if is_main || reachable_ret_states = [] then []
          else
            let common =
              match reachable_ret_states with
              | [] -> []
              | (_, st0) :: rest ->
                List.fold_left (fun acc (_, st) -> flow_slots_join ~widen_mode:0 acc (rs_slots st)) (rs_slots st0) rest
            in
            List.filter_map (fun s ->
              match Hashtbl.find_opt pbid_to_idx (BigZ.to_string (fs_base s)) with
              | Some pidx when mod_params = [] || z_in_list pidx mod_params -> Some (((pidx, fs_off s), fs_ty s), fs_av s)
              | _ -> None
            ) common
        in
        (* Infer rcs_mod_frame_ranges for struct-modifying callees *)
        let mod_frame_ranges =
          if is_main || pres then []
          else
            let range_tbl : (string, BigZ.t * BigZ.t * BigZ.t) Hashtbl.t = Hashtbl.create 4 in
            List.iter (fun nd ->
              match cn_instr nd, rel_inv_lookup final_rinv (cn_pc nd) with
              | CIStore (ptr, _, et, _), Some st when not (ae_is_bot (rs_env st)) ->
                (match rel_expr_eval_av (rs_env st) (rs_rel st) ptr with
                 | AVPtr (bid, ol, oh, _) ->
                   (match Hashtbl.find_opt pbid_to_idx (BigZ.to_string bid) with
                    | Some pidx ->
                      let hi = BigZ.add oh (btype_elem_size et) in
                      let k = BigZ.to_string pidx in
                      (match Hashtbl.find_opt range_tbl k with
                       | None -> Hashtbl.replace range_tbl k (pidx, ol, hi)
                       | Some (_, lo0, hi0) -> Hashtbl.replace range_tbl k (pidx, BigZ.min lo0 ol, BigZ.max hi0 hi))
                    | None -> ())
                 | _ -> ())
              | _ -> ()
            ) nodes;
            let cand_ranges = Hashtbl.fold (fun _ (pidx, lo, hi) acc -> ((pidx, lo), hi) :: acc) range_tbl [] in
            if cand_ranges <> [] && check_mod_frame_ranges_ok final_env param_cfg_ids callees_list final_rinv cand_ranges nodes then
              cand_ranges
            else []
        in
        let param_reqs = List.map (fun pcid -> ae_get final_env pcid) param_cfg_ids in
        let fid = sym_id tbl fn_name in
        let summary =
          Mk_rel_callee_summary (
            fid, not is_main, param_reqs, ret_av_opt, ret_lin_opt,
            pres, in_slots, out_slots, mod_params, mod_frame_ranges,
            in_rels, in_cstrs, dcs_opt
          )
        in
        let rel_entry = Mk_cfg_rel_mod_entry (fid, param_cfg_ids, final_cfg, final_init_st, alloc_plans, final_rinv, summary) in
        let mod_ok =
          match api_check_cfg_module_rel (List.rev (rel_entry :: !verified_rel_entries_rev)) with
          | VOk () -> true
          | VErr _ -> false
        in
        let (final_mod_ok, final_summary, final_entry) =
          if mod_ok then (true, summary, rel_entry)
          else if not is_main then
            (* Retry as non-callable root if return/slot summary could not be generalized *)
            let s_nc =
              Mk_rel_callee_summary (fid, false, param_reqs, ret_av_opt, None, false, [], [], [], [], [], [], None)
            in
            let e_nc = Mk_cfg_rel_mod_entry (fid, param_cfg_ids, final_cfg, final_init_st, alloc_plans, final_rinv, s_nc) in
            match api_check_cfg_module_rel (List.rev (e_nc :: !verified_rel_entries_rev)) with
            | VOk () -> (true, s_nc, e_nc) | VErr _ -> (false, summary, rel_entry)
          else (false, summary, rel_entry)
        in
        if final_mod_ok then begin
          if rcs_callable final_summary then begin
            Hashtbl.replace verified_callees fn_name final_summary;
            verified_summaries_rev := final_summary :: !verified_summaries_rev
          end;
          verified_rel_entries_rev := final_entry :: !verified_rel_entries_rev
        end;
        let used_rel = in_rels <> [] || in_cstrs <> [] || dcs_opt <> None || alloc_plans <> [] || ret_lin_opt <> None in
        Hashtbl.replace results_by_fn fn_name (`Assoc [
          ("function", `String fn_name); ("status", `String "certified");
          ("cfg_nodes", `Int (List.length nodes)); ("mem_slots", `Int (List.length final_fslots));
          ("flow_sensitive_slots", `Bool (final_fslots <> [] || out_slots <> []));
          ("relational_checked", `Bool used_rel);
          ("rocq_lowered", `Bool true);
          ("module_dag_verified", `Bool final_mod_ok); ("eva_vars_exported", `Int eva_vars_exported);
        ])
      | Error err ->
        Hashtbl.replace results_by_fn fn_name (`Assoc [
          ("function", `String fn_name); ("status", `String "outside_fragment");
          ("reason", `String (Printf.sprintf "CertifiedEvaRelChecker check declined (%s code=%d detail=%d)"
            (error_name err) (BigZ.to_int (api_error_code err)) (BigZ.to_int (api_error_detail err))));
          ("cfg_nodes", `Int (List.length nodes)); ("rocq_lowered", `Bool true);
          ("eva_vars_exported", `Int eva_vars_exported);
        ])
  ) sorted_fns;
  List.filter_map (fun inv_j -> Hashtbl.find_opt results_by_fn JU.(inv_j |> member "function" |> to_string)) eva_invs

(* ========================================================================= *)
(* Main CLI driver                                                           *)
(* ========================================================================= *)

let read_all path =
  let ic = open_in_bin path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic;
  s

let sym_sig_of_json tbl (j : J.t) : sym_sig =
  Mk_sym_sig (
    sym_id tbl JU.(j |> member "name" |> to_string),
    JU.(j |> member "is_func" |> to_bool),
    btype_of_json tbl JU.(j |> member "type"),
    opt_bool_field "sym_sig" j "readonly" false,
    opt_bool_field "sym_sig" j "volatile" false
  )

let sym_sig_of_cl_extern tbl (ex : P.cl_extern) : sym_sig =
  Mk_sym_sig (sym_id tbl ex.P.ce_name, ex.P.ce_is_func, btype_of_cl tbl ex.P.ce_type, ex.P.ce_readonly, ex.P.ce_volatile)

let align_vars cil_vs cl_vs =
  let tbl_v = Hashtbl.create 16 in
  List.iter (fun (id, ty) -> Hashtbl.replace tbl_v id ty) cl_vs;
  let matched =
    List.filter_map (fun (id, _) ->
      match Hashtbl.find_opt tbl_v id with Some ty -> Hashtbl.remove tbl_v id; Some (id, ty) | None -> None
    ) cil_vs
  in
  let extras = List.filter (fun (id, _) -> Hashtbl.mem tbl_v id) cl_vs in
  matched @ extras

type prepared_tu = {
  pt_cil_md : cil_machdep;
  pt_cil_comps : comp_desc list;
  pt_cl_comps_aligned : comp_desc list;
  pt_cil_bf_comps : bf_comp_desc list;
  pt_cl_bf_comps_aligned : bf_comp_desc list;
  pt_cil_va_named : (string * bfunsig) list;
  pt_cil_va_sigs : bfunsig list;
  pt_cl_va_sigs_aligned : bfunsig list;
  pt_cil_globals : global_var_desc list;
  pt_cil_fn_pairs : (string * cil_function) list;
  pt_cl_fn_map : (string, clight_function) Hashtbl.t;
  pt_extra_cl_fn_names : string list;
  pt_cil_prog : cil_program;
  pt_cl_prog : clight_program;
  pt_exports : sym_sig list;
  pt_imports : sym_sig list;
  pt_hazard_opt : cil_expr option;
}

let prepare_tu ?(clightgen_v : string option) tbl target_cfg ptr64 char_signed
    (cil_json : J.t) (clight_src : string) : prepared_tu =
  let cil_md = machdep_of_json JU.(cil_json |> member "machdep") in
  let cl_prog_raw = P.parse_file ~ptr64 ~char_signed ?clightgen_v clight_src in
  let is_cil_anon nm =
    String.starts_with ~prefix:"__anonstruct_" nm || String.starts_with ~prefix:"__anonunion_" nm
  in
  let is_cl_anon nm =
    String.length nm >= 2 && nm.[0] = '_' &&
    String.for_all (fun c -> c >= '0' && c <= '9') (String.sub nm 1 (String.length nm - 1))
  in
  (* Structural type signature for anonymous composite alignment (disambiguating
     same-offset fields with different types and supporting nested anonymous tags). *)
  let rec json_type_struct_sig (j : J.t) : string =
    let k = JU.(j |> member "kind" |> to_string) in
    let vol = if opt_bool_field "btype" j "volatile" false then "v:" else "" in
    match k with
    | "void" -> "void"
    | "int" ->
      Printf.sprintf "%sint:%s:%s" vol JU.(j |> member "size" |> to_string) JU.(j |> member "signed" |> to_string)
    | "float" -> Printf.sprintf "%sfloat:%s" vol JU.(j |> member "size" |> to_string)
    | "pointer" -> Printf.sprintf "%sptr(%s)" vol (json_type_struct_sig JU.(j |> member "elem"))
    | "array" ->
      Printf.sprintf "%sarr(%s,%s)" vol (json_type_struct_sig JU.(j |> member "elem")) JU.(j |> member "len" |> to_string)
    | "struct" ->
      let nm = JU.(j |> member "name" |> to_string) in
      Printf.sprintf "%sstruct:%s" vol (if is_cil_anon nm then "<anon>" else nm)
    | "union" ->
      let nm = JU.(j |> member "name" |> to_string) in
      Printf.sprintf "%sunion:%s" vol (if is_cil_anon nm then "<anon>" else nm)
    | "function" ->
      let args = List.map json_type_struct_sig JU.(j |> member "args" |> to_list) in
      Printf.sprintf "fn(%s)->%s" (String.concat "," args) (json_type_struct_sig JU.(j |> member "ret"))
    | other -> other
  in
  let rec cl_type_struct_sig = function
    | P.TVoid -> "void"
    | P.TInt (sz, sg, v) ->
      let vs = if v then "v:" else "" in
      let szs = match sz with P.IBool -> "bool" | P.I8 -> "i8" | P.I16 -> "i16" | P.I32 -> "i32" in
      let sgs = if sg = P.Signed then "signed" else "unsigned" in
      Printf.sprintf "%sint:%s:%s" vs szs sgs
    | P.TLong (sg, v) ->
      Printf.sprintf "%sint:i64:%s" (if v then "v:" else "") (if sg = P.Signed then "signed" else "unsigned")
    | P.TFloat (fsz, v) ->
      Printf.sprintf "%sfloat:%s" (if v then "v:" else "") (if fsz = P.F32 then "f32" else "f64")
    | P.TPtr (t, v) -> Printf.sprintf "%sptr(%s)" (if v then "v:" else "") (cl_type_struct_sig t)
    | P.TArray (t, n, v) -> Printf.sprintf "%sarr(%s,%s)" (if v then "v:" else "") (cl_type_struct_sig t) (BigZ.to_string n)
    | P.TStruct (nm, v) ->
      Printf.sprintf "%sstruct:%s" (if v then "v:" else "") (if is_cl_anon nm then "<anon>" else nm)
    | P.TUnion (nm, v) ->
      Printf.sprintf "%sunion:%s" (if v then "v:" else "") (if is_cl_anon nm then "<anon>" else nm)
    | P.TFunc (args, ret, _) ->
      Printf.sprintf "fn(%s)->%s" (String.concat "," (List.map cl_type_struct_sig args)) (cl_type_struct_sig ret)
  in
  (* Clear stale per-TU aliases (Clight anon tags and non-canonical CIL anon aliases)
     while preserving tbl.canonical_comps across TUs in multi-TU mode. *)
  Hashtbl.clear tbl.comps;
  Hashtbl.iter (fun k v -> Hashtbl.replace tbl.comps k v) tbl.canonical_comps;
  let cil_comp_jsons = JU.(cil_json |> member "composites" |> to_list) in
  (* C99 6.2.7p1 cross-TU compatible anonymous struct/union typedef canonicalization:
     Frama-C assigns per-TU counters (e.g. __anonstruct___mpz_struct_8 vs _9) to
     identical header typedefs. Alias a later TU's anonymous tag to an earlier TU's
     canonical comp_id ONLY when the typedef stem and full layout (is_struct, sizeof,
     alignof, packed=false, exact field names, offsets, bitfield widths, types,
     signedness, volatile) match uniquely and bit-for-bit. Rocq still validates
     both TUs' full composite definitions and cross-TU compatibility lockstep. *)
  let cil_anon_stem (nm : string) : string option =
    if not (is_cil_anon nm) then None
    else
      match String.rindex_opt nm '_' with
      | Some idx when idx > 0 && idx + 1 < String.length nm ->
        let suf = String.sub nm (idx + 1) (String.length nm - idx - 1) in
        if String.for_all (fun c -> c >= '0' && c <= '9') suf then
          Some (String.sub nm 0 idx)
        else None
      | _ -> None
  in
  let rec json_type_full_sig (j : J.t) : string =
    let k = JU.(j |> member "kind" |> to_string) in
    let vol = if opt_bool_field "btype" j "volatile" false then "v:" else "" in
    match k with
    | "void" -> "void"
    | "int" ->
      Printf.sprintf "%sint:%s:%s" vol JU.(j |> member "size" |> to_string) JU.(j |> member "signed" |> to_string)
    | "float" -> Printf.sprintf "%sfloat:%s" vol JU.(j |> member "size" |> to_string)
    | "pointer" -> Printf.sprintf "%sptr(%s)" vol (json_type_full_sig JU.(j |> member "elem"))
    | "array" ->
      Printf.sprintf "%sarr(%s,%s)" vol (json_type_full_sig JU.(j |> member "elem")) JU.(j |> member "len" |> to_string)
    | "struct" ->
      let nm = JU.(j |> member "name" |> to_string) in
      Printf.sprintf "%sstruct:%s" vol nm
    | "union" ->
      let nm = JU.(j |> member "name" |> to_string) in
      Printf.sprintf "%sunion:%s" vol nm
    | "function" ->
      let args = List.map json_type_full_sig JU.(j |> member "args" |> to_list) in
      Printf.sprintf "fn(%s)->%s" (String.concat "," args) (json_type_full_sig JU.(j |> member "ret"))
    | other -> other
  in
  let cil_anon_full_sig_of_json (cj : J.t) : cil_anon_full_sig =
    let is_s = JU.(cj |> member "is_struct" |> to_bool) in
    let sz = JU.(cj |> member "sizeof" |> to_int) in
    let al = JU.(cj |> member "alignof" |> to_int) in
    let pk = opt_bool_field "composite" cj "packed" false in
    let flds =
      List.map (fun fj ->
        let is_bf = opt_bool_field "field" fj "is_bitfield" false in
        let bit_off = opt_int_field "field" fj "bit_offset" 0 in
        let bit_w = opt_int_field "field" fj "bit_width" 0 in
        let pad = opt_bool_field "field" fj "padding" false in
        let alignas =
          match JU.(fj |> member "alignas") with
          | `Int a -> Some a
          | `Null -> None
          | _ -> Some (-1)
        in
        (JU.(fj |> member "name" |> to_string),
         JU.(fj |> member "offset" |> to_int),
         is_bf,
         bit_off,
         bit_w,
         pad,
         alignas,
         json_type_full_sig JU.(fj |> member "type"))
      ) JU.(cj |> member "fields" |> to_list)
    in
    (is_s, sz, al, pk, List.length flds, flds)
  in
  let new_anon_entries : (string * string * cil_anon_full_sig * BigZ.t) list ref = ref [] in
  let used_canon_in_tu : (string, unit) Hashtbl.t = Hashtbl.create 16 in
  List.iter (fun cj ->
    let nm = JU.(cj |> member "name" |> to_string) in
    match Hashtbl.find_opt tbl.comps nm with
    | Some cid -> Hashtbl.replace used_canon_in_tu (BigZ.to_string cid) ()
    | None -> ()
  ) cil_comp_jsons;
  List.iter (fun cj ->
    let nm = JU.(cj |> member "name" |> to_string) in
    let pk = opt_bool_field "composite" cj "packed" false in
    if not pk && not (Hashtbl.mem tbl.comps nm) then
      match cil_anon_stem nm with
      | Some stem ->
        let fsig = cil_anon_full_sig_of_json cj in
        let existing = Option.value ~default:[] (Hashtbl.find_opt tbl.anon_cil_comps stem) in
        let exact = List.filter (fun (_, s0, _) -> s0 = fsig) existing in
        (match exact with
         | [ (_, _, canon_id) ] when not (Hashtbl.mem used_canon_in_tu (BigZ.to_string canon_id)) ->
           Hashtbl.replace used_canon_in_tu (BigZ.to_string canon_id) ();
           Hashtbl.replace tbl.comps nm canon_id
         | _ ->
           let cid = comp_id tbl nm in
           Hashtbl.replace used_canon_in_tu (BigZ.to_string cid) ();
           new_anon_entries := (stem, nm, fsig, cid) :: !new_anon_entries)
      | None -> ()
  ) cil_comp_jsons;
  List.iter (fun (stem, nm, fsig, cid) ->
    let existing = Option.value ~default:[] (Hashtbl.find_opt tbl.anon_cil_comps stem) in
    Hashtbl.replace tbl.anon_cil_comps stem ((nm, fsig, cid) :: existing)
  ) !new_anon_entries;
  let cil_comps_all = List.map (comp_of_json tbl) cil_comp_jsons in
  let cil_bf_comps = List.map (bf_comp_of_json tbl) cil_comp_jsons in
  let cil_bf_types = build_bf_field_type_map cil_bf_comps in
  let cil_comps = List.filter (fun c -> not (comp_has_bitfield c)) cil_comps_all in
  let cil_anon_sigs =
    List.filter_map (fun cj ->
      let nm = JU.(cj |> member "name" |> to_string) in
      if not (is_cil_anon nm) then None
      else
        let flds =
          List.map (fun fj ->
            (JU.(fj |> member "name" |> to_string),
             JU.(fj |> member "offset" |> to_int),
             json_type_struct_sig JU.(fj |> member "type"))
          ) JU.(cj |> member "fields" |> to_list)
        in
        Some (nm, (JU.(cj |> member "is_struct" |> to_bool), JU.(cj |> member "sizeof" |> to_int), JU.(cj |> member "alignof" |> to_int), List.length flds, flds))
    ) cil_comp_jsons
  in
  let cl_anon_sigs =
    List.filter_map (fun (c : P.cl_comp) ->
      if is_cl_anon c.P.cc_name then
        let cl_flds_typed = List.map (fun f -> (f.P.cf_name, f.P.cf_offset, cl_type_struct_sig f.P.cf_type)) c.P.cc_fields in
        Some (c.P.cc_name, (c.P.cc_is_struct, c.P.cc_sizeof, c.P.cc_alignof, List.length cl_flds_typed, cl_flds_typed))
      else None
    ) cl_prog_raw.P.pr_composites
  in
  let used_cil_anons = Hashtbl.create 8 in
  let used_cl_anons = Hashtbl.create 8 in
  (* Structural parent-field-path alignment for anonymous composites:
     starting from matched named composites, recursively align anonymous member
     types at identical field names (disambiguating repeated identical shapes
     such as `yaml_parser_s.buffer` vs `yaml_parser_s.raw_buffer`). Every
     composite's sizeof, alignof, field names, offsets, and types are still
     validated lockstep by Rocq. *)
  (* Align named composites that CompCert -dclight alpha-renamed with a `__<N>`
     suffix to avoid colliding with a function or variable of the same name
     (e.g. `struct stat__1` <-> `struct stat`, `struct sigaction__1` <-> `struct sigaction`).
     Strictly 1-to-1 and fail-closed on ambiguity or collision; Rocq still checks
     every field, offset, sizeof, and alignof lockstep. *)
  let cil_comp_by_name = Hashtbl.create 32 in
  List.iter (fun cj -> Hashtbl.replace cil_comp_by_name JU.(cj |> member "name" |> to_string) cj) cil_comp_jsons;
  let cl_comp_by_name = Hashtbl.create 32 in
  List.iter (fun (c : P.cl_comp) -> Hashtbl.replace cl_comp_by_name c.P.cc_name c) cl_prog_raw.P.pr_composites;
  let cl_shadow_comp_counts : (string, int) Hashtbl.t = Hashtbl.create 8 in
  List.iter (fun (c : P.cl_comp) ->
    if not (is_cl_anon c.P.cc_name) && not (Hashtbl.mem cil_comp_by_name c.P.cc_name) then
      match parse_cl_shadow_name c.P.cc_name with
      | Some (base, _) when Hashtbl.mem cil_comp_by_name base && not (Hashtbl.mem cl_comp_by_name base) ->
        let cnt = Option.value ~default:0 (Hashtbl.find_opt cl_shadow_comp_counts base) in
        Hashtbl.replace cl_shadow_comp_counts base (cnt + 1)
      | _ -> ()
  ) cl_prog_raw.P.pr_composites;
  List.iter (fun (c : P.cl_comp) ->
    if not (is_cl_anon c.P.cc_name) && not (Hashtbl.mem cil_comp_by_name c.P.cc_name) then
      match parse_cl_shadow_name c.P.cc_name with
      | Some (base, _) when Hashtbl.find_opt cl_shadow_comp_counts base = Some 1 ->
        (match Hashtbl.find_opt cil_comp_by_name base with
         | Some cj when JU.(cj |> member "is_struct" |> to_bool) = c.P.cc_is_struct ->
           Hashtbl.replace tbl.comps c.P.cc_name (comp_id tbl base);
           Hashtbl.replace cl_comp_by_name base c
         | _ -> ())
      | _ -> ()
  ) cl_prog_raw.P.pr_composites;
  let rec align_comp_fields (cj : J.t) (kc : P.cl_comp) : unit =
    let cl_fmap = Hashtbl.create 16 in
    List.iter (fun (f : P.cl_field) -> if f.P.cf_name <> "" then Hashtbl.replace cl_fmap f.P.cf_name f.P.cf_type) kc.P.cc_fields;
    List.iter (fun fj ->
      let fnm = JU.(fj |> member "name" |> to_string) in
      match Hashtbl.find_opt cl_fmap fnm with
      | Some kty -> align_anon_ty JU.(fj |> member "type") kty
      | None -> ()
    ) JU.(cj |> member "fields" |> to_list)
  and align_anon_ty (cj : J.t) (kt : P.cl_type) : unit =
    let k = JU.(cj |> member "kind" |> to_string) in
    match k, kt with
    | "pointer", P.TPtr (kt1, _) -> align_anon_ty JU.(cj |> member "elem") kt1
    | "array", P.TArray (kt1, _, _) -> align_anon_ty JU.(cj |> member "elem") kt1
    | "struct", P.TStruct (knm, _)
    | "union", P.TUnion (knm, _) ->
      let cnm = JU.(cj |> member "name" |> to_string) in
      if is_cil_anon cnm && is_cl_anon knm
         && not (Hashtbl.mem used_cil_anons cnm)
         && not (Hashtbl.mem used_cl_anons knm) then
        (match Hashtbl.find_opt cil_comp_by_name cnm, Hashtbl.find_opt cl_comp_by_name knm with
         | Some ccj, Some kcc when JU.(ccj |> member "is_struct" |> to_bool) = kcc.P.cc_is_struct ->
           Hashtbl.replace used_cil_anons cnm true;
           Hashtbl.replace used_cl_anons knm true;
           Hashtbl.replace tbl.comps knm (comp_id tbl cnm);
           align_comp_fields ccj kcc
         | _ -> ())
    | _ -> ()
  in
  List.iter (fun cj ->
    let nm = JU.(cj |> member "name" |> to_string) in
    if not (is_cil_anon nm) then
      match Hashtbl.find_opt cl_comp_by_name nm with
      | Some kc -> align_comp_fields cj kc
      | None -> ()
  ) cil_comp_jsons;
  List.iter (fun (c : P.cl_comp) ->
    if is_cl_anon c.P.cc_name && not (Hashtbl.mem used_cl_anons c.P.cc_name) then begin
      let cl_flds_typed = List.map (fun f -> (f.P.cf_name, f.P.cf_offset, cl_type_struct_sig f.P.cf_type)) c.P.cc_fields in
      let cl_sig_typed = (c.P.cc_is_struct, c.P.cc_sizeof, c.P.cc_alignof, List.length cl_flds_typed, cl_flds_typed) in
      let exact_matches =
        List.filter (fun (cnm, csig) -> csig = cl_sig_typed && not (Hashtbl.mem used_cil_anons cnm)) cil_anon_sigs
      in
      let rem_cl_exact =
        List.filter (fun (knm, ksig) -> ksig = cl_sig_typed && not (Hashtbl.mem used_cl_anons knm)) cl_anon_sigs
      in
      let chosen =
        match exact_matches with
        | [ (cnm, _) ] -> Some cnm
        | (cnm, _) :: _ when List.length exact_matches = List.length rem_cl_exact -> Some cnm
        | [] ->
          let cl_flds_basic = List.map (fun f -> (f.P.cf_name, f.P.cf_offset)) c.P.cc_fields in
          let cl_sig_basic = (c.P.cc_is_struct, c.P.cc_sizeof, c.P.cc_alignof, List.length cl_flds_basic, cl_flds_basic) in
          let basic_matches =
            List.filter (fun (cnm, (is_s, sz, al, n, flds)) ->
              let fb = List.map (fun (fn, fo, _) -> (fn, fo)) flds in
              (is_s, sz, al, n, fb) = cl_sig_basic && not (Hashtbl.mem used_cil_anons cnm)
            ) cil_anon_sigs
          in
          (match basic_matches with [ (cnm, _) ] -> Some cnm | _ -> None)
        | _ -> None
      in
      match chosen with
      | Some cnm ->
        Hashtbl.replace used_cil_anons cnm true;
        Hashtbl.replace used_cl_anons c.P.cc_name true;
        (* Alias Clight anonymous tag to canonical CIL comp_id without polluting canonical_comps bijection. *)
        Hashtbl.replace tbl.comps c.P.cc_name (comp_id tbl cnm)
      | None -> ()
    end
  ) cl_prog_raw.P.pr_composites;
  (* Align opaque (forward-declared, undefined) anonymous struct/union pointer tags
     that appear in matched function signatures but have no composite definition in either AST. *)
  let defined_cil_comps = Hashtbl.create 16 in
  List.iter (fun cj -> Hashtbl.replace defined_cil_comps JU.(cj |> member "name" |> to_string) ()) cil_comp_jsons;
  let defined_cl_comps = Hashtbl.create 16 in
  List.iter (fun (c : P.cl_comp) -> Hashtbl.replace defined_cl_comps c.P.cc_name ()) cl_prog_raw.P.pr_composites;
  let rec align_opaque_anon_ty (cj : J.t) (kt : P.cl_type) : unit =
    let k = JU.(cj |> member "kind" |> to_string) in
    match k, kt with
    | "pointer", P.TPtr (kt1, _) -> align_opaque_anon_ty JU.(cj |> member "elem") kt1
    | "array", P.TArray (kt1, _, _) -> align_opaque_anon_ty JU.(cj |> member "elem") kt1
    | "function", P.TFunc (kargs, kret, _) ->
      let cargs = JU.(cj |> member "args" |> to_list) in
      if List.length cargs = List.length kargs then
        List.iter2 align_opaque_anon_ty cargs kargs;
      align_opaque_anon_ty JU.(cj |> member "ret") kret
    | "struct", P.TStruct (knm, _)
    | "union", P.TUnion (knm, _) ->
      let cnm = JU.(cj |> member "name" |> to_string) in
      if is_cil_anon cnm && is_cl_anon knm
         && not (Hashtbl.mem defined_cil_comps cnm)
         && not (Hashtbl.mem defined_cl_comps knm)
         && not (Hashtbl.mem tbl.comps knm) then
        Hashtbl.replace tbl.comps knm (comp_id tbl cnm)
    | _ -> ()
  in
  let cl_raw_fn_tbl = Hashtbl.create 16 in
  List.iter (fun (f : P.cl_func) -> Hashtbl.replace cl_raw_fn_tbl f.P.fn_name f) cl_prog_raw.P.pr_functions;
  List.iter (fun fj ->
    let fnm = JU.(fj |> member "name" |> to_string) in
    match Hashtbl.find_opt cl_raw_fn_tbl fnm with
    | None -> ()
    | Some cf ->
      align_opaque_anon_ty JU.(fj |> member "return_type") cf.P.fn_return;
      let cparams = JU.(fj |> member "params" |> to_list) in
      if List.length cparams = List.length cf.P.fn_params then
        List.iter2 (fun pj (_, kty) -> align_opaque_anon_ty JU.(pj |> member "type") kty) cparams cf.P.fn_params;
      let cl_loc_tbl = Hashtbl.create 16 in
      List.iter (fun (vnm, vty) -> Hashtbl.replace cl_loc_tbl vnm vty) cf.P.fn_vars;
      List.iter (fun lj ->
        if not (JU.(lj |> member "temp" |> to_bool)) then
          let vnm = JU.(lj |> member "name" |> to_string) in
          match Hashtbl.find_opt cl_loc_tbl vnm with
          | Some kty -> align_opaque_anon_ty JU.(lj |> member "type") kty
          | None -> ()
      ) JU.(fj |> member "locals" |> to_list)
  ) JU.(cil_json |> member "functions" |> to_list);
  let cl_raw_ext_tbl = Hashtbl.create 16 in
  List.iter (fun (ex : P.cl_extern) -> Hashtbl.replace cl_raw_ext_tbl ex.P.ce_name ex.P.ce_type) cl_prog_raw.P.pr_externs;
  List.iter (fun field_nm ->
    List.iter (fun ej ->
      let enm = JU.(ej |> member "name" |> to_string) in
      match Hashtbl.find_opt cl_raw_ext_tbl enm with
      | Some kty -> align_opaque_anon_ty JU.(ej |> member "type") kty
      | None -> ()
    ) (opt_list_field "cil_program" cil_json field_nm)
  ) [ "imports"; "exports"; "vararg_externs" ];
  let rec align_opaque_in_json (j : J.t) : unit =
    match j with
    | `Assoc kvs ->
      (match List.assoc_opt "kind" kvs, List.assoc_opt "name" kvs, List.assoc_opt "type" kvs with
       | Some (`String "var"), Some (`String enm), Some cty ->
         (match Hashtbl.find_opt cl_raw_ext_tbl enm with
          | Some kty -> align_opaque_anon_ty cty kty
          | None -> ())
       | _ -> ());
      List.iter (fun (_, v) -> align_opaque_in_json v) kvs
    | `List xs -> List.iter align_opaque_in_json xs
    | _ -> ()
  in
  List.iter align_opaque_in_json JU.(cil_json |> member "functions" |> to_list);
  let cl_comps_all = List.map (comp_of_cl tbl) cl_prog_raw.P.pr_composites in
  let cl_comps = List.filter (fun c -> not (comp_has_bitfield c)) cl_comps_all in
  let cl_comp_map = Hashtbl.create 16 in
  List.iter (fun c -> Hashtbl.replace cl_comp_map (cd_id c) c) cl_comps;
  let matched_comps =
    List.filter_map (fun c ->
      let cid = cd_id c in
      match Hashtbl.find_opt cl_comp_map cid with Some cc -> Hashtbl.remove cl_comp_map cid; Some cc | None -> None
    ) cil_comps
  in
  let cl_comps_aligned = matched_comps @ List.filter (fun c -> Hashtbl.mem cl_comp_map (cd_id c)) cl_comps in
  let cl_bf_comps = List.map (bf_comp_of_cl tbl) cl_prog_raw.P.pr_composites in
  let cl_bf_map = Hashtbl.create 16 in
  List.iter (fun c -> Hashtbl.replace cl_bf_map (bcd_id c) c) cl_bf_comps;
  let matched_bf_comps =
    List.filter_map (fun c ->
      let cid = bcd_id c in
      match Hashtbl.find_opt cl_bf_map cid with Some cc -> Hashtbl.remove cl_bf_map cid; Some cc | None -> None
    ) cil_bf_comps
  in
  let cl_bf_comps_aligned = matched_bf_comps @ List.filter (fun c -> Hashtbl.mem cl_bf_map (bcd_id c)) cl_bf_comps in
  let canonical_strlit_name_of_cl_global (g : P.cl_global) : string option =
    let is_strlit_or_func =
      String.starts_with ~prefix:"__stringlit_" g.P.cg_name ||
      (g.P.cg_readonly && not g.P.cg_volatile &&
       (g.P.cg_name = "__func__" || String.starts_with ~prefix:"__func____" g.P.cg_name ||
        g.P.cg_name = "__PRETTY_FUNCTION__" || String.starts_with ~prefix:"__PRETTY_FUNCTION____" g.P.cg_name ||
        g.P.cg_name = "__FUNCTION__" || String.starts_with ~prefix:"__FUNCTION____" g.P.cg_name))
    in
    if not is_strlit_or_func then None
    else
      match g.P.cg_type with
      | P.TArray (P.TInt (P.I8, _, false), len_z, false) when BigZ.geq len_z BigZ.one && BigZ.fits_int len_z ->
        let len = BigZ.to_int len_z in
        let rec extract_bytes acc = function
          | [] -> Some (List.rev acc)
          | P.CI_Int8 v :: tl when BigZ.fits_int v -> extract_bytes (BigZ.to_int v :: acc) tl
          | _ -> None
        in
        (match extract_bytes [] g.P.cg_init with
         | Some bs when List.length bs = len ->
           (match List.rev bs with
            | 0 :: rev_prefix ->
              let prefix = List.rev rev_prefix in
              let buf = Bytes.create (List.length prefix) in
              List.iteri (fun i b -> Bytes.set buf i (Char.chr (b land 0xff))) prefix;
              let s = Bytes.unsafe_to_string buf in
              Some ("__fc_strlit_" ^ Digest.to_hex (Digest.string s))
            | _ -> None)
         | _ -> None)
      | P.TArray (P.TInt (P.I32, _, false), len_z, false) when BigZ.geq len_z BigZ.one && BigZ.fits_int len_z ->
        let len = BigZ.to_int len_z in
        let rec extract_words acc = function
          | [] -> Some (List.rev acc)
          | P.CI_Int32 v :: tl -> extract_words (v :: acc) tl
          | _ -> None
        in
        (match extract_words [] g.P.cg_init with
         | Some ws when List.length ws = len ->
           (match List.rev ws with
            | z0 :: rev_prefix when BigZ.equal z0 BigZ.zero ->
              let prefix = List.rev rev_prefix in
              let payload = String.concat "," (List.map BigZ.to_string prefix) in
              Some ("__fc_wstrlit_" ^ Digest.to_hex (Digest.string payload))
            | _ -> None)
         | _ -> None)
      | _ -> None
  in
  (* Per-TU deterministic content-keyed alias for CompCert __stringlit_* globals.
     Every hoisted string global still passes through Rocq's validate_program /
     validate_global_checked (checking ID, readonly, volatile, length, and every byte). *)
  let strlit_alias : (string, string) Hashtbl.t = Hashtbl.create 16 in
  let used_strlit_canon : (string, unit) Hashtbl.t = Hashtbl.create 16 in
  List.iter (fun (g : P.cl_global) ->
    match canonical_strlit_name_of_cl_global g with
    | Some canon when not (Hashtbl.mem used_strlit_canon canon) ->
      Hashtbl.replace used_strlit_canon canon ();
      Hashtbl.replace strlit_alias g.P.cg_name canon
    | _ -> ()
  ) cl_prog_raw.P.pr_globals;
  (* Align hoisted static-local globals: Frama-C CIL prefixes static locals with
     "<fn_name>_<local_name>" (and optional "_<n>"), whereas CompCert Clight emits
     "<local_name>" (or "<local_name>__<k>"). Every aligned global is still checked
     field-by-field and byte-by-byte by Rocq's validate_globals_tierd. *)
  let cil_glob_jsons = JU.(cil_json |> member "globals" |> to_list) in
  let cil_glob_names = Hashtbl.create 32 in
  List.iter (fun gj -> Hashtbl.replace cil_glob_names JU.(gj |> member "name" |> to_string) ()) cil_glob_jsons;
  let cl_glob_names = Hashtbl.create 32 in
  List.iter (fun (g : P.cl_global) ->
    let nm = Option.value ~default:g.P.cg_name (Hashtbl.find_opt strlit_alias g.P.cg_name) in
    Hashtbl.replace cl_glob_names nm ()
  ) cl_prog_raw.P.pr_globals;
  let cl_var_owner_fns : (string, string list) Hashtbl.t = Hashtbl.create 16 in
  let add_owner vnm fnm =
    let cur = Option.value ~default:[] (Hashtbl.find_opt cl_var_owner_fns vnm) in
    if not (List.mem fnm cur) then Hashtbl.replace cl_var_owner_fns vnm (fnm :: cur)
  in
  let rec scan_cl_e fnm = function
    | P.EVar (nm, _) -> add_owner nm fnm
    | P.EDeref (e, _) | P.EAddrof (e, _) | P.EUnop (_, e, _) | P.ECast (e, _) | P.EField (e, _, _) -> scan_cl_e fnm e
    | P.EBinop (_, e1, e2, _) -> scan_cl_e fnm e1; scan_cl_e fnm e2
    | _ -> ()
  in
  let rec scan_cl_s fnm = function
    | P.SSkip | P.SBreak | P.SContinue | P.SAsm _ | P.SGoto _ | P.SReturn None -> ()
    | P.SLabel (_, s) -> scan_cl_s fnm s
    | P.SReturn (Some e) -> scan_cl_e fnm e
    | P.SAssign (l, r) -> scan_cl_e fnm l; scan_cl_e fnm r
    | P.SSet (_, r) -> scan_cl_e fnm r
    | P.SCall ((_, vopt), fn, args) -> Option.iter (fun v -> add_owner v fnm) vopt; scan_cl_e fnm fn; List.iter (scan_cl_e fnm) args
    | P.SVolatileLoad (_, a, _) -> scan_cl_e fnm a
    | P.SVolatileStore (a, r, _) -> scan_cl_e fnm a; scan_cl_e fnm r
    | P.SSeq (a, b) | P.SLoop (a, b) -> scan_cl_s fnm a; scan_cl_s fnm b
    | P.SIf (c, t, e) -> scan_cl_e fnm c; scan_cl_s fnm t; scan_cl_s fnm e
    | P.SSwitch (e, cs) -> scan_cl_e fnm e; List.iter (fun (_, b) -> scan_cl_s fnm b) cs
  in
  List.iter (fun (f : P.cl_func) -> scan_cl_s f.P.fn_name f.P.fn_body) cl_prog_raw.P.pr_functions;
  let unmatched_cil_globs =
    List.filter_map (fun gj ->
      let nm = JU.(gj |> member "name" |> to_string) in
      if Hashtbl.mem cl_glob_names nm then None
      else Some (nm, btype_of_json tbl JU.(gj |> member "type"),
                 opt_bool_field "global" gj "readonly" false,
                 opt_bool_field "global" gj "volatile" false)
    ) cil_glob_jsons
  in
  let used_static_cil = Hashtbl.create 16 in
  List.iter (fun (g : P.cl_global) ->
    if not (Hashtbl.mem strlit_alias g.P.cg_name) && not (Hashtbl.mem cil_glob_names g.P.cg_name) then begin
      let kbase = match parse_cl_shadow_name g.P.cg_name with Some (b, _) -> b | None -> g.P.cg_name in
      let kbty = btype_of_cl tbl g.P.cg_type in
      let owners = Option.value ~default:[] (Hashtbl.find_opt cl_var_owner_fns g.P.cg_name) in
      let matches_fn fnm cnm =
        let pref = fnm ^ "_" ^ kbase in
        cnm = pref ||
        (String.starts_with ~prefix:(pref ^ "_") cnm &&
         let suf = String.sub cnm (String.length pref + 1) (String.length cnm - String.length pref - 1) in
         suf <> "" && String.for_all (fun c -> c >= '0' && c <= '9') suf)
      in
      let cands =
        List.filter (fun (cnm, cbty, cro, cvol) ->
          not (Hashtbl.mem used_static_cil cnm) &&
          btype_eqb cbty kbty && cro = g.P.cg_readonly && cvol = g.P.cg_volatile &&
          List.exists (fun fnm -> matches_fn fnm cnm) owners
        ) unmatched_cil_globs
      in
      match cands with
      | [ (cnm, _, _, _) ] ->
        Hashtbl.replace used_static_cil cnm ();
        Hashtbl.replace strlit_alias g.P.cg_name cnm
      | _ -> ()
    end
  ) cl_prog_raw.P.pr_globals;
  let cl_sym_name nm = Option.value ~default:nm (Hashtbl.find_opt strlit_alias nm) in
  let cil_globals = List.map (global_of_json tbl) JU.(cil_json |> member "globals" |> to_list) in
  let cl_globals = List.map (global_of_cl tbl cl_sym_name) cl_prog_raw.P.pr_globals in
  let cil_fn_vars_tbl : (string, (string * btype) list * (string * btype) list) Hashtbl.t = Hashtbl.create 16 in
  let cil_fn_pairs =
    List.map (fun fj ->
      let name = JU.(fj |> member "name" |> to_string) in
      let ret = btype_of_json tbl JU.(fj |> member "return_type") in
      let param_named =
        List.map (fun pj -> (JU.(pj |> member "name" |> to_string), btype_of_json tbl JU.(pj |> member "type")))
          JU.(fj |> member "params" |> to_list)
      in
      let params = List.map (fun (nm, bty) -> (sym_id tbl nm, bty)) param_named in
      let local_named =
        List.filter_map (fun lj ->
          let nm = JU.(lj |> member "name" |> to_string) in
          if JU.(lj |> member "temp" |> to_bool) || nm = "__retres" then None
          else Some (nm, btype_of_json tbl JU.(lj |> member "type"))
        ) JU.(fj |> member "locals" |> to_list)
      in
      let user_locals = List.map (fun (nm, bty) -> (sym_id tbl nm, bty)) local_named in
      Hashtbl.replace cil_fn_vars_tbl name (param_named, local_named);
      (name, Mk_cil_function (sym_id tbl name, ret, params, user_locals, cil_stmt_of_json tbl cil_bf_types JU.(fj |> member "body")))
    ) JU.(cil_json |> member "functions" |> to_list)
  in
  let cl_fn_map = Hashtbl.create 16 and cl_fn_order = ref [] in
  List.iter (fun f ->
    let kf = kfn_of_cl tbl cl_sym_name (Hashtbl.find_opt cil_fn_vars_tbl f.P.fn_name) cl_prog_raw f in
    Hashtbl.replace cl_fn_map f.P.fn_name kf;
    cl_fn_order := f.P.fn_name :: !cl_fn_order
  ) cl_prog_raw.P.pr_functions;
  let matched_fn_names = Hashtbl.create 16 in
  let cl_fns_matched =
    List.filter_map (fun (nm, cf) ->
      match Hashtbl.find_opt cl_fn_map nm with
      | None -> None
      | Some (Mk_clight_function (id, ret, ps, vs, ts, body)) ->
        Hashtbl.replace matched_fn_names nm true;
        let kf' = Mk_clight_function (id, ret, ps, align_vars (cf_vars cf) vs, ts, body) in
        Hashtbl.replace cl_fn_map nm kf';
        Some kf'
    ) cil_fn_pairs
  in
  let extra_cl_fn_names = List.filter (fun nm -> not (Hashtbl.mem matched_fn_names nm)) (List.rev !cl_fn_order) in
  let cl_fns_aligned = cl_fns_matched @ List.filter_map (Hashtbl.find_opt cl_fn_map) extra_cl_fn_names in
  let cl_glob_map = Hashtbl.create 16 in
  List.iter (fun g -> Hashtbl.replace cl_glob_map (gv_id g) g) cl_globals;
  let cl_globals_matched =
    List.filter_map (fun g ->
      let gid = gv_id g in
      match Hashtbl.find_opt cl_glob_map gid with Some cg -> Hashtbl.remove cl_glob_map gid; Some cg | None -> None
    ) cil_globals
  in
  let cl_globals_aligned = cl_globals_matched @ List.filter (fun g -> Hashtbl.mem cl_glob_map (gv_id g)) cl_globals in
  let main_id = sym_id tbl "main" in
  let cil_prog = Mk_cil_program (cil_md, cil_comps, cil_globals, List.map Stdlib.snd cil_fn_pairs, main_id) in
  let cl_prog = Mk_clight_program (target_cfg, cl_comps_aligned, cl_globals_aligned, cl_fns_aligned, main_id) in
  let cil_exports = List.map (sym_sig_of_json tbl) (opt_list_field "cil_program" cil_json "exports") in
  let cil_imports = List.map (sym_sig_of_json tbl) (opt_list_field "cil_program" cil_json "imports") in
  let defined_ids = Hashtbl.create 32 and cil_imp_ids = Hashtbl.create 16 in
  List.iter (fun (_, cf) -> Hashtbl.replace defined_ids (BigZ.to_string (cf_id cf)) ()) cil_fn_pairs;
  List.iter (fun g -> Hashtbl.replace defined_ids (BigZ.to_string (gv_id g)) ()) cil_globals;
  List.iter (fun s -> Hashtbl.replace cil_imp_ids (BigZ.to_string (ss_id s)) ()) cil_imports;
  let cl_extra_imports =
    List.filter_map (fun ex ->
      let s = sym_sig_of_cl_extern tbl ex in
      let ks = BigZ.to_string (ss_id s) in
      if Hashtbl.mem defined_ids ks || Hashtbl.mem cil_imp_ids ks then None else Some s
    ) cl_prog_raw.P.pr_externs
  in
  let cil_va_named =
    List.filter_map (fun vj ->
      let nm = JU.(vj |> member "name" |> to_string) in
      match btype_of_json tbl JU.(vj |> member "type") with
      | BTfunction (args, ret) ->
        Some (nm, Mk_bfunsig (sym_id tbl nm, args, ret, Some (z (List.length args))))
      | _ -> failwith ("validate_glue: non-function type in vararg_externs for " ^ nm)
    ) (opt_list_field "cil_program" cil_json "vararg_externs")
  in
  let cil_va_sigs = List.map Stdlib.snd cil_va_named in
  let cl_va_sigs =
    List.filter_map (fun (ex : P.cl_extern) ->
      if not ex.P.ce_is_func then None
      else
        match ex.P.ce_type with
        | P.TFunc (args, ret, true) ->
          let bargs = List.map (btype_of_cl tbl) args in
          let bret = btype_of_cl tbl ret in
          Some (Mk_bfunsig (sym_id tbl ex.P.ce_name, bargs, bret, Some (z (List.length bargs))))
        | _ -> None
    ) cl_prog_raw.P.pr_externs
  in
  let cl_va_map = Hashtbl.create 8 in
  List.iter (fun s -> Hashtbl.replace cl_va_map (bfs_id s) s) cl_va_sigs;
  let cl_va_matched =
    List.filter_map (fun s ->
      let id = bfs_id s in
      match Hashtbl.find_opt cl_va_map id with Some cs -> Hashtbl.remove cl_va_map id; Some cs | None -> None
    ) cil_va_sigs
  in
  let cl_va_sigs_aligned = cl_va_matched @ List.filter (fun s -> Hashtbl.mem cl_va_map (bfs_id s)) cl_va_sigs in
  {
    pt_cil_md = cil_md; pt_cil_comps = cil_comps; pt_cl_comps_aligned = cl_comps_aligned;
    pt_cil_bf_comps = cil_bf_comps; pt_cl_bf_comps_aligned = cl_bf_comps_aligned;
    pt_cil_va_named = cil_va_named; pt_cil_va_sigs = cil_va_sigs; pt_cl_va_sigs_aligned = cl_va_sigs_aligned;
    pt_cil_globals = cil_globals; pt_cil_fn_pairs = cil_fn_pairs; pt_cl_fn_map = cl_fn_map;
    pt_extra_cl_fn_names = extra_cl_fn_names; pt_cil_prog = cil_prog; pt_cl_prog = cl_prog;
    pt_exports = cil_exports; pt_imports = cil_imports @ cl_extra_imports;
    pt_hazard_opt = List.find_map (fun (_, cf) -> find_side_effect_hazard (cf_body cf)) cil_fn_pairs;
  }

let tu_id_tables_of_unit (sym_id_to_name : (string, string) Hashtbl.t)
    (comp_id_to_name : (string, string) Hashtbl.t) (pt : prepared_tu) (u : tu_unit) : id_binding list * id_binding list =
  let collect_bindings id_map ids =
    let seen = Hashtbl.create 16 in
    List.filter_map (fun id ->
      let ks = BigZ.to_string id in
      if Hashtbl.mem seen ks then None
      else begin
        Hashtbl.replace seen ks ();
        Option.map (fun nm -> Mk_id_binding (name_to_zlist nm, id)) (Hashtbl.find_opt id_map ks)
      end
    ) ids
    |> List.sort (fun a b -> BigZ.compare (ib_id a) (ib_id b))
  in
  let sym_ids =
    List.map ss_id (tu_exports u) @ List.map ss_id (tu_imports u) @
    List.map cf_id (cp_functions (tu_cil u)) @ List.map kf_id (kp_functions (tu_clight u)) @
    List.map gv_id (cp_globals (tu_cil u)) @ List.map gv_id (kp_globals (tu_clight u)) @
    List.map bfs_id pt.pt_cil_va_sigs @ List.map bfs_id pt.pt_cl_va_sigs_aligned @
    [ cp_main (tu_cil u); kp_main (tu_clight u) ]
  in
  let comp_ids =
    List.map cd_id (cp_composites (tu_cil u)) @ List.map cd_id (kp_composites (tu_clight u)) @
    List.map bcd_id pt.pt_cil_bf_comps @ List.map bcd_id pt.pt_cl_bf_comps_aligned
  in
  (collect_bindings sym_id_to_name sym_ids, collect_bindings comp_id_to_name comp_ids)

let parse_id_bindings_json (j : J.t) : id_binding list =
  List.map (fun entry ->
    let nm = JU.(entry |> member "name" |> to_string) in
    let id = z JU.(entry |> member "id" |> to_int) in
    Mk_id_binding (name_to_zlist nm, id)
  ) (JU.to_list j)

let resolve_file_cid (tbl : id_tables) (va_named : (string * bfunsig) list) : BigZ.t =
  match List.find_map (fun (nm, bfs) ->
    if nm = "fprintf" || nm = "fscanf" || nm = "__isoc99_fscanf" then
      match bfs_args bfs with
      | BTpointer (BTstruct (cid, _), _) :: _ -> Some cid
      | _ -> None
    else None
  ) va_named with
  | Some cid -> cid
  | None ->
    (match Hashtbl.find_opt tbl.comps "_IO_FILE" with
     | Some cid -> cid
     | None -> Option.value ~default:(z 1) (Hashtbl.find_opt tbl.comps "__fc_FILE"))

let vararg_specs_of_named (ptr64 : bool) (char_signed : bool) (wchar_signed : bool) (file_cid : BigZ.t)
    (va_named : (string * bfunsig) list) : vararg_extern_spec_entry list * string list =
  let seen = Hashtbl.create 8 in
  List.filter_map (fun (nm, bfs) ->
    if Hashtbl.mem seen nm then None
    else begin
      Hashtbl.replace seen nm ();
      let znm = name_to_zlist nm in
      let eff =
        match api_lookup_audited_vararg_libc_template ptr64 char_signed wchar_signed file_cid znm with
        | Some tpl -> avt_effect tpl
        | None -> ExtIoPure
      in
      Some (Mk_vararg_extern_spec (znm, bfs, eff, true, false), nm ^ "(...)")
    end
  ) va_named
  |> List.split

let build_fn_verdicts ?(tu_prefix = "") (pt : prepared_tu) : J.t list =
  let label nm = if tu_prefix = "" then nm else tu_prefix ^ "::" ^ nm in
  let public_ids = List.map ss_id pt.pt_exports in
  let matched_cil_fns =
    List.filter_map (fun (nm, cf) ->
      if Hashtbl.mem pt.pt_cl_fn_map nm then Some cf else None
    ) pt.pt_cil_fn_pairs
  in
  let has_bf =
    List.exists (fun bc ->
      List.exists (fun md -> match bm_member md with BMember_bitfield _ -> true | BMember_plain _ -> false)
        (bcd_members bc)
    ) pt.pt_cil_bf_comps
  in
  (List.map (fun (nm, cf) ->
    match Hashtbl.find_opt pt.pt_cl_fn_map nm with
    | None ->
      if api_validate_unreferenced_cil_only_static (cf_id cf) (cp_main pt.pt_cil_prog)
           public_ids matched_cil_fns pt.pt_cil_globals
      then `Assoc [ ("function", `String (label nm)); ("status", `String "ok"); ("note", `String "unreferenced_cil_only_static") ]
      else `Assoc [ ("function", `String (label nm)); ("status", `String "error"); ("error_kind", `String "ControlFlowMismatch") ]
    | Some kf ->
      let fn_res =
        api_validate_function_tierd_pair has_bf pt.pt_cil_globals
          pt.pt_cil_bf_comps pt.pt_cl_bf_comps_aligned
          pt.pt_cil_va_sigs pt.pt_cl_va_sigs_aligned
          pt.pt_cil_comps pt.pt_cl_comps_aligned cf kf
      in
      (match fn_res with
       | VOk () -> `Assoc [ ("function", `String (label nm)); ("status", `String "ok") ]
       | VErr err ->
         `Assoc [
           ("function", `String (label nm)); ("status", `String "error");
           ("error_kind", `String (error_name err));
           ("error_code", `Int (BigZ.to_int (api_error_code err)));
           ("error_detail", `Int (BigZ.to_int (api_error_detail err)));
         ])
  ) pt.pt_cil_fn_pairs)
  @ List.map (fun nm ->
    `Assoc [ ("function", `String (label nm)); ("status", `String "error"); ("error_kind", `String "ControlFlowMismatch") ]
  ) pt.pt_extra_cl_fn_names

let split_tu_pair (spec : string) : string * string * string option =
  match String.split_on_char ':' spec with
  | [ c; k ] -> (c, k, None)
  | [ c; k; cg ] -> (c, k, if cg = "" then None else Some cg)
  | _ -> failwith ("--tu expects <cil.json>:<file.light.c>[:<file.clightgen.v>], got: " ^ spec)

let () =
  let cil_path = ref "" and clight_path = ref "" and clightgen_v_path = ref "" and multi_tu = ref false in
  let tu_specs_rev = ref [] and combined_cil_path = ref "" and sym_table_path = ref "" in
  let target = ref "x86_64-linux" and out_path = ref "" and cert_eva = ref false and compile_only = ref false in
  let args = Sys.argv and i = ref 1 in
  while !i < Array.length args do
    (match args.(!i) with
     | "--cil" -> incr i; cil_path := args.(!i)
     | "--clight" -> incr i; clight_path := args.(!i)
     | "--clightgen-v" -> incr i; clightgen_v_path := args.(!i)
     | "--multi-tu" -> multi_tu := true
     | "--tu" -> incr i; tu_specs_rev := args.(!i) :: !tu_specs_rev
     | "--combined-cil" -> incr i; combined_cil_path := args.(!i)
     | "--symbol-table" -> incr i; sym_table_path := args.(!i)
     | "--target" -> incr i; target := args.(!i)
     | "--out" -> incr i; out_path := args.(!i)
     | "--cert-eva" -> cert_eva := true
     | "--compile-only" -> compile_only := true
     | other -> failwith ("Unknown argument: " ^ other));
    incr i
  done;
  let tbl = create_tables () in
  let (target_cfg, ptr64, char_signed, wchar_signed) = target_cfg_of_name !target in
  let emit_verdict verdict status_s =
    let out_str = J.pretty_to_string verdict ^ "\n" in
    if !out_path <> "" then (let oc = open_out_bin !out_path in output_string oc out_str; close_out oc)
    else print_string out_str;
    if status_s = "ok" then exit 0 else exit 1
  in
  let emit_parse_error mode msg =
    emit_verdict (`Assoc [
      ("status", `String "error"); ("mode", `String mode); ("target", `String !target);
      ("machdep_check", `String "error"); ("composite_env_check", `String "error");
      ("program_validation", `String "error"); ("error_kind", `String "ParseClightError");
      ("parser_error", `String msg);
    ]) "error"
  in
  let emit_glue_error mode msg =
    emit_verdict (`Assoc [
      ("status", `String "error"); ("mode", `String mode); ("target", `String !target);
      ("machdep_check", `String "error"); ("composite_env_check", `String "error");
      ("program_validation", `String "error"); ("error_kind", `String "ValidateGlueError");
      ("glue_error", `String msg);
    ]) "error"
  in
  if !multi_tu then begin
    let tu_specs = List.rev !tu_specs_rev in
    if tu_specs = [] then (prerr_endline "Usage: cil_clight_validator --multi-tu --tu <cil.json>:<tu.light.c> ... [--symbol-table <tbl.json>] [--combined-cil <all.json>] [--target ...] [--cert-eva] [--out verdict.json]"; exit 2);
    try
      let prepared =
        List.mapi (fun idx spec ->
          let (cpath, kpath, cgpath_opt) = split_tu_pair spec in
          let clightgen_v = Option.map read_all cgpath_opt in
          let pt = prepare_tu ?clightgen_v tbl target_cfg ptr64 char_signed (J.from_file cpath) (read_all kpath) in
          let u = Mk_tu_unit (z (idx + 1), pt.pt_cil_prog, pt.pt_cl_prog, pt.pt_exports, pt.pt_imports) in
          (idx + 1, Filename.basename kpath, pt, u)
        ) tu_specs
      in
      let tu_units = List.map (fun (_, _, _, u) -> u) prepared in
      let sym_id_to_name = Hashtbl.create 64 and comp_id_to_name = Hashtbl.create 16 in
      Hashtbl.iter (fun nm id -> Hashtbl.replace sym_id_to_name (BigZ.to_string id) nm) tbl.syms;
      Hashtbl.iter (fun nm id -> Hashtbl.replace comp_id_to_name (BigZ.to_string id) nm) tbl.canonical_comps;
      let exported_ids = Hashtbl.create 32 in
      List.iter (fun (_, _, pt, _) ->
        List.iter (fun s -> Hashtbl.replace exported_ids (BigZ.to_string (ss_id s)) ()) pt.pt_exports
      ) prepared;
      let (global_syms, global_comps) =
        if !sym_table_path <> "" then
          let sj = J.from_file !sym_table_path in
          let gs =
            match JU.(sj |> member "global_syms") with
            | `Null -> bindings_of_hashtbl tbl.syms
            | j -> parse_id_bindings_json j
          in
          let gc =
            match JU.(sj |> member "global_comps") with
            | `Null -> bindings_of_hashtbl tbl.canonical_comps
            | j -> parse_id_bindings_json j
          in
          (gs, gc)
        else
          (bindings_of_hashtbl tbl.syms, bindings_of_hashtbl tbl.canonical_comps)
      in
      let tu_tbl_pairs = List.map (fun (_, _, pt, u) -> tu_id_tables_of_unit sym_id_to_name comp_id_to_name pt u) prepared in
      let tu_sym_tbls = List.map Stdlib.fst tu_tbl_pairs and tu_comp_tbls = List.map Stdlib.snd tu_tbl_pairs in
      let active_extern_specs, active_extern_labels =
        List.filter_map (fun (nm, ty, eff, desc) ->
          match Hashtbl.find_opt tbl.syms nm with
          | Some sid when not (Hashtbl.mem exported_ids (BigZ.to_string sid)) ->
            Some (Mk_extern_spec (name_to_zlist nm, Mk_sym_sig (sid, true, ty, false, false), eff, true), desc)
          | _ -> None
        ) (audited_extern_catalogue ptr64 char_signed)
        |> List.split
      in
      let all_va_named =
        List.concat_map (fun (_, _, pt, _) ->
          List.filter (fun (_, bfs) -> not (Hashtbl.mem exported_ids (BigZ.to_string (bfs_id bfs)))) pt.pt_cil_va_named
        ) prepared
      in
      let file_cid = resolve_file_cid tbl all_va_named in
      let active_vararg_specs, active_vararg_labels =
        vararg_specs_of_named ptr64 char_signed wchar_signed file_cid all_va_named
      in
      let hazard_opt = List.find_map (fun (_, _, pt, _) -> pt.pt_hazard_opt) prepared in
      let md_ok = List.for_all (fun (_, _, pt, _) -> match api_check_machdep pt.pt_cil_md target_cfg with VOk () -> true | VErr _ -> false) prepared in
      let comp_ok = List.for_all (fun (_, _, pt, _) ->
        match api_check_composite_env pt.pt_cil_comps pt.pt_cl_comps_aligned,
              api_check_composite_env_bf pt.pt_cil_bf_comps pt.pt_cl_bf_comps_aligned with
        | VOk (), VOk () -> true
        | _ -> false
      ) prepared in
      let check_multi_tu_tierd () : unit validation_result =
        let bind r f = match r with VOk x -> f x | VErr e -> VErr e in
        bind (api_check_id_bijection (fun z0 -> CrossTuInterfaceMismatch z0) global_syms) (fun () ->
        bind (api_check_id_bijection (fun z0 -> CrossTuCompositeMismatch z0) global_comps) (fun () ->
        bind (check_tu_id_tables (fun z0 -> CrossTuInterfaceMismatch z0) global_syms tu_sym_tbls tu_units) (fun () ->
        bind (check_tu_id_tables (fun z0 -> CrossTuCompositeMismatch z0) global_comps tu_comp_tbls tu_units) (fun () ->
        bind (api_check_tu_ids_covered global_syms global_comps tu_units) (fun () ->
        bind (api_validate_extern_spec_table global_syms active_extern_specs) (fun wl ->
        bind (api_validate_vararg_extern_table_audited ptr64 char_signed wchar_signed file_cid global_syms active_vararg_specs) (fun _va_sigs ->
          match prepared with
          | [] -> VErr (ControlFlowMismatch (z 90))
          | (_, _, _, u0) :: _ ->
            let md0 = cp_machdep (tu_cil u0) in
            let cfg0 = kp_target (tu_clight u0) in
            let main0 = cp_main (tu_cil u0) in
            let rec check_tus = function
              | [] -> VOk ()
              | (_, _, pt, u) :: tl ->
                if not (cil_machdep_eqb (cp_machdep (tu_cil u)) md0) then VErr (MachdepMismatch (z 91))
                else if not (compcert_target_cfg_eqb (kp_target (tu_clight u)) cfg0) then VErr (MachdepMismatch (z 92))
                else if not (BigZ.equal (cp_main (tu_cil u)) main0) then VErr (ControlFlowMismatch (z 91))
                else
                  bind (api_validate_program_tierd (List.map ss_id pt.pt_exports)
                          pt.pt_cil_bf_comps pt.pt_cl_bf_comps_aligned
                          pt.pt_cil_va_sigs pt.pt_cl_va_sigs_aligned
                          pt.pt_cil_prog pt.pt_cl_prog) (fun () ->
                  bind (check_exports_match_tu (tu_cil u) (tu_exports u)) (fun () ->
                    check_tus tl))
            in
            let all_exps = List.concat_map tu_exports tu_units in
            let full_wl = wl @ List.map vararg_spec_to_sym_sig active_vararg_specs in
            bind (check_tus prepared) (fun () ->
            bind (check_all_composites_compat tu_units) (fun () ->
            bind (api_check_all_bf_composites_compat (List.map (fun (_, _, pt, _) -> pt.pt_cil_bf_comps) prepared)) (fun () ->
            bind (check_no_dup_exports all_exps) (fun () ->
              check_all_imports_resolved all_exps full_wl tu_units)))))))))))
      in
      let multi_res =
        match hazard_opt with
        | Some hz -> api_validate_expr [] hz (KEConstInt (z 0, BTint (BI32, BSigned, false)))
        | None -> check_multi_tu_tierd ()
      in
      let per_tu_json =
        List.map (fun (idx, tu_name, pt, _) ->
          let pub_ids = List.map ss_id pt.pt_exports in
          let tu_prog_ok =
            match api_validate_program_tierd pub_ids pt.pt_cil_bf_comps pt.pt_cl_bf_comps_aligned
                    pt.pt_cil_va_sigs pt.pt_cl_va_sigs_aligned pt.pt_cil_prog pt.pt_cl_prog with
            | VOk () -> "ok" | VErr _ -> "error"
          in
          `Assoc [
            ("tu_index", `Int idx); ("tu_name", `String tu_name); ("per_tu_status", `String tu_prog_ok);
            ("composites_checked", `Int (List.length pt.pt_cil_bf_comps));
            ("globals_checked", `Int (List.length pt.pt_cil_globals));
            ("functions_checked", `Int (List.length pt.pt_cil_fn_pairs));
            ("exports_count", `Int (List.length pt.pt_exports));
            ("imports_count", `Int (List.length pt.pt_imports));
          ]
        ) prepared
      in
      let cert_eva_results =
        if not !cert_eva || !combined_cil_path = "" then []
        else
          let comb_json = J.from_file !combined_cil_path in
          let comb_md = machdep_of_json JU.(comb_json |> member "machdep") in
          let comb_comps = List.map (comp_of_json tbl) JU.(comb_json |> member "composites" |> to_list) in
          let comb_globals = List.map (global_of_json tbl) JU.(comb_json |> member "globals" |> to_list) in
          let merged_cl_fn_map = Hashtbl.create 32 in
          List.iter (fun (_, _, pt, _) -> Hashtbl.iter (Hashtbl.replace merged_cl_fn_map) pt.pt_cl_fn_map) prepared;
          run_certified_eva_module tbl comb_md comb_comps comb_globals JU.(comb_json |> member "eva_invariants" |> to_list) merged_cl_fn_map
      in
      let certified_fn_count = List.length (List.filter (fun j -> JU.(j |> member "status" |> to_string) = "certified") cert_eva_results) in
      let (status_s, err_fields) =
        match multi_res with
        | VOk () -> ("ok", [])
        | VErr err ->
          ("error", [
            ("error_kind", `String (error_name err));
            ("error_code", `Int (BigZ.to_int (api_error_code err)));
            ("error_detail", `Int (BigZ.to_int (api_error_detail err)));
          ])
      in
      let comp_final_ok = comp_ok && (match multi_res with VErr (CrossTuCompositeMismatch _) -> false | _ -> true) in
      let verdict =
        `Assoc ([
          ("status", `String status_s); ("mode", `String "multi_tu"); ("target", `String !target);
          ("machdep_check", `String (if md_ok then "ok" else "error"));
          ("composite_env_check", `String (if comp_final_ok then "ok" else "error"));
          ("program_validation", `String status_s); ("multi_tu_link_validation", `String status_s);
          ("id_bijection_checked", `Bool true); ("extern_spec_table_checked", `Bool true);
          ("tu_count", `Int (List.length prepared)); ("tus", `List per_tu_json);
          ("whitelisted_externs", `List (List.map (fun s -> `String s) (active_extern_labels @ active_vararg_labels)));
          ("composites_checked", `Int (List.fold_left (fun a (_, _, pt, _) -> a + List.length pt.pt_cil_bf_comps) 0 prepared));
          ("globals_checked", `Int (List.fold_left (fun a (_, _, pt, _) -> a + List.length pt.pt_cil_globals) 0 prepared));
          ("functions_checked", `Int (List.fold_left (fun a (_, _, pt, _) -> a + List.length pt.pt_cil_fn_pairs) 0 prepared));
          ("functions", `List (List.concat_map (fun (_, _, pt, _) -> build_fn_verdicts pt) prepared));
          ("certified_eva_enabled", `Bool !cert_eva); ("certified_eva_functions", `Int certified_fn_count);
          ("certified_eva_results", `List cert_eva_results);
        ] @ err_fields)
      in
      emit_verdict verdict status_s
    with
    | Failure msg when String.starts_with ~prefix:"parse_clight:" msg -> emit_parse_error "multi_tu" msg
    | Failure msg when String.starts_with ~prefix:"validate_glue:" msg -> emit_glue_error "multi_tu" msg
    | JU.Type_error (msg, _) -> emit_glue_error "multi_tu" ("validate_glue: json type error: " ^ msg)
    | Yojson.Json_error msg -> emit_glue_error "multi_tu" ("validate_glue: malformed json: " ^ msg)
  end else begin
    if !cil_path = "" || !clight_path = "" then (prerr_endline "Usage: cil_clight_validator --cil <cil.json> --clight <file.light.c> [--target x86_64-linux] [--compile-only] [--cert-eva] [--out verdict.json]"; exit 2);
    try
      let cil_json = J.from_file !cil_path in
      let clightgen_v = if !clightgen_v_path = "" then None else Some (read_all !clightgen_v_path) in
      let pt = prepare_tu ?clightgen_v tbl target_cfg ptr64 char_signed cil_json (read_all !clight_path) in
      let md_res = api_check_machdep pt.pt_cil_md target_cfg in
      let comp_res =
        match api_check_composite_env pt.pt_cil_comps pt.pt_cl_comps_aligned with
        | VErr _ as e -> e
        | VOk () -> api_check_composite_env_bf pt.pt_cil_bf_comps pt.pt_cl_bf_comps_aligned
      in
      let prog_res =
        match pt.pt_hazard_opt with
        | Some hz -> api_validate_expr [] hz (KEConstInt (z 0, BTint (BI32, BSigned, false)))
        | None ->
          match api_validate_program_tierd (List.map ss_id pt.pt_exports)
                  pt.pt_cil_bf_comps pt.pt_cl_bf_comps_aligned
                  pt.pt_cil_va_sigs pt.pt_cl_va_sigs_aligned
                  pt.pt_cil_prog pt.pt_cl_prog with
          | VErr _ as e -> e
          | VOk () ->
            if (not !compile_only) && pt.pt_cil_va_named <> [] then begin
              let file_cid = resolve_file_cid tbl pt.pt_cil_va_named in
              let va_specs, _ = vararg_specs_of_named ptr64 char_signed wchar_signed file_cid pt.pt_cil_va_named in
              let global_syms = bindings_of_hashtbl tbl.syms in
              match api_validate_vararg_extern_table_audited ptr64 char_signed wchar_signed file_cid global_syms va_specs with
              | VOk _ -> VOk ()
              | VErr err -> VErr err
            end else
              VOk ()
      in
      let cert_eva_results =
        if not !cert_eva then []
        else run_certified_eva_module tbl pt.pt_cil_md pt.pt_cil_comps pt.pt_cil_globals JU.(cil_json |> member "eva_invariants" |> to_list) pt.pt_cl_fn_map
      in
      let certified_fn_count = List.length (List.filter (fun j -> JU.(j |> member "status" |> to_string) = "certified") cert_eva_results) in
      let (status_s, err_fields) =
        match prog_res with
        | VOk () -> ("ok", [])
        | VErr err ->
          ("error", [
            ("error_kind", `String (error_name err));
            ("error_code", `Int (BigZ.to_int (api_error_code err)));
            ("error_detail", `Int (BigZ.to_int (api_error_detail err)));
          ])
      in
      let verdict =
        `Assoc ([
          ("status", `String status_s); ("mode", `String "single_tu"); ("target", `String !target);
          ("machdep_check", `String (match md_res with VOk () -> "ok" | VErr _ -> "error"));
          ("composite_env_check", `String (match comp_res with VOk () -> "ok" | VErr _ -> "error"));
          ("program_validation", `String status_s);
          ("composites_checked", `Int (List.length pt.pt_cil_bf_comps));
          ("globals_checked", `Int (List.length pt.pt_cil_globals));
          ("functions_checked", `Int (List.length pt.pt_cil_fn_pairs));
          ("functions", `List (build_fn_verdicts pt));
          ("certified_eva_enabled", `Bool !cert_eva); ("certified_eva_functions", `Int certified_fn_count);
          ("certified_eva_results", `List cert_eva_results);
        ] @ err_fields)
      in
      emit_verdict verdict status_s
    with
    | Failure msg when String.starts_with ~prefix:"parse_clight:" msg -> emit_parse_error "single_tu" msg
    | Failure msg when String.starts_with ~prefix:"validate_glue:" msg -> emit_glue_error "single_tu" msg
    | JU.Type_error (msg, _) -> emit_glue_error "single_tu" ("validate_glue: json type error: " ^ msg)
    | Yojson.Json_error msg -> emit_glue_error "single_tu" ("validate_glue: malformed json: " ^ msg)
  end
