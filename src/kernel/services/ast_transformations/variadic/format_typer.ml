(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Format_types
module Ksa = Frama_c_verified_v6_cores.Kernel_stdlib_aux_core_rocq

exception Type_not_found of string
exception Invalid_specifier

type arg_dir = [ `ArgIn
               | `ArgInArray of precision option (* for '%.*s' or '%.42s' *)
               | `ArgOut
               | `ArgOutArray ]

type typdef_finder = Logic_typing.type_namespace -> string -> Cil_types.typ


let get_typedef ?(find_typedef = Globals.Types.find_type) s =
  try
    find_typedef Logic_typing.Typedef s
  with Not_found ->
    raise (Type_not_found s)

let ksa_lm_of = function
  | None -> Ksa.LMNone
  | Some `hh -> Ksa.LMhh
  | Some `h -> Ksa.LMh
  | Some `l -> Ksa.LMl
  | Some `ll -> Ksa.LMll
  | Some `j -> Ksa.LMj
  | Some `z -> Ksa.LMz
  | Some `t -> Ksa.LMt
  | Some `L -> Ksa.LML

let ksa_int_conv_of = function
  | `d -> Ksa.SC_d
  | `i -> Ksa.SC_i
  | `u -> Ksa.SC_u
  | `o -> Ksa.SC_o
  | `x | `b -> Ksa.SC_x
  | `n -> Ksa.SC_n

let ksa_s_conv_of = function
  | `d -> Ksa.SC_d
  | `i -> Ksa.SC_i
  | `u -> Ksa.SC_u
  | `o -> Ksa.SC_o
  | `x | `b -> Ksa.SC_x
  | `f | `e | `g | `a | `f32 -> Ksa.SC_f
  | `f64 -> Ksa.SC_f64
  | `c -> Ksa.SC_c
  | `s -> Ksa.SC_s
  | `Brackets _ -> Ksa.SC_brackets []
  | `p -> Ksa.SC_p
  | `n -> Ksa.SC_n

let ksa_ikind_to_typ = function
  | Ksa.CIKBool -> Cil_const.mk_tint Cil_types.IBool
  | Ksa.CIKChar -> Cil_const.charType
  | Ksa.CIKSChar -> Cil_const.scharType
  | Ksa.CIKUChar -> Cil_const.ucharType
  | Ksa.CIKShort -> Cil_const.shortType
  | Ksa.CIKUShort -> Cil_const.ushortType
  | Ksa.CIKInt -> Cil_const.intType
  | Ksa.CIKUInt -> Cil_const.uintType
  | Ksa.CIKLong -> Cil_const.longType
  | Ksa.CIKULong -> Cil_const.ulongType
  | Ksa.CIKLongLong -> Cil_const.longLongType
  | Ksa.CIKULongLong -> Cil_const.ulongLongType
  | Ksa.CIKInt128 -> Cil_const.mk_tint Cil_types.IInt128
  | Ksa.CIKUInt128 -> Cil_const.mk_tint Cil_types.IUInt128

let signed_ikind = function
  | Cil_types.IUChar | IChar | ISChar | IBool -> Cil_types.ISChar
  | IUShort | IShort -> Cil_types.IShort
  | IUInt | IInt -> Cil_types.IInt
  | IULong | ILong -> Cil_types.ILong
  | IULongLong | ILongLong -> Cil_types.ILongLong
  | IUInt128 | IInt128 -> Cil_types.IInt128

let unsigned_ikind = function
  | Cil_types.IUChar | IChar | ISChar | IBool -> Cil_types.IUChar
  | IUShort | IShort -> Cil_types.IUShort
  | IUInt | IInt -> Cil_types.IUInt
  | IULong | ILong -> Cil_types.IULong
  | IULongLong | ILongLong -> Cil_types.IULongLong
  | IUInt128 | IInt128 -> Cil_types.IUInt128

let signed_size_t ?find_typedef () =
  try get_typedef ?find_typedef "ssize_t"
  with Type_not_found _ ->
    let sz_t = get_typedef ?find_typedef "size_t" in
    match Ast_types.C.unroll_node sz_t with
    | Cil_types.TInt ik -> Cil_const.mk_tint (signed_ikind ik)
    | _ -> sz_t

let unsigned_ptrdiff_t ?find_typedef () =
  let pt = get_typedef ?find_typedef "ptrdiff_t" in
  match Ast_types.C.unroll_node pt with
  | Cil_types.TInt ik -> Cil_const.mk_tint (unsigned_ikind ik)
  | _ -> pt

let ksa_ikind_is_signed = function
  | Ksa.CIKSChar | Ksa.CIKShort | Ksa.CIKInt
  | Ksa.CIKLong | Ksa.CIKLongLong | Ksa.CIKInt128 -> true
  | Ksa.CIKBool | Ksa.CIKChar | Ksa.CIKUChar | Ksa.CIKUShort
  | Ksa.CIKUInt | Ksa.CIKULong | Ksa.CIKULongLong | Ksa.CIKUInt128 -> false

let ksa_var_type_int_lm lm conv =
  Ksa.api_var_type_int_lm lm conv

let type_int_specifier ?find_typedef lm conv =
  match ksa_var_type_int_lm (ksa_lm_of lm) (ksa_int_conv_of conv) with
  | None -> raise Invalid_specifier
  | Some ik ->
    let is_signed = ksa_ikind_is_signed ik in
    match lm with
    | Some `j ->
      get_typedef ?find_typedef (if is_signed then "intmax_t" else "uintmax_t")
    | Some `z ->
      if is_signed then signed_size_t ?find_typedef ()
      else get_typedef ?find_typedef "size_t"
    | Some `t ->
      if is_signed then get_typedef ?find_typedef "ptrdiff_t"
      else unsigned_ptrdiff_t ?find_typedef ()
    | _ -> ksa_ikind_to_typ ik

let ptr = Cil_const.mk_tptr

let type_f_specifier ?find_typedef spec =
  match spec.f_conversion_specifier, spec.f_length_modifier with
  | (#integer_specifier as c), lm -> type_int_specifier ?find_typedef lm c
  | `f32, None -> Cil_const.mk_tfloat Cil_types.FFloat32
  | `f64, None -> Cil_const.mk_tfloat Cil_types.FFloat64
  | #float_specifier, None    -> Cil_const.doubleType
  | #float_specifier, Some `l -> Cil_const.doubleType
  | #float_specifier, Some `L -> Cil_const.longDoubleType
  | `c, None    -> Cil_const.intType
  | `c, Some `l -> get_typedef ?find_typedef "wint_t"
  | `s, None    -> Cil_const.charPtrType
  | `s, Some `l -> ptr (get_typedef ?find_typedef "wchar_t")
  | `p, None    -> Cil_const.voidPtrType
  | `n, lm -> ptr (type_int_specifier ?find_typedef lm `n)
  | _, _ -> raise Invalid_specifier

let type_s_specifier ?find_typedef spec =
  match spec.s_conversion_specifier, spec.s_length_modifier with
  | (#integer_specifier as c), lm -> ptr (type_int_specifier ?find_typedef lm c)
  | `f32, None -> ptr (Cil_const.mk_tfloat Cil_types.FFloat32)
  | `f64, None -> ptr (Cil_const.mk_tfloat Cil_types.FFloat64)
  | #float_specifier, None    -> ptr (Cil_const.floatType)
  | #float_specifier, Some `l -> ptr (Cil_const.doubleType)
  | #float_specifier, Some `L -> ptr (Cil_const.longDoubleType)
  | (`c | `s | `Brackets _), None    -> Cil_const.charPtrType
  | (`c | `s | `Brackets _), Some `l -> ptr (get_typedef ?find_typedef "wchar_t")
  | `p, None    -> ptr (Cil_const.voidPtrType)
  | `n, lm -> ptr (type_int_specifier ?find_typedef lm `n)
  | _, _ -> raise Invalid_specifier


let type_f_format ?find_typedef format =
  let r = ref [] in
  let add_types spec =
    match spec with
    | Char _ -> ()
    | Specification s ->
      if s.f_field_width = Some `FWStar then
        r := (Cil_const.intType, `ArgIn) :: !r;
      if s.f_precision = Some PStar then
        r := (Cil_const.intType, `ArgIn) :: !r;
      let dir = match s.f_conversion_specifier with
        | `s -> `ArgInArray s.f_precision
        | `n -> `ArgOut
        | _ ->  `ArgIn
      in
      r := (type_f_specifier ?find_typedef s, dir) :: !r;
  in
  List.iter add_types format;
  List.rev !r

let ksa_var_scanf_arg_dir spec =
  Ksa.api_var_scanf_arg_dir spec

let type_s_format ?find_typedef format =
  let r = ref [] in
  let add_types spec =
    match spec with
    | Char _ -> ()
    | Specification s ->
      let ksa_spec : Ksa.scanf_spec =
        {
          Ksa.ss_suppress = s.s_assignment_suppression;
          Ksa.ss_width =
            (match s.s_field_width with
             | Some (`FWInt w) -> Some (Z.of_int w)
             | None -> None);
          Ksa.ss_lm = ksa_lm_of s.s_length_modifier;
          Ksa.ss_conv = ksa_s_conv_of s.s_conversion_specifier;
        }
      in
      let dir =
        match ksa_var_scanf_arg_dir ksa_spec with
        | Ksa.ArgOutArray -> `ArgOutArray
        | _ -> `ArgOut
      in
      if not s.s_assignment_suppression then
        r := (type_s_specifier ?find_typedef s, dir) :: !r;
  in
  List.iter add_types format;
  List.rev !r


let type_format ?find_typedef = function
  | FFormat f -> type_f_format ?find_typedef f
  | SFormat s -> type_s_format ?find_typedef s
