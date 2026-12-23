(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(* $id$ *)

(** Some utilities *)

open Cil_types
module Ksa = Frama_c_verified_v6_cores.Kernel_stdlib_aux_core_rocq

(** [sizeof(char)] in bits *)
let sizeofchar () = Z.of_int (Cil.bitsSizeOf Cil_const.charType)

(** [sizeof(char* )] in bits *)
let sizeofpointer () =  Cil.bitsSizeOf (Machine.uintptr_type ())

(** 2^(8 * sizeof( void * )) *)
let max_byte_size () =
  Z.two_power_of_int (sizeofpointer())

(** 8 * 2^(8 * sizeof( void * )) *)
let max_bit_size () =
  Z.mul
    (sizeofchar())
    (max_byte_size ())

(** 2^(8 x sizeof( void * )) - 1 *)
let max_byte_address () = Z.pred (max_byte_size())

(** 8 * 2^(8 x sizeof( void * )) - 1 *)
let max_bit_address () = Z.pred (max_bit_size())

let warn_if_zero ty r =
  if r = 0 then
    Kernel.warning
      "size of '%a' is zero. Check target code or Frama-C -machdep option."
      Printer.pp_typ ty;
  r

let warn_if_void typ =
  match typ.tnode with
  | TVoid -> Kernel.warning ~current:true ~once:true "using size of 'void'"
  | _ -> ()

(* [sizeof ty] is the size of [ty] in bits; it may return [`Top]. *)
let sizeof typ =
  warn_if_void typ;
  try Z_or_top.of_int (Cil.bitsSizeOf typ)
  with Cil.SizeOfError _ -> Z_or_top.top

(* [osizeof ty] is the size of [ty] in bytes; it may return [`Top]. *)
let osizeof typ =
  warn_if_void typ;
  try Z_or_top.of_int (warn_if_zero typ (Cil.bitsSizeOf typ) / 8)
  with Cil.SizeOfError _ -> Z_or_top.top

exception Neither_Int_Nor_Enum_Nor_Pointer

(** May raise [Neither_Int_Nor_Enum_Nor_Pointer] if the sign of the type is not
    meaningful. [true] means that the type is signed. *)
let is_signed_int_enum_pointer ty =
  match Ast_types.C.unroll_node ty with
  | TInt k | TEnum {ekind=k} -> Cil.isSigned k
  | TPtr _ -> false
  | TFloat _ | TFun _ | TBuiltin_va_list
  | TVoid | TArray _ | TComp _
  | TNamed _  -> raise Neither_Int_Nor_Enum_Nor_Pointer

(** Returns the sign of type of the [lval]. [true] means that the type is
    signed. *)
let signof_typeof_lval lv =
  let typ = Cil.typeOfLval lv in
  is_signed_int_enum_pointer typ

(** Returns the size of a the type of the variable in bits. *)
let sizeof_vid v = sizeof v.vtype

(** Returns the size of a the type of the variable in bits. *)
let sizeof_lval lv =
  let typ = Cil.typeOfLval lv in
  let typ = Ast_types.C.unroll typ in
  if Ast_types.C.is_integral typ then (* We might be a bitfield *)
    let rec get_size off =
      match off with
      | NoOffset | Index (_,NoOffset) -> sizeof typ
      | Field (f,NoOffset) ->
        (match f.fbitfield with
         | None -> sizeof typ
         | Some i -> Z_or_top.of_int i)
      | Field (_,f) | Index(_,f) -> get_size f
    in get_size (snd lv)

  else sizeof typ

(** Returns the size of the type pointed by a pointer type in bits.
    Never call it on a non pointer type. *)
let sizeof_pointed typ =
  match Ast_types.C.unroll_node typ with
  | TPtr typ -> sizeof typ
  | TArray (typ,_) -> sizeof typ
  | _ ->
    Kernel.fatal "TYPE IS: %a (unrolled as %a)"
      Printer.pp_typ typ
      Printer.pp_typ (Ast_types.C.unroll typ)

(** Returns the size of the type pointed by a pointer type in bytes.
    Never call it on a non pointer type. *)
let osizeof_pointed typ =
  match Ast_types.C.unroll_node typ with
  | TPtr typ -> osizeof typ
  | TArray (typ,_) -> osizeof typ
  | _ ->
    assert false (*
        Format.printf "TYPE IS: %a\n" Printer.pp_typ typ;
        Z_or_top.top*)

(** Returns the size of the type pointed by a pointer type of the [lval] in
    bits. Never call it on a non pointer type [lval]. *)
let sizeof_pointed_lval lv = sizeof_pointed (Cil.typeOfLval lv)



(* -------------------------------------------------------------------------- *)
(* --- Pretty Printing                                                    --- *)
(* -------------------------------------------------------------------------- *)

type types =
  | NoneYet
  | SomeType of typ
  | Mixed

let update_types types t = match types with
  | NoneYet -> SomeType t
  | Mixed -> Mixed
  | SomeType t' -> if Cil_datatype.Typ.equal t t' then types else Mixed

type ppenv = {
  fmt : Format.formatter ;
  use_align : bool ;
  rh_size : Z.t ;
  mutable misaligned : bool ;
  mutable types: types ;
}
type bfinfo = Other | Bitfield of int64
type fieldpart =
  | NamedField of string * bfinfo * typ * Z.t * Z.t * Z.t
  (* name, parameters to pretty_bits_internal for the field *)
  | RawField of char * Z.t * Z.t
  (* parameters for raw_bits of the raw field *)

type arraypart =
  | ArrayPart of Z.t * Z.t * typ * Z.t * Z.t * Z.t
  (* start index, stop index, typ of element , align , start, stop *)

let rec pretty_bits_internal env bfinfo typ ~align ~start ~stop =
  assert ( Z.leq Z.zero align
           && Z.lt align env.rh_size);
  assert (if (Z.lt start Z.zero
              || Z.lt stop Z.minus_one) then
            (Format.printf "start: %a stop: %a@."
               Z.pretty start
               Z.pretty stop;
             false) else true);
  let update_types typ = env.types <- update_types env.types typ in

  let req_size = Z.length start stop in
  (*    Format.printf "align:%Ld size: %Ld start:%Ld stop:%Ld req_size:%Ld@\n"
        align size start stop req_size;*)
  let raw_bits c start stop =
    let cond =
      env.use_align
      && ((not (Z.equal (Z.erem start env.rh_size) align))
          || (not (Z.equal req_size env.rh_size)))
    in
    Format.fprintf env.fmt "[%s%t]%s"
      (if Kernel.debug_atleast 1 then String.make 1 c else "")
      (fun fmt ->
         if Z.equal stop (max_bit_address ()) then
           Format.fprintf fmt "bits %a to .." Z.pretty start
         else
           Format.fprintf fmt "bits %a to %a"
             Z.pretty start
             Z.pretty stop
      )
      (if cond then (env.misaligned <- true ; "#") else "")
  in
  assert (if (Z.lt req_size Z.zero
              || Z.lt start Z.zero
              || Z.lt stop Z.minus_one) then
            (Format.printf "req_s: %a start: %a stop: %a@."
               Z.pretty req_size
               Z.pretty start
               Z.pretty stop;
             false) else true);
  let typ = Ast_types.C.unroll typ in
  match typ.tnode with
  | TInt _ | TPtr _ | TEnum _  | TFloat _
  | TVoid | TBuiltin_va_list | TNamed _ | TFun (_, _, _) ->
    let size =
      match bfinfo with
      | Other -> begin
          try Z.of_int (Cil.bitsSizeOf typ)
          with Cil.SizeOfError _ -> Z.zero
        end
      | Bitfield i -> Z.of_int64 i
    in
    (if Z.is_zero start
     && Z.equal size req_size then
       (* pretty print a full offset *)
       (if not env.use_align ||
           (Z.equal start align && Z.equal env.rh_size size)
        then update_types typ
        else (env.types <- Mixed;
              env.misaligned <- true ;
              Format.pp_print_char env.fmt '#'))
     else (
       env.types <- Mixed;
       raw_bits 'b' start stop)
    )

  | TComp compinfo ->
    let size = Z.of_int (try Cil.bitsSizeOf typ
                         with Cil.SizeOfError _ -> 0)
    in
    if (not env.use_align) && Z.compare req_size size = 0
    then
      update_types typ (* do not print sub-fields if the size is exactly
                          the right one and the alignment is not important *)
    else begin
      try
        let full_fields_to_print = List.fold_left
            (fun acc field ->
               let start_o,width_o = Cil.fieldBitsOffset field in
               let start_o,width_o =
                 Z.of_int start_o, Z.of_int width_o
               in

               let new_start =
                 if compinfo.cstruct then
                   Z.max Z.zero (Z.sub start start_o)
                 else start
               in
               let new_stop =
                 if compinfo.cstruct then
                   Z.min
                     (Z.sub stop start_o)
                     (Z.pred width_o)
                 else stop
               in
               if Z.leq new_start new_stop then
                 let new_bfinfo = match field.fbitfield with
                   | None -> Other
                   | Some i -> Bitfield (Int64.of_int i)
                 in
                 let new_align =
                   Z.erem (Z.sub align start_o) env.rh_size
                 in
                 let name = Format.asprintf "%a" Printer.pp_field field in
                 NamedField( name ,
                             new_bfinfo , field.ftype ,
                             new_align , new_start , new_stop ) :: acc
               else
                 acc)
            []
            (Option.value ~default:[] compinfo.cfields)
        in
        (* find non covered intervals in structs *)
        let non_covered,succ_last =
          if compinfo.cstruct then
            List.fold_left
              (fun ((s,last_field_offset) as acc) field ->
                 let current_offset = Field (field,NoOffset) in
                 let start_o,width_o = Cil.bitsOffset typ current_offset in
                 let start_o,width_o =
                   Z.of_int start_o, Z.of_int width_o
                 in
                 let succ_stop_o = Z.add start_o width_o in
                 if Z.gt start_o stop then acc
                 else if Z.leq succ_stop_o start then acc
                 else if Z.gt start_o last_field_offset then
                   (* found a hole *)
                   (RawField('c', last_field_offset,Z.pred start_o)::s,
                    succ_stop_o)
                 else
                   (s,succ_stop_o)
              )
              (full_fields_to_print,start)
              (Option.value ~default:[] compinfo.cfields)
          else full_fields_to_print, Z.zero
        in
        let overflowing =
          if compinfo.cstruct && Z.leq succ_last stop
          then RawField('o',Z.max start succ_last,stop)::non_covered
          else non_covered
        in
        let pretty_one_field = function
          | NamedField(name,bf,ftyp,align,start,stop) ->
            Format.fprintf env.fmt ".%s" name ;
            pretty_bits_internal env bf ftyp ~align ~start ~stop
          | RawField(c,start,stop) ->
            env.types <- Mixed;
            Format.pp_print_char env.fmt '.' ;
            raw_bits c start stop
        in
        let rec pretty_all_fields = function
          | [] -> ()
          | [f] -> pretty_one_field f
          | f::fs ->
            pretty_all_fields fs ;
            Format.pp_print_string env.fmt "; ";
            pretty_one_field f ;
        in
        match overflowing with
        | [] -> Format.pp_print_string env.fmt "{}"
        | [f] -> pretty_one_field f
        | fs ->
          Format.pp_print_char env.fmt '{' ;
          pretty_all_fields fs ;
          Format.pp_print_char env.fmt '}'
      with Cil.SizeOfError _ ->
        raw_bits '?' start stop
    end

  | TArray (typ, _) ->
    let size =
      try Z.of_int (Cil.bitsSizeOf typ)
      with Cil.SizeOfError _ -> Z.zero
    in
    if Z.is_zero size then
      raw_bits 'z' start stop
    else
      let start_case,rem_start_size = Z.ediv_rem start size in
      let stop_case,rem_stop_size =  Z.ediv_rem stop size in
      if Z.equal start_case stop_case then (* part of one element *)
        let new_align =
          Z.erem
            (Z.sub align (Z.mul start_case size))
            env.rh_size
        in
        Format.fprintf env.fmt "[%a]" Z.pretty start_case;
        pretty_bits_internal env Other typ
          ~align:new_align
          ~start:rem_start_size
          ~stop:rem_stop_size
      else if Z.equal (Z.erem start env.rh_size) align
           && (Z.is_zero (Z.erem size env.rh_size))
      then
        let pred_size = Z.pred size in
        let start_full_case =
          if Z.is_zero rem_start_size then start_case
          else Z.succ start_case
        in
        let stop_full_case =
          if Z.equal rem_stop_size pred_size then stop_case
          else Z.pred stop_case
        in
        let first_part = if Z.is_zero rem_start_size
          then []
          else [ArrayPart(start_case,start_case,
                          typ,align,rem_start_size,pred_size)]
        in
        let middle_part =
          if Z.lt stop_full_case start_full_case
          then []
          else [ArrayPart(start_full_case,stop_full_case,
                          typ,align,Z.zero,pred_size)]
        in
        let last_part =
          if Z.equal rem_stop_size pred_size
          then []
          else [ArrayPart(stop_case,stop_case,
                          typ,align,Z.zero,rem_stop_size)]
        in
        let do_part = function
          | ArrayPart(start_index,stop_index,typ,align,start,stop) ->
            if Z.equal start_index stop_index then
              Format.fprintf env.fmt "[%a]"
                Z.pretty start_index
            else
              Format.fprintf env.fmt "[%a..%a]"
                Z.pretty start_index
                Z.pretty stop_index ;
            pretty_bits_internal env Other typ ~align ~start ~stop
        in
        let rec do_all_parts = function
          | [] -> ()
          | [p] -> do_part p
          | p::ps ->
            do_part p ;
            Format.pp_print_string env.fmt "; " ;
            do_all_parts ps
        in
        match first_part @ middle_part @ last_part with
        | [] -> Format.pp_print_string env.fmt "{}"
        | [p] -> do_part p
        | ps ->
          Format.pp_print_char env.fmt '{' ;
          do_all_parts ps ;
          Format.pp_print_char env.fmt '}' ;
      else (env.types <- Mixed;
            raw_bits 'a' start stop)


let pretty_bits typ ~use_align ~align ~rh_size ~start ~stop fmt =
  (* It is simpler to perform all computation using an absolute offset:
     Cil easily gives offset information in terms of offset since the start,
     but not easily the offset between two fields (with padding) *)
  let align =
    Z.erem (Abstract_interp.Rel.add_abs start align) rh_size
  in
  assert (Z.leq Z.zero align
          && Z.lt align rh_size);
  if Z.lt start Z.zero then
    (Format.fprintf fmt "[%sbits %a to %a]#(negative offsets)"
       (if Kernel.debug_atleast 1 then "?" else "")
       Z.pretty start Z.pretty stop;
     true, None)
  else
    let env = {
      fmt = fmt ;
      rh_size = rh_size ;
      use_align = use_align ;
      misaligned = false ;
      types = NoneYet ;
    } in
    pretty_bits_internal env Other typ ~align ~start ~stop ;
    env.misaligned,
    (match env.types with
     | Mixed | NoneYet -> None
     | SomeType t -> Some t)

(* -------------------------------------------------------------------------- *)
(* --- Mapping numeric offset -> symbolic one                             --- *)
(* -------------------------------------------------------------------------- *)

exception NoMatchingOffset

type offset_match =
  | MatchType of typ
  | MatchSize of Z.t
  | MatchFirst
  | MatchLast

(* Comparison of the shape of two types.  Attributes are completely ignored. *)
let rec type_compatible t1 t2 =
  match Ast_types.C.unroll_node t1, Ast_types.C.unroll_node t2 with
  | TVoid, TVoid -> true
  | TInt i1, TInt i2 -> i1 = i2
  | TFloat f1, TFloat f2 -> f1 = f2
  | TPtr t1, TPtr t2 -> type_compatible t1 t2
  | TArray (t1', s1), TArray (t2', s2) ->
    type_compatible t1' t2' &&
    (s1 == s2 || try Z.equal (Cil.lenOfArray64 s1) (Cil.lenOfArray64 s2)
     with Cil.LenOfArray _ -> false)
  | TFun (r1, a1, v1), TFun (r2, a2, v2) ->
    v1 = v2 && type_compatible r1 r2 &&
    (match a1, a2 with
     | None, _ | _, None -> true
     | Some l1, Some l2 ->
       try
         List.for_all2
           (fun (_, t1, _) (_, t2, _) -> type_compatible t1 t2) l1 l2
       with Invalid_argument _ -> false)
  | TNamed _, TNamed _ -> assert false
  | TComp c1, TComp c2 -> c1.ckey = c2.ckey
  | TEnum e1, TEnum e2 -> e1.ename = e2.ename
  | TBuiltin_va_list, TBuiltin_va_list -> true
  | (TVoid | TInt _ | TFloat _ | TPtr _ | TArray _ | TFun _ | TNamed _ |
     TComp _ | TEnum _ | TBuiltin_va_list), _ ->
    false

(* We have found a possible matching offset of type [typ] for [om], do we stop
   here? *)
let offset_matches om typ =
  match om with
  | MatchFirst -> true
  | MatchSize size -> Z.equal size (Z.of_int (Cil.bitsSizeOf typ))
  | MatchType typ' -> type_compatible typ typ'
  | MatchLast ->
    match Ast_types.C.unroll_node typ with
    | TArray _ | TComp _ -> false
    | _ -> true

(* Can we match [om] inside a cell of an array whose elements have size
   [size_elt] *)
let offset_match_cell om size_elt =
  match om with
  | MatchFirst | MatchLast -> true
  | MatchSize size -> Z.leq size size_elt
  | MatchType typ' -> Z.leq (Z.of_int (Cil.bitsSizeOf typ')) size_elt

let minus_one_expr = Cil.mone ~loc:Kernel.gen_loc

let ksa_find_comp_field_idx candidates offset =
  let ksa_descs = List.map (fun (_, (d, _)) -> d) candidates in
  let decode = function
    | None -> None
    | Some (Ksa.MField (fid, _)) | Some (Ksa.MFieldIndex (fid, _, _)) ->
      Some (Z.to_int fid)
  in
  decode (Ksa.api_ana_find_offset ksa_descs offset Z.one)

let ksa_check_bitfield_width desc offset req_sz =
  let scalar_desc =
    { desc with Ksa.bf_elem_bits = Z.zero; bf_array_len = Z.zero }
  in
  Option.fold ~none:false
    ~some:(function
      | Ksa.MField (fid, _) | Ksa.MFieldIndex (fid, _, _) ->
        Z.equal fid desc.Ksa.bf_id)
    (Ksa.api_ana_find_offset [scalar_desc] offset req_sz)

let rec find_offset typ ~offset om =
  (* Format.printf "Searching offset %a in %a, size %a@."
     Z.pretty offset
     Printer.pp_typ typ
     Z.pretty size; *)
  let loc = Kernel.gen_loc in
  if Z.is_zero offset && offset_matches om typ then
    NoOffset, typ
  else
    match Ast_types.C.unroll_node typ with
    | TArray (typ_elt, _) ->
      let size_elt = Z.of_int (Cil.bitsSizeOf typ_elt) in
      if Z.is_zero size_elt then
        begin
          (* array of elements of size 0 - trying to recompute the original
             offset in the case of multidimensional incomplete arrays is
             too complicated, to we just "normalize" everything to -1, which
             should be a noticeable visual indicator that the element size is 0.
             Since the sizeof each element is zero, any offset is valid anyway.
          *)
          let typ =
            Cil_const.mk_tarray typ_elt (Some minus_one_expr)
          in
          Index (minus_one_expr, NoOffset), typ
        end
      else
        let start = Z.ediv offset size_elt in
        let exp_start = Cil.kinteger64 ~loc start in
        let rem = Z.erem offset size_elt in
        if offset_match_cell om size_elt then
          (* [size] covers at most one cell; we continue in the relevant one *)
          let off, typ = find_offset typ_elt ~offset:rem om in
          Index (exp_start, off), typ
        else begin
          match om with
          | MatchFirst | MatchLast | MatchType _ -> raise NoMatchingOffset
          | MatchSize size ->
            if Z.is_zero rem
            && Z.is_zero (Z.erem size size_elt)
            then
              (* We cover more than one cell, but we are aligned. *)
              let nb = Z.ediv size size_elt in
              let exp_nb = Cil.kinteger64 ~loc nb in
              let typ =
                Cil_const.mk_tarray typ_elt (Some exp_nb)
              in
              Index (exp_start, NoOffset), typ
            else (* We match different parts of multiple cells: too imprecise. *)
              raise NoMatchingOffset
        end

    | TComp ci ->
      let req_size_of_om len_fi =
        match om with
        | MatchSize size -> Some size
        | MatchType typ' -> Some (Z.of_int (Cil.bitsSizeOf typ'))
        | MatchFirst | MatchLast -> Some len_fi
      in
      let fields = Option.value ~default:[] ci.cfields in
      let fields_arr = Array.of_list fields in
      let mk_desc_opt idx fi =
        try
          let off_fi, len_fi = Cil.bitsOffset typ (Field (fi, NoOffset)) in
          let off_fi, len_fi = Z.of_int off_fi, Z.of_int len_fi in
          let base_desc : Ksa.bit_field_desc =
            {
              Ksa.bf_id = Z.of_int idx;
              bf_off = off_fi;
              bf_width = len_fi;
              bf_typ_bits = Z.of_int (Cil.bitsSizeOf fi.ftype);
              bf_is_bitfield = Option.is_some fi.fbitfield;
              bf_volatile = Ast_types.C.is_volatile fi.ftype;
              bf_elem_bits = Z.one;
              bf_array_len = len_fi;
            }
          in
          Some (idx, (base_desc, len_fi))
        with Cil.SizeOfError _ | Cil.Not_representable -> None
      in
      let indexed_descs =
        List.filter_map (fun x -> x) (List.mapi mk_desc_opt fields)
      in
      let rec search_descs = function
        | [] -> raise NoMatchingOffset
        | candidates ->
          (* Route struct/union field interval lookup through verified
             Kernel_stdlib_aux_core_rocq.api_ana_find_offset (#392):
             rejects padding gaps (offset < bf_off) and out-of-range offsets. *)
          match ksa_find_comp_field_idx candidates offset with
          | None -> raise NoMatchingOffset
          | Some matched_idx ->
            let fi = fields_arr.(matched_idx) in
            let desc, len_fi = List.assoc matched_idx candidates in
            let rem = Z.sub offset desc.Ksa.bf_off in
            let rec drop_through = function
              | [] -> []
              | (i, _) :: rest when i = matched_idx -> rest
              | _ :: rest -> drop_through rest
            in
            try
              (* For bitfields, verify via api_ana_find_offset that the
                 requested access matches [fi]'s actual bit width (#392). *)
              (match fi.fbitfield, req_size_of_om len_fi with
               | Some _, Some req_sz ->
                 if not (ksa_check_bitfield_width desc offset req_sz) then
                   raise NoMatchingOffset
               | _ -> ());
              let off, ftyp = find_offset fi.ftype ~offset:rem om in
              Field (fi, off), ftyp
            with NoMatchingOffset when not ci.cstruct ->
              (* In the union case, retry remaining fields. *)
              search_descs (drop_through candidates)
      in
      search_descs indexed_descs

    | _ -> raise NoMatchingOffset

let find_offset typ ~offset om =
  try
    find_offset typ ~offset om
  with Cil.SizeOfError _ | Cil.Not_representable -> raise NoMatchingOffset
