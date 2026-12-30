(******************************************************************************)
(*                                                                            *)
(*  SPDX-License-Identifier LGPL-2.1                                          *)
(*  Copyright (C)                                                             *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)      *)
(*  INRIA (Institut National de Recherche en Informatique et en Automatique)  *)
(*                                                                            *)
(******************************************************************************)

open Logic_const
open Cil_types

exception Not_well_formed of Fileloc.t * string
exception Unknown_ext

let opposite_relation = function
  | Rgt -> Rle
  | Rlt -> Rge
  | Rle -> Rgt
  | Rge -> Rlt
  | Req -> Rneq
  | Rneq -> Req

let symmetric_relation = function
  | Rgt -> Rlt
  | Rlt -> Rgt
  | Rle -> Rge
  | Rge -> Rle
  | Req -> Req
  | Rneq -> Rneq

let relation_to_binop = function
  | Rlt -> Lt
  | Rgt -> Gt
  | Rle -> Le
  | Rge -> Ge
  | Req -> Eq
  | Rneq -> Ne

let is_compatible_ltype t1 t2 =
  Cil_datatype.Logic_type.equal t1 t2 ||
  (match Ast_types.Acsl.unroll_ltdef t1, Ast_types.Acsl.unroll_ltdef t2 with
   | Ctype t1, Ctype t2 ->
     let open Ast_types in
     if C.is_array t1 && C.is_array t2 then
       C.is_void @@ C.array_element t2
     else false
   | _ -> false)

let is_instance_of vars t1 t2 =
  let rec aux map t1 t2 =
    if is_compatible_ltype t1 t2 then true, map else begin
      match (Ast_types.Acsl.unroll t1, Ast_types.Acsl.unroll t2) with
      | _, Lvar s when List.mem s vars ->
        if Datatype.String.Map.mem s map then
          is_compatible_ltype t1 (Datatype.String.Map.find s map),
          map
        else
          true, Datatype.String.Map.add s t1 map
      | Ltype(ty1,prms1), Ltype(ty2,prms2) ->
        if Cil_datatype.Logic_type_info.equal ty1 ty2 then
          aux_list map prms1 prms2
        else false, map
      | Larrow(args1,rt1), Larrow(args2,rt2) ->
        let flag,map as res = aux map rt1 rt2 in
        if flag then aux_list map args1 args2 else res
      | Ctype t1, Ctype t2 ->
        Cil_datatype.Typ.equal
          (Cil.typeDeepDropAllAttributes t1)
          (Cil.typeDeepDropAllAttributes t2),
        map
      | (Lvar _ | Ctype _ | Lboolean | Linteger | Lreal | Ltype _ | Larrow _), _ ->
        Cil_datatype.Logic_type.equal t1 t2, map
    end
  and aux_list map l1 l2 =
    match l1, l2 with
    | [], [] -> true, map
    | [], _ | _, [] -> false, map
    | t1 :: tl1, t2 :: tl2 ->
      let flag, map as res = aux map t1 t2 in
      if flag then aux_list map tl1 tl2 else res
  in fst (aux Datatype.String.Map.empty t1 t2)

(* ************************************************************************* *)
(** {1 From C to logic}*)
(* ************************************************************************* *)

let plain_array_to_ptr ty =
  let open Current_loc.Operators in
  match Ast_types.Acsl.unroll ty with
  | Ctype({ tnode = TArray(ty,lo); tattr } as tarr) ->
    let length_attr =
      match lo with
      | None -> []
      | Some e ->
        let<> UpdatedCurrentLoc = e.eloc in
        try
          let len = Cil.bitsSizeOf tarr in
          let len =
            if Cil.bitsSizeOf ty == 0 then 0
            else try len / (Cil.bitsSizeOf ty)
              with Cil.SizeOfError _ ->
                Kernel.fatal
                  "Inconsistent information: I know the length of \
                   array type %a, but not of its elements."
                  !Cil.pp_typ_ref tarr
          in
          (* Normally, overflow is checked in bitsSizeOf itself *)
          let la = AInt (Z.of_int len) in
          [ ("arraylen",[la]) ]
        with Cil.SizeOfError _ ->
          Kernel.warning ~current:true
            "Cannot represent length of array as an attribute";
          []
    in
    let tattr = Ast_attributes.add_list length_attr tattr in
    Ctype (Cil_const.mk_tptr ~tattr ty)
  | ty -> ty

let array_to_ptr = Ast_types.Acsl.plain_or_set plain_array_to_ptr

let coerce_type typ =
  let ty = Ast_types.C.unroll typ in
  if Ast_types.C.is_integral ty then Linteger
  else if Ast_types.C.is_float ty then Lreal
  else Ctype typ

let translate_old_label s p =
  let get_label () =
    match s.labels with
    | [] ->
      s.labels <-
        [Label (Printf.sprintf "__sid_%d_label" s.sid,
                Cil_datatype.Stmt.loc s,false)]
    | _ -> ()
  in
  let make_new_at_predicate p =
    get_label();
    let res = pat (p, (StmtLabel (ref s)))
    in res.pred_content
  in
  let make_new_at_term t =
    get_label ();
    let res = tat (t, (StmtLabel (ref s))) in
    res.term_node
  in
  let vis = object
    inherit Cil.nopCilVisitor
    method! vpredicate_node = function
      | Pat(p,lab) when lab = Logic_const.old_label ->
        Cil.ChangeDoChildrenPost(make_new_at_predicate p, fun x -> x)
      | _ -> Cil.DoChildren
    method! vterm_node = function
      | Tat(t,lab) when lab = Logic_const.old_label ->
        Cil.ChangeDoChildrenPost(make_new_at_term t, fun x->x)
      | _ -> Cil.DoChildren
  end
  in Cil.visitCilPredicate vis p

let rec is_C_array t =
  let is_C_array_lhost = function
      TVar { lv_origin = Some _ } -> true
    (* \result always refer to a C value *)
    | TResult _ -> true
    (* dereference implies an access to a C value. *)
    | TMem _ -> true
    | TVar _ -> false
  in
  (* TUpdate gives back a logic array, TStartOf has pointer type anyway,
     other constructors are never arrays. *)
  let is_C = function
    | TStartOf (lh,_) -> is_C_array_lhost lh
    | TLval(lh,_) -> is_C_array_lhost lh
    | Tif(_,t1,t2) -> is_C_array t1 && is_C_array t2
    | Tlet (_,t) -> is_C_array t
    | _ -> false
  in
  Ast_types.Acsl.is_array t.term_type && is_C t.term_node

(** do not use it on something which is not a C array *)
let rec mk_logic_StartOf t =
  let my_type = array_to_ptr t.term_type in
  match t.term_node with
    TLval s -> { t with term_node = TStartOf s; term_type = my_type }
  | Tif(c,t1,t2) ->
    { t with
      term_node = Tif(c,mk_logic_StartOf t1, mk_logic_StartOf t2);
      term_type = my_type
    }
  | Tlet (body,t) ->
    { t with term_node = Tlet(body, mk_logic_StartOf t);
             term_type = my_type }
  | _ -> Kernel.fatal "mk_logic_StartOf given a non-C-array term"

(* Make an AddrOf. Given an lval of type T will give back an expression of
 * type ptr(T)  *)
let mk_logic_AddrOf ?(loc=Kernel.gen_loc) lval typ =
  let lift_set typ =
    Ast_types.Acsl.transform_element
      (fun typ -> Ctype (Cil_const.mk_tptr (Ast_types.Acsl.get_ctype typ))) typ
  in
  match lval with
  | TMem e, TNoOffset -> Logic_const.term ~loc e.term_node e.term_type
  | b, TIndex(z, TNoOffset) when Cil.isLogicZero z ->
    Logic_const.term ~loc (TStartOf (b, TNoOffset)) (lift_set typ)
  | _ ->
    Logic_const.term ~loc (TAddrOf lval) (lift_set typ)

let is_C_array_or_ptr t =
  Ast_types.Acsl.is_ptr t.term_type || is_C_array t

let mk_logic_pointer_or_StartOf t =
  if is_C_array_or_ptr t then
    if is_C_array t then mk_logic_StartOf t else t
  else
    Kernel.fatal ~loc:t.term_loc
      "%a is neither a pointer nor a C array" !Cil.pp_term_ref t

(* Does the same kind of optimization than [Cil.mkCastT] for [Ctype]. *)
let mk_cast ?loc ?(force=false) newt t =
  let newt' = Ast_types.C.remove_attributes_for_logic_type newt in
  let target = Ast_types.Acsl.set_lifting ~source:(Ctype newt) ~lift:t.term_type in
  if is_compatible_ltype t.term_type target then t
  else
    let rec unroll_cast e = match e.term_node with
      | TCast(false, Ctype oldt,e)
        when Ast_types.C.(is_ptr newt' && is_ptr oldt)
          || is_compatible_ltype
               (Ctype (Ast_types.C.remove_attributes_for_logic_type oldt))
               (Ctype newt')
        -> unroll_cast e
      | TCast(true,Linteger,e)
        when Ast_types.C.is_scalar newt'
        -> unroll_cast e
      | TCast(true,Lreal,e)
        when Ast_types.C.is_float newt'
        -> unroll_cast e
      | _ -> e
    in
    let tres = if force then t else unroll_cast t in
    let loc = match loc with None -> t.term_loc | Some loc -> loc in
    (* we keep newt as the cast target, as newt' might have unrolled typedefs
       in order to remove attributes, resulting in a less user-friendly type *)
    Logic_const.term ~loc (TCast (false, Ctype newt, tres)) target

(* -------------------------------------------------------------------------- *)
(* --- Constant Conversions                                               --- *)
(* -------------------------------------------------------------------------- *)

let real_of_float s f =
  { r_literal = s ; r_nearest = f ; r_upper = f ; r_lower = f }

let real_of_parsed s p =
  let r_nearest = Typed_float.(to_float p.nearest) in
  let r_upper = Typed_float.(to_float p.upper) in
  let r_lower = Typed_float.(to_float p.lower) in
  { r_literal = s ; r_nearest ; r_upper ; r_lower }

let constant_to_lconstant c = match c with
  | CInt64(i,_,s) -> Integer (i,s)
  | CChr s -> LChr s
  | CEnum e -> LEnum e
  | CReal (f,_,Some s) -> LReal (real_of_float s f)
  | CReal (f,fkind,None) ->
    let s = match fkind with
      | FFloat  | FFloat32 -> Format.sprintf "%.8ef" f
      | FDouble | FFloat64 | FLongDouble -> Format.sprintf "%.16ed" f
    in
    LReal (real_of_float s f)

let lconstant_to_constant c = match c with
  | Boolean b ->
    CInt64 ((if b then Z.one else Z.zero), IBool, None)
  | Integer (i,s) ->
    begin
      try
        CInt64(i,Cil.intKindForValue i false,s)
      with Cil.Not_representable ->
        Kernel.abort
          "Cannot represent logical integer in C: %a"
          Z.pretty i
    end
  | LStr _ | LWStr _ ->
    (* TODO: generate globals on the fly? *)
    Kernel.abort "ACSL (wide) string literals are not representable in C"
  | LChr s -> CChr s
  | LReal r -> CReal (r.r_nearest,FDouble,Some r.r_literal)
  | LEnum e -> CEnum e

let float_exact_suffixes = ["F"; "D"; "F32"; "F64"]
let string_has_suffix suffixes s =
  let supper = String.uppercase_ascii s in
  List.exists (fun suffix -> String.ends_with ~suffix supper) suffixes

let parse_float ?loc literal =
  (* If the string has suffix 'F', 'D', 'F32' or 'F64', then it represents a
     single or double constant and the nearest parsed float is exact.
     Otherwise, use the upper and lower float computed by [parse]. *)
  let is_nearest_exact = string_has_suffix float_exact_suffixes literal in
  let res = Typed_float.parse literal in
  let error s = Errorloc.abort_context "%s" s in
  let Parsed (format, p) = Result.value_or_else ~error res in
  let nearest = Typed_float.(to_float p.nearest) in
  let fkind = Typed_float.parsed_fkind format in
  let creal =
    if is_nearest_exact
    then real_of_float literal nearest
    else real_of_parsed literal p
  in
  let vreal = Logic_const.term ?loc (TConst(LReal creal)) Lreal in
  if is_nearest_exact then
    let ty = Cil_const.mk_tfloat fkind in
    Logic_const.term ?loc (TCast(false, Ctype ty,vreal)) (Ctype ty)
  else vreal

let mk_coerce ltyp t =
  Logic_const.term ~loc:t.term_loc (TCast (true, ltyp, t)) ltyp

(* Verified drop-in (AcslTyping_core, issue #236): convert a live logic_real
   and C float kind into Acsl_typing_core_rocq.lreal and decide cast stripping
   via Acsl_typing_core_rocq.api_numeric_coerce. *)
let rocq_q_of_finite_float (x : float) =
  let module AT = Frama_c_verified_non_eva_cores.Acsl_typing_core_rocq in
  let bits = Int64.bits_of_float x in
  let sign = Int64.shift_right_logical bits 63 <> 0L in
  let exp_bits =
    Int64.to_int (Int64.logand (Int64.shift_right_logical bits 52) 0x7ffL)
  in
  let frac_bits = Int64.logand bits 0xfffffffffffffL in
  let bf =
    if exp_bits = 0x7ff then
      if frac_bits = 0L then AT.B754_infinity0 sign
      else AT.B754_nan0 (sign, Z.of_int64 frac_bits)
    else if exp_bits = 0 then
      if frac_bits = 0L then AT.B754_zero0 sign
      else AT.B754_finite0 (sign, Z.of_int64 frac_bits, Z.of_int (-1074))
    else
      let mant = Z.of_int64 (Int64.logor frac_bits 0x10000000000000L) in
      AT.B754_finite0 (sign, mant, Z.of_int (exp_bits - 1075))
  in
  AT.q_of_double bf

let rocq_parse_literal_q (raw : string) =
  let module AT = Frama_c_verified_non_eva_cores.Acsl_typing_core_rocq in
  let s = String.trim raw in
  let len = String.length s in
  if len = 0 then None
  else
    let neg, start =
      match s.[0] with
      | '-' -> true, 1
      | '+' -> false, 1
      | _ -> false, 0
    in
    let strip_suffix str =
      let u = String.uppercase_ascii str in
      let drop n = String.sub str 0 (String.length str - n) in
      if String.ends_with ~suffix:"F32" u || String.ends_with ~suffix:"F64" u then drop 3
      else if String.ends_with ~suffix:"F" u || String.ends_with ~suffix:"D" u
              || String.ends_with ~suffix:"L" u then drop 1
      else str
    in
    let body = strip_suffix (String.sub s start (len - start)) in
    let blen = String.length body in
    let apply_sign (q : AT.q) : AT.q =
      if neg then { q with AT.qnum = Z.neg q.AT.qnum } else q
    in
    if blen >= 2 && body.[0] = '0' && (body.[1] = 'x' || body.[1] = 'X') then begin
      let rec find_p i =
        if i >= blen then None
        else if body.[i] = 'p' || body.[i] = 'P' then Some i
        else find_p (i + 1)
      in
      match find_p 2 with
      | None -> None
      | Some pi ->
        let mant_s = String.sub body 2 (pi - 2) in
        let exp_s = String.sub body (pi + 1) (blen - pi - 1) in
        match int_of_string_opt exp_s with
        | None -> None
        | Some exp_val ->
          let rec scan i seen_dot digits frac_digits acc =
            if i >= String.length mant_s then Some (digits, frac_digits, acc)
            else
              let ch = mant_s.[i] in
              if ch = '.' then
                if seen_dot then None
                else scan (i + 1) true digits frac_digits acc
              else
                let d =
                  if ch >= '0' && ch <= '9' then Char.code ch - Char.code '0'
                  else if ch >= 'a' && ch <= 'f' then 10 + Char.code ch - Char.code 'a'
                  else if ch >= 'A' && ch <= 'F' then 10 + Char.code ch - Char.code 'A'
                  else -1
                in
                if d < 0 then None
                else
                  let acc' = Z.add (Z.shift_left acc 4) (Z.of_int d) in
                  let frac' = if seen_dot then frac_digits + 1 else frac_digits in
                  scan (i + 1) seen_dot (digits + 1) frac' acc'
          in
          match scan 0 false 0 0 Z.zero with
          | None -> None
          | Some (0, _, _) -> None
          | Some (_, _, m) when Z.equal m Z.zero -> Some { AT.qnum = Z.zero; qden = Z.one }
          | Some (_, frac_digits, m) ->
            let bin_exp = exp_val - 4 * frac_digits in
            if abs bin_exp > 2000 then None
            else Some (AT.q_of_mant_exp neg m (Z.of_int bin_exp))
    end else begin
      let rec find_e i =
        if i >= blen then None
        else if body.[i] = 'e' || body.[i] = 'E' then Some i
        else find_e (i + 1)
      in
      let mant_s, exp_opt =
        match find_e 0 with
        | None -> body, Some 0
        | Some ei ->
          String.sub body 0 ei,
          int_of_string_opt (String.sub body (ei + 1) (blen - ei - 1))
      in
      match exp_opt with
      | None -> None
      | Some exp_val ->
        let rec scan i seen_dot digits frac_digits acc =
          if i >= String.length mant_s then Some (digits, frac_digits, acc)
          else
            let ch = mant_s.[i] in
            if ch = '.' then
              if seen_dot then None
              else scan (i + 1) true digits frac_digits acc
            else if ch >= '0' && ch <= '9' then
              let d = Char.code ch - Char.code '0' in
              let acc' = Z.add (Z.mul acc (Z.of_int 10)) (Z.of_int d) in
              let frac' = if seen_dot then frac_digits + 1 else frac_digits in
              scan (i + 1) seen_dot (digits + 1) frac' acc'
            else None
        in
        match scan 0 false 0 0 Z.zero with
        | None -> None
        | Some (0, _, _) -> None
        | Some (_, _, m) when Z.equal m Z.zero -> Some { AT.qnum = Z.zero; qden = Z.one }
        | Some (_, frac_digits, m) ->
          let dec_exp = exp_val - frac_digits in
          if abs dec_exp > 1100 then None
          else Some (apply_sign (AT.dec_value m (Z.of_int dec_exp)))
    end

let rocq_float_cast_strippable rfk ~r_suffixed ~r_lit ~r_lower ~r_nearest ~r_upper : bool =
  let module AT = Frama_c_verified_non_eva_cores.Acsl_typing_core_rocq in
  let lr : AT.lreal =
    { r_lit; r_suffixed; r_lower; r_nearest; r_upper; r_finite = true }
  in
  let is_real = function
    | AT.CTReal _ -> true
    | _ -> false
  in
  is_real (AT.api_numeric_coerce AT.ToReal (AT.CTCastF (rfk, lr)))

let rocq_can_strip_float_cast (fk : Cil_types.fkind) (r : Cil_types.logic_real) : bool =
  let module AT = Frama_c_verified_non_eva_cores.Acsl_typing_core_rocq in
  let rfk =
    match fk with
    | FFloat | FFloat32 -> AT.FFloat
    | FDouble | FFloat64 -> AT.FDouble
    | FLongDouble -> AT.FLongDouble
  in
  let is_single_suf = string_has_suffix ["F"; "F32"] r.r_literal in
  let is_double_suf = string_has_suffix ["D"; "F64"] r.r_literal in
  let is_single_fk = match fk with FFloat | FFloat32 -> true | _ -> false in
  let r_suffixed =
    (is_single_suf && is_single_fk) || (is_double_suf && not is_single_fk)
  in
  let r_near_f = Floating_point.round_if_single_precision fk r.r_nearest in
  let r_low_f = Floating_point.round_if_single_precision fk r.r_lower in
  let r_up_f = Floating_point.round_if_single_precision fk r.r_upper in
  let lit_q_opt =
    if is_single_suf || is_double_suf then rocq_q_of_finite_float r.r_nearest
    else rocq_parse_literal_q r.r_literal
  in
  match lit_q_opt,
        rocq_q_of_finite_float r_low_f,
        rocq_q_of_finite_float r_near_f,
        rocq_q_of_finite_float r_up_f with
  | Some r_lit, Some r_lower, Some r_nearest, Some r_upper ->
    rocq_float_cast_strippable rfk ~r_suffixed ~r_lit ~r_lower ~r_nearest ~r_upper
  | _ -> false

let rec numeric_coerce ltyp t =
  let oldt = Ast_types.Acsl.unroll t.term_type in
  match t.term_node with
  | TCast (true, lt,e) when Cil.no_op_coerce lt e ->
    (* coercion hidden by the printer, but still present *)
    numeric_coerce ltyp e
  | TConst(Integer _) when ltyp = Linteger
    -> { t with term_type = Linteger }
  | TConst(LReal r) when ltyp = Lreal ->
    (* Verified drop-in (AcslTyping_core, issue #236): delegate exactness
       check to Acsl_typing_core_rocq.api_numeric_coerce. *)
    (match oldt with
     | Ctype ty ->
       (match Ast_types.C.unroll_node ty with
        | TFloat fk ->
          if rocq_can_strip_float_cast fk r then { t with term_type = Lreal }
          else mk_coerce ltyp t
        | _ -> { t with term_type = Lreal })
     | _ -> { t with term_type = Lreal })
  | TCast (false, Ctype ty,e) ->
    begin match ltyp, Ast_types.C.unroll_node ty, e.term_node with
      | Linteger, TInt ik, TConst(Integer(v,_))
        when (match ik with
              | IBool ->
                Frama_c_verified_non_eva_cores.Acsl_typing_core_rocq.fits_in_int
                  Frama_c_verified_non_eva_cores.Acsl_typing_core_rocq.IBool v
              | _ -> Cil.fitsInInt ik v) ->
        { e with term_type = Linteger }
      | Lreal, TFloat fk, TConst(LReal r)
        when rocq_can_strip_float_cast fk r ->
        { e with term_type = Lreal }
      | Linteger, TInt ik, TConst(LEnum { eival }) ->
        ( match Cil.constFoldToInt eival with
          | Some i when Cil.fitsInInt ik i -> mk_coerce ltyp e
          | _ -> mk_coerce ltyp t )
      | _ -> mk_coerce ltyp t
    end
  | Trange(a,b) ->
    let ra = numeric_bound ltyp a in
    let rb = numeric_bound ltyp b in
    { t with term_node = Trange(ra,rb) ;
             term_type = Ast_types.Acsl.make_set ltyp }
  | Tunion ts ->
    { t with term_node = Tunion (List.map (numeric_coerce ltyp) ts) ;
             term_type = Ast_types.Acsl.make_set ltyp }
  | Tinter ts ->
    { t with term_node = Tinter (List.map (numeric_coerce ltyp) ts) ;
             term_type = Ast_types.Acsl.make_set ltyp }
  | Tcomprehension(t,qs,cond) ->
    { t with term_node = Tcomprehension (numeric_coerce ltyp t,qs,cond) ;
             term_type = Ast_types.Acsl.make_set ltyp }
  | _ ->
    let ltyp = Ast_types.Acsl.set_lifting ~source:ltyp ~lift:oldt in
    if Cil_datatype.Logic_type.equal oldt ltyp then t
    else mk_coerce ltyp t

and numeric_bound ltyp = function
  | None -> None
  | Some a -> Some (numeric_coerce ltyp a)

let substitution_list tprms args =
  let open Result.Operators in
  let subst = ref [] in
  let no_subst t1 t2 =
    Result.error
      (Format.asprintf
         "Cannot unify logic types %a and %a"
         Cil_datatype.Logic_type.pretty t1 Cil_datatype.Logic_type.pretty t2)
  in
  let check_equal t1 t2 =
    if not (Cil_datatype.Logic_type.equal t1 t2) then no_subst t1 t2 else Ok ()
  in
  let rec check_types (t1:logic_type) t2 =
    match Ast_types.Acsl.unroll t1, Ast_types.Acsl.unroll t2 with
    | Lvar v, _ ->
      (match List.assoc_opt v !subst with
       | Some t1 -> check_equal t1 t2
       | None -> subst := (v,t2) ::!subst; Ok ())
    (* Poor man's polymorphism on C types. *)
    | Ctype t1, Ctype t2
      when Ast_types.C.(is_array t1 && is_array t2 && is_void (array_element t1)) -> Ok ()
    | Ctype t1, Ctype t2
      when Ast_types.C.(is_void_ptr t1 && is_ptr t2) -> Ok ()

    | (Ctype _| Lboolean | Linteger | Lreal), _ ->
      check_equal t1 t2
    | Ltype (ti1,args1), Ltype(ti2,args2) ->
      if Cil_datatype.Logic_type_info.equal ti1 ti2 then
        List.fold_left2 check_type_lists (Ok()) args1 args2
      else no_subst t1 t2
    | Larrow (args1,rt1), Larrow(args2,rt2) ->
      if List.length args1 <> List.length args2 then
        no_subst t1 t2
      else begin
        let* () = List.fold_left2 check_type_lists (Ok()) args1 args2 in
        check_types rt1 rt2
      end
    | (Ltype _ | Larrow _), _ -> no_subst t1 t2
  and check_type_lists acc t1 t2 =
    let* () = acc in check_types t1 t2
  in
  let* () = List.fold_left2 check_type_lists (Ok()) tprms args in
  Ok !subst

let subst_app prms args =
  let tprms = List.map (fun v -> v.lv_type) prms in
  let targs = List.map (fun a -> a.term_type) args in
  substitution_list tprms targs

let subst_ctor tprms args =
  let targs = List.map (fun a -> a.term_type) args in
  substitution_list tprms targs

let substitution t1 t2 = substitution_list [t1] [t2]

let type_of_term_node =
  let open Result.Operators in
  function
  | TConst (Boolean _) -> Ok Lboolean
  | TConst (Integer (_, _)) -> Ok Linteger
  | TConst (LStr s) -> Ok (Ctype (Cil.typeOf_string_literal s))
  | TConst (LWStr l) -> Ok (Ctype (Cil.typeOf_wstring_literal l))
  | TConst (LChr _) -> Ok (Ctype (Cil_const.charType))
  | TConst (LReal _) -> Ok Lreal
  | TConst (LEnum ei) -> Ok (Ctype (Cil_const.mk_tint ei.eihost.ekind))
  | TLval lv -> Ok (Cil.typeOfTermLval lv)
  | TSizeOf _ | TSizeOfE _ | TAlignOf _ | TAlignOfE _ ->
    Ok Linteger
  | TUnOp (Neg, t) ->
    let ty = if Ast_types.Acsl.is_integral t.term_type then Linteger else Lreal in
    Ok (Ast_types.Acsl.set_lifting ~source:ty ~lift:t.term_type)
  | TUnOp (BNot, t) -> Ok (Ast_types.Acsl.set_lifting ~source:Linteger ~lift:t.term_type)
  | TUnOp (LNot, t) -> Ok (Ast_types.Acsl.set_lifting ~source:Lboolean ~lift:t.term_type)
  | TBinOp (PlusPI, t1, t2)| TBinOp (MinusPI, t1, t2)  ->
    Ok (Ast_types.Acsl.set_lifting ~source:t1.term_type ~lift:t2.term_type)
  | TBinOp (MinusPP, t1, t2) ->
    Ok Ast_types.Acsl.(set_lifting
                         ~source:(set_lifting ~source:Linteger ~lift:t1.term_type)
                         ~lift:t2.term_type)
  | TBinOp (PlusA, t1, t2) | TBinOp (MinusA, t1, t2)
  | TBinOp (Mult,t1,t2) | TBinOp (Div,t1,t2) | TBinOp (Mod,t1,t2) ->
    let open Ast_types.Acsl in
    let ty1 = t1.term_type and ty2 = t2.term_type in
    if plain_or_set is_plain_real_or_float ty1 || plain_or_set is_plain_real_or_float ty2
    then Ok (set_lifting ~source:(set_lifting ~source:Lreal ~lift:ty1) ~lift:ty2)
    else Ok (set_lifting ~source:(set_lifting ~source:Linteger ~lift:ty1) ~lift:ty2)
  | TBinOp (Shiftlt,t1,t2) | TBinOp (Shiftrt,t1,t2)
  | TBinOp (BAnd,t1,t2) | TBinOp (BXor,t1,t2) | TBinOp (BOr,t1,t2) ->
    Ok (Ast_types.Acsl.(set_lifting
                          ~source:(set_lifting ~source:Linteger ~lift:t1.term_type)
                          ~lift:t2.term_type))
  | TBinOp (Lt,t1,t2) | TBinOp (Gt,t1,t2) | TBinOp (Le,t1,t2)
  | TBinOp (Ge,t1,t2) | TBinOp (LAnd,t1,t2) | TBinOp (LOr,t1,t2) ->
    Ok (Ast_types.Acsl.(set_lifting
                          ~source:(set_lifting ~source:Lboolean ~lift:t1.term_type)
                          ~lift:t2.term_type))
  | TBinOp (Eq,_, _) | TBinOp (Ne, _, _) -> Ok Lboolean
  | TCast (_, ty, t) -> Ok (Ast_types.Acsl.set_lifting ~source:ty ~lift:t.term_type)
  | TAddrOf lv ->
    let open Ast_types.Acsl in
    let ty = Cil.typeOfTermLval lv in
    let plain_ptr = plain_or_set (fun l -> Ctype (Cil_const.mk_tptr (get_ctype l))) ty in
    Ok (set_lifting ~source:plain_ptr ~lift:ty)
  | TStartOf lv ->
    let open Ast_types.Acsl in
    let ty = Cil.typeOfTermLval lv in
    let plain_ptr =
      plain_or_set (fun l -> Ctype (Cil_const.mk_tptr (direct_array_element_ctype l))) ty
    in
    Ok (set_lifting ~source:plain_ptr ~lift:ty)
  | Tapp (li, _, args) ->
    let none =
      (Format.asprintf "%a is a predicate but is used as a logic function"
         Cil_datatype.Logic_info.pretty li)
    in
    let* rt = Option.to_result ~none li.l_type in
    let+ l = subst_app li.l_profile args in
    Ast_types.Acsl.instantiate l rt
  | Tlambda (quants,t) ->
    Ok (Larrow(List.map (fun v -> v.lv_type) quants, t.term_type))
  | TDataCons (ct, args) ->
    let lt = ct.ctor_type in
    let+ subst = subst_ctor ct.ctor_params args in
    Ast_types.Acsl.instantiate subst (Ltype(lt,List.map (fun s -> Lvar s) lt.lt_params))
  | Tif (_, t1, _) -> Ok t1.term_type
  | Tat (t, _) -> Ok t.term_type
  | Tbase_addr (_, _) -> Ok (Ctype Cil_const.voidPtrType)
  | Toffset (_, _) -> Ok Linteger
  | Tblock_length (_, _) -> Ok Linteger
  | Tnull -> Ok (Ctype Cil_const.voidPtrType)
  | TUpdate (t, _, _) -> Ok t.term_type
  | Ttypeof _ | Ttype _ -> Ok (Ltype(Logic_env.find_logic_type "typetag",[]))
  | Tempty_set | Tunion [] | Tinter [] ->
    Ok (Ast_types.Acsl.make_set (Lvar "__elem__"))
  | Tunion (x::_) | Tinter (x::_) ->
    Ok (
      if Ast_types.Acsl.(is_plain_set (unroll_ltdef x.term_type)) then x.term_type
      else Ast_types.Acsl.make_set x.term_type)
  | Tcomprehension (t, _, _) -> Ok (Ast_types.Acsl.make_set t.term_type)
  | Trange (_, _) -> Ok (Ast_types.Acsl.make_set Linteger)
  | Tlet (_, t) -> Ok (t.term_type)

(* Don't forget to keep is_zero_comparable
   and scalar_term_to_predicate in sync. *)

let is_zero_comparable t =
  match Ast_types.Acsl.unroll t.term_type with
  | Ctype { tnode = (TInt _ | TFloat _ | TPtr _  | TArray _ | TFun _ | TEnum _) } -> true
  | Ctype { tnode = (TVoid  | TNamed _ | TComp _ | TBuiltin_va_list) } -> false
  | Linteger | Lreal | Lboolean -> true
  | Ltype _ -> false
  | Lvar _ | Larrow _ -> false

let scalar_term_conversion conversion t =
  let loc = t.term_loc in
  let int_conversion t =
    conversion ~loc false t (Cil.lzero ~loc ()) in
  let real_conversion ?ltyp t =
    conversion ~loc false t (Logic_const.treal_zero ~loc ?ltyp ()) in
  let ptr_conversion t =
    conversion ~loc false t (Logic_const.term ~loc Tnull t.term_type) in
  let bool_conversion t =
    conversion ~loc true t (Logic_const.tboolean ~loc true) in
  match Ast_types.Acsl.unroll t.term_type with
  | Ctype { tnode = (TInt _ | TEnum _) } -> int_conversion t
  | Ctype { tnode = TFloat _ } as ltyp -> real_conversion ~ltyp t
  | Ctype { tnode = TPtr _ } -> ptr_conversion t
  | Ctype { tnode = TArray _ } -> ptr_conversion t
  (* Could be transformed to \true: an array is never \null *)
  | Ctype { tnode = TFun _ } -> ptr_conversion t
  (* decay as pointer *)
  | Linteger -> int_conversion t
  | Lreal -> real_conversion t
  | Lboolean -> bool_conversion t
  | Ltype _ | Lvar _ | Larrow _
  | Ctype { tnode = (TVoid | TNamed _ | TComp _ | TBuiltin_va_list) }
    -> Kernel.fatal
         "Cannot convert a term of type %a"
         !Cil.pp_logic_type_ref t.term_type

let scalar_term_to_predicate =
  let conversion ~loc is_eq t1 t2 =
    let op = if is_eq then Req else Rneq in prel ~loc (op, t1, t2) in
  scalar_term_conversion conversion

let scalar_term_to_boolean =
  let conversion ~loc is_eq t1 t2 =
    let op = if is_eq then Eq else Ne in
    term ~loc (TBinOp(op,t1,t2)) Lboolean
  in
  scalar_term_conversion conversion

(* -------------------------------------------------------------------------- *)
(* --- Expr Conversion                                                    --- *)
(* -------------------------------------------------------------------------- *)

let is_boolean_binop op =
  let open Cil_types in
  match op with
  | Lt | Gt | Le | Ge | Eq | Ne | LAnd | LOr -> true
  | PlusA | PlusPI | MinusA | MinusPI | MinusPP
  | Mult | Div | Mod | Shiftlt | Shiftrt | BAnd | BXor | BOr -> false

let float_builtin prefix fkind =
  let name = match fkind with
    | FFloat   -> Printf.sprintf "\\%s_float" prefix
    | FFloat32 -> Printf.sprintf "\\%s_float32" prefix
    | FFloat64 -> Printf.sprintf "\\%s_float64" prefix
    | FDouble  -> Printf.sprintf "\\%s_double" prefix
    | FLongDouble ->
      Kernel.not_yet_implemented ~current:true "Builtins for long double type"
  in match Logic_env.find_all_logic_functions name with
  | [ lf ] -> Some lf
  | _ -> Kernel.fatal "Missing or ambiguous builtin %S" name

let get_float_binop op typ =
  match Ast_types.C.unroll_node typ, op with
  | TFloat fkind, PlusA  -> float_builtin "add" fkind
  | TFloat fkind, MinusA -> float_builtin "sub" fkind
  | TFloat fkind, Mult   -> float_builtin "mul" fkind
  | TFloat fkind, Div    -> float_builtin "div" fkind
  | _ -> None

let get_float_unop op typ =
  match Ast_types.C.unroll_node typ, op with
  | TFloat fkind, Neg  -> float_builtin "neg" fkind
  | _ -> None

let is_boolean_exp e =
  match e.enode with
  | BinOp(op,_,_,_) -> is_boolean_binop op
  | UnOp(LNot,_,_) -> true
  | _ -> false

let get_bool_kind e =
  match Cil.isInteger e with
  | Some i ->
    if Z.(equal i zero) then `False else
    if Z.(equal i one) then `True else
      `Term
  | None -> if is_boolean_exp e then `Bool else `Term

let rec expr_to_term ?(coerce:[`Always|`Never|`Minimize_cast]=`Never) e =
  let loc = e.eloc in
  let typ = Cil.typeOf e in
  let node =
    match e.enode with
    | Const c -> TConst (constant_to_lconstant c)
    | StartOf lv -> TStartOf (lval_to_term_lval lv)
    | AddrOf lv -> TAddrOf (lval_to_term_lval lv)
    | BinOp (op, _, _, _) when is_boolean_binop op ->
      let p = expr_to_predicate e in
      Tif (p, Cil.lone ~loc (), Cil.lzero ~loc ())
    | BinOp (op, a, b, _) ->
      begin match get_float_binop op typ with
        | Some phi ->
          let va = expr_to_term ~coerce:`Never a in
          let vb = expr_to_term ~coerce:`Never b in
          Tapp(phi,[],[va;vb])
        | None ->
          let va = expr_to_term ~coerce:`Always a in
          let vb = expr_to_term ~coerce:`Always b in
          TBinOp(op,va,vb)
      end
    | UnOp (LNot, c, _) ->
      let p = expr_to_predicate c in
      Tif (p, Cil.lzero ~loc (), Cil.lone ~loc ())
    | UnOp(op, a, _) ->
      begin match get_float_unop op typ with
        | Some phi ->
          let va = expr_to_term ~coerce:`Never a in
          Tapp(phi,[],[va])
        | None ->
          let va = expr_to_term ~coerce:`Always a in
          TUnOp(op,va)
      end
    | SizeOf t -> TSizeOf t
    | SizeOfE e -> TSizeOf (Cil.typeOf e)
    | AlignOf (typ, `Standard) -> TAlignOf typ
    | AlignOfE (e, `Standard) -> TAlignOf (Cil.typeOf e)
    | AlignOf (_, `GCC) ->
      begin match Cil.constFoldToInt e with
        | Some value -> TConst (Integer (value, None))
        | None -> Kernel.fatal ""
      end
    | AlignOfE (_, `GCC) ->
      begin match Cil.constFoldToInt e with
        | Some value -> TConst (Integer (value, None))
        | None -> Kernel.fatal ""
      end
    | Lval lv -> TLval (lval_to_term_lval lv)
    | CastE (ty,e) ->
      let coerce =
        if Ast_types.C.is_integral (Cil.typeOf e) then `Minimize_cast else `Never
      in
      let t = mk_cast ~loc ty (expr_to_term ~coerce e) in
      t.term_node
  in
  let ltyp =
    match type_of_term_node node with
    | Ok typ -> typ
    | Error msg ->
      Kernel.fatal "Ill-formed term node %a: %s"
        Cil_types.pp_term_node node msg
  in
  let v = mk_cast ~loc typ @@
    Logic_const.term ~loc node ltyp
  in
  match coerce with
  | `Never -> v
  | `Always when Ast_types.C.is_arithmetic typ ->
    if Ast_types.C.is_integral typ then numeric_coerce Linteger v
    else numeric_coerce Lreal v
  | `Minimize_cast when Ast_types.C.is_arithmetic typ ->
    let v =
      if Ast_types.C.is_integral typ then numeric_coerce Linteger v
      else numeric_coerce Lreal v
    in
    (match v.term_node with TCast(true,_,v) -> v | _ -> v)
  | `Always | `Minimize_cast -> v

and lval_to_term_lval (host,offset) =
  host_to_term_lhost host, offset_to_term_offset offset

and host_to_term_lhost = function
  | Var s -> TVar (Cil.cvar_to_lvar s)
  | Mem e -> TMem (expr_to_term e)

and offset_to_term_offset = function
  | NoOffset -> TNoOffset
  | Field (fi,off) ->
    TField(fi,offset_to_term_offset off)
  | Index (e,off) ->
    (* no need to coerce the index, ACSL accepts any kind of int as index. *)
    TIndex (expr_to_term ~coerce:`Minimize_cast e,offset_to_term_offset off)

and expr_to_predicate e =
  let open Cil_types in
  let unnamed = Logic_const.unnamed ~loc:e.eloc in
  let pnot p = unnamed @@ Pnot p in
  let prel r a b =
    let va = expr_to_term ~coerce:`Always a in
    let vb = expr_to_term ~coerce:`Always b in
    unnamed @@ Prel(r,va,vb)
  in match e.enode with
  | BinOp(Lt, a, b, _) -> prel Rlt a b
  | BinOp(Le, a, b, _) -> prel Rle a b
  | BinOp(Gt, a, b, _) -> prel Rgt a b
  | BinOp(Ge, a, b, _) -> prel Rge a b
  | BinOp(Eq, a, b, _) ->
    begin
      match get_bool_kind a , get_bool_kind b with
      | `True , `Bool -> expr_to_predicate b
      | `Bool , `True -> expr_to_predicate a
      | `False , `Bool -> pnot @@ expr_to_predicate b
      | `Bool , `False -> pnot @@ expr_to_predicate a
      | _ -> prel Req a b
    end
  | BinOp(Ne, a, b, _) ->
    begin
      match get_bool_kind a , get_bool_kind b with
      | `False , `Bool -> expr_to_predicate b
      | `Bool , `False -> expr_to_predicate a
      | `True , `Bool -> pnot @@ expr_to_predicate b
      | `Bool , `True -> pnot @@ expr_to_predicate a
      | _ -> prel Rneq a b
    end
  | BinOp(LAnd, a, b, _) ->
    unnamed @@ Pand(expr_to_predicate a,expr_to_predicate b)
  | BinOp(LOr, a, b, _) ->
    unnamed @@ Por(expr_to_predicate a,expr_to_predicate b)
  | UnOp(LNot, a, _) ->
    pnot @@ expr_to_predicate a
  | _ ->
    let t = expr_to_term ~coerce:`Always e in
    if is_zero_comparable t then
      scalar_term_to_predicate t
    else
      Kernel.fatal
        "Cannot convert into predicate the C expression %a"
        !Cil.pp_exp_ref e

and expr_to_ipredicate e =
  Logic_const.new_predicate (expr_to_predicate e)

(* ************************************************************************* *)
(** {1 Various utilities} *)
(* ************************************************************************* *)

let array_with_range arr size =
  let loc = arr.eloc in
  let arr = Cil.stripCasts arr in
  let typ_arr = Cil.typeOf arr in
  let no_cast =
    Ast_types.C.(is_any_char_ptr typ_arr || is_any_char_array typ_arr)
  in
  let char_ptr = Ctype Cil_const.charPtrType in
  let arr = expr_to_term arr in
  let arr =
    if no_cast then arr
    else mk_cast ~loc Cil_const.charPtrType arr
  and range_end =
    Logic_const.term ~loc:size.term_loc
      (TBinOp (MinusA, size, Cil.lconstant Z.one))
      size.term_type
  in
  let range = Logic_const.trange (Some (Cil.lconstant Z.zero),
                                  Some (range_end)) in
  Logic_const.term ~loc(TBinOp (PlusPI, arr, range)) char_ptr

let remove_logic_coerce t =
  match t.term_node with
  | TCast (true, _,t) -> t
  | _ -> t

let rec last_term_offset o =
  match o with
  | TNoOffset | TField (_, TNoOffset)
  | TIndex (_, TNoOffset) | TModel (_, TNoOffset) -> o
  | TField (_, o) | TIndex (_, o) | TModel (_, o) -> last_term_offset o

let rec remove_term_offset o =
  match o with
    TNoOffset -> TNoOffset, TNoOffset
  | TIndex(_,TNoOffset) | TField(_,TNoOffset) | TModel(_,TNoOffset) ->
    TNoOffset, o
  | TIndex(e,o) ->
    let (oth,last) = remove_term_offset o in TIndex(e,oth), last
  | TField(f,o) ->
    let (oth,last) = remove_term_offset o in TField(f,oth), last
  | TModel(f,o) ->
    let oth,last = remove_term_offset o in TModel(f,oth), last

let rec lval_contains_result v =
  match v with
    TResult _ -> true
  | TMem t -> contains_result t
  | TVar _ -> false
and loffset_contains_result o =
  match o with
    TNoOffset -> false
  | TField(_,o) | TModel(_,o) -> loffset_contains_result o
  | TIndex(t,o) -> contains_result t || loffset_contains_result o

(** @return [true] if the underlying lval contains an occurrence of
    \result; [false] otherwise or if the term is not an lval. *)
and contains_result t =
  match t.term_node with
    TLval(v,offs) -> lval_contains_result v || loffset_contains_result offs
  | Tat(t,_) -> contains_result t
  | _ -> false

(** @return the definition of a predicate.
    @raise Not_found if the predicate is only declared *)
let get_pred_body pi =
  match pi.l_body with LBpred p -> p | _ -> raise Not_found

let is_result = Logic_const.is_result

let is_trivially_false p =
  match p.pred_content with
    Pfalse -> true
  | _ -> false

let is_trivially_true p =
  match p.pred_content with
    Ptrue -> true
  | _ -> false

let is_annot_next_stmt c =
  match c.annot_content with
  | AStmtSpec _ -> true
  | AExtended(_,is_loop,{ext_clause; ext_plugin}) ->
    let warn_not_a_code_annot () =
      Kernel.(
        warning ~wkey:wkey_acsl_extension
          "%s is not a code annotation extension" ext_clause)
    in
    (match Logic_env.extension_category ~plugin:ext_plugin ext_clause with
     | Ext_code_annot_stmt | Ext_code_annot_loop -> false
     | Ext_code_annot_next_stmt -> true
     | Ext_code_annot_loop_and_stmt -> not is_loop
     | Ext_contract | Ext_global -> warn_not_a_code_annot () ; false)
  | AAssert _ | AInvariant _ | AVariant _
  | AAssigns _ | AAllocation _ -> false

let rec add_attribute_glob_annot a g =
  match g with
  | Dfun_or_pred ({ l_var_info },_) | Dinvariant({ l_var_info }, _)
  | Dtype_annot ( { l_var_info }, _) ->
    l_var_info.lv_attr <- Ast_attributes.add a l_var_info.lv_attr; g
  | Dvolatile(v,r,w,al,l) ->
    Dvolatile(v,r,w,Ast_attributes.add a al,l)
  | Daxiomatic(n,l,al,loc) ->
    Daxiomatic(n,List.map (add_attribute_glob_annot a) l,
               Ast_attributes.add a al,loc)
  | Dmodule(n,l,al,loader,loc) ->
    Dmodule(n,List.map (add_attribute_glob_annot a) l,
            Ast_attributes.add a al,loader,loc)
  | Dtype(ti,_) -> ti.lt_attr <- Ast_attributes.add a ti.lt_attr; g
  | Dlemma(n,labs,t,p,al,l) ->
    Dlemma(n,labs,t,p,Ast_attributes.add a al,l)
  | Dmodel_annot (mi,_) ->
    mi.mi_attr <- Ast_attributes.add a mi.mi_attr; g
  | Dextended (e,al,l) -> Dextended(e,Ast_attributes.add a al,l)

let behavior_has_only_assigns bhvs =
  bhvs.b_requires = [] && bhvs.b_assumes = [] &&
  bhvs.b_post_cond = [] && bhvs.b_allocation = FreeAllocAny &&
  bhvs.b_extended = []

let funspec_has_only_assigns spec =
  List.for_all behavior_has_only_assigns spec.spec_behavior &&
  spec.spec_variant = None &&
  spec.spec_terminates = None &&
  spec.spec_complete_behaviors = [] &&
  spec.spec_disjoint_behaviors = []

let is_same_list f l1 l2 =
  try List.for_all2 f l1 l2 with Invalid_argument _ -> false

let is_same_logic_label l1 l2 = Cil_datatype.Logic_label.equal l1 l2

let compare_logic_label l1 l2 = Cil_datatype.Logic_label.compare l1 l2

let is_same_opt f x1 x2 =
  match x1,x2 with
    None, None -> true
  | Some x1, Some x2 -> f x1 x2
  | None, _ | _, None -> false

let compare_opt f x1 x2 =
  match x1, x2 with
  | None, None -> 0
  | Some _, None -> 1
  | None, Some _ -> -1
  | Some x1, Some x2 -> f x1 x2

let is_same_c_type t1 t2 =
  Cil_datatype.Logic_type_ByName.equal (Ctype t1) (Ctype t2)

let is_same_string (s1: string) s2  = s1 = s2

let is_same_c_unop (u1: unop) u2 = u1 = u2

let is_same_c_binop (b1: binop) b2 = b1 = b2

let rec is_same_attrparam p1 p2 =
  match p1,p2 with
  | AInt i1, AInt i2 -> Z.equal i1 i2
  | AStr s1, AStr s2 -> is_same_string s1 s2
  | ACons (s1, p1), ACons (s2, p2) ->
    is_same_string s1 s2 && is_same_list is_same_attrparam p1 p2
  | ASizeOf t1, ASizeOf t2 -> is_same_c_type t1 t2
  | ASizeOfE p1, ASizeOfE p2 -> is_same_attrparam p1 p2
  | AAlignOf (t1, i1), AAlignOf (t2, i2) ->
    is_same_c_type t1 t2 && Cil_types.equal_standard_or_gcc i1 i2
  | AAlignOfE (p1, i1), AAlignOfE (p2, i2) ->
    is_same_attrparam p1 p2 && Cil_types.equal_standard_or_gcc i1 i2
  | AUnOp(u1,p1), AUnOp(u2,p2) ->
    is_same_c_unop u1 u2 && is_same_attrparam p1 p2
  | ABinOp(b1,l1,r1), ABinOp(b2,l2,r2) ->
    is_same_c_binop b1 b2 && is_same_attrparam l1 l2 && is_same_attrparam r1 r2
  | ADot(p1,f1), ADot(p2,f2) ->
    is_same_string f1 f2 && is_same_attrparam p1 p2
  | AStar p1, AStar p2 -> is_same_attrparam p1 p2
  | AAddrOf p1, AAddrOf p2 -> is_same_attrparam p1 p2
  | AIndex(a1,i1), AIndex(a2,i2) ->
    is_same_attrparam a1 a2 && is_same_attrparam i1 i2
  | AQuestion(q1,t1,e1), AQuestion(q2,t2,e2) ->
    is_same_attrparam q1 q2 && is_same_attrparam t1 t2
    && is_same_attrparam e1 e2
  | _ -> false

let is_same_attribute (s1,prm1) (s2,prm2) =
  is_same_string s1 s2 && is_same_list is_same_attrparam prm1 prm2

let is_same_attributes l1 l2 = is_same_list is_same_attribute l1 l2

let is_same_var v1 v2 =
  v1.lv_name = v2.lv_name &&
  Cil_datatype.Logic_type_ByName.equal v1.lv_type v2.lv_type &&
  is_same_attributes v1.lv_attr v2.lv_attr

let compare_var v1 v2 =
  let res = String.compare v1.lv_name v2.lv_name in
  if res = 0 then
    Cil_datatype.Logic_type_ByName.compare v1.lv_type v2.lv_type
  else res

let is_same_logic_signature l1 l2 =
  l1.l_var_info.lv_name = l2.l_var_info.lv_name &&
  is_same_opt Cil_datatype.Logic_type_ByName.equal l1.l_type l2.l_type &&
  is_same_list is_same_string l1.l_tparams l2.l_tparams &&
  is_same_list is_same_var l1.l_profile l2.l_profile &&
  is_same_list is_same_logic_label l1.l_labels l2.l_labels

let compare_logic_signature l1 l2 =
  let res = String.compare l1.l_var_info.lv_name l2.l_var_info.lv_name in
  if res = 0 then
    let res =
      compare_opt Cil_datatype.Logic_type_ByName.compare l1.l_type l2.l_type
    in
    if res = 0 then
      let res = List.compare String.compare l1.l_tparams l2.l_tparams in
      if res = 0 then
        let res = List.compare compare_var l1.l_profile l2.l_profile in
        if res = 0 then
          List.compare compare_logic_label l1.l_labels l2.l_labels
        else res
      else res
    else res
  else res

let is_same_logic_profile l1 l2 =
  l1.l_var_info.lv_name = l2.l_var_info.lv_name &&
  is_same_list (fun v1 v2 -> Cil_datatype.Logic_type_ByName.equal v1.lv_type v2.lv_type)
    l1.l_profile l2.l_profile

let is_same_builtin_profile l1 l2 =
  l1.bl_name = l2.bl_name &&
  is_same_list (fun (_,t1) (_,t2) -> Cil_datatype.Logic_type_ByName.equal t1 t2)
    l1.bl_profile l2.bl_profile

let is_qualified a =
  try ignore @@ String.index a ':' ; true with Not_found -> false

let longident = Str.split @@ Str.regexp_string "::"

let mem_logic_function f =
  List.exists (is_same_logic_profile f) @@
  Logic_env.find_all_logic_functions f.l_var_info.lv_name

let add_logic_function = Logic_env.add_logic_function_gen is_same_logic_profile
let remove_logic_function = Logic_env.remove_logic_info_gen is_same_logic_profile

let is_same_logic_ctor_info ci1 ci2 =
  ci1.ctor_name = ci2.ctor_name &&
  ci1.ctor_type.lt_name =  ci2.ctor_type.lt_name &&
  is_same_list Cil_datatype.Logic_type_ByName.equal ci1.ctor_params ci2.ctor_params

let compare_logic_ctor_info ci1 ci2 =
  let res = String.compare ci1.ctor_name ci2.ctor_name in
  if res = 0 then
    let res = String.compare ci1.ctor_type.lt_name ci2.ctor_type.lt_name in
    if res = 0 then
      List.compare
        Cil_datatype.Logic_type_ByName.compare ci1.ctor_params ci2.ctor_params
    else res
  else res

let is_same_pconstant c1 c2 =
  let open Logic_ptree in
  match c1, c2 with
  | IntConstant c1, IntConstant c2 -> c1 = c2
  | IntConstant _, _ | _, IntConstant _ -> false
  | FloatConstant c1, FloatConstant c2 -> c1 = c2
  | FloatConstant _,_ | _,FloatConstant _ -> false
  | StringConstant c1, StringConstant c2 -> c1 = c2
  | StringConstant _,_ | _,StringConstant _ -> false
  | WStringConstant c1, WStringConstant c2 -> c1 = c2

let rec is_same_term t1 t2 =
  match t1.term_node, t2.term_node with
    TConst c1, TConst c2 -> Cil_datatype.Logic_constant.equal c1 c2
  | TLval l1, TLval l2 -> is_same_tlval l1 l2
  | TSizeOf t1, TSizeOf t2 -> Cil_datatype.TypByName.equal t1 t2
  | TSizeOfE t1, TSizeOfE t2 -> is_same_term t1 t2
  | TAlignOf t1, TAlignOf t2 -> Cil_datatype.TypByName.equal t1 t2
  | TAlignOfE t1, TAlignOfE t2 -> is_same_term t1 t2
  | TUnOp (o1,t1), TUnOp(o2,t2) -> o1 = o2 && is_same_term t1 t2
  | TBinOp(o1,l1,r1), TBinOp(o2,l2,r2) ->
    Cil_types.equal_binop o1 o2 && is_same_term l1 l2 && is_same_term r1 r2
  | TCast (b1, ty1,t1), TCast (b2, ty2,t2) ->
    b1 = b2 && Cil_datatype.Logic_type_ByName.equal ty1 ty2 && is_same_term t1 t2
  | TAddrOf l1, TAddrOf l2 -> is_same_tlval l1 l2
  | TStartOf l1, TStartOf l2 -> is_same_tlval l1 l2
  | Tapp(f1,labels1, args1), Tapp(f2, labels2, args2) ->
    is_same_logic_signature f1 f2
    && List.for_all2
      is_same_logic_label
      labels1 labels2
    && List.for_all2 is_same_term args1 args2
  | Tif(c1,t1,e1), Tif(c2,t2,e2) ->
    is_same_predicate c1 c2 && is_same_term t1 t2 && is_same_term e1 e2
  | Tbase_addr (l1,t1), Tbase_addr (l2,t2)
  | Tblock_length (l1,t1), Tblock_length (l2,t2)
  | Toffset (l1,t1), Toffset (l2,t2)
  | Tat(t1,l1), Tat(t2,l2) -> is_same_logic_label l1 l2 && is_same_term t1 t2
  | Tnull, Tnull -> true
  | Tlambda (v1,t1), Tlambda(v2,t2) ->
    is_same_list is_same_var v1 v2 && is_same_term t1 t2
  | TUpdate(t1,i1,nt1), TUpdate(t2,i2,nt2) ->
    is_same_term t1 t2 && is_same_offset i1 i2 && is_same_term nt1 nt2
  | Ttypeof t1, Ttypeof t2 ->
    is_same_term t1 t2
  | Ttype ty1, Ttype ty2 -> Cil_datatype.TypByName.equal ty1 ty2
  | TDataCons(ci1,prms1), TDataCons(ci2,prms2) ->
    is_same_logic_ctor_info ci1 ci2 &&
    is_same_list is_same_term prms1 prms2

  | Tempty_set, Tempty_set -> true
  | (Tunion l1, Tunion l2) | (Tinter l1, Tinter l2) ->
    (try List.for_all2 is_same_term l1 l2
     with Invalid_argument _ -> false)
  | Tcomprehension(e1,q1,p1), Tcomprehension(e2,q2,p2) ->
    is_same_term e1 e2 && is_same_list is_same_var q1 q2 &&
    is_same_opt is_same_predicate p1 p2
  | Trange(l1,h1), Trange(l2,h2) ->
    is_same_opt is_same_term l1 l2 && is_same_opt is_same_term h1 h2
  | Tlet(d1,b1), Tlet(d2,b2) ->
    is_same_logic_info d1 d2 && is_same_term b1 b2
  | (TConst _ | TLval _ | TSizeOf _ | TSizeOfE _
    | TAlignOf _ | TAlignOfE _ | TUnOp _ | TBinOp _ | TCast _
    | TAddrOf _ | TStartOf _ | Tapp _ | Tlambda _ | TDataCons _
    | Tif _ | Tat _ | Tbase_addr _ | Tblock_length _ | Toffset _ | Tnull
    | TUpdate _ | Ttypeof _ | Ttype _
    | Tcomprehension _ | Tempty_set | Tunion _ | Tinter _ | Trange _
    | Tlet _
    ),_ -> false

and is_same_logic_info l1 l2 =
  is_same_logic_signature l1 l2 &&
  is_same_logic_body l1.l_body l2.l_body

and is_same_logic_body b1 b2 =
  match b1,b2 with
  | LBnone, LBnone -> true
  | LBreads l1, LBreads l2 -> is_same_list is_same_identified_term l1 l2
  | LBterm t1, LBterm t2 -> is_same_term t1 t2
  | LBpred p1, LBpred p2 -> is_same_predicate p1 p2
  | LBinductive l1, LBinductive l2 -> is_same_list is_same_indcase l1 l2
  | (LBnone | LBinductive _ | LBpred _ | LBterm _ | LBreads _), _ ->
    false

and is_same_indcase (id1,labs1,typs1,p1) (id2,labs2,typs2,p2) =
  id1 = id2 &&
  is_same_list is_same_logic_label labs1 labs2 &&
  is_same_list (=) typs1 typs2 &&
  is_same_predicate p1 p2

and is_same_tlval (h1,o1) (h2,o2) =
  is_same_lhost h1 h2 && is_same_offset o1 o2

and is_same_lhost h1 h2 =
  match h1, h2 with
    TVar v1, TVar v2 -> is_same_var v1 v2
  | TMem t1, TMem t2 -> is_same_term t1 t2
  | TResult t1, TResult t2 -> Cil_datatype.TypByName.equal t1 t2
  | (TVar _ | TMem _ | TResult _ ),_ -> false

and is_same_offset o1 o2 =
  match o1, o2 with
    TNoOffset, TNoOffset -> true
  | TField (f1,o1), TField(f2,o2) ->
    f1.fname = f2.fname && is_same_offset o1 o2
  | TModel(f1,o1), TModel(f2,o2) ->
    f1.mi_name = f2.mi_name && is_same_offset o1 o2
  | TIndex(t1,o1), TIndex(t2,o2) ->
    is_same_term t1 t2 && is_same_offset o1 o2
  | (TNoOffset| TField _| TIndex _ | TModel _),_ -> false

and is_same_predicate_node p1 p2 =
  match p1, p2 with
  | Pfalse, Pfalse -> true
  | Ptrue, Ptrue -> true
  | Papp(i1,labels1,args1), Papp(i2,labels2,args2) ->
    is_same_logic_signature i1 i2 &&
    List.for_all2
      is_same_logic_label
      labels1
      labels2
    &&
    List.for_all2 is_same_term args1 args2
  | Prel(r1,lt1,rt1), Prel(r2,lt2,rt2) ->
    r1 = r2 && is_same_term lt1 lt2 && is_same_term rt1 rt2
  | Pand(lp1,rp1), Pand(lp2,rp2) | Por(lp1,rp1), Por(lp2,rp2)
  | Pxor (lp1,rp1), Pxor(lp2,rp2) | Pimplies(lp1,rp1), Pimplies(lp2,rp2)
  | Piff(lp1,rp1), Piff(lp2,rp2) ->
    is_same_predicate lp1 lp2 && is_same_predicate rp1 rp2
  | Pnot p1, Pnot p2 ->
    is_same_predicate p1 p2
  | Pif (c1,t1,e1), Pif(c2,t2,e2) ->
    is_same_predicate c1 c2 && is_same_predicate t1 t2 &&
    is_same_predicate e1 e2
  | Plet (d1,p1), Plet(d2,p2) ->
    is_same_logic_info d1 d2 && is_same_predicate p1 p2
  | Pforall(q1,p1), Pforall(q2,p2) ->
    is_same_list is_same_var q1 q2 && is_same_predicate p1 p2
  | Pexists(q1,p1), Pexists(q2,p2) ->
    is_same_list is_same_var q1 q2 && is_same_predicate p1 p2
  | Pat(p1,l1), Pat(p2,l2) ->
    is_same_logic_label l1 l2 && is_same_predicate p1 p2
  | Pallocable (l1,t1), Pallocable (l2,t2)
  | Pfreeable (l1,t1), Pfreeable (l2,t2)
  | Pvalid (l1,t1), Pvalid (l2,t2)
  | Pvalid_read (l1,t1), Pvalid_read (l2,t2)
  | Pobject_pointer (l1,t1), Pobject_pointer (l2,t2)
  | Pinitialized (l1,t1), Pinitialized (l2,t2) ->
    is_same_logic_label l1 l2 && is_same_term t1 t2
  | Pvalid_function t1, Pvalid_function t2 ->
    is_same_term t1 t2
  | Pdangling (l1,t1), Pdangling (l2,t2) ->
    is_same_logic_label l1 l2 && is_same_term t1 t2
  | Paligned (l1,n1), Paligned (l2,n2) ->
    is_same_term l1 l2 && is_same_term n1 n2
  | Ppointer_comparable (l1,t1,n1), Ppointer_comparable (l2,t2,n2) ->
    is_same_logic_label l1 l2 &&
    is_same_term t1 t2 && is_same_term n1 n2
  | Pfresh (l1,m1,t1,n1), Pfresh (l2,m2,t2,n2) ->
    is_same_logic_label l1 l2 && is_same_logic_label m1 m2 &&
    is_same_term t1 t2 && is_same_term n1 n2
  | Pseparated(seps1), Pseparated(seps2) ->
    (try List.for_all2 is_same_term seps1 seps2
     with Invalid_argument _ -> false)
  | (Pfalse | Ptrue | Papp _ | Prel _ | Pand _ | Por _ | Pimplies _
    | Piff _ | Pnot _ | Pif _ | Plet _ | Pforall _ | Pexists _
    | Pat _ | Pvalid _ | Pvalid_read _ | Pobject_pointer _ | Pvalid_function _
    | Pinitialized _ | Pdangling _ | Paligned _ | Ppointer_comparable _
    | Pfresh _ | Pallocable _ | Pfreeable _ | Pxor _ | Pseparated _
    ), _ -> false

and is_same_predicate pred1 pred2 =
  is_same_list Datatype.String.equal pred1.pred_name pred2.pred_name &&
  is_same_predicate_node pred1.pred_content pred2.pred_content


and is_same_toplevel_predicate p1 p2 =
  p1.tp_kind = p2.tp_kind &&
  is_same_predicate p1.tp_statement p2.tp_statement

and is_same_identified_predicate p1 p2 =
  is_same_toplevel_predicate p1.ip_content p2.ip_content

and is_same_identified_term l1 l2 =
  is_same_term l1.it_content l2.it_content

let is_same_deps z1 z2 = match (z1,z2) with
    (FromAny, FromAny) -> true
  | From loc1, From loc2 -> is_same_list is_same_identified_term loc1 loc2
  | (FromAny | From _), _ -> false

let is_same_from (b1,f1) (b2,f2) =
  is_same_identified_term b1 b2 && is_same_deps f1 f2

let is_same_assigns a1 a2 =
  match (a1,a2) with
    (WritesAny, WritesAny) -> true
  | Writes loc1, Writes loc2 -> is_same_list is_same_from loc1 loc2
  | (WritesAny | Writes _), _ -> false

let is_same_allocation a1 a2 =
  match (a1,a2) with
    (FreeAllocAny, FreeAllocAny) -> true
  | FreeAlloc(f1,a1), FreeAlloc(f2,a2) ->
    is_same_list is_same_identified_term f1 f2 &&
    is_same_list is_same_identified_term a1 a2
  | (FreeAllocAny | FreeAlloc _), _ -> false

let is_same_variant (v1,o1 : Cil_types.variant) (v2,o2: Cil_types.variant) =
  is_same_term v1 v2 &&
  (match o1, o2 with None, None -> true | None, _ | _, None -> false
                   | Some o1, Some o2 -> o1 = o2)

let is_same_post_cond ((k1: Cil_types.termination_kind),p1) (k2,p2) =
  k1 = k2 && is_same_identified_predicate p1 p2

let is_same_behavior b1 b2 =
  (* Verified drop-in (AcslTyping_core, issue #239): intern live behavior
     clauses and delegate full comparison (including b_allocation) to
     Acsl_typing_core_rocq.api_is_same_behavior. *)
  let module AT = Frama_c_verified_non_eva_cores.Acsl_typing_core_rocq in
  let intern eq tbl x =
    let rec find = function
      | [] ->
        let id = List.length !tbl in
        tbl := (id, x) :: !tbl;
        id
      | (id, y) :: rest -> if eq x y then id else find rest
    in
    find !tbl
  in
  let pred_tbl = ref [] in
  let from_tbl = ref [] in
  let term_tbl = ref [] in
  let intern_pred p = intern is_same_identified_predicate pred_tbl p in
  let intern_from f = intern is_same_from from_tbl f in
  let intern_term t = intern is_same_identified_term term_tbl t in
  let tk_code = function
    | Normal -> 0
    | Exits -> 1
    | Breaks -> 2
    | Continues -> 3
    | Returns -> 4
  in
  let to_rocq_assigns = function
    | WritesAny -> AT.WritesAny
    | Writes l -> AT.Writes (List.map intern_from l)
  in
  let to_rocq_alloc = function
    | FreeAllocAny -> AT.AllocAny
    | FreeAlloc (f, a) ->
      AT.Alloc (List.map intern_term f, List.map intern_term a)
  in
  let to_rocq_behavior name_id b : AT.behavior =
    { b_name = name_id;
      b_assumes = List.map intern_pred b.b_assumes;
      b_requires = List.map intern_pred b.b_requires;
      b_post = List.map (fun (k, p) -> (tk_code k, intern_pred p)) b.b_post_cond;
      b_assigns = to_rocq_assigns b.b_assigns;
      b_alloc = to_rocq_alloc b.b_allocation }
  in
  let name2 = if String.equal b1.b_name b2.b_name then 0 else 1 in
  let rb1 = to_rocq_behavior 0 b1 in
  let rb2 = to_rocq_behavior name2 b2 in
  AT.api_is_same_behavior rb1 rb2

let is_same_spec spec1 spec2 =
  is_same_list
    is_same_behavior spec1.spec_behavior spec2.spec_behavior
  &&
  is_same_opt is_same_variant spec1.spec_variant spec2.spec_variant
  &&
  is_same_opt is_same_identified_predicate
    spec1.spec_terminates spec2.spec_terminates
  && spec1.spec_complete_behaviors = spec2.spec_complete_behaviors
  && spec1.spec_disjoint_behaviors = spec2.spec_disjoint_behaviors

let is_same_logic_type_def d1 d2 =
  match d1,d2 with
    LTsum l1, LTsum l2 -> is_same_list is_same_logic_ctor_info l1 l2
  | LTsyn ty1, LTsyn ty2 -> Cil_datatype.Logic_type_ByName.equal ty1 ty2
  | (LTsyn _ | LTsum _), _ -> false

let is_same_logic_type_info t1 t2 =
  t1.lt_name = t2.lt_name &&
  is_same_list (=) t1.lt_params  t2.lt_params &&
  is_same_attributes t1.lt_attr t2.lt_attr &&
  is_same_opt is_same_logic_type_def t1.lt_def t2.lt_def

let rec is_same_extension x1 x2 =
  Datatype.String.equal x1.ext_clause x2.ext_clause &&
  (x1.ext_has_status = x2.ext_has_status) &&
  is_same_extension_content x1.ext_content x2.ext_content

and is_same_extension_content c1 c2 =
  match c1, c2 with
  | Ext_id i1, Ext_id i2 -> i1 = i2
  | Ext_terms t1, Ext_terms t2 ->
    is_same_list is_same_term t1 t2
  | Ext_preds p1, Ext_preds p2 ->
    is_same_list is_same_predicate p1 p2
  | Ext_record (id1, a1), Ext_record (id2, a2) ->
    let is_same_record (id1,c1) (id2,c2) =
      is_same_string id1 id2 && is_same_extension_content c1 c2 in
    is_same_string id1 id2 && is_same_list is_same_record a1 a2
  | (Ext_id _ | Ext_preds _ | Ext_terms _ | Ext_record _ ), _ -> false

let is_same_code_annotation (ca1:code_annotation) (ca2:code_annotation) =
  match ca1.annot_content, ca2.annot_content with
  | AAssert(l1,p1), AAssert(l2,p2) ->
    is_same_list (=) l1 l2 && is_same_toplevel_predicate p1 p2
  | AStmtSpec (l1,s1), AStmtSpec (l2,s2) ->
    is_same_list (=) l1 l2 && is_same_spec s1 s2
  | AInvariant(l1,b1,p1), AInvariant(l2,b2,p2) ->
    is_same_list (=) l1 l2 && b1 = b2 && is_same_toplevel_predicate p1 p2
  | AVariant v1, AVariant v2 -> is_same_variant v1 v2
  | AAssigns(l1,a1), AAssigns(l2,a2) ->
    is_same_list (=) l1 l2 && is_same_assigns a1 a2
  | AAllocation(l1,fa1), AAllocation(l2,fa2) ->
    is_same_list (=) l1 l2 &&
    is_same_allocation fa1 fa2
  | AExtended (l1,b1,e1), AExtended(l2,b2,e2) ->
    is_same_list (=) l1 l2 && ((b1:bool) = b2) && is_same_extension e1 e2
  | (AAssert _ | AStmtSpec _ | AInvariant _ | AExtended _
    | AVariant _ | AAssigns _ | AAllocation _), _ -> false

let is_same_model_info mi1 mi2 =
  mi1.mi_name = mi2.mi_name &&
  is_same_c_type mi1.mi_base_type mi2.mi_base_type &&
  Cil_datatype.Logic_type_ByName.equal mi1.mi_field_type mi2.mi_field_type &&
  is_same_attributes mi1.mi_attr mi2.mi_attr

let rec is_same_global_annotation ga1 ga2 =
  match (ga1,ga2) with
  | Dfun_or_pred (li1,_), Dfun_or_pred (li2,_) -> is_same_logic_info li1 li2
  | Daxiomatic (id1,ga1,attr1,_), Daxiomatic (id2,ga2,attr2,_) ->
    id1 = id2 && is_same_list is_same_global_annotation ga1 ga2
    && is_same_attributes attr1 attr2
  | Dmodule (id1,ga1,attr1,loader1,_), Dmodule (id2,ga2,attr2,loader2,_) ->
    id1 = id2 && is_same_list is_same_global_annotation ga1 ga2 && loader1 = loader2
    && is_same_attributes attr1 attr2
  | Dtype (t1,_), Dtype (t2,_) -> is_same_logic_type_info t1 t2
  | Dlemma(n1,labs1,typs1,st1,attr1,_),
    Dlemma(n2,labs2,typs2,st2,attr2,_) ->
    is_same_string n1 n2 &&
    is_same_list is_same_logic_label labs1 labs2 &&
    is_same_list (=) typs1 typs2 && is_same_toplevel_predicate st1 st2 &&
    is_same_attributes attr1 attr2
  | Dinvariant (li1,_), Dinvariant (li2,_) -> is_same_logic_info li1 li2
  | Dtype_annot (li1,_), Dtype_annot (li2,_) -> is_same_logic_info li1 li2
  | Dmodel_annot (li1,_), Dmodel_annot (li2,_) -> is_same_model_info li1 li2
  | Dvolatile(t1,r1,w1,attr1,_), Dvolatile(t2,r2,w2,attr2,_) ->
    is_same_list is_same_identified_term t1 t2 &&
    is_same_opt (fun x y -> x.vname = y.vname) r1 r2 &&
    is_same_opt (fun x y -> x.vname = y.vname) w1 w2 &&
    is_same_attributes attr1 attr2
  | Dextended(id1,_,_), Dextended(id2,_,_) -> id1 = id2
  | (Dfun_or_pred _ | Daxiomatic _ | Dmodule _ | Dtype _ | Dlemma _
    | Dinvariant _ | Dtype_annot _ | Dmodel_annot _
    | Dvolatile _ | Dextended _),
    (Dfun_or_pred _ | Daxiomatic _ | Dmodule _ | Dtype _ | Dlemma _
    | Dinvariant _ | Dtype_annot _ | Dmodel_annot _
    | Dvolatile _ | Dextended _) -> false

let is_same_axiomatic ax1 ax2 =
  is_same_list is_same_global_annotation ax1 ax2

let is_same_pl_constant c1 c2 =
  let open Logic_ptree in
  match c1,c2 with
  | IntConstant s1, IntConstant s2
  | FloatConstant s1, FloatConstant s2
  | StringConstant s1, StringConstant s2
  | WStringConstant s1, WStringConstant s2 -> s1 = s2
  | (IntConstant _| FloatConstant _
    | StringConstant _ | WStringConstant _), _ -> false

let rec is_same_pl_array_size c1 c2 =
  match c1,c2 with
  | None, None -> true
  | Some e1, Some e2 -> is_same_lexpr e1 e2
  | _, _ -> false

and is_same_pl_type t1 t2 =
  let open Logic_ptree in
  match t1, t2 with
  | LTvoid, LTvoid
  | LTboolean, LTboolean
  | LTinteger, LTinteger
  | LTreal, LTreal -> true
  | LTint k1, LTint k2 ->
    (match k1, k2 with
     | IBool, IBool
     | IChar, IChar
     | ISChar, ISChar
     | IUChar, IUChar
     | IInt, IInt
     | IUInt, IUInt
     | IShort, IShort
     | IUShort, IUShort
     | ILong, ILong
     | IULong, IULong
     | ILongLong, ILongLong
     | IULongLong, IULongLong
     | IInt128, IInt128
     | IUInt128, IUInt128 -> true
     | (IBool | IChar | ISChar | IUChar | IInt | IUInt
       | IShort | IUShort | ILong
       | IULong | ILongLong | IULongLong | IInt128 | IUInt128), _ -> false
    )
  | LTfloat k1, LTfloat k2 ->
    (match k1,k2 with
     | FFloat, FFloat | FDouble, FDouble | FLongDouble, FLongDouble -> true
     | FFloat32, FFloat32 | FFloat64, FFloat64 -> true
     | (FFloat | FDouble | FLongDouble | FFloat32 | FFloat64), _ -> false)
  | LTarray (t1,c1), LTarray(t2,c2) ->
    is_same_pl_type t1 t2 && is_same_pl_array_size c1 c2
  | LTpointer t1, LTpointer t2 -> is_same_pl_type t1 t2
  | LTenum s1, LTenum s2 | LTstruct s1, LTstruct s2
  | LTunion s1, LTunion s2 -> s1 = s2
  | LTnamed (s1,prms1), LTnamed(s2,prms2) ->
    s1 = s2 && is_same_list is_same_pl_type prms1 prms2
  | LTarrow(prms1,t1), LTarrow(prms2,t2) ->
    is_same_list is_same_pl_type prms1 prms2 && is_same_pl_type t1 t2
  | LTattribute(t1,attr1), LTattribute(t2,attr2) ->
    is_same_pl_type t1 t2 && attr1 = attr2
  | (LTvoid | LTboolean | LTinteger | LTreal | LTint _ | LTfloat _ | LTarrow _
    | LTarray _ | LTpointer _ | LTenum _
    | LTunion _ | LTnamed _ | LTstruct _ | LTattribute _),_ ->
    false

and is_same_quantifiers qs1 qs2 =
  is_same_list (fun (t1,x1) (t2,x2) -> x1 = x2 && is_same_pl_type t1 t2) qs1 qs2

and is_same_path_elt p1 p2 =
  let open Logic_ptree in
  match p1, p2 with
    PLpathField s1, PLpathField s2 -> s1 = s2
  | PLpathIndex e1, PLpathIndex e2 -> is_same_lexpr e1 e2
  | (PLpathField _ | PLpathIndex _), _ -> false

and is_same_update_term t1 t2 =
  let open Logic_ptree in
  match t1, t2 with
  | PLupdateTerm e1, PLupdateTerm e2 -> is_same_lexpr e1 e2
  | PLupdateCont l1, PLupdateCont l2 ->
    let is_same_elt (p1,e1) (p2,e2) =
      is_same_list is_same_path_elt p1 p2 && is_same_update_term e1 e2
    in is_same_list is_same_elt l1 l2
  | PLupdExtCont l1, PLupdExtCont l2 ->
    let is_same_elt (p1,op1,e1) (p2,op2,e2) =
      equal_upop op1 op2 &&
      is_same_string p1 p2 && is_same_update_term e1 e2
    in is_same_list is_same_elt l1 l2
  | (PLupdateTerm _ | PLupdateCont _ | PLupdExtCont _ ), _ -> false

and is_same_lexpr l1 l2 =
  let open Logic_ptree in
  match l1.lexpr_node,l2.lexpr_node with
  | PLvar s1, PLvar s2 -> s1 = s2
  | PLapp (s1,l1,arg1), PLapp (s2,l2,arg2) ->
    s1 = s2 && is_same_list (=) l1 l2 && is_same_list is_same_lexpr arg1 arg2
  | PLlambda(q1,e1), PLlambda(q2,e2)
  | PLforall (q1,e1), PLforall(q2,e2)
  | PLexists(q1,e1), PLexists(q2,e2) ->
    is_same_quantifiers q1 q2 && is_same_lexpr e1 e2
  | PLlet(x1,d1,e1), PLlet(x2,d2,e2) ->
    x1 = x2 && is_same_lexpr d1 d2 && is_same_lexpr e1 e2
  | PLconstant c1, PLconstant c2 -> is_same_pl_constant c1 c2
  | PLunop(op1,e1), PLunop(op2,e2) ->
    equal_unop op1 op2 && is_same_lexpr e1 e2
  | PLbinop(le1,op1,re1), PLbinop(le2,op2,re2) ->
    equal_binop op1 op2 && is_same_lexpr le1 le2 && is_same_lexpr re1 re2
  | PLdot(e1,f1), PLdot(e2,f2) | PLarrow(e1,f1), PLarrow(e2,f2) ->
    f1 = f2 && is_same_lexpr e1 e2
  | PLarrget(b1,o1), PLarrget(b2,o2) ->
    is_same_lexpr b1 b2 && is_same_lexpr o1 o2
  | PLlist l1, PLlist l2 ->
    is_same_list is_same_lexpr l1 l2
  | PLold e1, PLold e2 -> is_same_lexpr e1 e2
  | PLat (e1,s1), PLat(e2,s2) -> s1 = s2 && is_same_lexpr e1 e2
  | PLresult, PLresult | PLnull, PLnull
  | PLfalse, PLfalse | PLtrue, PLtrue | PLempty, PLempty ->
    true
  | PLcast(t1,e1), PLcast(t2,e2) ->
    is_same_pl_type t1 t2 && is_same_lexpr e1 e2
  | PLrange(l1,h1), PLrange(l2,h2) ->
    is_same_opt is_same_lexpr l1 l2 && is_same_opt is_same_lexpr h1 h2
  | PLalignof t1, PLalignof t2 -> is_same_pl_type t1 t2
  | PLsizeof t1, PLsizeof t2 -> is_same_pl_type t1 t2
  | PLsizeofE e1,PLsizeofE e2 | PLtypeof e1,PLtypeof e2-> is_same_lexpr e1 e2
  | PLupdate(b1,p1,r1), PLupdate(b2,p2,r2) ->
    is_same_lexpr b1 b2
    && is_same_list is_same_path_elt p1 p2 && is_same_update_term r1 r2
  | PLupdExt(b1,p1,op1,r1), PLupdExt(b2,p2,op2,r2) ->
    equal_upop op1 op2 && is_same_lexpr b1 b2
    && is_same_string p1 p2 && is_same_update_term r1 r2
  | PLinitIndex l1, PLinitIndex l2 ->
    let is_same_elt (i1,v1) (i2,v2) =
      is_same_lexpr i1 i2 && is_same_lexpr v1 v2
    in is_same_list is_same_elt l1 l2
  | PLinitField l1, PLinitField l2 ->
    let is_same_elt (s1,v1) (s2,v2) = s1 = s2 && is_same_lexpr v1 v2 in
    is_same_list is_same_elt l1 l2
  | PLtype t1, PLtype t2 -> is_same_pl_type t1 t2
  | PLrel(le1,r1,re1), PLrel(le2,r2,re2) ->
    equal_relation r1 r2 && is_same_lexpr le1 le2 && is_same_lexpr re1 re2
  | PLrepeat (l1, r1), PLrepeat (l2,r2)
  | PLand(l1,r1), PLand(l2,r2) | PLor(l1,r1), PLor(l2,r2)
  | PLimplies(l1,r1), PLimplies(l2,r2) | PLxor(l1,r1), PLxor(l2,r2)
  | PLiff(l1,r1), PLiff(l2,r2) ->
    is_same_lexpr l1 l2 && is_same_lexpr r1 r2
  | PLnot e1, PLnot e2 ->
    is_same_lexpr e1 e2
  | PLfresh (l1,e11,e12), PLfresh (l2,e21,e22) ->
    l1=l2 && is_same_lexpr e11 e21 && is_same_lexpr e12 e22
  | PLallocable (l1,e1), PLallocable (l2,e2)
  | PLfreeable (l1,e1), PLfreeable (l2,e2)
  | PLvalid (l1,e1), PLvalid (l2,e2)
  | PLvalid_read (l1,e1), PLvalid_read (l2,e2)
  | PLobject_pointer (l1,e1), PLobject_pointer (l2,e2)
  | PLbase_addr (l1,e1), PLbase_addr (l2,e2)
  | PLoffset (l1,e1), PLoffset (l2,e2)
  | PLblock_length (l1,e1), PLblock_length (l2,e2)
  | PLinitialized (l1,e1), PLinitialized (l2,e2) ->
    l1=l2 && is_same_lexpr e1 e2
  | PLvalid_function e1, PLvalid_function e2 ->
    is_same_lexpr e1 e2
  | PLdangling (l1,e1), PLdangling (l2,e2) ->
    l1=l2 && is_same_lexpr e1 e2
  | PLpointer_comparable (l1, e11, e12), PLpointer_comparable (l2, e21, e22) ->
    l1=l2 && is_same_lexpr e11 e21 && is_same_lexpr e12 e22
  | PLaligned (l1,n1), PLaligned (l2,n2) ->
    is_same_lexpr l1 l2 && is_same_lexpr n1 n2
  | PLseparated l1, PLseparated l2 ->
    is_same_list is_same_lexpr l1 l2
  | PLif(c1,t1,e1), PLif(c2,t2,e2) ->
    is_same_lexpr c1 c2 && is_same_lexpr t1 t2 && is_same_lexpr e1 e2
  | PLnamed(s1,e1), PLnamed(s2,e2) -> s1 = s2 && is_same_lexpr e1 e2
  | PLcomprehension(e1,q1,p1), PLcomprehension(e2,q2,p2) ->
    is_same_lexpr e1 e2 && is_same_quantifiers q1 q2
    && is_same_opt is_same_lexpr p1 p2
  | PLset l1, PLset l2 | PLunion l1, PLunion l2 | PLinter l1, PLinter l2 ->
    is_same_list is_same_lexpr l1 l2
  | (PLvar _ | PLapp _ | PLlambda _ | PLlet _ | PLconstant _ | PLunop _
    | PLbinop _ | PLdot _ | PLarrow _ | PLarrget _ | PLlist _ | PLrepeat _
    | PLold _ | PLat _
    | PLbase_addr _ | PLblock_length _ | PLoffset _
    | PLresult | PLnull | PLcast _
    | PLrange _ | PLalignof _ | PLsizeof _ | PLsizeofE _ | PLtypeof _
    | PLupdate _ | PLupdExt _ | PLinitIndex _ | PLtype _ | PLfalse
    | PLtrue | PLinitField _ | PLrel _ | PLand _ | PLor _ | PLxor _
    | PLimplies _ | PLiff _ | PLnot _ | PLif _ | PLforall _
    | PLexists _ | PLvalid _ | PLvalid_read _
    | PLobject_pointer _ | PLvalid_function _
    | PLfreeable _ | PLallocable _ | PLaligned _ | PLpointer_comparable _
    | PLinitialized _ | PLdangling _ | PLseparated _ | PLfresh _ | PLnamed _
    | PLcomprehension _ | PLunion _ | PLinter _
    | PLset _ | PLempty
    ),_ -> false

let hash_label l =
  match l with
    StmtLabel _ -> 0 (* We can't rely on sid at this point. *)
  | BuiltinLabel l -> 19 + Hashtbl.hash l
  | FormalLabel s -> 23 + Hashtbl.hash s

exception StopRecursion of int

let hash_quantifiers (acc, depth , tot) quant =
  if depth <= 0 then raise (StopRecursion acc);
  let hash_one (acc, tot) lv =
    if tot <= 0 then raise (StopRecursion acc);
    (acc + Datatype.String.hash lv.lv_name, tot - 1)
  in
  List.fold_left hash_one (acc, tot) quant

let rec hash_term (acc,depth,tot) t =
  if tot <= 0 || depth <= 0 then raise (StopRecursion acc)
  else begin
    match t.term_node with
    | TConst c -> (acc + Cil_datatype.Logic_constant.hash c, tot - 1)
    | TLval lv -> hash_term_lval (acc+19,depth - 1,tot -1) lv
    | TSizeOf t -> (acc + 38 + Cil_datatype.TypByName.hash t, tot - 1)
    | TSizeOfE t -> hash_term (acc+57,depth -1, tot-1) t
    | TAlignOf t -> (acc + 95 + Cil_datatype.TypByName.hash t, tot - 1)
    | TAlignOfE t -> hash_term (acc+114,depth-1,tot-1) t
    | TUnOp(op,t) -> hash_term (acc+133+Hashtbl.hash op,depth-1,tot-2) t
    | TBinOp(bop,t1,t2) ->
      let hash1,tot1 =
        hash_term (acc+152+Hashtbl.hash bop,depth-1,tot-2) t1
      in
      hash_term (hash1,depth-1,tot1) t2
    | TCast (false, Ctype ty,t) ->
      let hash1 = Cil_datatype.TypByName.hash ty in
      hash_term (acc+171+hash1,depth-1,tot-2) t
    | TCast (true, _,t) ->
      hash_term (acc + 587, depth - 1, tot - 1) t
    | TCast (false, _,_) -> assert false
    (* TODO (NB) : Should check the magic values here to see if we can merge
       them *)
    | TAddrOf lv -> hash_term_lval (acc+190,depth-1,tot-1) lv
    | TStartOf lv -> hash_term_lval (acc+209,depth-1,tot-1) lv
    | Tapp (li,labs,apps) -> hash_app (acc,depth,tot) li labs apps
    | Tlambda(quants,t) ->
      let hash_var (acc,tot) lv =
        if tot = 0 then raise (StopRecursion acc)
        else (acc + Hashtbl.hash lv.lv_name,tot-1)
      in
      let (acc,tot) = List.fold_left hash_var (acc+247,tot-1) quants in
      hash_term (acc,depth-1,tot-1) t
    | TDataCons(ctor,args) ->
      let hash = acc + 266 + Hashtbl.hash ctor.ctor_name in
      let hash_one_term (acc,tot) t = hash_term (acc,depth-1,tot) t in
      List.fold_left hash_one_term (hash,tot-1) args
    | Tif(c,t1,t2) ->
      let hash1,tot1 = hash_predicate (acc+285,depth-1,tot) c in
      let hash2,tot2 = hash_term (hash1,depth-1,tot1) t1 in
      hash_term (hash2,depth-1,tot2) t2
    | Tat(t,l) ->
      let hash = acc + 304 + hash_label l in
      hash_term (hash,depth-1,tot-2) t
    | Tbase_addr (l,t) ->
      let hash = acc + 323 + hash_label l in
      hash_term (hash,depth-1,tot-2) t
    | Tblock_length (l,t) ->
      let hash = acc + 342 + hash_label l in
      hash_term (hash,depth-1,tot-2) t
    | Toffset (l,t) ->
      let hash = acc + 351 + hash_label l in
      hash_term (hash,depth-1,tot-2) t
    | Tnull -> acc+361, tot - 1
    | TUpdate(t1,off,t2) ->
      let hash1,tot1 = hash_term (acc+418,depth-1,tot-1) t1 in
      let hash2,tot2 = hash_term_offset (hash1,depth-1,tot1) off in
      hash_term (hash2,depth-1,tot2) t2
    | Ttypeof t -> hash_term (acc+437,depth-1,tot-1) t
    | Ttype t -> acc + 456 + Cil_datatype.TypByName.hash t, tot - 1
    | Tempty_set -> acc + 475, tot - 1
    | Tunion tl ->
      let hash_one_term (acc,tot) t = hash_term (acc,depth-1,tot) t in
      List.fold_left hash_one_term (acc+494,tot-1) tl
    | Tinter tl ->
      let hash_one_term (acc,tot) t = hash_term (acc,depth-1,tot) t in
      List.fold_left hash_one_term (acc+513,tot-1) tl
    | Tcomprehension (t,quants,pred) -> (* TODO: hash predicates *)
      let hash_var (acc,tot) lv =
        if tot = 0 then raise (StopRecursion acc)
        else (acc + Hashtbl.hash lv.lv_name,tot-1)
      in
      let (acc,tot) = List.fold_left hash_var (acc+532,tot-1) quants in
      let (acc,tot) =
        match pred with
        | None -> (acc,tot-1)
        | Some pred -> hash_predicate (acc,depth-1,tot-1) pred
      in
      hash_term (acc,depth-1,tot-1) t
    | Trange(t1,t2) ->
      let acc = acc + 551 in
      let acc,tot =
        match t1 with
          None -> acc,tot - 1
        | Some t -> hash_term (acc,depth-1,tot-2) t
      in
      if tot <= 0 then raise (StopRecursion acc)
      else
        (match t2 with
           None -> acc, tot - 1
         | Some t -> hash_term (acc,depth-1,tot-1) t)
    | Tlet(li,t) ->
      hash_term
        (acc + 570 + Hashtbl.hash li.l_var_info.lv_name, depth-1, tot-1)
        t
  end

and hash_app (acc,depth,tot) li labs apps =
  let hash1 = acc + 228 + Hashtbl.hash li.l_var_info.lv_name in
  let hash_lb (acc,tot) l =
    if tot = 0 then raise (StopRecursion acc) else (acc + hash_label l,tot - 1)
  in
  let hash_one_term (acc,tot) t = hash_term (acc,depth-1,tot) t in
  let res = List.fold_left hash_lb (hash1,tot-1) labs in
  List.fold_left hash_one_term res apps

and hash_term_lval (acc,depth,tot) (h,o) =
  if depth <= 0 || tot <= 0 then raise (StopRecursion acc)
  else begin
    let hash, tot = hash_term_lhost (acc, depth-1, tot - 1) h in
    hash_term_offset (hash, depth-1, tot) o
  end

and hash_term_lhost (acc,depth,tot) h =
  if depth<=0 || tot <= 0 then raise (StopRecursion acc)
  else begin
    match h with
    | TVar lv -> acc + Hashtbl.hash lv.lv_name, tot - 1
    | TResult t -> acc + 19 + Cil_datatype.TypByName.hash t, tot - 2
    | TMem t -> hash_term (acc+38,depth-1,tot-1) t
  end

and hash_term_offset (acc,depth,tot) o =
  if depth<=0 || tot <= 0 then raise (StopRecursion acc)
  else begin
    match o with
    | TNoOffset -> acc, tot - 1
    | TField(fi,o) ->
      hash_term_offset (acc+19+Hashtbl.hash fi.fname,depth-1,tot-1) o
    | TModel(mi,o) ->
      hash_term_offset
        (acc+31+Cil_datatype.Model_info.hash mi,depth-1,tot-1) o
    | TIndex (t,o) ->
      let hash, tot = hash_term (acc+37,depth-1,tot-1) t in
      hash_term_offset (hash,depth-1,tot) o
  end

and hash_predicate (acc,depth,tot) p =
  if depth <= 0 || tot <= 0 then raise (StopRecursion acc)
  else begin
    match p.pred_content with
    | Pfalse -> (tot-1, acc + 17)
    | Ptrue -> (tot-1, acc + 29)
    | Papp (li,labs,apps) -> hash_app (acc,depth,tot) li labs apps
    | Pseparated l ->
      let hash_one (acc,tot) t = hash_term (acc,depth - 1, tot) t in
      List.fold_left hash_one (acc + 37,tot-1) l
    | Prel (rel,t1,t2) ->
      let acc = acc + 43 + Hashtbl.hash rel in
      let (acc,tot) = hash_term (acc,depth-1,tot-1) t1 in
      hash_term (acc,depth-1,tot-1) t2
    | Pand (p1,p2) ->
      let (acc,tot) = hash_predicate (acc + 47, depth - 1, tot - 1) p1 in
      hash_predicate (acc,depth - 1, tot) p2
    | Por (p1,p2) ->
      let (acc,tot) = hash_predicate (acc + 53, depth - 1, tot - 1) p1 in
      hash_predicate (acc,depth - 1, tot) p2
    | Pxor (p1, p2) ->
      let (acc, tot) = hash_predicate (acc + 67, depth - 1, tot - 1) p1 in
      hash_predicate (acc, depth - 1, tot) p2
    | Pimplies (p1, p2) ->
      let (acc, tot) = hash_predicate (acc + 79, depth - 1, tot - 1) p1 in
      hash_predicate (acc, depth - 1, tot) p2
    | Piff (p1, p2) ->
      let (acc, tot) = hash_predicate (acc + 83, depth - 1, tot - 1) p1 in
      hash_predicate (acc, depth - 1, tot) p2
    | Pnot p -> hash_predicate (acc + 97, depth - 1, tot - 1) p
    | Pif (t,p1,p2) ->
      let (acc, tot) = hash_predicate (acc + 103, depth - 1, tot - 1) t in
      let (acc, tot) = hash_predicate (acc + 113, depth - 1, tot) p1 in
      hash_predicate (acc + 127, depth - 1, tot) p2
    | Plet (li, p) ->
      hash_predicate
        (acc + 147 + Hashtbl.hash li.l_var_info.lv_name, depth - 1, tot -1)
        p
    | Pforall (quant, p) ->
      let (acc, tot) = hash_predicate (acc+157, depth - 1, tot - 1) p in
      hash_quantifiers (acc, depth - 1, tot) quant
    | Pexists(quant, p) ->
      let (acc, tot) = hash_predicate (acc + 163, depth - 1, tot - 1) p in
      hash_quantifiers (acc, depth - 1, tot) quant
    | Pat (p, l) ->
      hash_predicate (acc + 173 + hash_label l, depth - 1, tot - 1) p
    | Pvalid_read (l, t) ->
      hash_term (acc + 187 + hash_label l, depth - 1, tot - 1) t
    | Pobject_pointer (l, t) ->
      hash_term (acc + 181 + hash_label l, depth - 1, tot - 1) t
    | Pvalid (l, t) ->
      hash_term (acc + 193 + hash_label l, depth - 1, tot - 1) t
    | Pvalid_function t -> hash_term (acc + 203, depth - 1, tot - 1) t
    | Pinitialized (l, t) ->
      hash_term (acc + 217 + hash_label l, depth - 1, tot - 1) t
    | Pdangling (l, t) ->
      hash_term (acc + 227 + hash_label l, depth - 1, tot - 1) t
    | Pallocable (l, t) ->
      hash_term (acc + 233 + hash_label l, depth - 1, tot - 1) t
    | Pfreeable (l, t) ->
      hash_term (acc + 247 + hash_label l, depth - 1, tot - 1) t
    | Pfresh (l1, l2, t1, t2) ->
      let (acc, tot) =
        hash_term
          (acc + 259 + hash_label l1 + hash_label l2, depth - 1, tot - 2) t1
      in
      hash_term (acc, depth-1, tot) t2
    | Paligned (l, n) ->
      let (acc,tot) = hash_term (acc + 263, depth - 1, tot - 1) l in
      hash_term (acc,depth - 1, tot) n
    | Ppointer_comparable (l, t1, t2) ->
      let (acc, tot) =
        hash_term
          (acc + 269 + hash_label l, depth - 1, tot - 2) t1
      in
      hash_term (acc, depth-1, tot) t2
  end

let hash_term t =
  try fst (hash_term (0,10,100) t)
  with StopRecursion h -> h

let hash_predicate p =
  try fst (hash_predicate (0,10,100) p)
  with StopRecursion h -> h

let rec compare_term t1 t2 =
  match t1.term_node, t2.term_node with
    TConst c1, TConst c2 -> Cil_datatype.Logic_constant.compare c1 c2
  | TConst _, _ -> 1
  | _,TConst _ -> -1
  | TLval l1, TLval l2 -> compare_tlval l1 l2
  | TLval _, _ -> 1
  | _, TLval _ -> -1
  | TSizeOf t1, TSizeOf t2 -> Cil_datatype.TypByName.compare t1 t2
  | TSizeOf _, _ -> 1
  | _, TSizeOf _ -> -1
  | TSizeOfE t1, TSizeOfE t2 -> compare_term t1 t2
  | TSizeOfE _, _ -> 1
  | _, TSizeOfE _ -> -1
  | TAlignOf t1, TAlignOf t2 -> Cil_datatype.TypByName.compare t1 t2
  | TAlignOf _, _ -> 1
  | _, TAlignOf _ -> -1
  | TAlignOfE t1, TAlignOfE t2 -> compare_term t1 t2
  | TAlignOfE _, _ -> 1
  | _, TAlignOfE _ -> -1
  | TUnOp (o1,t1), TUnOp(o2,t2) ->
    let res = Stdlib.compare o1 o2 in
    if res = 0 then compare_term t1 t2 else res
  | TUnOp _, _ -> 1
  | _, TUnOp _ -> -1
  | TBinOp(o1,l1,r1), TBinOp(o2,l2,r2) ->
    let res = Stdlib.compare o1 o2 in
    if res = 0 then
      let res = compare_term l1 l2 in
      if res = 0 then compare_term r1 r2 else res
    else res
  | TBinOp _, _ -> 1
  | _, TBinOp _ -> -1
  | TCast (false, ty1,t1), TCast (false, ty2,t2)
  | TCast (true, ty1,t1), TCast (true, ty2,t2) ->
    let res = Cil_datatype.Logic_type_ByName.compare ty1 ty2 in
    if res = 0 then compare_term t1 t2 else res
  | TCast (false,_,_), _ -> 1
  | _, TCast (false,_,_) -> -1
  | TCast(true,_,_), _ -> 1
  | _, TCast(true,_,_) -> -1
  | TAddrOf l1, TAddrOf l2 -> compare_tlval l1 l2
  | TAddrOf _, _ -> 1
  | _, TAddrOf _ -> -1
  | TStartOf l1, TStartOf l2 -> compare_tlval l1 l2
  | TStartOf _, _ -> 1
  | _, TStartOf _ -> -1
  | Tapp(f1,labels1, args1), Tapp(f2, labels2, args2) ->
    let res = compare_logic_signature f1 f2 in
    if res = 0 then
      let res = List.compare compare_logic_label labels1 labels2 in
      if res = 0 then List.compare compare_term args1 args2 else res
    else res
  | Tapp _, _ -> 1
  | _, Tapp _ -> -1
  | Tif(c1,t1,e1), Tif(c2,t2,e2) ->
    let res = compare_predicate c1 c2 in
    if res = 0 then
      let res = compare_term t1 t2 in
      if res = 0 then compare_term e1 e2 else res
    else res
  | Tif _, _ -> 1
  | _, Tif _ -> -1
  | Tbase_addr (l1,t1), Tbase_addr (l2,t2)
  | Tblock_length (l1,t1), Tblock_length (l2,t2)
  | Toffset (l1,t1), Toffset (l2,t2)
  | Tat(t1,l1), Tat(t2,l2) ->
    let res = compare_logic_label l1 l2 in
    if res = 0 then compare_term t1 t2 else res
  | Tbase_addr _, _ -> 1
  | _, Tbase_addr _ -> -1
  | Tblock_length _, _ -> 1
  | _, Tblock_length _ -> -1
  | Toffset _, _ -> 1
  | _, Toffset _ -> -1
  | Tat _, _ -> 1
  | _, Tat _ -> -1
  | Tnull, Tnull -> 0
  | Tnull, _ -> 1
  | _, Tnull -> -1
  | Tlambda (v1,t1), Tlambda(v2,t2) ->
    let res = List.compare compare_var v1 v2 in
    if res = 0 then compare_term t1 t2 else res
  | Tlambda _, _ -> 1
  | _, Tlambda _ -> -1
  | TUpdate(t1,i1,nt1), TUpdate(t2,i2,nt2) ->
    let res = compare_term t1 t2 in
    if res = 0 then
      let res = compare_offset i1 i2 in
      if res = 0 then compare_term nt1 nt2 else res
    else res
  | TUpdate _, _ -> 1
  | _, TUpdate _ -> -1
  | Ttypeof t1, Ttypeof t2 -> compare_term t1 t2
  | Ttypeof _, _ -> 1
  | _, Ttypeof _ -> -1
  | Ttype ty1, Ttype ty2 -> Cil_datatype.TypByName.compare ty1 ty2
  | Ttype _, _ -> 1
  | _, Ttype _ -> -1
  | TDataCons(ci1,prms1), TDataCons(ci2,prms2) ->
    let res = compare_logic_ctor_info ci1 ci2 in
    if res = 0 then List.compare compare_term prms1 prms2 else res
  | TDataCons _, _ -> 1
  | _, TDataCons _ -> -1
  | Tempty_set, Tempty_set -> 0
  | Tempty_set, _ -> 1
  | _, Tempty_set -> -1
  | (Tunion l1, Tunion l2) | (Tinter l1, Tinter l2) ->
    List.compare compare_term l1 l2
  | Tunion _, _ -> 1
  | _, Tunion _ -> -1
  | Tinter _, _ -> 1
  | _, Tinter _ -> -1
  | Tcomprehension(e1,q1,p1), Tcomprehension(e2,q2,p2) ->
    let res = compare_term e1 e2 in
    if res = 0 then
      let res = List.compare compare_var q1 q2 in
      if res = 0 then compare_opt compare_predicate p1 p2 else res
    else res
  | Tcomprehension _, _ -> 1
  | _, Tcomprehension _ -> -1
  | Trange(l1,h1), Trange(l2,h2) ->
    let res = compare_opt compare_term l1 l2 in
    if res = 0 then compare_opt compare_term h1 h2 else res
  | Trange _, _ -> 1
  | _, Trange _ -> -1
  | Tlet(d1,b1), Tlet(d2,b2) ->
    let res = compare_logic_info d1 d2 in
    if res = 0 then compare_term b1 b2 else res

and compare_logic_info l1 l2 =
  let res = compare_logic_signature l1 l2 in
  if res = 0 then compare_logic_body l1.l_body l2.l_body else res

and compare_logic_body b1 b2 =
  match b1,b2 with
  | LBnone, LBnone -> 0
  | LBnone, _ -> 1
  | _, LBnone -> -1
  | LBreads l1, LBreads l2 ->
    List.compare compare_identified_term l1 l2
  | LBreads _, _ -> 1
  | _, LBreads _ -> -1
  | LBterm t1, LBterm t2 -> compare_term t1 t2
  | LBterm _, _ -> 1
  | _, LBterm _ -> -1
  | LBpred p1, LBpred p2 -> compare_predicate p1 p2
  | LBpred _, _ -> 1
  | _, LBpred _ -> -1
  | LBinductive l1, LBinductive l2 ->
    List.compare compare_indcase l1 l2

and compare_indcase (id1,labs1,typs1,p1) (id2,labs2,typs2,p2) =
  let res = String.compare id1 id2 in
  if res = 0 then
    let res = List.compare compare_logic_label labs1 labs2 in
    if res = 0 then
      let res =
        List.compare String.compare typs1 typs2
      in
      if res = 0 then compare_predicate p1 p2 else res
    else res
  else res

and compare_tlval (h1,o1) (h2,o2) =
  let res = compare_lhost h1 h2 in
  if res = 0 then compare_offset o1 o2 else res

and compare_lhost h1 h2 =
  match h1, h2 with
  | TVar v1, TVar v2 -> compare_var v1 v2
  | TVar _, _ -> 1
  | _, TVar _ -> -1
  | TMem t1, TMem t2 -> compare_term t1 t2
  | TMem _, _ -> 1
  | _, TMem _ -> -1
  | TResult t1, TResult t2 -> Cil_datatype.TypByName.compare t1 t2

and compare_offset o1 o2 =
  match o1, o2 with
  | TNoOffset, TNoOffset -> 0
  | TNoOffset, _ -> 1
  | _, TNoOffset -> -1
  | TField (f1,o1), TField(f2,o2) ->
    let res = String.compare f1.fname f2.fname in
    if res = 0 then compare_offset o1 o2 else res
  | TField _, _ -> 1
  | _, TField _ -> -1
  | TModel(f1,o1), TModel(f2,o2) ->
    let res = String.compare f1.mi_name f2.mi_name in
    if res = 0 then compare_offset o1 o2 else res
  | TModel _, _ -> 1
  | _, TModel _ -> -1
  | TIndex(t1,o1), TIndex(t2,o2) ->
    let res = compare_term t1 t2 in
    if res = 0 then compare_offset o1 o2 else res

and compare_predicate_node p1 p2 =
  match p1, p2 with
  | Pfalse, Pfalse -> 0
  | Pfalse, _ -> 1
  | _, Pfalse -> -1
  | Ptrue, Ptrue -> 0
  | Ptrue, _ -> 1
  | _, Ptrue -> -1
  | Papp(i1,labels1,args1), Papp(i2,labels2,args2) ->
    let res = compare_logic_signature i1 i2 in
    if res = 0 then
      let res = List.compare compare_logic_label labels1 labels2 in
      if res = 0 then List.compare compare_term args1 args2 else res
    else res
  | Papp _, _ -> 1
  | _, Papp _ -> -1
  | Prel(r1,lt1,rt1), Prel(r2,lt2,rt2) ->
    let res = Stdlib.compare r1 r2 in
    if res = 0 then
      let res = compare_term lt1 lt2 in
      if res = 0 then compare_term rt1 rt2 else res
    else res
  | Prel _, _ -> 1
  | _, Prel _ -> -1
  | Pand(lp1,rp1), Pand(lp2,rp2) | Por(lp1,rp1), Por(lp2,rp2)
  | Pxor (lp1,rp1), Pxor(lp2,rp2) | Pimplies(lp1,rp1), Pimplies(lp2,rp2)
  | Piff(lp1,rp1), Piff(lp2,rp2) ->
    let res = compare_predicate lp1 lp2 in
    if res = 0 then compare_predicate rp1 rp2 else res
  | Pand _, _ -> 1
  | _, Pand _ -> -1
  | Por _, _ -> 1
  | _, Por _ -> -1
  | Pxor _, _ -> 1
  | _, Pxor _ -> -1
  | Pimplies _, _ -> 1
  | _, Pimplies _ -> -1
  | Piff _, _ -> 1
  | _, Piff _ -> -1
  | Pnot p1, Pnot p2 -> compare_predicate p1 p2
  | Pnot _, _ -> 1
  | _, Pnot _ -> -1
  | Pif (c1,t1,e1), Pif(c2,t2,e2) ->
    let res = compare_predicate c1 c2 in
    if res = 0 then
      let res = compare_predicate t1 t2 in
      if res = 0 then compare_predicate e1 e2 else res
    else res
  | Pif _, _ -> 1
  | _, Pif _ -> -1
  | Plet (d1,p1), Plet(d2,p2) ->
    let res = compare_logic_info d1 d2 in
    if res = 0 then compare_predicate p1 p2 else res
  | Plet _, _ -> 1
  | _, Plet _ -> -1
  | Pforall(q1,p1), Pforall(q2,p2) | Pexists(q1,p1), Pexists(q2,p2) ->
    let res = List.compare compare_var q1 q2 in
    if res = 0 then compare_predicate p1 p2 else res
  | Pforall _, _ -> 1
  | _, Pforall _ -> -1
  | Pexists _, _ -> 1
  | _, Pexists _ -> -1
  | Pat(p1,l1), Pat(p2,l2) ->
    let res = compare_logic_label l1 l2 in
    if res = 0 then compare_predicate p1 p2 else res
  | Pat _, _ -> 1
  | _, Pat _ -> -1
  | Pallocable (l1,t1), Pallocable (l2,t2)
  | Pfreeable (l1,t1), Pfreeable (l2,t2)
  | Pvalid (l1,t1), Pvalid (l2,t2)
  | Pvalid_read (l1,t1), Pvalid_read (l2,t2)
  | Pobject_pointer (l1,t1), Pobject_pointer (l2,t2)
  | Pinitialized (l1,t1), Pinitialized (l2,t2)
  | Pdangling (l1,t1), Pdangling (l2,t2) ->
    let res = compare_logic_label l1 l2 in
    if res = 0 then compare_term t1 t2 else res
  | Paligned (t1,n1), Paligned (t2,n2) ->
    let res = compare_term t1 t2 in
    if res = 0 then compare_term n1 n2
    else res
  | Pallocable _, _ -> 1
  | _, Pallocable _ -> -1
  | Pfreeable _, _ -> 1
  | _, Pfreeable _ -> -1
  | Pvalid _, _ -> 1
  | _, Pvalid _ -> -1
  | Pvalid_read _, _ -> 1
  | _, Pvalid_read _ -> -1
  | Pobject_pointer _, _ -> 1
  | _, Pobject_pointer _ -> -1
  | Pinitialized _, _ -> 1
  | _, Pinitialized _ -> -1
  | Pdangling _, _ -> 1
  | _, Pdangling _ -> -1
  | Paligned _, _ -> 1
  | _, Paligned _ -> -1
  | Pvalid_function t1, Pvalid_function t2 ->
    compare_term t1 t2
  | Pvalid_function _, _ -> 1
  | _, Pvalid_function _ -> -1
  | Pfresh (l1,m1,t1,n1), Pfresh (l2,m2,t2,n2) ->
    let res = compare_logic_label l1 l2 in
    if res = 0 then
      let res = compare_logic_label m1 m2 in
      if res = 0 then
        let res = compare_term t1 t2 in
        if res = 0 then compare_term n1 n2 else res
      else res
    else res
  | Pfresh _, _ -> 1
  | _, Pfresh _ -> -1
  | Ppointer_comparable (l1,t11,t12), Ppointer_comparable (l2,t21,t22) ->
    let res = compare_logic_label l1 l2 in
    if res = 0 then
      let res = compare_term t11 t21 in
      if res = 0 then compare_term t12 t22 else res
    else res
  | Ppointer_comparable _, _ -> 1
  | _, Ppointer_comparable _ -> -1
  | Pseparated(seps1), Pseparated(seps2) ->
    List.compare compare_term seps1 seps2

and compare_predicate pred1 pred2 =
  let res = List.compare String.compare pred1.pred_name pred2.pred_name in
  if res = 0 then compare_predicate_node pred1.pred_content pred2.pred_content else res

(* unused for now *)
(* and compare_identified_predicate p1 p2 =
   let res = List.compare String.compare p1.ip_name p2.ip_name in
   if res = 0 then compare_predicate p1.ip_content p2.ip_content else res
*)
and compare_identified_term l1 l2 = compare_term l1.it_content l2.it_content

let get_behavior_names spec =
  List.fold_left (fun acc b ->  b.b_name::acc) [] spec.spec_behavior

let merge_allocation fa1 fa2 =
  if is_same_allocation fa1 fa2 then fa1
  else
    match (fa1,fa2) with
    | FreeAllocAny, _ -> fa2
    | _, FreeAllocAny -> fa1
    | FreeAlloc([],a),FreeAlloc(f,[])
    | FreeAlloc(f,[]),FreeAlloc([],a) -> FreeAlloc(f,a);
    | _ ->
      Kernel.warning ~once:true ~current:true
        "incompatible allocations clauses. Keeping only the first one.";
      fa1

let concat_allocation fa1 fa2 =
  if is_same_allocation fa1 fa2 then fa1
  else
    match (fa1,fa2) with
    | FreeAllocAny, _ -> fa2
    | _, FreeAllocAny -> fa1
    | FreeAlloc(f1,a1),FreeAlloc(f2,a2) -> FreeAlloc(f1@f2,a1@a2)

(* Merge two from clauses (arguments of constructor Writes). For each assigned
   location, find the From clauses and verify that they are equal. This avoids
   duplicates. Beware: this is quadratic in case of mismatch between the two
   assigns lists. However, in most cases the lists are the same *)
let merge_assigns_list l1 l2 =
  (* Find [asgn] in the list of from clauses given as second argument *)
  let rec matches asgn = function
    | [] -> None, []
    | (asgn', _ as hd) :: q ->
      if is_same_identified_term asgn asgn' then
        Some hd, q  (* Return matching from clause *)
      else
        let r, l = matches asgn q in (* Search further on *)
        r, hd :: l
  in
  let rec aux l1 l2 = match l1, l2 with
    | [], [] -> [] (* Merge finished *)
    | [], _ :: _ -> aux l2 l1 (* to get the warnings on the elements of l2 *)
    | (asgn1, from1 as cl1) :: q1, l2 ->
      match matches asgn1 l2 with
      | None, l2 -> (* asgn1 is only in l1 *)
        (* Warn only if asgn1 is not \result, as \result is only
           useful to specify a \from clause (and is removed without one)*)
        if not (Logic_const.is_result asgn1.it_content) then begin
          let loc = asgn1.it_content.term_loc in
          Kernel.warning ~once:true ~loc
            "location %a is not present in all assigns clauses"
            !Cil.pp_identified_term_ref asgn1;
        end;
        (asgn1, from1) :: aux q1 l2
      | Some (asgn2, from2 as cl2), q2 ->
        (* asgn1 is in l1 and l2. Check the from clauses *)
        if is_same_deps from1 from2 || from2 = FromAny then
          cl1 :: aux q1 q2
        else if from1 = FromAny then
          cl2 :: aux q1 q2
        else begin
          let loc1 = asgn1.it_content.term_loc in
          let loc2 = asgn2.it_content.term_loc in
          Kernel.warning ~once:true ~loc:loc1
            "@[incompatible@ from@ clauses (%a:'%a'@ and@ %a:'%a').@ \
             Keeping@ only@ the first@ one.@]"
            Fileloc.pretty loc1 !Cil.pp_from_ref cl1
            Fileloc.pretty loc2 !Cil.pp_from_ref cl2;
          cl1 :: aux q1 q2
        end
  in
  aux l1 l2

let merge_assigns a1 a2 =
  if is_same_assigns a1 a2 then a1
  else
    match (a1,a2) with
    | WritesAny, _ -> a2
    | _, WritesAny -> a1
    | Writes l1, Writes l2 -> Writes (merge_assigns_list l1 l2)

let concat_assigns a1 a2 =
  match a1,a2 with
  | WritesAny, _ | _, WritesAny -> WritesAny
  | Writes l1, Writes l2 -> Writes (l1 @ l2)

let merge_ip_list l1 l2 =
  List.fold_right
    (fun p acc ->
       if List.exists (fun x -> is_same_identified_predicate p x) acc then acc
       else p::acc)
    l1 l2

let merge_post_cond l1 l2 =
  List.fold_right
    (fun (k1,p1 as pc) acc ->
       if
         List.exists
           (fun (k2,p2) -> k1 = k2 && is_same_identified_predicate p1 p2) acc
       then acc
       else pc::acc)
    l1 l2

let pp_old_loc fmt oldloc =
  if Fileloc.is_empty oldloc then
    Format.ifprintf fmt ""
  else
    Format.fprintf fmt " (old location: %a)"
      Fileloc.pretty oldloc

let merge_behaviors ?(oldloc=Kernel.gen_loc) ~silent old_behaviors fresh_behaviors =
  old_behaviors @
  (List.filter
     (fun b ->
        try
          let old_b = List.find (fun x -> x.b_name = b.b_name) old_behaviors in
          if not (is_same_behavior b old_b) then begin
            if not silent then
              Kernel.warning ~current:true "found two %s%a. Merging them%t"
                (if Cil.is_default_behavior b then "contracts"
                 else "behaviors named " ^ b.b_name)
                pp_old_loc oldloc
                (fun fmt ->
                   if Kernel.debug_atleast 1 then
                     Format.fprintf fmt ":@ @[%a@]@ vs.@ @[%a@]"
                       !Cil.pp_behavior_ref b !Cil.pp_behavior_ref old_b)
            ;
            old_b.b_assumes <- merge_ip_list old_b.b_assumes b.b_assumes;
            old_b.b_requires <- merge_ip_list old_b.b_requires b.b_requires;
            old_b.b_post_cond <-
              merge_post_cond old_b.b_post_cond b.b_post_cond;
            old_b.b_assigns <- merge_assigns old_b.b_assigns b.b_assigns;
            old_b.b_allocation <- merge_allocation old_b.b_allocation b.b_allocation;
          end ;
          false
        with Not_found -> true)
     fresh_behaviors)

let merge_funspec ?(oldloc=Kernel.gen_loc) ?(silent_about_merging_behav=false) old_spec fresh_spec =
  if not (is_same_spec old_spec fresh_spec || Cil.is_empty_funspec fresh_spec)
  then
    if Cil.is_empty_funspec old_spec then begin
      old_spec.spec_terminates <- fresh_spec.spec_terminates;
      old_spec.spec_behavior <- fresh_spec.spec_behavior;
      old_spec.spec_complete_behaviors <- fresh_spec.spec_complete_behaviors;
      old_spec.spec_disjoint_behaviors <- fresh_spec.spec_disjoint_behaviors;
      old_spec.spec_variant <- fresh_spec.spec_variant;
    end else begin
      old_spec.spec_behavior <-
        merge_behaviors ~oldloc ~silent:silent_about_merging_behav
          old_spec.spec_behavior fresh_spec.spec_behavior ;
      (match old_spec.spec_variant,fresh_spec.spec_variant with
       | None,None -> ()
       | Some _, None -> ()
       | None, Some _ -> old_spec.spec_variant <- fresh_spec.spec_variant
       | Some _old, Some _fresh ->
         Kernel.warning ~current:true
           "found two variants for function specification%a. \
            Keeping only the first one."
           pp_old_loc oldloc);
      (match old_spec.spec_terminates, fresh_spec.spec_terminates with
       | None, None -> ()
       | Some p1, Some p2 when is_same_identified_predicate p1 p2 -> ()
       | _ ->
         Kernel.warning ~current:true
           "found two different terminates clauses \
            for function specification%a. Keeping only the first one"
           pp_old_loc oldloc);
      old_spec.spec_complete_behaviors <-
        List.fold_left (fun acc b ->
            if List.mem b old_spec.spec_complete_behaviors then acc
            else b::acc)
          old_spec.spec_complete_behaviors
          fresh_spec.spec_complete_behaviors ;
      old_spec.spec_disjoint_behaviors <-
        List.fold_left (fun acc b ->
            if List.mem b old_spec.spec_disjoint_behaviors then acc
            else b::acc)
          old_spec.spec_disjoint_behaviors
          fresh_spec.spec_disjoint_behaviors

    end

let clear_funspec spec =
  let tmp = Cil.empty_funspec () in
  spec.spec_terminates <- tmp.spec_terminates;
  spec.spec_behavior <- tmp.spec_behavior;
  spec.spec_complete_behaviors <- tmp.spec_complete_behaviors;
  spec.spec_disjoint_behaviors <- tmp.spec_disjoint_behaviors;
  spec.spec_variant <- tmp.spec_variant

let lhost_c_type thost =
  let extract_ctype lty =
    let rec get = function
      | Ctype typ -> Some typ
      | Ltype (tdef,_) as ty when Ast_types.Acsl.is_unrollable_ltdef tdef ->
        get (Ast_types.Acsl.unroll_ltdef ty)
      | Ltype _ | Lvar _ | Lboolean | Linteger | Lreal | Larrow _ -> None
    in
    match Ast_types.Acsl.plain_or_set get lty with
    | None ->
      Kernel.fatal "[lhost_c_type] logic type %a does not represent a C type"
        !Cil.pp_logic_type_ref lty
    | Some ty ->
      ty
  in
  match thost with
  | TVar v -> extract_ctype v.lv_type
  | TMem t ->
    let ty = extract_ctype t.term_type in
    (match Ast_types.C.unroll_node ty with
     | TPtr ty -> ty
     | _ -> assert false)
  | TResult ty -> ty

let use_predicate = function Assert | Admit -> true | Check -> false
let verify_predicate = function Assert | Check -> true | Admit -> false

let is_assert ca =
  match ca.annot_content with AAssert (_, p) -> p.tp_kind = Assert | _ -> false

let is_check ca =
  match ca.annot_content with AAssert (_, p) -> p.tp_kind = Check | _ -> false

let is_admit ca =
  match ca.annot_content with AAssert (_, p) -> p.tp_kind = Admit | _ -> false

let is_contract ca =
  match ca.annot_content with AStmtSpec _ -> true | _ -> false

let is_stmt_invariant ca =
  match ca.annot_content with  AInvariant(_,f,_) -> not f | _ -> false

let is_loop_invariant ca =
  match ca.annot_content with AInvariant(_,f,_) -> f | _ -> false

let is_invariant ca =
  match ca.annot_content with AInvariant _ -> true | _ -> false

let is_variant ca =
  match ca.annot_content with AVariant _ -> true | _ -> false

let is_allocation ca =
  match ca.annot_content with AAllocation _ -> true | _ -> false

let is_assigns ca =
  match ca.annot_content with AAssigns _ -> true | _ -> false

let is_loop_extension ca =
  match ca.annot_content with AExtended (_,is_loop,_) -> is_loop | _ -> false

let is_loop_annot s =
  is_loop_invariant s || is_assigns s || is_allocation s ||
  is_variant s || is_loop_extension s

let is_trivial_annotation a =
  match a.annot_content with
  | AAssert (_,a) -> is_trivially_true a.tp_statement
  | AStmtSpec _ | AInvariant _ | AVariant _
  | AAssigns _| AAllocation _ | AExtended _
    -> false

let extract_contract l =
  List.fold_right
    (fun ca l -> match ca.annot_content with
         AStmtSpec (l1,spec) -> (l1,spec) :: l | _ -> l) l []

class complete_types =
  object(self)
    inherit Cil.nopCilVisitor
    method private insert_cast_app li args =
      let rec insert_cast typs terms (changed, args') =
        match typs, terms with
        | [], [] -> if changed then List.rev args' else args
        | [], rest -> if changed then List.rev args' @ rest else args
        | _, [] -> if changed then List.rev args' else args
        | { lv_type = typ } :: typs, t :: terms ->
          let t' =
            match Ast_types.Acsl.unroll typ with
            | Ctype typ -> mk_cast typ t
            | _ -> t
          in
          insert_cast typs terms (changed || t != t', t' :: args')
      in
      insert_cast li.l_profile args (false, [])

    method private insert_cast_term t =
      match t.term_node with
      | Tapp (li, labs, args) ->
        let args' = self#insert_cast_app li args in
        { t with term_node = Tapp(li,labs,args') }
      | _ -> t

    method private insert_cast_pred p =
      match p.pred_content with
      | Papp (li, labs, args) ->
        let args' = self#insert_cast_app li args in
        { p with pred_content = Papp(li,labs,args') }
      | _ -> p

    method! vpredicate _ = Cil.DoChildrenPost self#insert_cast_pred

    method! vterm t =
      match t.term_node with
      | TLval (TVar v, TNoOffset)
        when Ast_types.Acsl.plain_or_set_ctype Cil.isCompleteType v.lv_type &&
             not (Ast_types.Acsl.plain_or_set_ctype Cil.isCompleteType t.term_type) ->
        Cil.ChangeDoChildrenPost({ t with term_type = v.lv_type }, fun x -> x)
      | _ -> Cil.DoChildrenPost self#insert_cast_term

    method! vinst = function
      | Code_annot _ -> Cil.DoChildren
      | _ -> Cil.SkipChildren

    method! vexpr _ = Cil.SkipChildren
    method! vlval _ = Cil.SkipChildren
    method! vtype _ = Cil.SkipChildren
    method! vinit _ _ _ = Cil.SkipChildren
  end

let complete_types f = Cil.visitCilFile (new complete_types) f

let pointer_comparable ?loc ?(label=Logic_const.here_label) t1 t2 =
  let add_cast t =
    match Ast_types.Acsl.unroll_ltdef t.term_type with
    | Ctype ty ->
      (match Ast_types.C.unroll_deep_node ty with
       | TPtr _ -> t
       | TInt _ | TFloat _ | TEnum _ ->
         (* Value may emit pointer_comparable alarms on anything that
            may be compared. We cast scalar to void* to account for
            this *)
         mk_cast ~loc:t.term_loc Cil_const.voidPtrType t
       | TVoid | TFun _ | TNamed _ | TComp _ | TBuiltin_va_list
       | TArray _ (* in logic array do not decay implicitly into pointers. *) ->
         Kernel.fatal "Trying to call \\pointer_comparable on non-pointer value"
      )
    | _ ->
      Kernel.fatal
        "Trying to call \\pointer_comparable on non-C pointer type value"
  in
  let t1 = add_cast t1 in
  let t2 = add_cast t2 in
  Logic_const.ppointer_comparable ?loc (label, t1, t2)

let is_min_max_function name li =
  li.l_var_info.lv_name = name &&
  match li.l_profile with
  | [e] ->
    Cil_datatype.Logic_type.equal e.lv_type (Ast_types.Acsl.make_set Linteger)
  | _ -> false
let is_max_function li = is_min_max_function "\\max" li
let is_min_function li = is_min_max_function "\\min" li


let rec constFoldTermToInt ?(machdep=true) (e: term) : Z.t option =
  match e.term_node with
  | TBinOp(bop, e1, e2) -> constFoldBinOpToInt ~machdep bop e1 e2
  | TUnOp(unop, e) -> constFoldUnOpToInt ~machdep unop e
  | TConst(LChr c) -> Some (Cil.charConstToInt c)
  | TConst(LEnum {eival = v}) -> Cil.constFoldToInt ~machdep v
  | TConst (Boolean b) -> Some (if b then Z.one else Z.zero)
  | TConst (Integer (i, _)) -> Some i
  | TConst (LReal _ | LWStr _ | LStr _) -> None
  | TSizeOf typ -> constFoldSizeOfToInt ~machdep typ
  | TSizeOfE t -> begin
      match Ast_types.Acsl.unroll t.term_type with
      | Ctype typ -> constFoldSizeOfToInt ~machdep typ
      | _ -> None
    end
  | TAlignOf t -> begin
      try Some (Z.of_int (Cil.bytesAlignOf t))
      with Cil.SizeOfError _ -> None
    end
  | TAlignOfE _ -> None (* exp case is very complex, and possibly incorrect *)
  | TCast (false, Ctype typ, e) -> constFoldCastToInt ~machdep typ e
  | TCast (true, Linteger, e) -> constFoldTermToInt ~machdep e
  | Toffset (_, t) -> if machdep then constFoldToffset t else None
  | Tnull -> Some Z.zero
  | Tapp (li, _, [{term_node = (Tunion args |
                                TCast (true, _, {term_node = Tunion args}))}])
    when is_max_function li ->
    constFoldMinMax ~machdep Z.max args
  | Tapp (li, _, [{term_node = (Tunion args |
                                TCast (true, _, {term_node = Tunion args}))}])
    when is_min_function li ->
    constFoldMinMax ~machdep Z.min args
  | Tif ({pred_content = Prel (rel, op1, op2)}, t1, t2) ->
    let open Option.Operators in
    let* int1 = constFoldTermToInt ~machdep op1 in
    let* int2 = constFoldTermToInt ~machdep op2 in
    let cmp = match rel with
        Rlt -> (<) | Rgt -> (>) | Rle -> (<=) | Rge -> (>=) | Req -> (=) | Rneq -> (<>)
    in
    constFoldTermToInt ~machdep (if cmp int1 int2 then t1 else t2)

  | TLval _ | TAddrOf _ | TStartOf _ | Tapp _ | Tlambda _ | TDataCons _
  | Tif _ | Tat _ | Tbase_addr _ | Tblock_length _
  | TUpdate _ | Ttypeof _ | Ttype _ | Tempty_set | Tunion _ | Tinter _
  | Tcomprehension _ | Trange _ | Tlet _
  | TCast _ ->
    None

and constFoldCastToInt ~machdep typ e =
  try
    let ik = match Ast_types.C.unroll_node typ with
      | TInt ik -> ik
      | TPtr _ -> Machine.uintptr_kind ()
      | TEnum ei -> ei.ekind
      | _ -> raise Exit
    in
    match constFoldTermToInt ~machdep e with
    | Some i  -> Some (fst (Cil.truncateInteger64 ik i))
    | _ -> None
  with Exit -> None

and constFoldSizeOfToInt ~machdep typ =
  if machdep then
    try Some (Z.of_int (Cil.bytesSizeOf typ))
    with Cil.SizeOfError _ -> None
  else None

and constFoldUnOpToInt ~machdep unop e =
  let i = constFoldTermToInt ~machdep e in
  match i with
  | None -> None
  | Some i ->
    match unop with
    | Neg -> Some (Z.neg i)
    | BNot -> Some (Z.lognot i)
    | LNot ->
      Some (if Z.is_zero i then Z.one else Z.zero)

and rocq_fold_div_mod ~is_mod i1 i2 =
  let module AT = Frama_c_verified_non_eva_cores.Acsl_typing_core_rocq in
  let op = if is_mod then AT.FMod else AT.FDiv in
  AT.api_fold (AT.FBin (op, AT.FK i1, AT.FK i2))

and constFoldBinOpToInt ~machdep bop e1 e2 =
  match constFoldTermToInt ~machdep e1, constFoldTermToInt ~machdep e2 with
  | Some i1, Some i2 -> begin
      let comp op = Some (if op i1 i2 then Z.one else Z.zero) in
      let logic op =
        let b1 = not (Z.is_zero i1) and b2 = not (Z.is_zero i2) in
        Some (if op b1 b2 then Z.one else Z.zero)
      in
      match bop with
      | PlusA -> Some (Z.add i1 i2)
      | MinusA -> Some (Z.sub i1 i2)
      | PlusPI | MinusPI | MinusPP -> None
      | Mult -> Some (Z.mul i1 i2)
      | Div ->
        (* Verified drop-in (AcslTyping_core, issue #238): C truncating div,
           total on zero divisor via Acsl_typing_core_rocq.api_fold. *)
        rocq_fold_div_mod ~is_mod:false i1 i2
      | Mod ->
        rocq_fold_div_mod ~is_mod:true i1 i2
      | BAnd -> Some (Z.logand i1 i2)
      | BOr -> Some (Z.logor i1 i2)
      | BXor -> Some (Z.logxor i1 i2)

      | Shiftlt when Z.(geq i2 zero) -> Some (Z.shift_left_z i1 i2)
      | Shiftrt when Z.(geq i2 zero) -> Some (Z.shift_right_z i1 i2)
      | Shiftlt | Shiftrt -> None

      | Cil_types.Eq -> comp Z.equal
      | Cil_types.Ne -> comp (fun i1 i2 -> not (Z.equal i1 i2))
      | Cil_types.Le -> comp Z.leq
      | Cil_types.Ge -> comp Z.geq
      | Cil_types.Lt -> comp Z.lt
      | Cil_types.Gt -> comp Z.gt

      | LAnd -> logic (&&)
      | LOr -> logic (||)

    end
  | None, _ | _, None -> None

(* [t] is the argument of [\offset] *)
and constFoldToffset t =
  match t.term_node with
  | TStartOf (TVar v, offset) | TAddrOf (TVar v, offset) -> begin
      try
        let start, _width = bitsLogicOffset v.lv_type offset in
        let size_char = 8z in
        if Z.(is_zero (erem start size_char)) then
          Some (Z.ediv start size_char)
        else None (* bitfields *)
      with Cil.SizeOfError _ -> None
    end
  | _ -> None

(* This function supposes that ~machdep is [true] *)
and bitsLogicOffset ltyp off : Z.t * Z.t =
  let rec loopOff typ width start = function
    | TNoOffset -> start, width
    | TIndex(e, off) -> begin
        let ei = match constFoldTermToInt e with
          | Some i -> i
          | None -> raise (Cil.SizeOfError ("Index is not constant", typ))
        in
        let typ_e = Ast_types.C.direct_array_element typ in
        let size_e = Z.of_int (Cil.bitsSizeOf typ_e) in
        loopOff typ size_e (Z.(add start (mul ei size_e))) off
      end
    | TField(f, off) ->
      if f.fcomp.cstruct then begin
        (* Force the computation of the fields fsize_in_bits and
           foffset_in_bits *)
        ignore (Cil.bitsOffset typ (Field (f, NoOffset)));
        let size = Z.of_int (Option.get f.fsize_in_bits) in
        let offset_f = Z.of_int (Option.get f.foffset_in_bits) in
        loopOff f.ftype size (Z.add start offset_f) off
      end
      else
        (* All union fields start at offset 0 *)
        loopOff f.ftype (Z.of_int (Cil.bitsSizeOf f.ftype)) start off
    | TModel _ -> raise (Cil.SizeOfError ("bitsLogicOffset on model field", typ))
  in
  match Ast_types.Acsl.unroll ltyp with
  | Ctype typ -> loopOff typ Z.zero Z.zero off
  | _ -> raise (Cil.SizeOfError ("bitsLogicOffset on logic type", Cil_const.voidPtrType))

(* Handle \min(\union(args)) or \max(\union(args)), depending on [f] *)
and constFoldMinMax ~machdep f args =
  match args with
  | [] -> None (* meaningless, cannot simplify *)
  | arg :: args ->
    let aux res t =
      match res, constFoldTermToInt ~machdep t with
      | None, _ | _, None -> None
      | Some i, Some i' -> Some (f i i')
    in
    List.fold_left aux (constFoldTermToInt ~machdep arg) args

let rec fold_itv f b e acc =
  if Z.equal b e then f acc b
  else fold_itv f (Z.succ b) e (f acc b)

(* Find the initializer for index [i] in [init] *)
let find_init_by_index init i =
  let same_offset (off, _) = match off with
    | Index (i', NoOffset) ->
      Z.equal i (Option.get (Cil.isInteger i'))
    | _ -> false
  in
  snd (List.find same_offset init)

(* Find the initializer for field [f] in [init] *)
let find_init_by_field init f =
  let same_offset (off, _) = match off with
    | Field (f', NoOffset) -> f == f'
    | _ -> false
  in
  snd (List.find same_offset init)

exception CannotSimplify

(* Evaluate the bounds of the range [b..e] as constants. The array being
   indexed has type [typ]. If [b] or [e] are not specified, use default
   values. *)
let const_fold_trange_bounds typ b e =
  let extract = function None -> raise CannotSimplify | Some i -> i in
  let b = match b with
    | Some tb -> extract (constFoldTermToInt tb)
    | None -> Z.zero
  in
  let e = match e with
    | Some te -> extract (constFoldTermToInt te)
    | None ->
      match Ast_types.C.unroll_node typ with
      | TArray (_, Some size) ->
        Z.pred (extract (Cil.isInteger size))
      | _ -> raise CannotSimplify
  in
  b, e

let extract = function None -> raise CannotSimplify | Some i -> i

let lift_set_index f i typ =
  let module S = Z.Set in
  let add_index acc i = S.union acc (f i) in
  match i.term_node with
  | Tunion tl ->
    let conv t = extract (constFoldTermToInt t) in
    List.fold_left add_index S.empty (List.map conv tl)
  | Trange (b, e) ->
    let b, e = const_fold_trange_bounds typ b e in
    fold_itv add_index b e S.empty
  | _ ->
    let i = extract (constFoldTermToInt i) in
    add_index S.empty i

(** Find the value corresponding to the logic offset [loff] inside the
    initializer [init]. Zero is used as a default value when the initializer is
    incomplete. [loff] must have an integral type. Returns a set of values
    when [loff] contains ranges. *)
let find_initial_value init loff =
  let module S = Z.Set in
  let rec aux loff init =
    match loff, init with
    | TNoOffset, SingleInit e -> S.singleton (extract (Cil.constFoldToInt e))
    | TIndex (i, loff), CompoundInit (typ, l) ->
      (* Add the initializer at offset [Index(i, loff)] to [acc]. *)
      let single_index i =
        try aux loff (find_init_by_index l i)
        with Not_found -> S.singleton Z.zero
      in
      lift_set_index single_index i typ
    | TField (f, loff), CompoundInit (_, l) ->
      if f.fcomp.cstruct then
        try aux loff (find_init_by_field l f)
        with Not_found -> S.singleton Z.zero
      else (* too complex, a value might be written through another field *)
        raise CannotSimplify
    | TNoOffset, CompoundInit _
    | (TIndex _ | TField _), SingleInit _ -> assert false
    | TModel _, _ -> raise CannotSimplify
  in
  try
    match init with
    | None -> Some (S.singleton Z.zero)
    | Some (CInit init) -> Some (aux loff init)
    | Some (StrInit (Str s)) ->
      (match loff with
       | TIndex(t,TNoOffset) ->
         let len = Z.of_int @@ String.length s in
         let single_index i =
           if Z.equal i len then S.singleton Z.zero
           else if Z.geq Z.zero i && Z.lt i len then
             S.singleton (Z.of_int (Char.code s.[Z.to_int i]))
           else raise CannotSimplify
         in
         let typ = Cil.typeOf_string_literal s in
         Some (lift_set_index single_index t typ)
       | _ -> None)
    | Some (StrInit (Wstr l)) ->
      (match loff with
       | TIndex(t,TNoOffset) ->
         let len = Z.of_int @@ List.length l in
         let single_index i =
           if Z.equal i len then S.singleton Z.zero
           else if Z.geq Z.zero i && Z.lt i len then
             S.singleton (Z.of_int64 (List.nth l (Z.to_int i)))
           else raise CannotSimplify
         in
         let typ = Cil.typeOf_wstring_literal l in
         Some (lift_set_index single_index t typ)
       | _ -> None)
  with CannotSimplify -> None

(** Evaluate the given term l-value in the initial state *)
let eval_term_lval global_find_init (lhost, loff) =
  match lhost with
  | TVar lvi -> begin
      (* See if we can evaluate the l-value using the initializer of lvi*)
      let off_type = Cil.typeTermOffset lvi.lv_type loff in
      if Ast_types.Acsl.plain_or_set Ast_types.Acsl.is_plain_integral off_type then
        match lvi.lv_origin with
        | Some vi when vi.vglob && Ast_types.C.has_qualifier "const" vi.vtype ->
          find_initial_value (global_find_init vi) loff
        | _ -> None
      else None
    end
  | _ -> None

class simplify_const_lval global_find_init = object (self)
  inherit Cil.genericCilVisitor (Visitor_behavior.copy (Project.current ()))

  method! vterm t =
    match t.term_node with
    | TLval tlv -> begin
        (* simplify recursively tlv before attempting evaluation *)
        let tlv = Cil.visitCilTermLval (self:>Cil.cilVisitor) tlv in
        match eval_term_lval global_find_init tlv with
        | None -> Cil.SkipChildren
        | Some itvs ->
          (* Replace the value/set of values found by something that has the
             expected logic type (plain/Set) *)
          let typ = Ast_types.Acsl.plain_or_set Fun.id t.term_type in
          let aux i l = Logic_const.term (TConst (Integer (i,None))) typ :: l in
          let l = Z.Set.fold aux itvs [] in
          match l, Ast_types.Acsl.is_plain t.term_type with
          | [i], true -> Cil.ChangeTo i
          | _, false -> Cil.ChangeTo (Logic_const.term (Tunion l) t.term_type)
          | _ -> Cil.SkipChildren
      end
    | _ -> Cil.DoChildren
end




let plain_arithmetic_type = Ast_types.Acsl.is_plain_arithmetic

let plain_integral_type = Ast_types.Acsl.is_plain_integral

let plain_fun_ptr = Ast_types.Acsl.is_plain_fun_ptr

let plain_array_type = Ast_types.Acsl.is_plain_array

let plain_pointer_type = Ast_types.Acsl.is_plain_ptr

let is_arithmetic_type = Ast_types.Acsl.is_arithmetic

let is_integral_type = Ast_types.Acsl.is_integral

let is_fun_ptr = Ast_types.Acsl.is_fun_ptr

let is_array_type = Ast_types.Acsl.is_array

let is_pointer_type = Ast_types.Acsl.is_ptr

let is_list_type = Ast_types.Acsl.is_plain_list

let is_set_type = Ast_types.Acsl.is_plain_set

let type_of_set_elem = Ast_types.Acsl.set_element

let type_of_list_elem = Ast_types.Acsl.list_element

let type_of_pointed = Ast_types.Acsl.direct_pointed

let type_of_array_elem = Ast_types.Acsl.direct_array_element

let isLogicPointer = is_C_array_or_ptr

let isLogicType = Ast_types.Acsl.plain_or_set_ctype

(** true if the type is a C array (or a set of)*)
let isLogicArrayType = Ast_types.Acsl.is_array

let isLogicCharType = Ast_types.Acsl.is_char

let isLogicAnyCharType = Ast_types.Acsl.is_any_char

let isLogicVoidType = Ast_types.Acsl.is_void

let isLogicPointerType = Ast_types.Acsl.is_ptr

let isLogicVoidPointerType = Ast_types.Acsl.is_void_ptr

let logicCType = Ast_types.Acsl.get_ctype

let logic_type_remove_qualifiers = Ast_types.Acsl.remove_qualifiers

let is_same_type = Cil_datatype.Logic_type_ByName.equal
