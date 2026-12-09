(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types

open Misc

module Options = Reduc_options
module KS = Frama_c_verified_v4_cores.Kernel_spec_core_rocq

let not_yet ~what =
  Options.warning "Not yet: %s" what

(* [int_to_predicate ~loc lop te i] create a predicate where [te] [lop] [i]. *)
let int_to_predicate ~loc ~lop te (i: Z.t) =
  let ti = Logic_const.tint i in
  Logic_const.prel ~loc (lop, te, ti)

(* Unsigned 64-bit IEEE-754 representation for Kernel_spec_core_rocq. *)
let bits_of_float (f : float) : Z.t =
  let i64 = Int64.bits_of_float f in
  let lo = Z.of_int64 (Int64.logand i64 0x7fff_ffff_ffff_ffffL) in
  if Int64.compare i64 0L < 0 then
    Z.add lo (Z.shift_left Z.one 63)
  else lo

(* Format an exact dyadic rational from Kernel_spec_core_rocq.api_value2acsl
   as an exact ACSL/WP decimal real literal (no %.12g inward rounding). *)
let exact_decimal_of_q (q : KS.q) : string =
  if Z.equal q.KS.qnum Z.zero then "0."
  else
    let neg = Z.lt q.KS.qnum Z.zero in
    let n = Z.abs q.KS.qnum in
    let d = q.KS.qden in
    let k = Z.trailing_zeros d in
    let scaled = Z.mul n (Z.pow (Z.of_int 5) k) in
    let ten = Z.of_int 10 in
    let rec strip z k =
      if k > 0 then
        let q', r' = Z.div_rem z ten in
        if Z.equal r' Z.zero then strip q' (k - 1) else (z, k)
      else (z, k)
    in
    let scaled, k = strip scaled k in
    let s = Z.to_string scaled in
    let len = String.length s in
    let sign = if neg then "-" else "" in
    if k = 0 then sign ^ s ^ ".0"
    else if k < len then
      sign ^ String.sub s 0 (len - k) ^ "." ^ String.sub s (len - k) k
    else if k - len <= 6 then
      sign ^ "0." ^ String.make (k - len) '0' ^ s
    else
      let exp = len - 1 - k in
      if len = 1 then sign ^ s ^ ".0e" ^ string_of_int exp
      else
        sign ^ String.sub s 0 1 ^ "." ^ String.sub s 1 (len - 1) ^ "e" ^
        string_of_int exp

let exact_real_of_q ~loc (f : float) (q : KS.q) =
  let s = exact_decimal_of_q q in
  let r = { r_literal = s; r_upper = f; r_lower = f; r_nearest = f } in
  Logic_const.term ~loc (TConst (LReal r)) Lreal

let mk_is_nan_predicate ~loc t =
  let t_flt =
    match Ast_types.Acsl.unroll t.term_type with
    | Ctype ct ->
      (match Ast_types.C.unroll_node ct with
       | TFloat _ -> t
       | _ -> Logic_utils.mk_cast ~loc Cil_const.doubleType t)
    | _ -> Logic_utils.mk_cast ~loc Cil_const.doubleType t
  in
  let all_predicates = Logic_env.find_all_logic_functions "\\is_NaN" in
  let compatible li =
    match li.l_profile with
    | [ lv ] ->
      Cil_datatype.Logic_type.equal
        (Ast_types.Acsl.unroll t_flt.term_type)
        (Ast_types.Acsl.unroll lv.lv_type)
    | _ -> false
  in
  match List.find_opt compatible all_predicates with
  | Some pi -> Logic_const.unnamed ~loc (Papp (pi, [], [ t_flt ]))
  | None -> Logic_const.ptrue

let rec apred_to_predicate_opt ~loc ~mn ~mx te (ap : KS.apred) =
  match ap with
  | KS.PTrue -> None
  | KS.PFalse -> Some Logic_const.pfalse
  | KS.PEqZ k -> Some (int_to_predicate ~loc ~lop:Req te k)
  | KS.PGeZ k -> Some (int_to_predicate ~loc ~lop:Rge te k)
  | KS.PLeZ k -> Some (int_to_predicate ~loc ~lop:Rle te k)
  | KS.PFloorModEq (m, r) ->
    let tdiff =
      if Z.equal r Z.zero then te
      else
        Logic_const.term ~loc
          (TBinOp (MinusA, te, Logic_const.tint ~loc r)) Linteger
    in
    let tmodop =
      Logic_const.term ~loc (TBinOp (Mod, tdiff, Logic_const.tint ~loc m)) Linteger
    in
    Some (int_to_predicate ~loc ~lop:Req tmodop Z.zero)
  | KS.PTruncModEq (m, r) ->
    let tmodop =
      Logic_const.term ~loc (TBinOp (Mod, te, Logic_const.tint ~loc m)) Linteger
    in
    Some (int_to_predicate ~loc ~lop:Req tmodop r)
  | KS.PGeQ q ->
    Some (Logic_const.prel ~loc (Rge, te, exact_real_of_q ~loc mn q))
  | KS.PLeQ q ->
    Some (Logic_const.prel ~loc (Rle, te, exact_real_of_q ~loc mx q))
  | KS.PIsNaN -> Some (mk_is_nan_predicate ~loc te)
  | KS.PAnd (a, b) ->
    Option.merge
      (fun pa pb -> Logic_const.pand ~loc (pa, pb))
      (apred_to_predicate_opt ~loc ~mn ~mx te a)
      (apred_to_predicate_opt ~loc ~mn ~mx te b)
  | KS.POr (a, KS.PFalse) -> apred_to_predicate_opt ~loc ~mn ~mx te a
  | KS.POr (KS.PFalse, b) -> apred_to_predicate_opt ~loc ~mn ~mx te b
  | KS.POr (a, b) ->
    (match apred_to_predicate_opt ~loc ~mn ~mx te a,
           apred_to_predicate_opt ~loc ~mn ~mx te b with
     | Some pa, Some pb -> Some (Logic_const.por ~loc (pa, pb))
     | None, _ | _, None -> None)

(* [interval_to_predicate_opt ~loc te min max] may create an interval
   predicate where [min] <= [te] <= [max]. *)
let interval_to_predicate_opt ~loc te min max =
  let min_predicate =
    int_to_predicate ~loc ~lop:Rge te
  and max_predicate =
    int_to_predicate ~loc ~lop:Rle te
  in
  Option.merge
    (fun pmin pmax -> Logic_const.pand ~loc (pmin, pmax))
    (Option.map min_predicate min)
    (Option.map max_predicate max)

(* [congruence_to_predicate_opt ~loc te rem modulo] delegates floor-congruence
   encoding to Kernel_spec_core_rocq.api_value2acsl. *)
let congruence_to_predicate_opt ~loc te rem modulo =
  if Z.(equal modulo one) then None
  else
    match KS.api_value2acsl (KS.IItv (Z.zero, Z.zero, rem, modulo)) with
    | KS.PAnd (_, KS.PAnd (_, cpred)) ->
      apred_to_predicate_opt ~loc ~mn:0. ~mx:0. te cpred
    | ap -> apred_to_predicate_opt ~loc ~mn:0. ~mx:0. te ap

let fval_to_predicate_opt ~loc t f =
  match Ival.min_and_max_float f with
  | None, false -> None
  | None, true ->
    (match KS.api_ext_bits (bits_of_float Float.nan) with
     | KS.XNaN -> Some (mk_is_nan_predicate ~loc t)
     | _ -> None)
  | Some (fmn, fmx), is_nan ->
    let mn = Fval.F.to_float fmn in
    let mx = Fval.F.to_float fmx in
    let ap =
      KS.api_value2acsl (KS.IFloat (bits_of_float mn, bits_of_float mx, is_nan))
    in
    apred_to_predicate_opt ~loc ~mn ~mx t ap

(* [ival_to_predicate_opt ~loc t ival] may create a predicate from different
   domains contained in [ival]. *)
let ival_to_predicate_opt ~loc t ival =
  if Ival.is_float ival
  then fval_to_predicate_opt ~loc t ival
  else
    match Ival.project_small_set ival with
    | Some [] -> None
    | Some is ->
      let ap = KS.api_value2acsl (KS.ISmall is) in
      apred_to_predicate_opt ~loc ~mn:0. ~mx:0. t ap
    | None ->
      match Ival.min_max_r_mod ival with
      | (None, None, _, modulo) when Z.is_one modulo ->(*Top*) None
      | (Some lo, Some hi, rem, modulo) ->
        let ap = KS.api_value2acsl (KS.IItv (lo, hi, rem, modulo)) in
        apred_to_predicate_opt ~loc ~mn:0. ~mx:0. t ap
      | (min, max, rem, modulo) ->
        let pint = interval_to_predicate_opt ~loc t min max in
        let pcon = congruence_to_predicate_opt ~loc t rem modulo in
        Option.merge
          (fun pint pcon -> Logic_const.pand ~loc (pint, pcon))
          pint
          pcon


(* [valid_to_predicate_opt ~loc t valid] may create validity predicate *only*
   for valid locations. *)
let valid_to_predicate_opt ~loc t valid =
  let here_lbl = BuiltinLabel Here in
  match valid with
  | Base.Empty -> None
  | Base.Known (bmn, bmx) | Base.Unknown (bmn, Some bmx, _) ->
    let tbmn = Cil.lconstant ~loc bmn in
    let tbmx = Cil.lconstant ~loc bmx in
    let p = Logic_const.pvalid_range ~loc (here_lbl, t, tbmn, tbmx) in
    Some p
  | Base.Unknown (_, _, _) -> None
  | Base.Variable { Base.min_alloc = bmn } when Z.(equal bmn minus_one) ->
    not_yet ~what:"Invalid Base.Variable above max_alloc";
    None
  | Base.Variable { Base.min_alloc = bmn; Base.max_alloc = bmx } ->
    not_yet ~what:"Invalid Base.Variable above max_alloc";
    let tbmn = Cil.lconstant ~loc bmn in
    let tbmx = Cil.lconstant ~loc bmx in
    let p = Logic_const.pvalid_range ~loc (here_lbl, t, tbmn, tbmx) in
    Some p
  | Base.Invalid ->
    not_yet ~what:"Invalid Base";
    None

let base_to_predicate ~loc t (b: Base.t) =
  match b with
  | Base.Var (_vi, valid) | Base.Allocated (_vi, _, valid) ->
    valid_to_predicate_opt ~loc t valid
  | Base.CLogic_Var (_lvi, _typ, _) -> raise (Not_implemented "Base.CLogic_Var")
  | Base.Null | Base.Absolute _ -> assert false (*by projecting ival*)


let base_offset_to_predicate ~loc t b o =
  if Ival.equal Ival.zero o then
    base_to_predicate ~loc t b
  else begin
    not_yet ~what:"Base w/ offsets";
    None
  end

let _base_offsets_to_predicate ~loc t (m: Cvalue.V.M.t) =
  let aux b o (acc: predicate list) =
    let p_opt = base_offset_to_predicate ~loc t b o in
    (Option.to_list p_opt) @ acc
  in
  match Cvalue.V.M.fold aux m [] with
  | [] -> None
  | ps -> Some (Logic_const.pands ps)

let value_to_predicate_opt ?(loc=Reduc_options.gen_loc) t v =
  let open Cvalue.V in
  match v with
  | Top _ -> None
  | Map _m ->
    try
      let ival = project_ival v in
      ival_to_predicate_opt ~loc t ival
    with
    | Not_based_on_null -> (* base_offsets_to_predicate ~loc t m *) None

let exp_to_predicate ?(loc=Reduc_options.gen_loc) stmt e =
  let value = Eva.Results.(before stmt |> eval_exp e |> as_ival) in
  let te = Logic_utils.expr_to_term ~coerce:`Never e in
  Option.bind (ival_to_predicate_opt ~loc te) (Result.to_option value)

let lval_to_predicate ?(loc=Reduc_options.gen_loc) stmt lv =
  let value = Eva.Results.(before stmt |> eval_lval lv |> as_ival) in
  let e = Cil.new_exp ~loc (Lval lv) in
  let te = Logic_utils.expr_to_term ~coerce:`Never e in
  Option.bind (ival_to_predicate_opt ~loc te) (Result.to_option value)
