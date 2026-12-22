(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cil_types
open Analyses_datatype

type binop =
  | Plus | Minus | Mult | Div | Mod (* arithmetic operators *)
  | Lt | Gt | Le | Ge | Eq | Ne (* arithmetic comparison *)
  | And | Or (* logical operators *)

type unop =
  | Neg   (* arithmetic operator *)
  | Not  (* Logical operator *)

type bottom = InductiveIncompleteFallthrough

type exp =
  {
    enode : exp_node;
    rtes : rte list;
    origin : Pred_or_term.t
  }

and exp_node =
  | Integer of {ity : Number_ty.t; n : Z.t}
  | UnOp of unop_node
  | BinOp of binop_node
  | If of {ity : Number_ty.t; op1 : exp; op2 : exp; op3 : exp}
  | Lval of lval
  | SizeOf of typ
  | Coerce of {coerce_to : typ; coerced : exp}
  | Bottom of bottom

and unop_node = {ity : Number_ty.t; unop : unop; op : exp}

and binop_node = {ity : Number_ty.t; binop : binop; op1 : exp; op2 : exp}

and lhost =
  | Var of varinfo
  | Mem of exp

and lval = lhost * offset

and offset =
  | NoOffset
  | Field of fieldinfo * offset
  | Index of exp * offset

and rte = {rnode : exp_node; rorigin : predicate}


let zero ity = Integer {n = Z.zero; ity}

let one ity = Integer {n = Z.one; ity}

module Aux = struct

  let of_bool = function
    | true -> one (C_integer IInt)
    | false -> zero (C_integer IInt)

  let under_coerce e =
    match e.enode with
    | Coerce {coerced = e} -> e
    | _ -> e

  let of_exp_node ~origin ?(rtes=[]) enode = {enode; rtes; origin}

  let integer ~origin ~rtes ~ity n =
    of_exp_node ~origin ~rtes @@ Integer {n; ity}
end

module Pretty = struct
  open Format

  let pp_binop fmt b =
    fprintf fmt "%s"
      (match b with
       | Plus -> "+"
       | Minus -> "-"
       | Mult -> "*"
       | Div -> "/"
       | Mod -> "%"
       | Lt -> "<"
       | Gt -> ">"
       | Le -> "<="
       | Ge -> ">="
       | Eq -> "=="
       | Ne -> "!="
       | And -> "&&"
       | Or -> "||")

  let pp_unop fmt u =
    fprintf fmt "%s"
      (match u with
       | Neg -> "-"
       | Not -> "!")

  let rec pp_lhost fmt = function
    | Var vi -> Printer.pp_varinfo fmt vi
    | Mem exp -> fprintf fmt "*@[%a@]" pp_exp exp

  and pp_lval fmt (host, offset) =
    pp_lhost fmt host;
    pp_offset fmt offset

  and pp_offset fmt = function
    | NoOffset -> Printer.pp_offset fmt NoOffset
    | Field (fi, o) ->
      fprintf fmt ".%a%a" Printer.pp_field fi pp_offset o
    | Index (e, o) ->
      fprintf fmt "[%a]%a" pp_exp e pp_offset o

  and pp_exp fmt {enode} = pp_exp_node fmt enode

  and pp_exp_node fmt = function
    | Integer {ity; n} ->
      fprintf fmt "@[%a@]@ :@ @[%a@]" Z.pretty n Analyses_types.pp_number_ty ity;
    | UnOp {unop; op} ->
      fprintf fmt "@[%a@]@%a@" pp_unop unop pp_exp op
    | BinOp {binop; op1; op2} ->
      fprintf fmt "@[%a@]@ %a@ @[%a@]" pp_exp op1 pp_binop binop pp_exp op2
    | If {op1; op2; op3} ->
      fprintf fmt "if %a@ then @[%a@]@ else @[%a@]"
        pp_exp op1 pp_exp op2 pp_exp op3
    | Lval lval -> pp_lval fmt lval
    | SizeOf ty -> fprintf fmt "SizeOf(@[%a])" Printer.pp_typ ty
    | Coerce {coerce_to = ty; coerced = exp} ->
      fprintf fmt "Coerce(@[%a@],@ @[%a@])" Printer.pp_typ ty pp_exp exp
    | Bottom InductiveIncompleteFallthrough ->
      Format.pp_print_string fmt "\"fallthrough\""

  let pp_rtes fmt rtes =
    let pp_rte fmt rte = fprintf fmt "%a" pp_exp_node rte.rnode in
    Pretty_utils.pp_list ~pre:"[" ~suf:"]" ~sep:";@ " pp_rte fmt rtes
end

exception No_opt

let verified_eval_binop op z1 z2 =
  let core_op =
    match op with
    | Plus -> Frama_c_verified_v5_cores.Eacsl_core_rocq.OAdd
    | Minus -> Frama_c_verified_v5_cores.Eacsl_core_rocq.OSub
    | Mult -> Frama_c_verified_v5_cores.Eacsl_core_rocq.OMul
    | Div -> Frama_c_verified_v5_cores.Eacsl_core_rocq.ODiv
    | Mod -> Frama_c_verified_v5_cores.Eacsl_core_rocq.OMod
    | _ -> assert false
  in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_eval_binop core_op z1 z2

let verified_c_div_overflow ik op z1 z2 =
  let bits = Z.of_int (Cil.bitsSizeOf (Cil_const.mk_tint ik)) in
  let signed = Cil.isSigned ik in
  let core_op =
    match op with
    | Div -> Frama_c_verified_v5_cores.Eacsl_core_rocq.ODiv
    | Mod -> Frama_c_verified_v5_cores.Eacsl_core_rocq.OMod
    | _ -> Frama_c_verified_v5_cores.Eacsl_core_rocq.OAdd
  in
  Frama_c_verified_v5_cores.Eacsl_core_rocq.api_c_div_overflow bits signed core_op z1 z2

let verified_eval_neg z =
  let t = Frama_c_verified_v5_cores.Eacsl_core_rocq.TNeg
      (Frama_c_verified_v5_cores.Eacsl_core_rocq.TVar 0) in
  match Frama_c_verified_v5_cores.Eacsl_core_rocq.api_eval_term [ z ] [] [] [] t with
  | Some v -> v
  | None -> assert false

let verified_machine_eval_cint ik z =
  let bits = Z.of_int (Cil.bitsSizeOf (Cil_const.mk_tint ik)) in
  let signed = Cil.isSigned ik in
  let t = Frama_c_verified_v5_cores.Eacsl_core_rocq.TVar 0 in
  match Frama_c_verified_v5_cores.Eacsl_core_rocq.api_machine_eval bits signed [ z ] [] [] [] t with
  | Some v -> v
  | None -> assert false

let verified_eval_rel r z1 z2 =
  let core_r =
    match r with
    | Lt -> Frama_c_verified_v5_cores.Eacsl_core_rocq.RLt
    | Gt -> Frama_c_verified_v5_cores.Eacsl_core_rocq.RGt
    | Le -> Frama_c_verified_v5_cores.Eacsl_core_rocq.RLe
    | Ge -> Frama_c_verified_v5_cores.Eacsl_core_rocq.RGe
    | Eq -> Frama_c_verified_v5_cores.Eacsl_core_rocq.REq
    | Ne -> Frama_c_verified_v5_cores.Eacsl_core_rocq.RNe
    | _ -> assert false
  in
  let p = Frama_c_verified_v5_cores.Eacsl_core_rocq.PRel
      (core_r,
       Frama_c_verified_v5_cores.Eacsl_core_rocq.TVar 0,
       Frama_c_verified_v5_cores.Eacsl_core_rocq.TVar 1) in
  Z.equal
    (Frama_c_verified_v5_cores.Eacsl_core_rocq.api_eval_pred [ z1; z2 ] [] [] [] p)
    Z.one

let verified_rac_lnot n =
  let p = Frama_c_verified_v5_cores.Eacsl_core_rocq.PNot
      (Frama_c_verified_v5_cores.Eacsl_core_rocq.PRel
         (Frama_c_verified_v5_cores.Eacsl_core_rocq.RNe,
          Frama_c_verified_v5_cores.Eacsl_core_rocq.TVar 0,
          Frama_c_verified_v5_cores.Eacsl_core_rocq.TInt Z.zero)) in
  Z.equal
    (Frama_c_verified_v5_cores.Eacsl_core_rocq.api_rac_exec [ n ] [] [] [] p)
    Z.zero

let verified_rac_truthy_typed n =
  let p = Frama_c_verified_v5_cores.Eacsl_core_rocq.PRel
      (Frama_c_verified_v5_cores.Eacsl_core_rocq.RNe,
       Frama_c_verified_v5_cores.Eacsl_core_rocq.TVar 0,
       Frama_c_verified_v5_cores.Eacsl_core_rocq.TInt Z.zero) in
  Z.equal
    (Frama_c_verified_v5_cores.Eacsl_core_rocq.api_rac_exec_typed
       [ (n, n) ] [] [ n ] [] [] [] p)
    Z.zero

let verified_interlang_if_preserve_coerce c_val x_val other_val =
  let u_val = if Z.is_zero c_val then other_val else x_val in
  Frama_c_verified_v5_cores.Eacsl_ext_core_rocq.api_interlang_if_eq
    c_val x_val other_val u_val

module Optimisation = struct
  open Aux

  let sizeof ~origin ~ity ty =
    try
      let sz = Z.of_int @@ Cil.bytesSizeOf ty in
      let sz =
        match ity with
        | Analyses_types.C_integer ik -> verified_machine_eval_cint ik sz
        | _ -> sz
      in
      integer ~origin ~rtes:[] ~ity sz
    with Cil.SizeOfError _ -> raise No_opt

  let neg ~origin ~ity e =
    match e.enode with
    | Integer {n} ->
      of_exp_node ~origin ~rtes:e.rtes (Integer {n = verified_eval_neg n; ity})
    | _ -> raise No_opt

  let lnot ~origin e =
    match e.enode with
    | Integer {n} ->
      of_exp_node ~origin ~rtes:e.rtes (of_bool (verified_rac_lnot n))
    | _ -> raise No_opt

  let plus ~origin ~ity e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n = z1}, _ when Z.is_zero z1 ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes) e2.enode
    | _, Integer {n = z2} when Z.is_zero z2 ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes) e1.enode
    | Integer {n = z1}, Integer {n = z2} ->
      (match verified_eval_binop Plus z1 z2 with
       | Some v -> integer ~origin ~rtes:(e1.rtes @ e2.rtes) ~ity v
       | None -> raise No_opt)
    | _ -> raise No_opt

  let minus ~origin ~ity e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n = z1}, Integer {n = z2} when Z.is_zero z1 ->
      integer ~origin ~rtes:(e1.rtes @ e2.rtes) ~ity (verified_eval_neg z2)
    | _, Integer {n = z2} when Z.is_zero z2 ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes) e1.enode
    | Integer {n = z1}, Integer {n = z2} ->
      (match verified_eval_binop Minus z1 z2 with
       | Some v -> integer ~origin ~rtes:(e1.rtes @ e2.rtes) ~ity v
       | None -> raise No_opt)
    | _ -> raise No_opt

  let mult ~origin ~ity e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n = z1}, _ when Z.is_zero z1 ->
      integer ~origin ~rtes:(e1.rtes @ e2.rtes) ~ity (Z.zero)
    | _, Integer {n = z2} when Z.is_zero z2 ->
      integer ~origin ~rtes:(e1.rtes @ e2.rtes) ~ity (Z.zero)
    | Integer {n = z1}, _ when Z.is_one z1 ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes) e2.enode
    | _, Integer {n = z2} when Z.is_one z2 ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes) e1.enode
    | Integer {n = z1}, Integer {n = z2} ->
      (match verified_eval_binop Mult z1 z2 with
       | Some v -> integer ~origin ~rtes:(e1.rtes @ e2.rtes) ~ity v
       | None -> raise No_opt)
    | _ -> raise No_opt


  let div ~origin ~ity e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n = z1}, _ when Z.is_zero z1 ->
      integer ~origin ~rtes:(e1.rtes @ e2.rtes) ~ity (Z.zero)
    | Integer {n = z1}, Integer {n = z2} when not (Z.is_zero z2) ->
      let ovf =
        match ity with
        | Analyses_types.C_integer ik -> verified_c_div_overflow ik Div z1 z2
        | _ -> false
      in
      if ovf then raise No_opt
      else
        (match verified_eval_binop Div z1 z2 with
         | Some v -> integer ~origin ~rtes:(e1.rtes @ e2.rtes) ~ity v
         | None -> raise No_opt)
    | _ -> raise No_opt

  let modulo ~origin ~ity e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n = z1}, _ when Z.is_zero z1 ->
      integer ~origin ~rtes:(e1.rtes @ e2.rtes) ~ity (Z.zero)
    | Integer {n = z1}, Integer {n = z2} when not (Z.is_zero z2) ->
      let ovf =
        match ity with
        | Analyses_types.C_integer ik -> verified_c_div_overflow ik Mod z1 z2
        | _ -> false
      in
      if ovf then raise No_opt
      else
        (match verified_eval_binop Mod z1 z2 with
         | Some v -> integer ~origin ~rtes:(e1.rtes @ e2.rtes) ~ity v
         | None -> raise No_opt)
    | _ -> raise No_opt

  let lt ~origin e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n = z1}, Integer {n = z2} ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes)
        (of_bool @@ verified_eval_rel Lt z1 z2)
    | _ -> raise No_opt

  let gt ~origin e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n = z1}, Integer {n = z2} ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes)
        (of_bool @@ verified_eval_rel Gt z1 z2)
    | _ -> raise No_opt

  let le ~origin e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n = z1}, Integer {n = z2} ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes)
        (of_bool @@ verified_eval_rel Le z1 z2)
    | _ -> raise No_opt

  let ge ~origin e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n = z1}, Integer {n = z2} ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes)
        (of_bool @@ verified_eval_rel Ge z1 z2)
    | _ -> raise No_opt

  let eq ~origin e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n = z1}, Integer {n = z2} ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes)
        (of_bool @@ verified_eval_rel Eq z1 z2)
    | _ -> raise No_opt

  let ne ~origin e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n = z1}, Integer {n = z2} ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes)
        (of_bool @@ verified_eval_rel Ne z1 z2)
    | _ -> raise No_opt

  let lconj ~origin e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n}, _ ->
      if verified_rac_truthy_typed n then
        of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes) e2.enode
      else
        of_exp_node ~origin ~rtes:(under_coerce e1).rtes (of_bool false)
    | _ -> raise No_opt

  let ldisj ~origin e1 e2 =
    match e1.enode, e2.enode with
    | Integer {n}, _ ->
      if verified_rac_truthy_typed n then
        of_exp_node ~origin ~rtes:(under_coerce e1).rtes (of_bool true)
      else
        of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes) e2.enode
    | _ -> raise No_opt

  let conditional ~origin e1 e2 e3 =
    match e1.enode with
    | Integer {n} when not @@ Z.is_zero n ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e2.rtes) e2.enode
    | Integer {n} when Z.is_zero n ->
      of_exp_node ~origin ~rtes:(e1.rtes @ e3.rtes) e3.enode
    | _ -> raise No_opt

  let unop ~origin uop ity e =
    let e = under_coerce e in
    match uop with
    | Neg -> neg ~origin ~ity e
    | Not -> lnot ~origin e

  let binop ~origin bop ity e1 e2 =
    let e1, e2 = under_coerce e1, under_coerce e2 in
    match bop with
    | Plus -> plus ~origin ~ity e1 e2
    | Minus -> minus ~origin ~ity e1 e2
    | Mult -> mult ~origin ~ity e1 e2
    | Div -> div ~origin ~ity e1 e2
    | Mod -> modulo ~origin ~ity e1 e2
    | Lt -> lt ~origin e1 e2
    | Gt -> gt ~origin e1 e2
    | Le -> le ~origin e1 e2
    | Ge -> ge ~origin e1 e2
    | Eq -> eq ~origin e1 e2
    | Ne -> ne ~origin e1 e2
    | And -> lconj ~origin e1 e2
    | Or -> ldisj ~origin e1 e2

  (* verified model (EacslExt_core, #265) *)
  let conditional ~origin ~ity e1 e2 e3 =
    let e1 = under_coerce e1 in
    let res = conditional ~origin e1 e2 e3 in
    let preserve_coerce =
      match e1.enode with
      | Integer {n = c} ->
        let v2 = match (under_coerce e2).enode with Integer {n} -> n | _ -> Z.one in
        let v3 = match (under_coerce e3).enode with Integer {n} -> n | _ -> Z.zero in
        verified_interlang_if_preserve_coerce c v2 v3
      | _ -> true
    in
    match ity with
    | Analyses_types.C_integer ik when preserve_coerce ->
      of_exp_node ~origin ~rtes:res.rtes
        (Coerce { coerce_to = Cil_const.mk_tint ik; coerced = { res with rtes = [] } })
    | Analyses_types.C_float fk when preserve_coerce ->
      of_exp_node ~origin ~rtes:res.rtes
        (Coerce { coerce_to = Cil_const.mk_tfloat fk; coerced = { res with rtes = [] } })
    | _ -> res
end

module Exp = struct
  open Aux

  let lval ~origin lval = of_exp_node ~origin @@ Lval lval
  let integer ~origin ~ity n = of_exp_node ~origin @@ Integer {ity; n}
  let rte rte =
    of_exp_node ~origin:(Analyses_types.PoT_pred rte.rorigin) rte.rnode

  let mk_true ~origin () = integer ~origin ~ity:(C_integer IInt) Z.one
  let mk_false ~origin () = integer ~origin ~ity:(C_integer IInt) Z.zero

  let try_optimise ~origin unopt_exp opt_exp =
    let orig = of_exp_node ~origin unopt_exp in
    if not @@ Options.Optimisations.Smart_il.get () then orig else
      try
        let res = opt_exp () in
        Options.debug ~dkey:Options.Dkey.interlang_print_opt ~level:3
          "@[%a@] => @[%a@]" Pretty.pp_exp orig Pretty.pp_exp res;
        res
      with No_opt -> orig

  let sizeof ~origin ~ity ty =
    try_optimise ~origin
      (SizeOf ty)
      (fun () -> Optimisation.sizeof ~origin ~ity ty)

  let unop ~origin uop ity e =
    try_optimise ~origin
      (UnOp {unop = uop; ity; op = e})
      (fun () -> Optimisation.unop ~origin uop ity e)

  let binop ~origin bop ity e1 e2 =
    try_optimise ~origin
      (BinOp {binop = bop; ity; op1 = e1; op2 = e2})
      (fun () -> Optimisation.binop ~origin bop ity e1 e2)

  let conditional ~origin ity e1 e2 e3 =
    try_optimise ~origin
      (If {ity; op1 = e1; op2 = e2; op3 = e3})
      ((fun () -> Optimisation.conditional ~origin ~ity e1 e2 e3))

  let coerce ~origin ~coerce_to exp =
    match exp with
    | {enode = Coerce c; origin} as exp -> (* collapse stacked coercions *)
      {exp with origin; enode = Coerce {c with coerce_to}}
    | exp -> of_exp_node ~origin @@ Coerce {coerce_to; coerced = exp}

  let inductive_incomplete_fallthrough ~origin =
    Aux.of_exp_node ~origin @@ Bottom InductiveIncompleteFallthrough
end

module Rte = struct
  let make p e = {rnode = e.enode; rorigin = p}
end

module Lhost = struct
  let var vi = Var vi
  let mem e = Mem e
end

module Helpers = struct
  let attach_rtes rtes e = {e with rtes = e.rtes @ rtes}
  let is_div_or_mod = function
    | (Div | Mod) -> true | _ -> false
end
