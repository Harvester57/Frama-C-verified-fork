(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Cvalue

module BF = Frama_c_verified_cores.Builtins_float_core_rocq

let special_float_mode () =
  match Kernel.SpecialFloat.get () with
  | "none"       -> BF.SF_None
  | "nan"        -> BF.SF_NaN
  | "non-finite" -> BF.SF_NonFinite
  | _            -> assert false

let bf_prec_of_fkind = function
  | Cil_types.FFloat | Cil_types.FFloat32 -> BF.Single
  | Cil_types.FDouble | Cil_types.FFloat64 -> BF.Double
  | Cil_types.FLongDouble -> BF.Long_Double

let bf_fval_of_fval (f : Fval.t) : BF.fval =
  match Fval.min_and_max f with
  | None, _ -> BF.FNaN
  | Some (lo, hi), nan -> BF.FItv (Fval.F.to_float lo, Fval.F.to_float hi, nan)

let fval_of_bf_fval fk : BF.fval -> Fval.t = function
  | BF.FNaN -> Fval.nan
  | BF.FItv (lo, hi, nan) ->
    Fval.inject ~nan (Fval.kind fk) (Fval.F.of_float lo) (Fval.F.of_float hi)

let bf_cval_of_arg fk (arg : Cvalue.V.t) : BF.cval =
  if Cvalue.V.is_bottom arg then BF.CVMap []
  else
    try
      let i = Cvalue.V.project_ival arg in
      let f = Ival.project_float i in
      let fv = bf_fval_of_fval f in
      let iv = match fk with
        | Cil_types.FFloat | Cil_types.FFloat32 -> BF.IFloat32 fv
        | _ -> BF.IFloat64 fv
      in
      BF.CVMap [ (BF.base_null, iv) ]
    with Cvalue.V.Not_based_on_null ->
      BF.CVTop (BF.BSTop, Z.zero)

(* Alarms should be handled by the preconditions of the builtin. This function
   only removes the forbidden floating-point values via
   Builtins_float_core_rocq.api_remove_special. *)
let remove_special_float fk value =
  let prec = bf_prec_of_fkind fk in
  let mode = special_float_mode () in
  let f = Ival.project_float (Cvalue.V.project_ival value) in
  Option.fold ~none:Cvalue.V.bottom
    ~some:(fun fv -> Cvalue.V.inject_float (fval_of_bf_fval fk fv))
    (BF.api_remove_special prec mode (bf_fval_of_fval f))

let arity2 fk caml_fun _state actuals =
  match actuals with
  | [_, arg1; _, arg2] ->
    let f_bf v1 v2 =
      bf_fval_of_fval
        (caml_fun (Fval.kind fk) (fval_of_bf_fval fk v1) (fval_of_bf_fval fk v2))
    in
    let a1 = bf_cval_of_arg fk arg1 in
    let a2 = bf_cval_of_arg fk arg2 in
    let out =
      match fk with
      | Cil_types.FFloat | Cil_types.FFloat32 ->
        BF.api_builtin_arity2_float BF.SF_None f_bf a1 a2
      | _ ->
        BF.api_builtin_arity2_double BF.SF_None f_bf a1 a2
    in
    let result =
      List.filter_map
        (fun cv ->
           match cv with
           | BF.CVMap [ (_, (BF.IFloat64 fv | BF.IFloat32 fv)) ] ->
             let r = remove_special_float fk (Cvalue.V.inject_float (fval_of_bf_fval fk fv)) in
             if V.is_bottom r then None else Some r
           | BF.CVTop _ ->
             Some (Cvalue.V.topify Origin.Arith (V.join arg1 arg2))
           | _ -> None)
        out
    in
    Builtins.Result result
  | _ -> raise (Builtins.Invalid_nb_of_args 2)

let register_arity2 c_name fk f =
  let name = "Frama_C_" ^ c_name in
  let replace = c_name in
  let t = Cil_const.mk_tfloat fk in
  let typ () = t, [t; t] in
  Builtins.register_builtin name ~replace ~typ (arity2 fk f)

let () =
  let open Fval in
  register_arity2 "atan2" Cil_types.FDouble atan2;
  register_arity2 "atan2f" Cil_types.FFloat atan2;
  register_arity2 "pow" Cil_types.FDouble pow;
  register_arity2 "powf" Cil_types.FFloat pow;
  register_arity2 "fmod" Cil_types.FDouble fmod;
  register_arity2 "fmodf" Cil_types.FFloat fmod

type bf_unop =
  | Bf_sqrt
  | Bf_floor
  | Bf_ceil
  | Bf_trunc
  | Bf_round

let apply_bf_unop op prec v =
  match op with
  | Bf_sqrt -> BF.api_sqrt prec v
  | Bf_floor -> BF.api_floor prec v
  | Bf_ceil -> BF.api_ceil prec v
  | Bf_trunc -> BF.api_trunc prec v
  | Bf_round -> BF.api_round prec v

let arity1_core name fk f_bf _state actuals =
  match actuals with
  | [_, arg] ->
    let a = bf_cval_of_arg fk arg in
    let out =
      match fk with
      | Cil_types.FFloat | Cil_types.FFloat32 ->
        BF.api_builtin_arity1_float BF.SF_None f_bf a
      | _ ->
        BF.api_builtin_arity1_double BF.SF_None f_bf a
    in
    let result =
      List.filter_map
        (fun cv ->
           match cv with
           | BF.CVMap [ (_, (BF.IFloat64 fv | BF.IFloat32 fv)) ] ->
             let r = remove_special_float fk (Cvalue.V.inject_float (fval_of_bf_fval fk fv)) in
             if V.is_bottom r then None else Some r
           | BF.CVTop _ ->
             Self.result ~level:3 ~once:true ~current:true
               "function %s applied to address" name;
             Some (Cvalue.V.topify Origin.Arith arg)
           | _ -> None)
        out
    in
    Builtins.Result result
  | _ -> raise (Builtins.Invalid_nb_of_args 1)

let arity1 name fk caml_fun state actuals =
  let f_bf v = bf_fval_of_fval (caml_fun (Fval.kind fk) (fval_of_bf_fval fk v)) in
  arity1_core name fk f_bf state actuals

let register_arity1 c_name fk f =
  let name = "Frama_C_" ^ c_name in
  let replace = c_name in
  let t = Cil_const.mk_tfloat fk in
  let typ () = t, [t] in
  Builtins.register_builtin name ~replace ~typ (arity1 name fk f)

let register_arity1_bf c_name fk op =
  let name = "Frama_C_" ^ c_name in
  let replace = c_name in
  let t = Cil_const.mk_tfloat fk in
  let typ () = t, [t] in
  let prec = bf_prec_of_fkind fk in
  Builtins.register_builtin name ~replace ~typ
    (arity1_core name fk (fun v -> apply_bf_unop op prec v))

let () =
  let open Fval in
  register_arity1 "cos" Cil_types.FDouble cos;
  register_arity1 "sin" Cil_types.FDouble sin;
  register_arity1 "acos" Cil_types.FDouble acos;
  register_arity1 "asin" Cil_types.FDouble asin;
  register_arity1 "atan" Cil_types.FDouble atan;
  register_arity1 "log" Cil_types.FDouble log;
  register_arity1 "log10" Cil_types.FDouble log10;
  register_arity1 "exp" Cil_types.FDouble exp;
  register_arity1_bf "sqrt" Cil_types.FDouble Bf_sqrt;
  register_arity1_bf "floor" Cil_types.FDouble Bf_floor;
  register_arity1_bf "ceil" Cil_types.FDouble Bf_ceil;
  register_arity1_bf "trunc" Cil_types.FDouble Bf_trunc;
  register_arity1_bf "round" Cil_types.FDouble Bf_round;

  register_arity1 "cosf" Cil_types.FFloat cos;
  register_arity1 "sinf" Cil_types.FFloat sin;
  register_arity1 "acosf" Cil_types.FFloat acos;
  register_arity1 "asinf" Cil_types.FFloat asin;
  register_arity1 "atanf" Cil_types.FFloat atan;
  register_arity1 "logf" Cil_types.FFloat log;
  register_arity1 "log10f" Cil_types.FFloat log10;
  register_arity1 "expf" Cil_types.FFloat exp;
  register_arity1 "sqrtf" Cil_types.FFloat sqrt;
  register_arity1 "floorf" Cil_types.FFloat floor;
  register_arity1 "ceilf" Cil_types.FFloat ceil;
  register_arity1 "truncf" Cil_types.FFloat trunc;
  register_arity1 "roundf" Cil_types.FFloat round
