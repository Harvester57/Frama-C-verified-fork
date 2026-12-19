(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

(* -------------------------------------------------------------------------- *)
(* --- Floats Arithmetic Model                                            --- *)
(* -------------------------------------------------------------------------- *)

open Ctypes
open Qed
open Lang
open Lang.E
open Lang.F

(* -------------------------------------------------------------------------- *)
(* --- Library                                                            --- *)
(* -------------------------------------------------------------------------- *)

let ft32 = Lang.extern_t "frama_c_wp.cfloat.Cfloat.f32"
let ft64 = Lang.extern_t "frama_c_wp.cfloat.Cfloat.f64"

let f32 = Lang.extern_map (fun adt -> Lang.t_data adt []) ft32
let f64 = Lang.extern_map (fun adt -> Lang.t_data adt []) ft64

let ftau = function
  | Float32 -> !@f32
  | Float64 -> !@f64

let ft_suffix = function Float32 -> "f32" | Float64 -> "f64"
let pp_suffix fmt ft = Format.pp_print_string fmt (ft_suffix ft)

(* Qed exact representations, linked to f32/f64 *)
let fq32 = Lang.extern_f "frama_c_wp.cfloat.Cfloat.to_fq32"
let fq64 = Lang.extern_f "frama_c_wp.cfloat.Cfloat.to_fq64"

let mk_builtin descr =
  Ctypes.f_memo (Format.kasprintf Lang.extern_f descr pp_suffix)

let f_model = mk_builtin "frama_c_wp.cfloat.Cfloat.model_%a"
let f_delta = mk_builtin "frama_c_wp.cfloat.Cfloat.delta_%a"
let f_epsilon = mk_builtin "frama_c_wp.cfloat.Cfloat.error_%a"
let f_sqrt = mk_builtin "frama_c_wp.cfloat.Cfloat.sqrt_%a"

(* -------------------------------------------------------------------------- *)
(* --- Model Setting                                                      --- *)
(* -------------------------------------------------------------------------- *)

type model = Real | Float

let model = Context.create ~default:Float "Cfloat.model"

let tau_of_float f =
  match Context.get model with
  | Real -> Logic.Real
  | Float -> ftau f

let float_name = function
  | Float32 -> "float"
  | Float64 -> "double"

let model_name = function
  | Float -> "Float"
  | Real  -> "Real"

(* -------------------------------------------------------------------------- *)
(* --- Operators                                                          --- *)
(* -------------------------------------------------------------------------- *)

type op =
  | LT
  | EQ
  | LE
  | NE
  | NEG
  | ADD
  | SUB
  | MUL
  | DIV
  | REAL
  | ROUND
  | EXACT

let op_name = function
  | LT -> "lt"
  | EQ -> "eq"
  | LE -> "le"
  | NE -> "ne"
  | NEG -> "neg"
  | ADD -> "add"
  | SUB -> "sub"
  | MUL -> "mul"
  | DIV -> "div"
  | REAL -> "of"
  | ROUND -> "to"
  | EXACT -> "exact"

(* -------------------------------------------------------------------------- *)
(* --- Registry                                                           --- *)
(* -------------------------------------------------------------------------- *)

module REGISTRY = WpContext.Index
    (struct
      include Lang.Fun
      type key = lfun
      type data = op * c_float
      let name = "Wp.Cfloat.REGISTRY"
    end)

let find = REGISTRY.find

let () = Context.register
    begin fun () ->
      REGISTRY.define !@fq32 (EXACT,Float32) ;
      REGISTRY.define !@fq64 (EXACT,Float64) ;
    end

(* -------------------------------------------------------------------------- *)
(* --- Literals                                                           --- *)
(* -------------------------------------------------------------------------- *)

let rfloat = Floating_point.round_to_single_precision

let ieee_round_of_q ulp q =
  let module Wg = Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq in
  match ulp with
  | Float32 -> Wg.api_q_to_float32 q.Q.num q.Q.den
  | Float64 -> Wg.api_q_to_float64 q.Q.num q.Q.den

let float_of_round_result =
  let module Wg = Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq in
  function
  | Wg.IRR_Zero -> 0.0
  | Wg.IRR_Finite (neg, mant, shift) ->
    let v = ldexp (Z.to_float mant) (Z.to_int shift) in
    if neg then -. v else v
  | Wg.IRR_Inf neg -> if neg then neg_infinity else infinity
  | Wg.IRR_NaN -> nan

let fmake ulp value =
  let v = match ulp with
    | Float32 -> rfloat value
    | Float64 -> value
  in
  if not (Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq.api_f64_bits_is_finite
            (Z.of_int64 (Int64.bits_of_float v)))
  then raise Not_found ;
  match ulp with
  | Float32 -> F.e_fun !@fq32 [F.e_float v]
  | Float64 -> F.e_fun !@fq64 [F.e_float v]

let qmake ulp q =
  fmake ulp (float_of_round_result (ieee_round_of_q ulp q))

(* Verified drop-in (WpBackend_core, issue #305 + #42): parse both C99
   hexadecimal and decimal floating constants (including f32/f64 suffixes)
   exactly via Wp_backend_core_rocq.api_parse_literal. *)
let decode_rat_opt = function
  | Some (num, den) -> Q.make num den
  | None -> raise Not_found

let parse_real_literal r =
  decode_rat_opt
    (Frama_c_verified_v4_cores.Wp_backend_core_rocq.api_parse_literal r)

let parse_literal ~model v r =
  try
    let suffix = match Floating_point.extract_suffix r with
      | Some (_, suffix, _) -> suffix
      | None -> raise Not_found
    in
    if model = Float && suffix <> "" then Q.of_float v
    else parse_real_literal r
  with Failure _ | Not_found | Invalid_argument _ ->
    Warning.error "Unexpected constant literal %S" r

let acsl_lit l =
  let open Cil_types in
  let q = parse_literal ~model:(Context.get model) l.r_nearest l.r_literal in
  if Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq.api_q_is_finite q.Q.num q.Q.den
  then F.e_real q
  else Warning.error "Unexpected constant literal %S" l.r_literal

let code_lit ulp value original =
  let is_fin =
    Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq.api_f64_bits_is_finite
      (Z.of_int64 (Int64.bits_of_float value))
  in
  match Context.get model , ulp , original with
  | Float , Float32 , _ when is_fin ->
    F.e_fun ~result:!@f32 !@fq32 [F.e_float value]
  | Float , Float64 , _ when is_fin ->
    F.e_fun ~result:!@f64 !@fq64 [F.e_float value]
  | Float , _ , _ ->
    Warning.error "Non-finite floating-point constant"
  | Real , _ , None when is_fin -> F.e_float value
  | Real , _ , None ->
    Warning.error "Non-finite floating-point constant"
  | Real , _ , Some r ->
    let q = parse_literal ~model:Real value r in
    if Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq.api_q_is_finite q.Q.num q.Q.den
    then F.e_real q
    else Warning.error "Unexpected constant literal %S" r

(* -------------------------------------------------------------------------- *)
(* --- Literal Output                                                     --- *)
(* -------------------------------------------------------------------------- *)

let printers = [
  Printf.sprintf "%.0g" ;
  Printf.sprintf "%.1g" ;
  Printf.sprintf "%.2g" ;
  Printf.sprintf "%.3g" ;
  Printf.sprintf "%.4g" ;
  Printf.sprintf "%.5g" ;
  Printf.sprintf "%.6g" ;
  Printf.sprintf "%.9g" ;
  Printf.sprintf "%.12g" ;
  Printf.sprintf "%.15g" ;
  Printf.sprintf "%.18g" ;
  Printf.sprintf "%.21g" ;
  Printf.sprintf "%.32g" ;
  Printf.sprintf "%.64g" ;
]

let re_int_float = Str.regexp "\\(-?[0-9]+\\)\\(e[+-]?[0-9]+\\)?$"

let force_float r =
  if Str.string_match re_int_float r 0
  then
    let group n r = try Str.matched_group n r with Not_found -> ""
    in group 1 r ^ ".0" ^ group 2 r
  else r

let float_lit ulp (q : Q.t) =
  let v = float_of_round_result (ieee_round_of_q ulp q) in
  let reparse ulp r =
    match ulp with
    | Float32 -> rfloat @@ float_of_string r
    | Float64 -> float_of_string r
  in
  let rec lookup ulp v = function
    | [] -> Pretty_utils.to_string Floating_point.pretty v
    | pp::pps ->
      let r = force_float @@ pp v in
      if reparse ulp r = v then r else
        lookup ulp v pps
  in lookup ulp v printers

(* -------------------------------------------------------------------------- *)
(* ---  Exact Float Representation for Why3 Export                        --- *)
(* -------------------------------------------------------------------------- *)

let re_float = Str.regexp
    "-?0x\\([0-9a-f]+\\).\\([0-9a-f]+\\)?0*p?\\([+-]?[0-9a-f]+\\)?$"

let const_float env fk q =
  let use_hex = true in
  let qf = float_of_round_result (ieee_round_of_q fk q) in
  let s = Pretty_utils.to_string (Floating_point.pretty_normal ~use_hex) qf in
  let s = String.lowercase_ascii s in
  if Str.string_match re_float s 0 then
    let group n r = try Str.matched_group n r with Not_found -> "" in
    let neg = Q.sign q < 0 in
    let int,frac,exp = (group 1 s), (group 2 s), (group 3 s) in
    let exp = if String.equal exp "" then None else Some exp in
    let ts = match fk with
      | Ctypes.Float32 -> ExportWhy3.CC.find_ts env "frama_c_wp.cfloat.Cfloat.f32"
      | Ctypes.Float64 -> ExportWhy3.CC.find_ts env "frama_c_wp.cfloat.Cfloat.f64"
    in
    let ty = Why3.Ty.ty_app ts [] in
    let rc = Why3.Number.real_literal ~radix:16 ~neg ~int ~frac ~exp in
    Why3.Term.t_const (Why3.Constant.ConstReal rc) ty
  else invalid_arg "Wp.Cfloat.const_float"

let hack_fqexact lf ft =
  let exact env _tr = function
    | [x] ->
      begin
        match Lang.F.repr x with
        | Kreal q -> const_float env ft q
        | _ -> raise Not_found
      end
    | _ -> raise Not_found
  in ExportWhy3.CC.hack lf exact

let () = Context.register
    begin fun () ->
      hack_fqexact !@fq32 Float32 ;
      hack_fqexact !@fq64 Float64 ;
    end

(* -------------------------------------------------------------------------- *)
(* --- Finites                                                            --- *)
(* -------------------------------------------------------------------------- *)

let fclass value _args =
  match Context.get model with
  | Real -> F.e_bool value
  | Float -> raise Not_found

let () = Context.register
    begin fun () ->
      LogicBuiltins.hack_lfun "\\is_finite"         (fclass true) ;
      LogicBuiltins.hack_lfun "\\is_NaN"            (fclass false) ;
      LogicBuiltins.hack_lfun "\\is_infinite"       (fclass false) ;
      LogicBuiltins.hack_lfun "\\is_plus_infinity"  (fclass false) ;
      LogicBuiltins.hack_lfun "\\is_minus_infinity" (fclass false) ;
    end

(* -------------------------------------------------------------------------- *)
(* --- Computations                                                       --- *)
(* -------------------------------------------------------------------------- *)

let rec exact e =
  match F.repr e with
  | Qed.Logic.Kreal r -> r
  | Qed.Logic.Kint z -> Q.of_bigint z
  | Qed.Logic.Fun( f , [ q ] ) when fq32 @= f || fq64 @= f -> exact q
  | _ -> raise Not_found

let f32_bits_of_float f =
  let z = Z.of_int32 (Int32.bits_of_float f) in
  if Z.sign z < 0 then Z.add z (Z.shift_left Z.one 32) else z

(* Verified drop-in (WpQed_core, issue #163): validate concrete float32
   round-of-real values via Wp_qed_core_rocq.api_f32_round_of_real. *)
let round_f32_of_real_bits fb =
  Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.api_f32_round_of_real
    (f32_bits_of_float (rfloat fb))

let round ulp e =
  match F.repr e with
  | Qed.Logic.Fun( f , [ b ] ) ->
    begin
      match find f with
      | REAL , ulp2 when ulp2 = ulp ->
        let qb = exact b in
        let fb = Q.to_float qb in
        begin match ulp with
        | Float32 ->
          let bits = f32_bits_of_float (rfloat fb) in
          begin match round_f32_of_real_bits fb with
          | Some rbits when Z.equal rbits bits -> b
          | Some _ -> qmake ulp qb
          | None -> raise Not_found
          end
        | Float64 ->
          if Float.is_finite fb && not (Q.equal qb Q.zero) then b
          else raise Not_found
        end
      | _ -> qmake ulp (exact e)
    end
  | _ -> qmake ulp (exact e)

(* Verified drop-in (WpQed_core, issue #162): do not collapse -0.0 to +0.0
   through Q.zero in the IEEE-754 Float model (checked via api_f32_is_neg_zero). *)
let is_f32_neg_zero f =
  Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.api_f32_is_neg_zero
    (f32_bits_of_float f)

let compute_float op ulp xs =
  let qmake_safe q =
    if Q.equal q Q.zero then raise Not_found else qmake ulp q
  in
  match op , xs with
  | NEG , [ x ] ->
    let qx = exact x in
    if is_f32_neg_zero (-. (Q.to_float qx)) then raise Not_found ;
    qmake_safe (Q.neg qx)
  | ADD , [ x ; y ] -> qmake_safe (Q.add (exact x) (exact y))
  | SUB , [ x ; y ] -> qmake_safe (Q.sub (exact x) (exact y))
  | MUL , [ x ; y ] -> qmake_safe (Q.mul (exact x) (exact y))
  | DIV , [ x ; y ] ->
    let res = match Q.div (exact x) (exact y) with
      | x when Q.classify x = Q.NZERO -> x
      | _ -> raise Not_found (* let Why3 take care of the division*)
    in qmake ulp res
  | ROUND , [ x ] -> round ulp x
  | REAL , [ x ] -> F.e_real (exact x)
  | LE , [ x ; y ] -> F.e_bool (Q.leq (exact x) (exact y))
  | LT , [ x ; y ] -> F.e_bool (Q.lt (exact x) (exact y))
  | EQ , [ x ; y ] -> F.e_bool (Q.equal (exact x) (exact y))
  | NE , [ x ; y ] -> F.e_bool (not (Q.equal (exact x) (exact y)))
  | _ -> raise Not_found

let compute_real op xs =
  match op , xs with
  | NEG , [ x ] -> F.e_opp x
  | ADD , [ x ; y ] -> F.e_add x y
  | SUB , [ x ; y ] -> F.e_sub x y
  | MUL , [ x ; y ] -> F.e_mul x y
  | DIV , [ x ; y ] -> F.e_div x y
  | (ROUND|REAL) , [ x ] -> x
  | LE , [ x ; y ] -> F.e_leq x y
  | LT , [ x ; y ] -> F.e_lt x y
  | EQ , [ x ; y ] -> F.e_eq x y
  | NE , [ x ; y ] -> F.e_neq x y
  | _ -> raise Not_found

module Compute = WpContext.StaticGenerator
    (struct
      type t = model * c_float * op
      let compare = Stdlib.compare
      let pretty fmt (m, ft, op) =
        Format.fprintf fmt "%s_%a_%s" (model_name m) pp_suffix ft (op_name op)
    end)
    (struct
      let name = "Wp.Cfloat.Compute"
      type key = model * c_float * op
      type data = lfun extern * (term list -> term)

      let compile ((m, ft, op) : key) : data =
        let impl = match m with
          | Real  -> compute_real op
          | Float -> compute_float op ft
        in
        let phi =
          Format.kasprintf Lang.extern_f
            "frama_c_wp.cfloat.Cfloat.%s_%a" (op_name op) pp_suffix ft in
        Lang.F.set_builtin !@phi impl ;
        REGISTRY.define !@phi (op, ft) ;
        (phi, impl)
    end)

(* -------------------------------------------------------------------------- *)
(* --- Operations                                                         --- *)
(* -------------------------------------------------------------------------- *)

let flt_eq ft = Compute.get (Context.get model, ft, EQ) |> fst
let flt_neq ft = Compute.get (Context.get model, ft, NE) |> fst
let flt_le ft = Compute.get (Context.get model, ft, LE) |> fst
let flt_lt ft = Compute.get (Context.get model, ft, LT) |> fst
let flt_neg ft = Compute.get (Context.get model, ft, NEG) |> fst
let flt_add ft = Compute.get (Context.get model, ft, ADD) |> fst
let flt_sub ft = Compute.get (Context.get model, ft, SUB) |> fst
let flt_mul ft = Compute.get (Context.get model, ft, MUL) |> fst
let flt_div ft = Compute.get (Context.get model, ft, DIV) |> fst
let flt_of_real ft = Compute.get (Context.get model, ft, ROUND) |> fst
let real_of_flt ft = Compute.get (Context.get model, ft, REAL) |> fst

(* -------------------------------------------------------------------------- *)
(* --- Builtins                                                           --- *)
(* -------------------------------------------------------------------------- *)

let builtin kind ft op xs =
  let phi, impl = Compute.get ((Context.get model), ft, op) in
  let xs = (if kind=`ReV then List.rev xs else xs) in
  try impl xs with Not_found ->
    let result = match kind with
      | `Binop | `Unop -> ftau ft
      | `Rel | `ReV -> Logic.Prop
    in F.e_fun ~result !@phi xs

let register_builtins ft =
  begin
    let suffix = float_name ft in
    let register (prefix,kind,op) =
      LogicBuiltins.hack_lfun
        (Printf.sprintf "\\%s_%s" prefix suffix)
        (builtin kind ft op)
    in List.iter register [
      "eq",`Rel,EQ ;
      "ne",`Rel,NE ;
      "lt",`Rel,LT ;
      "gt",`ReV,LT ;
      "le",`Rel,LE ;
      "ge",`ReV,LE ;
      "neg",`Unop,NEG ;
      "add",`Binop,ADD ;
      "sub",`Binop,SUB ;
      "mul",`Binop,MUL ;
      "div",`Binop,DIV ;
    ] ;
  end

let () = Context.register
    begin fun () ->
      register_builtins Float32 ;
      register_builtins Float64 ;
    end

(* -------------------------------------------------------------------------- *)
(* --- Models                                                             --- *)
(* -------------------------------------------------------------------------- *)

let hack_sqrt_builtin ft =
  let choose xs =
    match Context.get model with
    | Real -> F.e_fun ~result:t_real !@Cmath.f_sqrt xs
    | Float -> F.e_fun ~result:(ftau ft) !@(f_sqrt ft) xs
  in
  let name = match ft with
    | Float32 -> "sqrtf"
    | Float64 -> "sqrt"
  in
  LogicBuiltins.hack_lfun name choose

let register_builtins ft =
  let open LogicBuiltins in
  begin
    add_builtin "\\model" [F ft] (f_model ft) ;
    add_builtin "\\delta" [F ft] (f_delta ft) ;
    add_builtin "\\epsilon" [F ft] (f_epsilon ft) ;
    hack_sqrt_builtin ft ;
  end

let () = register_builtins Float32
let () = register_builtins Float64

(* -------------------------------------------------------------------------- *)
(* --- Conversion Symbols                                                 --- *)
(* -------------------------------------------------------------------------- *)

let real_of_float f a =
  match Context.get model with
  | Real -> a
  | Float -> e_fun ~result:Logic.Real !@(real_of_flt f) [a]

let float_of_real f a =
  match Context.get model with
  | Real -> a
  | Float -> e_fun ~result:(ftau f) !@(flt_of_real f) [a]

let float_of_int f a = float_of_real f (Cmath.real_of_int a)

(* -------------------------------------------------------------------------- *)
(* --- Float Arithmetics                                                  --- *)
(* -------------------------------------------------------------------------- *)

let fbinop rop fop f x y =
  match Context.get model with
  | Real -> rop x y
  | Float -> e_fun ~result:(ftau f) !@(fop f) [x;y]

let fcmp rop fop f x y =
  match Context.get model with
  | Real -> rop x y
  | Float -> p_call !@(fop f) [x;y]

let fadd = fbinop e_add flt_add
let fsub = fbinop e_sub flt_sub
let fmul = fbinop e_mul flt_mul
let fdiv = fbinop e_div flt_div
let fopp f x =
  match Context.get model with
  | Real -> e_opp x
  | Float -> e_fun ~result:(ftau f) !@(flt_neg f) [x]

let flt = fcmp p_lt flt_lt
let fle = fcmp p_leq flt_le
let feq = fcmp p_equal flt_eq
let fneq = fcmp p_neq flt_neq

(* -------------------------------------------------------------------------- *)
(* --- Registry                                                           --- *)
(* -------------------------------------------------------------------------- *)

let configure m =
  begin
    let orig_model = Context.push model m in
    let orig_floats = Context.push Lang.floats tau_of_float in
    let rollback () =
      Context.pop model orig_model ;
      Context.pop Lang.floats orig_floats
    in
    rollback
  end

(* -------------------------------------------------------------------------- *)
