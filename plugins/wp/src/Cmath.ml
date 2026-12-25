(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

open Qed
open Logic
open Lang
open Lang.E
open Lang.F

let f_builtin ?(injective=false) ?(params=[LogicBuiltins.R]) name ~link =
  let category =
    let open Qed.Logic in
    if injective then Injection else Function
  in
  let lfun = Lang.extern_f ~category link in
  LogicBuiltins.add_builtin name params lfun ; lfun

(* -------------------------------------------------------------------------- *)
(* --- Real Of Int                                                        --- *)
(* -------------------------------------------------------------------------- *)

let f_real_of_int = Lang.extern_f "real.FromInt.from_int"

let builtin_real_of_int e =
  match F.repr e with
  | Qed.Logic.Kint k -> F.e_real (Q.of_bigint k)
  | _ -> raise Not_found

(* -------------------------------------------------------------------------- *)
(* --- Truncate                                                           --- *)
(* -------------------------------------------------------------------------- *)

let f_truncate = f_builtin "\\truncate" ~link:"real.Truncate.truncate"
let f_ceil = f_builtin "\\ceil" ~link:"real.Truncate.ceil"
let f_floor = f_builtin "\\floor" ~link:"real.Truncate.floor"

let truncate_q f r =
  let module Wg = Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq in
  let op =
    if f == f_floor then Wg.TR_Floor
    else if f == f_ceil then Wg.TR_Ceil
    else Wg.TR_Truncate
  in
  match Wg.api_q_truncate op r.Q.num r.Q.den with
  | Some z -> F.e_zint z
  | None -> raise Not_found

let builtin_truncate f e =
  let open Qed.Logic in
  match F.repr e with
  | Kint _ -> e
  | Kreal r when Q.(equal r zero) -> e_zero
  (* Verified drop-in (WpGap_core, #65): exact Zarith floor/ceil/truncate via
     Wp_gap_core_rocq.api_q_truncate instead of int_of_float (Q.to_float r). *)
  | Kreal r -> truncate_q f r
  | Fun( f , [e] ) when f_real_of_int @= f -> e
  | _ -> raise Not_found

(* -------------------------------------------------------------------------- *)
(* --- Conversions                                                        --- *)
(* -------------------------------------------------------------------------- *)

let int_of_real x = e_fun !@f_truncate [x]
let real_of_int x = e_fun !@f_real_of_int [x]

let int_of_bool a = e_neq a F.e_zero (* if a != 0 then true else false *)
let bool_of_int a = e_if a F.e_one F.e_zero (* if a then 1 else 0 *)

(* -------------------------------------------------------------------------- *)
(* --- Sign                                                               --- *)
(* -------------------------------------------------------------------------- *)

(* rewrite a=b when a or b is f(x)
   for functions f such as 0 <= f(x) && ( f(x) = 0 <-> x = 0 ) *)
let builtin_positive_eq lfun ~domain ~zero ~injective a b =
  let lfun = !@lfun in
  let open Qed.Logic in
  begin match F.repr a , F.repr b with
    | Fun(f,[a]) , Fun(f',[b])
      when injective && f == lfun && f' == lfun && domain a && domain b ->
      (* injective a in domain && b in domain -> ( f(a) = f(b) <-> a = b ) *)
      e_eq a b
    | Fun(f,[a]) , _ when f == lfun && domain a ->
      if QED.eval_lt b zero then
        (* a in domain && b < 0 -> ( f(a) = b <-> false ) *)
        e_false
      else
      if QED.eval_eq zero b then
        (* a in domain && b = 0 -> ( f(a) = 0 <-> a = 0 ) *)
        e_eq a zero
      else raise Not_found
    | _ -> raise Not_found
  end

(* rewrite a<=b when a or b is f(x)
   for functions f such as 0 <= f(x) && f(x) = 0 <-> x = 0 *)
let builtin_positive_leq lfun ~domain ~zero ~monotonic a b =
  let lfun = !@lfun in
  let open Qed.Logic in
  begin match F.repr a , F.repr b with
    | Fun(f,[a]) , Fun(f',[b])
      when monotonic && f == lfun && f' == lfun && domain a && domain b ->
      (* increasing && a in domain && b in domain -> ( f(a) <= f(b) <-> a <= b) *)
      e_leq a b
    | Fun(f,[a]) , _ when f == lfun && domain a ->
      if QED.eval_lt b zero then
        (* a in domain && b < 0 -> ( f(a) <= b <-> false ) *)
        e_false
      else
      if QED.eval_eq zero b then
        (* a in domain && b = 0 -> ( f(a) <= b <-> a = 0 )*)
        e_eq a zero
      else raise Not_found
    | _ , Fun(f,[b]) when f == lfun && domain b && QED.eval_leq a zero ->
      (* b in domain && a <= 0 -> ( a <= f(b) <-> true *)
      e_true
    | _ -> raise Not_found
  end

(* rewrite a=b when a or b is f(x)
   for functions f such as 0 < f(x) *)
let builtin_strict_eq lfun ~domain ~zero ~injective a b =
  let lfun = !@lfun in
  let open Qed.Logic in
  begin match F.repr a , F.repr b with
    | Fun(f,[a]) , Fun(f',[b])
      when injective && f == lfun && f' == lfun && domain a && domain b ->
      (* injective && a in domain && b in domain -> ( f(a) = f(b) <-> a = b ) *)
      e_eq a b
    | Fun(f,[a]) , _ when f == lfun && domain a && QED.eval_leq b zero ->
      (* a in domain && b <= 0 -> ( f(a) = b <-> false ) *)
      e_false
    | _ -> raise Not_found
  end

(* rewrite a<=b when a or b is f(x)
   for functions f such as 0 < f(x) *)
let builtin_strict_leq lfun ~domain ~zero ~monotonic a b =
  let lfun = !@lfun in
  let open Qed.Logic in
  begin match F.repr a , F.repr b with
    | Fun(f,[a]) , Fun(f',[b])
      when monotonic && f == lfun && f' == lfun && domain a && domain b ->
      (* increasing && a in domain && b in domain -> ( f(a) <= f(b) <-> a <= b ) *)
      e_leq a b
    | Fun(f,[a]) , _ when f == lfun && domain a && QED.eval_leq b zero ->
      (* a in domain && b <= 0 -> ( f(a) <= b <-> false ) *)
      e_false
    | _ , Fun(f,[b]) when f == lfun && domain b && QED.eval_leq a zero ->
      (* b in domain && a <= 0 -> ( a <= f(b) <-> true ) *)
      e_true
    | _ -> raise Not_found
  end

(* -------------------------------------------------------------------------- *)
(* --- Absolute                                                           --- *)
(* -------------------------------------------------------------------------- *)

let f_iabs = Lang.extern_f "int.Abs.abs"
let f_rabs = Lang.extern_f "real.Abs.abs"

let () =
  begin
    LogicBuiltins.(add_builtin "\\abs" [Z] f_iabs) ;
    LogicBuiltins.(add_builtin "\\abs" [R] f_rabs) ;
  end

let domain_abs _x = true

let builtin_iabs_const k =
  F.e_zint (Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq.api_cabs k)

let builtin_iabs_times f k a =
  e_times (Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq.api_cabs k) (e_fun f [a])

let builtin_abs f z e =
  let open Qed.Logic in
  match F.repr e with
  | Times(k,a) -> builtin_iabs_times f k a
  | Kint k -> builtin_iabs_const k
  | Kreal r when Q.lt r Q.zero -> e_real (Q.neg r)
  | _ ->
    match is_true (e_leq z e) with
    | Yes -> e
    | No -> e_opp e
    | Maybe -> raise Not_found

let builtin_iabs_eq = builtin_positive_eq f_iabs
    ~domain:domain_abs ~zero:e_zero ~injective:false

let builtin_iabs_leq = builtin_positive_leq f_iabs
    ~domain:domain_abs ~zero:e_zero ~monotonic:false

let builtin_rabs_eq = builtin_positive_eq f_rabs
    ~domain:domain_abs ~zero:e_zero_real ~injective:false

let builtin_rabs_leq = builtin_positive_leq f_rabs
    ~domain:domain_abs ~zero:e_zero_real ~monotonic:false

(* -------------------------------------------------------------------------- *)
(* --- Square Root                                                        --- *)
(* -------------------------------------------------------------------------- *)

let f_sqrt = f_builtin "\\sqrt" ~link:"real.Square.sqrt"

let domain_sqrt x = QED.eval_leq e_zero_real x

let builtin_sqrt e =
  let open Qed.Logic in
  match F.repr e with
  | Kreal r when r == Q.zero -> F.e_zero_real (* srqt(0)==0 *)
  | Kreal r when r == Q.one -> F.e_one_real (* srqt(1)==1 *)
  | Mul[a;b] when eval_eq a b -> (* a==b ==> sqrt(a*b)==|a| *)
    e_fun !@f_rabs [a] (* a is smaller *)
  | _ -> raise Not_found

let builtin_sqrt_eq = builtin_positive_eq f_sqrt
    ~domain:domain_sqrt ~zero:e_zero_real ~injective:true

let builtin_sqrt_leq = builtin_positive_leq f_sqrt
    ~domain:domain_sqrt ~zero:e_zero_real ~monotonic:true

(* -------------------------------------------------------------------------- *)
(* --- Exponential                                                        --- *)
(* -------------------------------------------------------------------------- *)

let f_exp = f_builtin ~injective:true "\\exp" ~link:"frama_c_wp.cmath.ExpLog.exp"
let f_log = f_builtin "\\log" ~link:"frama_c_wp.cmath.ExpLog.log"
let f_log10 = f_builtin "\\log10" ~link:"frama_c_wp.cmath.ExpLog.log10"
let f_pow = f_builtin ~params:[R;R] "\\pow" ~link:"frama_c_wp.cmath.ExpLog.pow"
let f_power_int = f_builtin ~params:[R;Z] "\\pow" ~link:"real.PowerInt.power"

let () = ignore f_log10
let () = ignore f_power_int

let domain_exp _x = true
let domain_log x = QED.eval_lt e_zero_real x

let builtin_exp e =
  let open Qed.Logic in
  match F.repr e with
  | Kreal r when r == Q.zero -> F.e_one_real (* exp(0)==1 *)
  | Times(n,r) when n == Z.minus_one -> (* exp(-r) = 1/exp(r) *)
    F.e_div F.e_one_real (F.e_fun !@f_exp [r])
  | Fun( f , [x] ) when f_log @= f && domain_log x ->
    (* 0<x ==> exp(log(x)) = x *) x
  | _ -> raise Not_found

let builtin_log e =
  let open Qed.Logic in
  match F.repr e with
  | Kreal r when r == Q.one -> F.e_zero_real (* log(1) == 0 *)
  | Fun( f , [x] ) when f_exp @= f -> x (* log(exp(x)) == x *)
  | Fun( f , [x;n] ) when f_pow @= f && domain_log x ->
    (* 0<x ==> log(x^n) == n*log(x) *)
    F.e_mul n (F.e_fun !@f_log [x])
  | _ -> raise Not_found

(* Verified drop-in (WpQed_core, issue #157): guard pow(a,0)/pow(a,1)
   simplification by strict positivity a > 0 via api_cmath_pow_simp_q
   (and api_cmath_pow_simp on integer constants). *)
let cmath_pow_simp_q a_pos one_val base_val e_num e_den =
  Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.api_cmath_pow_simp_q
    a_pos one_val base_val e_num e_den

(* a^n = e^(n.log a) *)
let builtin_pow a n =
  let open Qed.Logic in
  let a_pos = domain_log a in
  match F.repr a, F.repr n with
  | Kreal ra, Kreal rn when Z.equal ra.Q.den Z.one && Z.equal rn.Q.den Z.one ->
    begin match Frama_c_verified_non_eva_cores.Wp_qed_core_rocq.api_cmath_pow_simp
                  a_pos ra.Q.num rn.Q.num with
    | Some res -> F.e_real (Q.of_bigint res)
    | None ->
      let module Wg = Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq in
      if Z.leq rn.Q.num (Z.of_int 64) && Wg.api_pow_int_ok ra.Q.num rn.Q.num then
        match Wg.api_pow_int ra.Q.num rn.Q.num with
        | Some res -> F.e_real (Q.of_bigint res)
        | None -> raise Not_found
      else raise Not_found
    end
  | _, Kreal r ->
    begin match cmath_pow_simp_q a_pos F.e_one_real a r.Q.num r.Q.den with
    | Some t -> t (* 0<a ==> a^0 == 1 and a^1 == a *)
    | None -> raise Not_found
    end
  | _ -> raise Not_found

let builtin_exp_eq = builtin_strict_eq f_exp
    ~domain:domain_exp ~zero:e_zero_real ~injective:true

let builtin_exp_leq = builtin_strict_leq f_exp
    ~domain:domain_exp ~zero:e_zero_real ~monotonic:true

(* -------------------------------------------------------------------------- *)
(* --- Trigonometry                                                       --- *)
(* -------------------------------------------------------------------------- *)

let f_sin = f_builtin "\\sin" ~link:"real.Trigonometry.sin"
let f_cos = f_builtin "\\cos" ~link:"real.Trigonometry.cos"
let f_tan = f_builtin "\\tan" ~link:"real.Trigonometry.tan"

let f_asin = f_builtin "\\asin" ~link:"frama_c_wp.cmath.ArcTrigo.asin"
let f_acos = f_builtin "\\acos" ~link:"frama_c_wp.cmath.ArcTrigo.acos"
let f_atan = f_builtin "\\atan" ~link:"frama_c_wp.cmath.ArcTrigo.atan"

let arctrig_const_in_domain (r : Q.t) : bool =
  Frama_c_verified_wp_gap_cores.Wp_gap_core_rocq.api_arctrig_domain_ok
    r.Q.num r.Q.den

let domain_asin_acos x =
  match F.repr x with
  | Qed.Logic.Kreal r -> arctrig_const_in_domain r
  | _ ->
    QED.eval_leq x e_one_real &&
    QED.eval_leq e_minus_one_real x

let domain_atan _x = true

let builtin_trigo f_arc ~domain e =
  match F.repr e with
  | Fun(f,[x]) when f == f_arc && domain x -> x
  | _ -> raise Not_found

(* -------------------------------------------------------------------------- *)
(* --- Hyperbolic                                                         --- *)
(* -------------------------------------------------------------------------- *)

let () =
  begin
    ignore (f_builtin "\\sinh" ~link:"real.Hyperbolic.sinh") ;
    ignore (f_builtin "\\cosh" ~link:"real.Hyperbolic.cosh") ;
    ignore (f_builtin "\\tanh" ~link:"real.Hyperbolic.tanh") ;
  end

(* -------------------------------------------------------------------------- *)
(* --- Polar Coordinates                                                  --- *)
(* -------------------------------------------------------------------------- *)

let () =
  begin
    ignore (f_builtin ~params:[R;R] "\\atan2" ~link:"real.Polar.atan2") ;
    ignore (f_builtin ~params:[R;R] "\\hypot" ~link:"real.Polar.hypot") ;
  end

(* -------------------------------------------------------------------------- *)
(* --- Registry                                                           --- *)
(* -------------------------------------------------------------------------- *)

let () = Context.register
    begin fun () ->

      F.set_builtin_1 !@f_real_of_int builtin_real_of_int ;
      F.set_builtin_1 !@f_truncate (builtin_truncate f_truncate) ;
      F.set_builtin_1 !@f_ceil (builtin_truncate f_ceil) ;
      F.set_builtin_1 !@f_floor (builtin_truncate f_floor) ;

      F.set_builtin_1   !@f_iabs (builtin_abs !@f_iabs e_zero) ;
      F.set_builtin_1   !@f_rabs (builtin_abs !@f_rabs e_zero_real) ;
      F.set_builtin_eq  !@f_iabs builtin_iabs_eq ;
      F.set_builtin_eq  !@f_rabs builtin_rabs_eq ;
      F.set_builtin_leq !@f_iabs builtin_iabs_leq ;
      F.set_builtin_leq !@f_rabs builtin_rabs_leq ;

      F.set_builtin_1   !@f_sqrt builtin_sqrt ;
      F.set_builtin_eq  !@f_sqrt builtin_sqrt_eq ;
      F.set_builtin_leq !@f_sqrt builtin_sqrt_leq ;

      F.set_builtin_1   !@f_log builtin_log ;
      F.set_builtin_1   !@f_exp builtin_exp ;
      F.set_builtin_eq  !@f_exp builtin_exp_eq ;
      F.set_builtin_leq !@f_exp builtin_exp_leq ;

      F.set_builtin_2   !@f_pow builtin_pow ;

      F.set_builtin_1 !@f_sin (builtin_trigo !@f_asin ~domain:domain_asin_acos) ;
      F.set_builtin_1 !@f_cos (builtin_trigo !@f_acos ~domain:domain_asin_acos) ;
      F.set_builtin_1 !@f_tan (builtin_trigo !@f_atan ~domain:domain_atan) ;
    end

(* -------------------------------------------------------------------------- *)
