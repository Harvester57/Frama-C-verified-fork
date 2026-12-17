(**************************************************************************)
(*                                                                        *)
(*  SPDX-License-Identifier LGPL-2.1                                      *)
(*  Copyright (C)                                                         *)
(*  CEA (Commissariat à l'énergie atomique et aux énergies alternatives)  *)
(*                                                                        *)
(**************************************************************************)

include Datatype.Rational
type scalar = t

let zero = Q.zero
let one = Q.one
let two = Q.of_int 2
let ten = 10z
let pos_inf = Q.inf
let neg_inf = Q.minus_inf
let of_float = Q.of_float
let to_float = Q.to_float
let of_int = Q.of_int

let represents ~scalar ~in_format =
  let f = Typed_float.represents ~float:(to_float scalar) ~in_format in
  Q.of_float (Typed_float.to_float f)

let is_valid q =
  match Q.classify q with
  | Q.UNDEF -> false
  | _ -> true



type sign = Positive | Negative

let hex_float_re =
  Str.regexp {|^\([+-]?\)0[xX]\([0-9a-fA-F]*\)\(\.\([0-9a-fA-F]*\)\)?\([pP]\([+-]?\)\([0-9]+\)\)?[fFlL]?$|}

let dec_float_re =
  Str.regexp {|^\([+-]?\)\([0-9]*\)\(\.\([0-9]*\)\)?\([eE]\([+-]?\)\([0-9]+\)\)?[fFlL]?$|}

let parse_sign = function
  | "" | "+" -> Positive
  | "-" -> Negative
  | _ -> raise (Failure "Invalid rational number")

let opt_group n s =
  try Str.matched_group n s with Not_found -> ""

let decode_rational_of_string lit neg = function
  | Some q ->
    Q.make
      q.Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.qnum
      q.Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.qden
  | None ->
    match lit with
    | Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.RSLDecHugeExp _ ->
      if neg then neg_inf else pos_inf
    | _ -> raise (Failure "Invalid rational number")

let parse_rational_via_core lit neg =
  decode_rational_of_string lit neg
    (Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq.api_rational_of_string lit)

let of_string str =
  (* EvaGap_core (#439): delegate hexadecimal and decimal float literal parsing
     (including 0x...p... and 0e<huge>) to verified api_rational_of_string. *)
  let module EG = Frama_c_verified_eva_gap_cores.Eva_gap_core_rocq in
  let max_safe_exp = 100000 in
  let s = String.trim str in
  let lit, neg =
    if Str.string_match hex_float_re s 0 && Str.match_end () = String.length s then begin
      let neg = (parse_sign (opt_group 1 s) = Negative) in
      let int_part = opt_group 2 s in
      let frac_part = opt_group 4 s in
      let hex_digits = int_part ^ frac_part in
      if hex_digits = "" then EG.RSLInvalid, neg
      else
        let mant = Z.of_string ("0x" ^ hex_digits) in
        let frac_bits = 4 * String.length frac_part in
        let exp_digits = opt_group 7 s in
        if exp_digits = "" then
          EG.RSLHex (neg, mant, Z.of_int (- frac_bits)), neg
        else
          let exp_neg = (parse_sign (opt_group 6 s) = Negative) in
          match int_of_string_opt exp_digits with
          | Some e when e <= max_safe_exp ->
            let p_exp = if exp_neg then - e else e in
            EG.RSLHex (neg, mant, Z.of_int (p_exp - frac_bits)), neg
          | _ ->
            if exp_neg then EG.RSLDecTinyExp (neg, mant), neg
            else EG.RSLDecHugeExp (neg, mant), neg
    end else if Str.string_match dec_float_re s 0 && Str.match_end () = String.length s then begin
      let neg = (parse_sign (opt_group 1 s) = Negative) in
      let int_part = opt_group 2 s in
      let frac_part = opt_group 4 s in
      let dec_digits = int_part ^ frac_part in
      if dec_digits = "" then EG.RSLInvalid, neg
      else
        let mant = Z.of_string dec_digits in
        let frac_len = String.length frac_part in
        let exp_digits = opt_group 7 s in
        if exp_digits = "" then
          EG.RSLDec (neg, mant, Z.of_int (- frac_len)), neg
        else
          let exp_neg = (parse_sign (opt_group 6 s) = Negative) in
          match int_of_string_opt exp_digits with
          | Some e when e <= max_safe_exp ->
            let dec_exp = if exp_neg then - e else e in
            EG.RSLDec (neg, mant, Z.of_int (dec_exp - frac_len)), neg
          | _ ->
            if exp_neg then EG.RSLDecTinyExp (neg, mant), neg
            else EG.RSLDecHugeExp (neg, mant), neg
    end else
      EG.RSLInvalid, false
  in
  parse_rational_via_core lit neg



let pow2 e =
  let scaling = Q.(mul_2exp one (Stdlib.abs e)) in
  if e >= 0 then scaling else Q.inv scaling

(* We want to compute ⌊log₂ q⌋ ≤ q ≤ ⌈log₂ q⌉, where q = a / b is a rational.
   This operation is not provided by Zarith so we cannot compute directly
   either ⌊log₂ (a / b)⌋ or ⌈log₂ (a / b)⌉. However, we can compute
   n = ⌊log₂ a⌋ and m = ⌊log₂ b⌋ using Zarith. Those equalities
   mean that n ≤ log₂ a < n + 1 and m ≤ log₂ b < m + 1, and thus
   we obtain n - m - 1 < log₂ a - log₂ b < n - m + 1, which is equivalent
   to 2 ^ (n - m - 1) < a / b < 2 ^ (n - m + 1). However, those bounds are
   not optimal. Indeed, we necessarily have one of the following :
   - n - m - 1 < n - m ≤ log₂ a - log₂ b < n - m + 1
   - n - m - 1 < log₂ a - log₂ b ≤ n - m < n - m + 1

   Testing which one is true comes down to check if 2 ^ (n - m) ≤ (a / b). *)
let log2 q =
  if Q.(q <= zero) then raise (Invalid_argument (Q.to_string q)) ;
  let middle = (Q.num q |> Z.log2) - (Q.den q |> Z.log2) in
  if Q.(pow2 middle <= q)
  then Field.{ lower = middle ; upper = middle + 1 }
  else Field.{ lower = middle - 1 ; upper = middle }

let neg = Q.neg
let abs = Q.abs
let min = Q.min
let max = Q.max

let sqrt q =
  if Q.sign q = 1 then
    let num = Q.num q and den = Q.den q in
    let acceptable_delta = Q.inv (Q.of_bigint @@ Z.pow ten 32) in
    let rec approx_starting_at_scaling scaling =
      let lower = Z.(sqrt (num * den * scaling * scaling)) in
      let upper = Z.(lower + one) in
      let denominator = Z.(den * scaling) in
      let lower = Q.(make lower denominator) in
      let upper = Q.(make upper denominator) in
      let delta = Q.(upper - lower) in
      if Q.(delta <= acceptable_delta) then Field.{ lower ; upper }
      else approx_starting_at_scaling Z.(scaling * scaling)
    in approx_starting_at_scaling ten
  else { lower = neg_inf ; upper = pos_inf }

let ( + ) = Q.( + )
let ( - ) = Q.( - )
let ( * ) = Q.( * )
let ( / ) = Q.( / )

let ( =  ) l r = Q.equal l r
let ( != ) l r = not (l = r)
let ( <= ) = Q.( <= )
let ( <  ) = Q.( <  )
let ( >= ) = Q.( >= )
let ( >  ) = Q.( >  )
