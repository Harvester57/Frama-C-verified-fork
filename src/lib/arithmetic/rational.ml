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
type exponent = Too_large | Too_small | Num of int | Den of int

let number   = Str.regexp {|\([+-]?\)\([0-9]*[.]?[0-9]*\)|}
let exponent = Str.regexp {|[eE]\([+-]?\)\([0-9]+\)|}

let parse_sign = function
  | "" | "+" -> Positive
  | "-" -> Negative
  | _ -> raise (Failure "Invalid rational number")

let parse_number str from =
  if Str.string_match number str from then
    let sign = Str.matched_group 1 str |> parse_sign in
    let number = Str.matched_group 2 str |> Q.of_string in
    let continue = Str.match_end () in
    sign, number, continue
  else raise (Failure "Invalid rational number")

let parse_exponent str from =
  if Str.string_match exponent str from then
    let sign = Str.matched_group 1 str |> parse_sign in
    let exponent = Str.matched_group 2 str in
    match int_of_string_opt exponent, sign with
    | Some e, Positive -> Num e
    | Some e, Negative -> Den e
    | None, Positive -> Too_large
    | None, Negative -> Too_small
  else Num 0

let apply_sign sign number =
  match sign with
  | Positive -> number
  | Negative -> Q.neg number

let of_string str =
  let pow10 e = Z.(pow ten e) |> Q.of_bigint in
  let sign, number, continue = parse_number str 0 in
  let rational =
    match parse_exponent str continue with
    | Too_large -> pos_inf
    | Too_small -> zero
    | Num e -> Q.(number * pow10 e)
    | Den e -> Q.(number / pow10 e)
  in apply_sign sign rational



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
