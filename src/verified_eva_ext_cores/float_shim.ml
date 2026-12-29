(* Audited IEEE-754 floating-point & directed-rounding shim for Rocq -> OCaml
   extraction of Fval_core.
   Every function is pure and total, matching Flocq.IEEE754.BinarySingleNaN
   semantics bit-for-bit on IEEE-754 binary32 (prec=24, emax=128) and
   binary64 (prec=53, emax=1024). *)

type t = float

type rmode = NE | ZR | DN | UP | NA

external c_binop_f32 : int -> int -> float -> float -> float = "fval_shim_binop_f32"
external c_binop_f64 : int -> int -> float -> float -> float = "fval_shim_binop_f64"
external c_sqrt_f32 : int -> float -> float = "fval_shim_sqrt_f32"
external c_sqrt_f64 : int -> float -> float = "fval_shim_sqrt_f64"
external c_conv_f64_to_f32 : int -> float -> float = "fval_shim_conv_f64_to_f32"
external c_round_int : int -> float -> float = "fval_shim_round_int"

let z_24 = Z.of_int 24
let z_128 = Z.of_int 128
let neg_zero_f : t = Int64.float_of_bits Int64.min_int
let flt_max_f : t = Int32.float_of_bits 0x7f7fffffl
let flt_min_sub_f : t = Int32.float_of_bits 0x00000001l
let dbl_max_f : t = Int64.float_of_bits 0x7fefffffffffffffL
let dbl_min_sub_f : t = Int64.float_of_bits 0x0000000000000001L

let is_single (prec : Z.t) (emax : Z.t) : bool = Z.equal prec z_24 && Z.equal emax z_128

let mode_code (m : rmode) : int =
  match m with
  | NE -> 0
  | ZR -> 1
  | DN -> 2
  | UP -> 3
  | NA -> 0

let f_zero (s : bool) : t = if s then neg_zero_f else 0.0
let f_inf (s : bool) : t = if s then neg_infinity else infinity
let f_nan : t = nan

let f_max_fin (prec : Z.t) (emax : Z.t) : t =
  if is_single prec emax then flt_max_f else dbl_max_f

let f_min_sub (prec : Z.t) (emax : Z.t) : t =
  if is_single prec emax then flt_min_sub_f else dbl_min_sub_f

let f_is_nan (x : t) : bool = classify_float x = FP_nan
let f_is_inf (x : t) : bool = classify_float x = FP_infinite

let f_is_finite (x : t) : bool =
  match classify_float x with
  | FP_nan | FP_infinite -> false
  | FP_normal | FP_subnormal | FP_zero -> true

let f_sign (x : t) : bool = if f_is_nan x then false else Int64.compare (Int64.bits_of_float x) 0L < 0

let total_order_key (x : t) : int64 =
  let b = Int64.bits_of_float x in
  if Int64.compare b 0L >= 0 then b else Int64.logxor b Int64.max_int

let f_total_compare (x : t) (y : t) : int =
  let nx = f_is_nan x and ny = f_is_nan y in
  if nx && ny then 0
  else if nx then -1
  else if ny then 1
  else
    let c = Int64.compare (total_order_key x) (total_order_key y) in
    if c < 0 then -1 else if c > 0 then 1 else 0

let f_ieee_compare (x : t) (y : t) : int option =
  if f_is_nan x || f_is_nan y then None
  else if x < y then Some (-1)
  else if x > y then Some 1
  else Some 0

let f_neg (x : t) : t =
  Int64.float_of_bits (Int64.logxor (Int64.bits_of_float x) Int64.min_int)

let f_abs (x : t) : t =
  Int64.float_of_bits (Int64.logand (Int64.bits_of_float x) Int64.max_int)

let f_next_f32 (x : t) : t =
  if f_is_nan x then f_nan
  else
    let b = Int32.bits_of_float x in
    if b = 0x7f800000l then infinity
    else if b = Int32.min_int then 0.0
    else if Int32.compare b 0l >= 0 then Int32.float_of_bits (Int32.succ b)
    else Int32.float_of_bits (Int32.pred b)

let f_next_f64 (x : t) : t =
  if f_is_nan x then f_nan
  else
    let b = Int64.bits_of_float x in
    if b = 0x7ff0000000000000L then infinity
    else if b = Int64.min_int then 0.0
    else if Int64.compare b 0L >= 0 then Int64.float_of_bits (Int64.succ b)
    else Int64.float_of_bits (Int64.pred b)

let f_next (prec : Z.t) (emax : Z.t) (x : t) : t =
  if is_single prec emax then f_next_f32 x else f_next_f64 x

let f_prev (prec : Z.t) (emax : Z.t) (x : t) : t =
  f_neg (f_next prec emax (f_neg x))

(* Exact, double-rounding-free IEEE-754 normalization of m * 2^e in any mode
   (NE, ZR, DN, UP, NA), matching Flocq.IEEE754.BinarySingleNaN.binary_normalize. *)
let binary_overflow (single : bool) (mode : rmode) (sign : bool) : t =
  let to_inf =
    match mode with
    | NE | NA -> true
    | ZR -> false
    | UP -> not sign
    | DN -> sign
  in
  if to_inf then f_inf sign
  else
    let mx = if single then flt_max_f else dbl_max_f in
    if sign then f_neg mx else mx

let encode_finite (single : bool) (sign : bool) (m : Z.t) (e : int) : t =
  if single then
    let m32 = Z.to_int32 m in
    let bits =
      if e = -149 && Int32.compare m32 0x00800000l < 0 then m32
      else
        let biased = Int32.of_int (e + 150) in
        let frac = Int32.logand m32 0x007fffffl in
        Int32.logor (Int32.shift_left biased 23) frac
    in
    let signed_bits = if sign then Int32.logor bits Int32.min_int else bits in
    Int32.float_of_bits signed_bits
  else
    let m64 = Z.to_int64 m in
    let bits =
      if e = -1074 && Int64.compare m64 0x0010000000000000L < 0 then m64
      else
        let biased = Int64.of_int (e + 1075) in
        let frac = Int64.logand m64 0x000fffffffffffffL in
        Int64.logor (Int64.shift_left biased 52) frac
    in
    let signed_bits = if sign then Int64.logor bits Int64.min_int else bits in
    Int64.float_of_bits signed_bits

let binary_normalize_z (single : bool) (mode : rmode) (m : Z.t) (e : int) (szero : bool) : t =
  if Z.equal m Z.zero then f_zero szero
  else
    let prec = if single then 24 else 53 in
    let emax = if single then 128 else 1024 in
    let emin = 3 - emax - prec in
    let sign = Z.sign m < 0 in
    let a = Z.abs m in
    let k = Z.numbits a in
    (* |m * 2^e| >= 2^(k - 1 + e). Guaranteed overflow if k - 1 + e >= emax. *)
    if k - 1 + e >= emax then binary_overflow single mode sign
    else if k + e < emin then
      (* Strictly between 0 and 0.5 * 2^emin: q = 0, half_bit = false, sticky = true. *)
      let round_up =
        match mode with
        | NE | NA | ZR -> false
        | DN -> sign
        | UP -> not sign
      in
      if round_up then
        let ms = if single then flt_min_sub_f else dbl_min_sub_f in
        if sign then f_neg ms else ms
      else f_zero sign
    else
      let target_e = max (k + e - prec) emin in
      let shift = target_e - e in
      let m_rounded =
        if shift <= 0 then Z.shift_left a (-shift)
        else
          let q = Z.shift_right a shift in
          let half_bit = Z.testbit a (shift - 1) in
          let sticky = Z.trailing_zeros a < shift - 1 in
          let round_up =
            match mode with
            | NE -> half_bit && (sticky || Z.is_odd q)
            | NA -> half_bit
            | ZR -> false
            | DN -> sign && (half_bit || sticky)
            | UP -> (not sign) && (half_bit || sticky)
          in
          if round_up then Z.succ q else q
      in
      if Z.equal m_rounded Z.zero then f_zero sign
      else if Z.numbits m_rounded > prec then
        (* Carry out: m_rounded = 2^prec -> normalize to 2^(prec - 1) at target_e + 1. *)
        let e_final = target_e + 1 in
        if e_final > emax - prec then binary_overflow single mode sign
        else encode_finite single sign (Z.shift_left Z.one (prec - 1)) e_final
      else encode_finite single sign m_rounded target_e

let decode_finite (x : t) : bool * Z.t * int =
  let b = Int64.bits_of_float x in
  let sign = Int64.compare b 0L < 0 in
  let exp_bits = Int64.to_int (Int64.logand (Int64.shift_right_logical b 52) 0x7ffL) in
  let frac = Int64.logand b 0x000fffffffffffffL in
  if exp_bits = 0 then
    if frac = 0L then (sign, Z.zero, 0)
    else (sign, Z.of_int64 frac, -1074)
  else (sign, Z.of_int64 (Int64.logor frac 0x0010000000000000L), exp_bits - 1075)

let f_add_na (single : bool) (x : t) (y : t) : t =
  if f_is_nan x || f_is_nan y then f_nan
  else if f_is_inf x then
    if f_is_inf y && f_sign x <> f_sign y then f_nan else x
  else if f_is_inf y then y
  else
    let sx, mx, ex = decode_finite x in
    let sy, my, ey = decode_finite y in
    if Z.equal mx Z.zero && Z.equal my Z.zero then f_zero (sx && sy)
    else if Z.equal mx Z.zero then
      binary_normalize_z single NA (if sy then Z.neg my else my) ey false
    else if Z.equal my Z.zero then
      binary_normalize_z single NA (if sx then Z.neg mx else mx) ex false
    else
      let e = min ex ey in
      let ax = Z.shift_left (if sx then Z.neg mx else mx) (ex - e) in
      let ay = Z.shift_left (if sy then Z.neg my else my) (ey - e) in
      binary_normalize_z single NA (Z.add ax ay) e false

let f_mul_na (single : bool) (x : t) (y : t) : t =
  if f_is_nan x || f_is_nan y then f_nan
  else
    let s = f_sign x <> f_sign y in
    if f_is_inf x then if y = 0.0 then f_nan else f_inf s
    else if f_is_inf y then if x = 0.0 then f_nan else f_inf s
    else
      let _, mx, ex = decode_finite x in
      let _, my, ey = decode_finite y in
      if Z.equal mx Z.zero || Z.equal my Z.zero then f_zero s
      else
        let p = Z.mul mx my in
        binary_normalize_z single NA (if s then Z.neg p else p) (ex + ey) s

let f_div_na (single : bool) (x : t) (y : t) : t =
  if f_is_nan x || f_is_nan y then f_nan
  else
    let s = f_sign x <> f_sign y in
    if f_is_inf x then if f_is_inf y then f_nan else f_inf s
    else if f_is_inf y then f_zero s
    else
      let _, mx, ex = decode_finite x in
      let _, my, ey = decode_finite y in
      if Z.equal my Z.zero then if Z.equal mx Z.zero then f_nan else f_inf s
      else if Z.equal mx Z.zero then f_zero s
      else
        let prec = if single then 24 else 53 in
        let emin = if single then -149 else -1074 in
        let shift_mag = max 0 (prec + 3 + Z.numbits my - Z.numbits mx) in
        let shift_sub = max 0 (ex - ey - (emin - 2)) in
        let shift = max shift_mag shift_sub in
        let q, r = Z.div_rem (Z.shift_left mx shift) my in
        let q_sticky =
          if Z.equal r Z.zero then Z.shift_left q 1
          else Z.logor (Z.shift_left q 1) Z.one
        in
        let signed_q = if s then Z.neg q_sticky else q_sticky in
        binary_normalize_z single NA signed_q (ex - ey - shift - 1) s

let f_sqrt_na (single : bool) (x : t) : t =
  if f_is_nan x then f_nan
  else if x = 0.0 then x
  else if f_sign x then f_nan
  else if f_is_inf x then infinity
  else
    let _, mx, ex = decode_finite x in
    let prec = if single then 24 else 53 in
    let emin = if single then -149 else -1074 in
    let s0 = if ex land 1 <> 0 then 1 else 0 in
    let k_mag = max 0 (prec + 3 - (Z.numbits mx / 2)) in
    let k_sub = max 0 (((ex - s0) / 2) - (emin - 2)) in
    let shift = s0 + (2 * max k_mag k_sub) in
    let q, r = Z.sqrt_rem (Z.shift_left mx shift) in
    let q_sticky =
      if Z.equal r Z.zero then Z.shift_left q 1
      else Z.logor (Z.shift_left q 1) Z.one
    in
    binary_normalize_z single NA q_sticky (((ex - shift) / 2) - 1) false

let f_add (prec : Z.t) (emax : Z.t) (mode : rmode) (x : t) (y : t) : t =
  let s = is_single prec emax in
  match mode with
  | NA -> f_add_na s x y
  | _ ->
    let mc = mode_code mode in
    if s then c_binop_f32 mc 0 x y else c_binop_f64 mc 0 x y

let f_sub (prec : Z.t) (emax : Z.t) (mode : rmode) (x : t) (y : t) : t =
  let s = is_single prec emax in
  match mode with
  | NA -> f_add_na s x (f_neg y)
  | _ ->
    let mc = mode_code mode in
    if s then c_binop_f32 mc 1 x y else c_binop_f64 mc 1 x y

let f_mul (prec : Z.t) (emax : Z.t) (mode : rmode) (x : t) (y : t) : t =
  let s = is_single prec emax in
  match mode with
  | NA -> f_mul_na s x y
  | _ ->
    let mc = mode_code mode in
    if s then c_binop_f32 mc 2 x y else c_binop_f64 mc 2 x y

let f_div (prec : Z.t) (emax : Z.t) (mode : rmode) (x : t) (y : t) : t =
  let s = is_single prec emax in
  match mode with
  | NA -> f_div_na s x y
  | _ ->
    let mc = mode_code mode in
    if s then c_binop_f32 mc 3 x y else c_binop_f64 mc 3 x y

let f_sqrt (prec : Z.t) (emax : Z.t) (mode : rmode) (x : t) : t =
  let s = is_single prec emax in
  match mode with
  | NA -> f_sqrt_na s x
  | _ ->
    let mc = mode_code mode in
    if s then c_sqrt_f32 mc x else c_sqrt_f64 mc x

let f_floor (x : t) : t = c_round_int 0 x
let f_ceil (x : t) : t = c_round_int 1 x
let f_trunc (x : t) : t = c_round_int 2 x
let f_round (x : t) : t = c_round_int 3 x

let f_conv (src_prec : Z.t) (src_emax : Z.t) (dst_prec : Z.t) (dst_emax : Z.t)
    (mode : rmode) (x : t) : t =
  let src_s = is_single src_prec src_emax in
  let dst_s = is_single dst_prec dst_emax in
  if (not src_s) && dst_s then
    match mode with
    | NA ->
      if f_is_nan x then f_nan
      else if f_is_inf x then x
      else
        let s, m, e = decode_finite x in
        if Z.equal m Z.zero then f_zero s
        else binary_normalize_z true NA (if s then Z.neg m else m) e s
    | _ -> c_conv_f64_to_f32 (mode_code mode) x
  else x

let f_of_Z (prec : Z.t) (emax : Z.t) (mode : rmode) (z : Z.t) : t =
  binary_normalize_z (is_single prec emax) mode z 0 false

let f_trunc_to_Z (x : t) : Z.t option =
  let b = Int64.bits_of_float x in
  let sign = Int64.compare b 0L < 0 in
  let exp_bits = Int64.to_int (Int64.logand (Int64.shift_right_logical b 52) 0x7ffL) in
  if exp_bits = 2047 then None
  else if exp_bits = 0 then Some Z.zero
  else
    let e = exp_bits - 1023 in
    if e < 0 then Some Z.zero
    else
      let frac = Int64.logand b 0x000fffffffffffffL in
      let mant = Z.of_int64 (Int64.logor frac 0x0010000000000000L) in
      let mag =
        if e >= 52 then Z.shift_left mant (e - 52)
        else Z.shift_right mant (52 - e)
      in
      Some (if sign then Z.neg mag else mag)
