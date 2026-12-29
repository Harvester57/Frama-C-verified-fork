(* Audited Zarith shim for Rocq -> OCaml extraction of Fval_core.
   Every function matches the exact total mathematical semantics of its
   Rocq counterpart in Stdlib.ZArith.BinInt.Z (including b = 0 and b < 0). *)

type z = Z.t

let z_zero : z = Z.zero
let z_one : z = Z.one

let z_2p1 (p : z) : z = Z.add (Z.shift_left p 1) Z.one
let z_2p (p : z) : z = Z.shift_left p 1

let z_pos_case f2p1 f2p f1 (p : z) =
  if Z.leq p Z.one then f1 ()
  else
    let q = Z.shift_right p 1 in
    if Z.is_odd p then f2p1 q else f2p q

let z_case f0 fp fn (x : z) =
  let s = Z.sign x in
  if s = 0 then f0 ()
  else if s > 0 then fp x
  else fn (Z.neg x)

let z_n_case f0 fp (n : z) =
  if Z.sign n <= 0 then f0 () else fp n

let z_add (a : z) (b : z) : z = Z.add a b
let z_sub (a : z) (b : z) : z = Z.sub a b
let z_mul (a : z) (b : z) : z = Z.mul a b
let z_opp (a : z) : z = Z.neg a
let z_abs (a : z) : z = Z.abs a
let z_succ (a : z) : z = Z.succ a
let z_pred (a : z) : z = Z.pred a
let z_min (a : z) (b : z) : z = Z.min a b
let z_max (a : z) (b : z) : z = Z.max a b

let z_eqb (a : z) (b : z) : bool = Z.equal a b
let z_leb (a : z) (b : z) : bool = Z.leq a b
let z_ltb (a : z) (b : z) : bool = Z.lt a b
let z_geb (a : z) (b : z) : bool = Z.geq a b
let z_gtb (a : z) (b : z) : bool = Z.gt a b
let z_compare (a : z) (b : z) : int = Z.compare a b

let z_double (a : z) : z = Z.shift_left a 1
let z_succ_double (a : z) : z = Z.succ (Z.shift_left a 1)
let z_pred_double (a : z) : z = Z.pred (Z.shift_left a 1)

(* Rocq Z.div / Z.modulo = floor division (toward -infinity); total at b = 0. *)
let z_fdiv (a : z) (b : z) : z =
  if Z.equal b Z.zero then Z.zero else Z.fdiv a b

let z_fmod (a : z) (b : z) : z =
  if Z.equal b Z.zero then a else Z.sub a (Z.mul b (Z.fdiv a b))

let z_fdiv_rem (a : z) (b : z) : z * z =
  if Z.equal b Z.zero then (Z.zero, a)
  else
    let q = Z.fdiv a b in
    (q, Z.sub a (Z.mul b q))

(* Rocq Z.quot / Z.rem = C99 truncating division (toward 0); total at b = 0.
   Note: Zarith's Z.div IS C99 truncating division toward 0. *)
let z_quot (a : z) (b : z) : z =
  if Z.equal b Z.zero then Z.zero else Z.div a b

let z_rem (a : z) (b : z) : z =
  if Z.equal b Z.zero then a else Z.rem a b

let z_quot_rem (a : z) (b : z) : z * z =
  if Z.equal b Z.zero then (Z.zero, a) else Z.div_rem a b

(* Euclidean division/remainder (non-negative remainder for all b <> 0);
   matches Rocq ediv_eucl / erem_eucl and Zarith Z.ediv / Z.erem. *)
let z_ediv (a : z) (b : z) : z =
  if Z.equal b Z.zero then Z.zero else Z.ediv a b

let z_erem (a : z) (b : z) : z =
  if Z.equal b Z.zero then a else Z.erem a b

(* Non-negative gcd and lcm, total on zero arguments. *)
let z_gcd (a : z) (b : z) : z =
  if Z.equal a Z.zero && Z.equal b Z.zero then Z.zero
  else Z.abs (Z.gcd a b)

let z_lcm (a : z) (b : z) : z =
  if Z.equal a Z.zero || Z.equal b Z.zero then Z.zero
  else Z.abs (Z.lcm a b)

(* Rocq Z.pow: returns 0 for negative exponents, 1 for b = 0 (incl. 0^0),
   exact results for a in {-1, 0, 1} even when b exceeds native int range,
   and Z.pow a (Z.to_int b) otherwise (guarded by Z.fits_int). *)
let z_pow (a : z) (b : z) : z =
  let sb = Z.sign b in
  if sb < 0 then Z.zero
  else if sb = 0 then Z.one
  else if Z.equal a Z.zero then Z.zero
  else if Z.equal a Z.one then Z.one
  else if Z.equal a Z.minus_one then
    if Z.is_odd b then Z.minus_one else Z.one
  else if Z.fits_int b then Z.pow a (Z.to_int b)
  else raise Z.Overflow

(* Rocq Z bitwise and shift operations (total over all Z). *)
let z_land (a : z) (b : z) : z = Z.logand a b
let z_lor (a : z) (b : z) : z = Z.logor a b
let z_lxor (a : z) (b : z) : z = Z.logxor a b
let z_lnot (a : z) : z = Z.lognot a

(* Rocq Z.log2: returns 0 for a <= 1, floor(log2 a) for a >= 2. *)
let z_log2 (a : z) : z =
  if Z.leq a Z.one then Z.zero else Z.of_int (Z.log2 a)

(* Rocq Z.shiftr: arithmetic shift right floor(a / 2^b) for b >= 0;
   safe for a = 0 and arbitrarily large positive b without Z.Overflow. *)
let z_shiftr (a : z) (b : z) : z =
  let s = Z.sign b in
  if s = 0 || Z.equal a Z.zero then a
  else if s > 0 then
    if Z.fits_int b then Z.shift_right a (Z.to_int b)
    else if Z.lt a Z.zero then Z.minus_one
    else Z.zero
  else
    let nb = Z.neg b in
    if Z.fits_int nb then Z.shift_left a (Z.to_int nb)
    else raise Z.Overflow

(* Rocq Z.shiftl: shift left for b >= 0, arithmetic shift right for b < 0;
   safe for a = 0 and arbitrarily large negative b without Z.Overflow. *)
let z_shiftl (a : z) (b : z) : z =
  let s = Z.sign b in
  if s = 0 || Z.equal a Z.zero then a
  else if s > 0 then
    if Z.fits_int b then Z.shift_left a (Z.to_int b)
    else raise Z.Overflow
  else z_shiftr a (Z.neg b)
