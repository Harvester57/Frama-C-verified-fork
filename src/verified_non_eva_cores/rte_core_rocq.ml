
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map f = function
| Some a -> Some (f a)
| None -> None

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)



type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)



(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Pos =
 struct
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

  (** val succ_double_mask : mask -> mask **)

  let succ_double_mask = function
  | IsNul -> IsPos Zarith_shim.z_one
  | IsPos p -> IsPos (Zarith_shim.z_2p1 p)
  | IsNeg -> IsNeg

  (** val double_mask : mask -> mask **)

  let double_mask = function
  | IsPos p -> IsPos (Zarith_shim.z_2p p)
  | x0 -> x0

  (** val double_pred_mask : Zarith_shim.z -> mask **)

  let double_pred_mask x =
    Zarith_shim.z_pos_case
      (fun p -> IsPos (Zarith_shim.z_2p (Zarith_shim.z_2p p)))
      (fun p -> IsPos (Zarith_shim.z_2p
      (Zarith_shim.z_pred_double p)))
      (fun _ -> IsNul)
      x

  (** val sub_mask : Zarith_shim.z -> Zarith_shim.z -> mask **)

  let rec sub_mask x y =
    Zarith_shim.z_pos_case
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> double_mask (sub_mask p q))
        (fun q -> succ_double_mask (sub_mask p q))
        (fun _ -> IsPos (Zarith_shim.z_2p p))
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> succ_double_mask (sub_mask_carry p q))
        (fun q -> double_mask (sub_mask p q))
        (fun _ -> IsPos (Zarith_shim.z_pred_double p))
        y)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun _ -> IsNeg)
        (fun _ -> IsNeg)
        (fun _ -> IsNul)
        y)
      x

  (** val sub_mask_carry : Zarith_shim.z -> Zarith_shim.z -> mask **)

  and sub_mask_carry x y =
    Zarith_shim.z_pos_case
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> succ_double_mask (sub_mask_carry p q))
        (fun q -> double_mask (sub_mask p q))
        (fun _ -> IsPos (Zarith_shim.z_pred_double p))
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> double_mask (sub_mask_carry p q))
        (fun q -> succ_double_mask (sub_mask_carry p q))
        (fun _ -> double_pred_mask p)
        y)
      (fun _ -> IsNeg)
      x

  (** val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1 **)

  let rec iter f x n0 =
    Zarith_shim.z_pos_case
      (fun n' -> f (iter f (iter f x n') n'))
      (fun n' -> iter f (iter f x n') n')
      (fun _ -> f x)
      n0

  (** val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int **)

  let rec compare_cont r x y =
    Zarith_shim.z_pos_case
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> compare_cont r p q)
        (fun q -> compare_cont 1 p q)
        (fun _ -> 1)
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q -> compare_cont (-1) p q)
        (fun q -> compare_cont r p q)
        (fun _ -> 1)
        y)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun _ -> (-1))
        (fun _ -> (-1))
        (fun _ -> r)
        y)
      x

  (** val of_succ_nat : int -> Zarith_shim.z **)

  let rec of_succ_nat n0 =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun x -> Zarith_shim.z_succ (of_succ_nat x))
      n0
 end

module Coq_Pos =
 struct
  (** val pred_N : Zarith_shim.z -> Zarith_shim.z **)

  let pred_N x =
    Zarith_shim.z_pos_case
      (fun p -> (Zarith_shim.z_2p p))
      (fun p -> (Zarith_shim.z_pred_double p))
      (fun _ -> Zarith_shim.z_zero)
      x

  (** val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1 **)

  let rec iter f x n0 =
    Zarith_shim.z_pos_case
      (fun n' -> f (iter f (iter f x n') n'))
      (fun n' -> iter f (iter f x n') n')
      (fun _ -> f x)
      n0

  (** val coq_lor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let rec coq_lor p q =
    Zarith_shim.z_pos_case
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun q0 -> Zarith_shim.z_2p1 (coq_lor p0 q0))
        (fun q0 -> Zarith_shim.z_2p1 (coq_lor p0 q0))
        (fun _ -> p)
        q)
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun q0 -> Zarith_shim.z_2p1 (coq_lor p0 q0))
        (fun q0 -> Zarith_shim.z_2p (coq_lor p0 q0))
        (fun _ -> Zarith_shim.z_2p1 p0)
        q)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun _ -> q)
        (fun q0 -> Zarith_shim.z_2p1 q0)
        (fun _ -> q)
        q)
      p

  (** val testbit : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let rec testbit p n0 =
    Zarith_shim.z_pos_case
      (fun p0 ->
      Zarith_shim.z_n_case
        (fun _ -> true)
        (fun n1 -> testbit p0 (pred_N n1))
        n0)
      (fun p0 ->
      Zarith_shim.z_n_case
        (fun _ -> false)
        (fun n1 -> testbit p0 (pred_N n1))
        n0)
      (fun _ -> Zarith_shim.z_n_case
                  (fun _ -> true)
                  (fun _ -> false)
                  n0)
      p

  (** val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let rec eq_dec p x0 =
    Zarith_shim.z_pos_case
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun p1 -> eq_dec p0 p1)
        (fun _ -> false)
        (fun _ -> false)
        x0)
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun _ -> false)
        (fun p1 -> eq_dec p0 p1)
        (fun _ -> false)
        x0)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun _ -> false)
        (fun _ -> false)
        (fun _ -> true)
        x0)
      p
 end

module N =
 struct
  (** val pos_div_eucl :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

  let rec pos_div_eucl a b =
    Zarith_shim.z_pos_case
      (fun a' ->
      let (q, r) = pos_div_eucl a' b in
      let r' = Zarith_shim.z_succ_double r in
      if Zarith_shim.z_leb b r'
      then ((Zarith_shim.z_succ_double q),
             ((fun a b -> Zarith_shim.z_max Zarith_shim.z_zero (Zarith_shim.z_sub a b))
               r' b))
      else ((Zarith_shim.z_double q), r'))
      (fun a' ->
      let (q, r) = pos_div_eucl a' b in
      let r' = Zarith_shim.z_double r in
      if Zarith_shim.z_leb b r'
      then ((Zarith_shim.z_succ_double q),
             ((fun a b -> Zarith_shim.z_max Zarith_shim.z_zero (Zarith_shim.z_sub a b))
               r' b))
      else ((Zarith_shim.z_double q), r'))
      (fun _ ->
      Zarith_shim.z_n_case
        (fun _ -> (Zarith_shim.z_zero, Zarith_shim.z_one))
        (fun p ->
        Zarith_shim.z_pos_case
          (fun _ -> (Zarith_shim.z_zero, Zarith_shim.z_one))
          (fun _ -> (Zarith_shim.z_zero, Zarith_shim.z_one))
          (fun _ -> (Zarith_shim.z_one, Zarith_shim.z_zero))
          p)
        b)
      a
 end

module Coq_N =
 struct
  (** val testbit : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let testbit a n0 =
    Zarith_shim.z_n_case
      (fun _ -> false)
      (fun p -> Coq_Pos.testbit p n0)
      a
 end

module Z =
 struct
 end

module Coq_Z =
 struct
  (** val of_nat : int -> Zarith_shim.z **)

  let of_nat n0 =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_zero)
      (fun n1 -> (Pos.of_succ_nat n1))
      n0

  (** val pos_div_eucl :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

  let rec pos_div_eucl a b =
    Zarith_shim.z_pos_case
      (fun a' ->
      let (q, r) = pos_div_eucl a' b in
      let r' =
        Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r)
          Zarith_shim.z_one
      in
      if Zarith_shim.z_ltb r' b
      then ((Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q), r')
      else ((Zarith_shim.z_add
              (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q)
              Zarith_shim.z_one),
             (Zarith_shim.z_sub r' b)))
      (fun a' ->
      let (q, r) = pos_div_eucl a' b in
      let r' = Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r in
      if Zarith_shim.z_ltb r' b
      then ((Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q), r')
      else ((Zarith_shim.z_add
              (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q)
              Zarith_shim.z_one),
             (Zarith_shim.z_sub r' b)))
      (fun _ ->
      if Zarith_shim.z_leb (Zarith_shim.z_2p Zarith_shim.z_one) b
      then (Zarith_shim.z_zero, Zarith_shim.z_one)
      else (Zarith_shim.z_one, Zarith_shim.z_zero))
      a

  (** val iter : Zarith_shim.z -> ('a1 -> 'a1) -> 'a1 -> 'a1 **)

  let iter n0 f x =
    Zarith_shim.z_case
      (fun _ -> x)
      (fun p -> Coq_Pos.iter f x p)
      (fun _ -> x)
      n0

  (** val eq_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let eq_dec x y =
    Zarith_shim.z_case
      (fun _ ->
      Zarith_shim.z_case
        (fun _ -> true)
        (fun _ -> false)
        (fun _ -> false)
        y)
      (fun p ->
      Zarith_shim.z_case
        (fun _ -> false)
        (fun p0 -> Coq_Pos.eq_dec p p0)
        (fun _ -> false)
        y)
      (fun p ->
      Zarith_shim.z_case
        (fun _ -> false)
        (fun _ -> false)
        (fun p0 -> Coq_Pos.eq_dec p p0)
        y)
      x
 end

(** val z_lt_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

let z_lt_dec x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> false)
    (fun _ -> true)
    (fun _ -> false)
    (Zarith_shim.z_compare x y)

(** val z_le_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

let z_le_dec x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> true)
    (fun _ -> false)
    (Zarith_shim.z_compare x y)

(** val z_le_gt_dec : Zarith_shim.z -> Zarith_shim.z -> bool **)

let z_le_gt_dec =
  z_le_dec

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

(** val shift_nat : int -> Zarith_shim.z -> Zarith_shim.z **)

let rec shift_nat n0 z0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> z0)
    (fun n1 -> Zarith_shim.z_2p (shift_nat n1 z0))
    n0

(** val shift_pos : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let shift_pos n0 z0 =
  Coq_Pos.iter (fun x -> Zarith_shim.z_2p x) z0 n0

(** val two_power_nat : int -> Zarith_shim.z **)

let two_power_nat n0 =
  (shift_nat n0 Zarith_shim.z_one)

(** val two_power_pos : Zarith_shim.z -> Zarith_shim.z **)

let two_power_pos x =
  (shift_pos x Zarith_shim.z_one)

(** val two_p : Zarith_shim.z -> Zarith_shim.z **)

let two_p x =
  Zarith_shim.z_case
    (fun _ -> Zarith_shim.z_one)
    (fun y -> two_power_pos y)
    (fun _ -> Zarith_shim.z_zero)
    x

(** val zeq : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zeq =
  Coq_Z.eq_dec

(** val zlt : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zlt =
  z_lt_dec

(** val zle : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zle =
  z_le_gt_dec

(** val proj_sumbool : bool -> bool **)

let proj_sumbool = function
| true -> true
| false -> false

(** val p_mod_two_p : Zarith_shim.z -> int -> Zarith_shim.z **)

let rec p_mod_two_p p n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> Zarith_shim.z_zero)
    (fun m ->
    Zarith_shim.z_pos_case
      (fun q -> Zarith_shim.z_succ_double (p_mod_two_p q m))
      (fun q -> Zarith_shim.z_double (p_mod_two_p q m))
      (fun _ -> Zarith_shim.z_one)
      p)
    n0

(** val zshiftin : bool -> Zarith_shim.z -> Zarith_shim.z **)

let zshiftin b x =
  if b then Zarith_shim.z_succ_double x else Zarith_shim.z_double x

(** val zzero_ext : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let zzero_ext n0 x =
  Coq_Z.iter n0 (fun rec0 x0 ->
    zshiftin
      ((fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
        x0)
      (rec0 ((fun a -> Zarith_shim.z_shiftr a Zarith_shim.z_one) x0)))
    (fun _ -> Zarith_shim.z_zero) x

(** val zsign_ext : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let zsign_ext n0 x =
  Coq_Z.iter (Zarith_shim.z_pred n0) (fun rec0 x0 ->
    zshiftin
      ((fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
        x0)
      (rec0 ((fun a -> Zarith_shim.z_shiftr a Zarith_shim.z_one) x0)))
    (fun x0 ->
    if (&&)
         ((fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
           x0)
         (proj_sumbool (zlt Zarith_shim.z_zero n0))
    then Zarith_shim.z_opp Zarith_shim.z_one
    else Zarith_shim.z_zero) x

(** val z_one_bits :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list **)

let rec z_one_bits n0 x i =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun m ->
    if (fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_one)
         x
    then i :: (z_one_bits m
                ((fun a -> Zarith_shim.z_shiftr a Zarith_shim.z_one) x)
                (Zarith_shim.z_add i Zarith_shim.z_one))
    else z_one_bits m ((fun a -> Zarith_shim.z_shiftr a Zarith_shim.z_one) x)
           (Zarith_shim.z_add i Zarith_shim.z_one))
    n0

(** val p_is_power2 : Zarith_shim.z -> bool **)

let rec p_is_power2 p =
  Zarith_shim.z_pos_case
    (fun _ -> false)
    (fun q -> p_is_power2 q)
    (fun _ -> true)
    p

(** val z_is_power2 : Zarith_shim.z -> Zarith_shim.z option **)

let z_is_power2 x =
  Zarith_shim.z_case
    (fun _ -> None)
    (fun p ->
    if p_is_power2 p then Some (Zarith_shim.z_log2 x) else None)
    (fun _ -> None)
    x

(** val zsize : Zarith_shim.z -> Zarith_shim.z **)

let zsize x =
  Zarith_shim.z_case
    (fun _ -> Zarith_shim.z_zero)
    (fun p ->
    ((fun p -> Zarith_shim.z_succ (Zarith_shim.z_log2 p)) p))
    (fun _ -> Zarith_shim.z_zero)
    x

(** val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let emin prec emax =
  Zarith_shim.z_sub
    (Zarith_shim.z_sub (Zarith_shim.z_2p1 Zarith_shim.z_one) emax) prec

(** val cond_Zopp : bool -> Zarith_shim.z -> Zarith_shim.z **)

let cond_Zopp b m =
  if b then Zarith_shim.z_opp m else m

type radix =
  Zarith_shim.z
  (* singleton inductive, whose constructor was Build_radix *)

(** val radix2 : radix **)

let radix2 =
  (Zarith_shim.z_2p Zarith_shim.z_one)

(** val iter_nat : ('a1 -> 'a1) -> int -> 'a1 -> 'a1 **)

let rec iter_nat f n0 x =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> x)
    (fun n' -> iter_nat f n' (f x))
    n0

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

type full_float =
| F754_zero of bool
| F754_infinity of bool
| F754_nan of bool * Zarith_shim.z
| F754_finite of bool * Zarith_shim.z * Zarith_shim.z

type binary_float0 =
| B754_zero0 of bool
| B754_infinity0 of bool
| B754_nan0 of bool * Zarith_shim.z
| B754_finite0 of bool * Zarith_shim.z * Zarith_shim.z

(** val b2BSN :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float **)

let b2BSN _ _ = function
| B754_zero0 s -> B754_zero s
| B754_infinity0 s -> B754_infinity s
| B754_nan0 (_, _) -> B754_nan
| B754_finite0 (s, m, e) -> B754_finite (s, m, e)

(** val fF2B :
    Zarith_shim.z -> Zarith_shim.z -> full_float -> binary_float0 **)

let fF2B _ _ = function
| F754_zero s -> B754_zero0 s
| F754_infinity s -> B754_infinity0 s
| F754_nan (b, pl) -> B754_nan0 (b, pl)
| F754_finite (s, m, e) -> B754_finite0 (s, m, e)

(** val bsign : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> bool **)

let bsign _ _ = function
| B754_zero0 s -> s
| B754_infinity0 s -> s
| B754_nan0 (s, _) -> s
| B754_finite0 (s, _, _) -> s

(** val get_nan_pl :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z **)

let get_nan_pl _ _ = function
| B754_nan0 (_, pl) -> pl
| _ -> Zarith_shim.z_one

(** val build_nan :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float0 **)

let build_nan prec emax x =
  B754_nan0 ((bsign prec emax x), (get_nan_pl prec emax x))

(** val bopp :
    Zarith_shim.z -> Zarith_shim.z -> (binary_float0 -> binary_float0) ->
    binary_float0 -> binary_float0 **)

let bopp prec emax opp_nan x = match x with
| B754_zero0 sx -> B754_zero0 (negb sx)
| B754_infinity0 sx -> B754_infinity0 (negb sx)
| B754_nan0 (_, _) -> build_nan prec emax (opp_nan x)
| B754_finite0 (sx, mx, ex) -> B754_finite0 ((negb sx), mx, ex)

(** val split_bits :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    (bool * Zarith_shim.z) * Zarith_shim.z **)

let split_bits mw ew x =
  let mm = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) mw in
  let em = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew in
  (((Zarith_shim.z_leb (Zarith_shim.z_mul mm em) x),
  (Zarith_shim.z_fmod x mm)),
  (Zarith_shim.z_fmod (Zarith_shim.z_fdiv x mm) em))

(** val binary_float_of_bits_aux :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> full_float **)

let binary_float_of_bits_aux mw ew =
  let prec = Zarith_shim.z_add mw Zarith_shim.z_one in
  let emax =
    Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub ew Zarith_shim.z_one)
  in
  (fun x ->
  let (p, ex) = split_bits mw ew x in
  let (sx, mx) = p in
  if Zarith_shim.z_eqb ex Zarith_shim.z_zero
  then (Zarith_shim.z_case
          (fun _ -> F754_zero sx)
          (fun px -> F754_finite (sx, px, (emin prec emax)))
          (fun _ -> F754_nan (false, Zarith_shim.z_one))
          mx)
  else if Zarith_shim.z_eqb ex
            (Zarith_shim.z_sub
              (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew)
              Zarith_shim.z_one)
       then (Zarith_shim.z_case
               (fun _ -> F754_infinity sx)
               (fun plx -> F754_nan (sx, plx))
               (fun _ -> F754_nan (false, Zarith_shim.z_one))
               mx)
       else (Zarith_shim.z_case
               (fun _ -> F754_nan (false, Zarith_shim.z_one))
               (fun px -> F754_finite (sx, px,
               (Zarith_shim.z_sub (Zarith_shim.z_add ex (emin prec emax))
                 Zarith_shim.z_one)))
               (fun _ -> F754_nan (false,
               Zarith_shim.z_one))
               (Zarith_shim.z_add mx
                 (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) mw))))

(** val binary_float_of_bits :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float0 **)

let binary_float_of_bits mw ew x =
  let prec = Zarith_shim.z_add mw Zarith_shim.z_one in
  let emax =
    Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub ew Zarith_shim.z_one)
  in
  fF2B prec emax (binary_float_of_bits_aux mw ew x)

type binary32 = binary_float0

(** val b32_of_bits : Zarith_shim.z -> binary32 **)

let b32_of_bits =
  binary_float_of_bits (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

type binary64 = binary_float0

(** val b64_of_bits : Zarith_shim.z -> binary64 **)

let b64_of_bits =
  binary_float_of_bits (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))

(** val default_nan_64 : bool * Zarith_shim.z **)

let default_nan_64 =
  (true,
    (let rec f n0 =
       (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
         (fun _ -> Zarith_shim.z_one)
         (fun n1 -> Zarith_shim.z_2p (f n1))
         n0
     in f (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ 0)))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val default_nan_32 : bool * Zarith_shim.z **)

let default_nan_32 =
  (true,
    (let rec f n0 =
       (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
         (fun _ -> Zarith_shim.z_one)
         (fun n1 -> Zarith_shim.z_2p (f n1))
         n0
     in f (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ 0))))))))))))))))))))))))

type comparison0 =
| Ceq
| Cne
| Clt
| Cle
| Cgt
| Cge

module type WORDSIZE =
 sig
  val wordsize : int
 end

module Make =
 functor (WS:WORDSIZE) ->
 struct
  (** val wordsize : int **)

  let wordsize =
    WS.wordsize

  (** val zwordsize : Zarith_shim.z **)

  let zwordsize =
    Coq_Z.of_nat wordsize

  (** val modulus : Zarith_shim.z **)

  let modulus =
    two_power_nat wordsize

  (** val half_modulus : Zarith_shim.z **)

  let half_modulus =
    Zarith_shim.z_fdiv modulus (Zarith_shim.z_2p Zarith_shim.z_one)

  (** val max_unsigned : Zarith_shim.z **)

  let max_unsigned =
    Zarith_shim.z_sub modulus Zarith_shim.z_one

  (** val max_signed : Zarith_shim.z **)

  let max_signed =
    Zarith_shim.z_sub half_modulus Zarith_shim.z_one

  (** val min_signed : Zarith_shim.z **)

  let min_signed =
    Zarith_shim.z_opp half_modulus

  type int =
    Zarith_shim.z
    (* singleton inductive, whose constructor was mkint *)

  (** val intval : int -> Zarith_shim.z **)

  let intval i =
    i

  (** val coq_Z_mod_modulus : Zarith_shim.z -> Zarith_shim.z **)

  let coq_Z_mod_modulus x =
    Zarith_shim.z_case
      (fun _ -> Zarith_shim.z_zero)
      (fun p -> p_mod_two_p p wordsize)
      (fun p ->
      let r = p_mod_two_p p wordsize in
      if zeq r Zarith_shim.z_zero
      then Zarith_shim.z_zero
      else Zarith_shim.z_sub modulus r)
      x

  (** val unsigned : int -> Zarith_shim.z **)

  let unsigned n0 =
    n0

  (** val signed : int -> Zarith_shim.z **)

  let signed n0 =
    let x = unsigned n0 in
    if zlt x half_modulus then x else Zarith_shim.z_sub x modulus

  (** val repr : Zarith_shim.z -> int **)

  let repr =
    coq_Z_mod_modulus

  (** val zero : int **)

  let zero =
    repr Zarith_shim.z_zero

  (** val one : int **)

  let one =
    repr Zarith_shim.z_one

  (** val mone : int **)

  let mone =
    repr (Zarith_shim.z_opp Zarith_shim.z_one)

  (** val iwordsize : int **)

  let iwordsize =
    repr zwordsize

  (** val eq_dec : int -> int -> bool **)

  let eq_dec =
    zeq

  (** val eq : int -> int -> bool **)

  let eq x y =
    if zeq (unsigned x) (unsigned y) then true else false

  (** val lt : int -> int -> bool **)

  let lt x y =
    if zlt (signed x) (signed y) then true else false

  (** val ltu : int -> int -> bool **)

  let ltu x y =
    if zlt (unsigned x) (unsigned y) then true else false

  (** val neg : int -> int **)

  let neg x =
    repr (Zarith_shim.z_opp (unsigned x))

  (** val add : int -> int -> int **)

  let add x y =
    repr (Zarith_shim.z_add (unsigned x) (unsigned y))

  (** val sub : int -> int -> int **)

  let sub x y =
    repr (Zarith_shim.z_sub (unsigned x) (unsigned y))

  (** val mul : int -> int -> int **)

  let mul x y =
    repr (Zarith_shim.z_mul (unsigned x) (unsigned y))

  (** val divs : int -> int -> int **)

  let divs x y =
    repr (Zarith_shim.z_quot (signed x) (signed y))

  (** val mods : int -> int -> int **)

  let mods x y =
    repr (Zarith_shim.z_rem (signed x) (signed y))

  (** val divu : int -> int -> int **)

  let divu x y =
    repr (Zarith_shim.z_fdiv (unsigned x) (unsigned y))

  (** val modu : int -> int -> int **)

  let modu x y =
    repr (Zarith_shim.z_fmod (unsigned x) (unsigned y))

  (** val coq_and : int -> int -> int **)

  let coq_and x y =
    repr (Zarith_shim.z_land (unsigned x) (unsigned y))

  (** val coq_or : int -> int -> int **)

  let coq_or x y =
    repr (Zarith_shim.z_lor (unsigned x) (unsigned y))

  (** val xor : int -> int -> int **)

  let xor x y =
    repr (Zarith_shim.z_lxor (unsigned x) (unsigned y))

  (** val not : int -> int **)

  let not x =
    xor x mone

  (** val shl : int -> int -> int **)

  let shl x y =
    repr (Zarith_shim.z_shiftl (unsigned x) (unsigned y))

  (** val shru : int -> int -> int **)

  let shru x y =
    repr (Zarith_shim.z_shiftr (unsigned x) (unsigned y))

  (** val shr : int -> int -> int **)

  let shr x y =
    repr (Zarith_shim.z_shiftr (signed x) (unsigned y))

  (** val rol : int -> int -> int **)

  let rol x y =
    let n0 = Zarith_shim.z_fmod (unsigned y) zwordsize in
    repr
      (Zarith_shim.z_lor (Zarith_shim.z_shiftl (unsigned x) n0)
        (Zarith_shim.z_shiftr (unsigned x) (Zarith_shim.z_sub zwordsize n0)))

  (** val ror : int -> int -> int **)

  let ror x y =
    let n0 = Zarith_shim.z_fmod (unsigned y) zwordsize in
    repr
      (Zarith_shim.z_lor (Zarith_shim.z_shiftr (unsigned x) n0)
        (Zarith_shim.z_shiftl (unsigned x) (Zarith_shim.z_sub zwordsize n0)))

  (** val rolm : int -> int -> int -> int **)

  let rolm x a m =
    coq_and (rol x a) m

  (** val shrx : int -> int -> int **)

  let shrx x y =
    divs x (shl one y)

  (** val mulhu : int -> int -> int **)

  let mulhu x y =
    repr
      (Zarith_shim.z_fdiv (Zarith_shim.z_mul (unsigned x) (unsigned y))
        modulus)

  (** val mulhs : int -> int -> int **)

  let mulhs x y =
    repr
      (Zarith_shim.z_fdiv (Zarith_shim.z_mul (signed x) (signed y)) modulus)

  (** val negative : int -> int **)

  let negative x =
    if lt x zero then one else zero

  (** val add_carry : int -> int -> int -> int **)

  let add_carry x y cin =
    if zlt
         (Zarith_shim.z_add (Zarith_shim.z_add (unsigned x) (unsigned y))
           (unsigned cin))
         modulus
    then zero
    else one

  (** val add_overflow : int -> int -> int -> int **)

  let add_overflow x y cin =
    let s =
      Zarith_shim.z_add (Zarith_shim.z_add (signed x) (signed y)) (signed cin)
    in
    if (&&) (proj_sumbool (zle min_signed s))
         (proj_sumbool (zle s max_signed))
    then zero
    else one

  (** val sub_borrow : int -> int -> int -> int **)

  let sub_borrow x y bin =
    if zlt
         (Zarith_shim.z_sub (Zarith_shim.z_sub (unsigned x) (unsigned y))
           (unsigned bin))
         Zarith_shim.z_zero
    then one
    else zero

  (** val sub_overflow : int -> int -> int -> int **)

  let sub_overflow x y bin =
    let s =
      Zarith_shim.z_sub (Zarith_shim.z_sub (signed x) (signed y)) (signed bin)
    in
    if (&&) (proj_sumbool (zle min_signed s))
         (proj_sumbool (zle s max_signed))
    then zero
    else one

  (** val shr_carry : int -> int -> int **)

  let shr_carry x y =
    if (&&) (lt x zero) (negb (eq (coq_and x (sub (shl one y) one)) zero))
    then one
    else zero

  (** val zero_ext : Zarith_shim.z -> int -> int **)

  let zero_ext n0 x =
    repr (zzero_ext n0 (unsigned x))

  (** val sign_ext : Zarith_shim.z -> int -> int **)

  let sign_ext n0 x =
    repr (zsign_ext n0 (unsigned x))

  (** val one_bits : int -> int list **)

  let one_bits x =
    map repr (z_one_bits wordsize (unsigned x) Zarith_shim.z_zero)

  (** val is_power2 : int -> int option **)

  let is_power2 x =
    match z_is_power2 (unsigned x) with
    | Some i -> Some (repr i)
    | None -> None

  (** val cmp : comparison0 -> int -> int -> bool **)

  let cmp c x y =
    match c with
    | Ceq -> eq x y
    | Cne -> negb (eq x y)
    | Clt -> lt x y
    | Cle -> negb (lt y x)
    | Cgt -> lt y x
    | Cge -> negb (lt x y)

  (** val cmpu : comparison0 -> int -> int -> bool **)

  let cmpu c x y =
    match c with
    | Ceq -> eq x y
    | Cne -> negb (eq x y)
    | Clt -> ltu x y
    | Cle -> negb (ltu y x)
    | Cgt -> ltu y x
    | Cge -> negb (ltu x y)

  (** val notbool : int -> int **)

  let notbool x =
    if eq x zero then one else zero

  (** val divmodu2 : int -> int -> int -> (int * int) option **)

  let divmodu2 nhi nlo d =
    if eq_dec d zero
    then None
    else let (q, r) =
           Zarith_shim.z_fdiv_rem
             (Zarith_shim.z_add (Zarith_shim.z_mul (unsigned nhi) modulus)
               (unsigned nlo))
             (unsigned d)
         in
         if zle q max_unsigned then Some ((repr q), (repr r)) else None

  (** val divmods2 : int -> int -> int -> (int * int) option **)

  let divmods2 nhi nlo d =
    if eq_dec d zero
    then None
    else let (q, r) =
           Zarith_shim.z_quot_rem
             (Zarith_shim.z_add (Zarith_shim.z_mul (signed nhi) modulus)
               (unsigned nlo))
             (signed d)
         in
         if (&&) (proj_sumbool (zle min_signed q))
              (proj_sumbool (zle q max_signed))
         then Some ((repr q), (repr r))
         else None

  (** val testbit : int -> Zarith_shim.z -> bool **)

  let testbit x i =
    (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
      (unsigned x) i

  (** val int_of_one_bits : int list -> int **)

  let rec int_of_one_bits = function
  | [] -> zero
  | a :: b -> add (shl one a) (int_of_one_bits b)

  (** val no_overlap :
      int -> Zarith_shim.z -> int -> Zarith_shim.z -> bool **)

  let no_overlap ofs1 sz1 ofs2 sz2 =
    let x1 = unsigned ofs1 in
    let x2 = unsigned ofs2 in
    (&&)
      ((&&) (proj_sumbool (zlt (Zarith_shim.z_add x1 sz1) modulus))
        (proj_sumbool (zlt (Zarith_shim.z_add x2 sz2) modulus)))
      ((||) (proj_sumbool (zle (Zarith_shim.z_add x1 sz1) x2))
        (proj_sumbool (zle (Zarith_shim.z_add x2 sz2) x1)))

  (** val size : int -> Zarith_shim.z **)

  let size x =
    zsize (unsigned x)

  (** val unsigned_bitfield_extract :
      Zarith_shim.z -> Zarith_shim.z -> int -> int **)

  let unsigned_bitfield_extract pos width n0 =
    zero_ext width (shru n0 (repr pos))

  (** val signed_bitfield_extract :
      Zarith_shim.z -> Zarith_shim.z -> int -> int **)

  let signed_bitfield_extract pos width n0 =
    sign_ext width (shru n0 (repr pos))

  (** val bitfield_insert :
      Zarith_shim.z -> Zarith_shim.z -> int -> int -> int **)

  let bitfield_insert pos width n0 p =
    let mask0 =
      shl (repr (Zarith_shim.z_sub (two_p width) Zarith_shim.z_one))
        (repr pos)
    in
    coq_or (shl (zero_ext width p) (repr pos)) (coq_and n0 (not mask0))
 end

module Wordsize_32 =
 struct
  (** val wordsize : int **)

  let wordsize =
    Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ 0)))))))))))))))))))))))))))))))
 end

module Int = Make(Wordsize_32)

module Wordsize_64 =
 struct
  (** val wordsize : int **)

  let wordsize =
    Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      0)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
 end

module Int64 =
 struct
  (** val wordsize : int **)

  let wordsize =
    Wordsize_64.wordsize

  (** val modulus : Zarith_shim.z **)

  let modulus =
    two_power_nat wordsize

  type int =
    Zarith_shim.z
    (* singleton inductive, whose constructor was mkint *)

  (** val intval : int -> Zarith_shim.z **)

  let intval i =
    i

  (** val coq_Z_mod_modulus : Zarith_shim.z -> Zarith_shim.z **)

  let coq_Z_mod_modulus x =
    Zarith_shim.z_case
      (fun _ -> Zarith_shim.z_zero)
      (fun p -> p_mod_two_p p wordsize)
      (fun p ->
      let r = p_mod_two_p p wordsize in
      if zeq r Zarith_shim.z_zero
      then Zarith_shim.z_zero
      else Zarith_shim.z_sub modulus r)
      x

  (** val unsigned : int -> Zarith_shim.z **)

  let unsigned n0 =
    n0

  (** val repr : Zarith_shim.z -> int **)

  let repr =
    coq_Z_mod_modulus
 end

(** val zofB :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z option **)

let zofB _ _ = function
| B754_zero0 _ -> Some Zarith_shim.z_zero
| B754_finite0 (s, m, e0) ->
  (Zarith_shim.z_case
     (fun _ -> Some (cond_Zopp s m))
     (fun e -> Some
     (Zarith_shim.z_mul (cond_Zopp s m) (Zarith_shim.z_pow radix2 e)))
     (fun e -> Some
     (cond_Zopp s (Zarith_shim.z_fdiv m (Zarith_shim.z_pow radix2 e))))
     e0)
| _ -> None

type float = binary64

type float32 = binary32

(** val quiet_nan_64_payload : Zarith_shim.z -> Zarith_shim.z **)

let quiet_nan_64_payload p =
  (fun x -> Zarith_shim.z_max Zarith_shim.z_one x)
    (p_mod_two_p
      (Coq_Pos.coq_lor p
        (iter_nat (fun x -> Zarith_shim.z_2p x) (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          0)))))))))))))))))))))))))))))))))))))))))))))))))))
          Zarith_shim.z_one))
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ
      0)))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val quiet_nan_64 : (bool * Zarith_shim.z) -> float **)

let quiet_nan_64 = function
| (s, p) -> B754_nan0 (s, (quiet_nan_64_payload p))

(** val default_nan_0 : float **)

let default_nan_0 =
  quiet_nan_64 default_nan_64

(** val quiet_nan_32_payload : Zarith_shim.z -> Zarith_shim.z **)

let quiet_nan_32_payload p =
  (fun x -> Zarith_shim.z_max Zarith_shim.z_one x)
    (p_mod_two_p
      (Coq_Pos.coq_lor p
        (iter_nat (fun x -> Zarith_shim.z_2p x) (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          0)))))))))))))))))))))) Zarith_shim.z_one))
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))))))))))))))))))))))))

(** val quiet_nan_32 : (bool * Zarith_shim.z) -> float32 **)

let quiet_nan_32 = function
| (s, p) -> B754_nan0 (s, (quiet_nan_32_payload p))

(** val default_nan_1 : float32 **)

let default_nan_1 =
  quiet_nan_32 default_nan_32

module Float =
 struct
  (** val neg_nan : float -> float **)

  let neg_nan = function
  | B754_nan0 (s, p) -> B754_nan0 ((negb s), p)
  | _ -> default_nan_0

  (** val neg : float -> float **)

  let neg =
    bopp (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) neg_nan

  (** val of_bits : Int64.int -> float **)

  let of_bits b =
    b64_of_bits (Int64.unsigned b)
 end

module Float32 =
 struct
  (** val neg_nan : float32 -> float32 **)

  let neg_nan = function
  | B754_nan0 (s, p) -> B754_nan0 ((negb s), p)
  | _ -> default_nan_1

  (** val neg : float32 -> float32 **)

  let neg =
    bopp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) neg_nan

  (** val of_bits : Int.int -> float32 **)

  let of_bits b =
    b32_of_bits (Int.unsigned b)
 end

type ikind =
| IBool
| IChar
| ISChar
| IUChar
| IShort
| IUShort
| IInt
| IUInt
| ILong
| IULong
| ILongLong
| IULongLong

type fkind =
| FFloat
| FDouble

(** val ik_size : ikind -> Zarith_shim.z **)

let ik_size = function
| IBool -> Zarith_shim.z_one
| IChar -> Zarith_shim.z_one
| ISChar -> Zarith_shim.z_one
| IUChar -> Zarith_shim.z_one
| IShort -> (Zarith_shim.z_2p Zarith_shim.z_one)
| IUShort -> (Zarith_shim.z_2p Zarith_shim.z_one)
| IInt -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| IUInt -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val ik_signed : ikind -> bool **)

let ik_signed = function
| IBool -> false
| IUChar -> false
| IUShort -> false
| IUInt -> false
| IULong -> false
| IULongLong -> false
| _ -> true

(** val ik_bits : ikind -> Zarith_shim.z **)

let ik_bits k =
  Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))) (ik_size k)

(** val fk_size : fkind -> Zarith_shim.z **)

let fk_size = function
| FFloat -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| FDouble ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val min_signed0 : Zarith_shim.z -> Zarith_shim.z **)

let min_signed0 w =
  Zarith_shim.z_opp
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub w Zarith_shim.z_one))

(** val max_signed0 : Zarith_shim.z -> Zarith_shim.z **)

let max_signed0 w =
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub w Zarith_shim.z_one))
    Zarith_shim.z_one

(** val max_unsigned0 : Zarith_shim.z -> Zarith_shim.z **)

let max_unsigned0 w =
  Zarith_shim.z_sub (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) w)
    Zarith_shim.z_one

(** val rng_min : bool -> Zarith_shim.z -> Zarith_shim.z **)

let rng_min signed0 w =
  if signed0 then min_signed0 w else Zarith_shim.z_zero

(** val rng_max : bool -> Zarith_shim.z -> Zarith_shim.z **)

let rng_max signed0 w =
  if signed0 then max_signed0 w else max_unsigned0 w

(** val ik_min : ikind -> Zarith_shim.z **)

let ik_min k = match k with
| IBool -> Zarith_shim.z_zero
| _ -> rng_min (ik_signed k) (ik_bits k)

(** val ik_max : ikind -> Zarith_shim.z **)

let ik_max k = match k with
| IBool -> Zarith_shim.z_one
| _ -> rng_max (ik_signed k) (ik_bits k)

(** val wrap : bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let wrap signed0 w z0 =
  let m =
    Zarith_shim.z_fmod z0
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) w)
  in
  if signed0
  then if Zarith_shim.z_leb
            (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
              (Zarith_shim.z_sub w Zarith_shim.z_one))
            m
       then Zarith_shim.z_sub m
              (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) w)
       else m
  else m

type tname =
| NIntptr
| NUintptr
| NOther of Zarith_shim.z

type typ =
| TVoid
| TInt of ikind
| TBitfield of ikind * Zarith_shim.z
| TEnum of ikind
| TFloat of fkind
| TPtr of typ
| TArray of typ * Zarith_shim.z option
| TComp of bool * Zarith_shim.z * Zarith_shim.z
| TFun of int
| TNamed of tname * typ

(** val unroll : typ -> typ **)

let rec unroll t = match t with
| TNamed (_, t') -> unroll t'
| _ -> t

(** val sizeof : typ -> Zarith_shim.z **)

let rec sizeof = function
| TInt k -> ik_size k
| TBitfield (k, _) -> ik_size k
| TEnum k -> ik_size k
| TFloat f -> fk_size f
| TPtr _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| TArray (t0, n0) ->
  (match n0 with
   | Some n1 ->
     Zarith_shim.z_mul (Zarith_shim.z_max Zarith_shim.z_zero n1) (sizeof t0)
   | None -> Zarith_shim.z_zero)
| TComp (_, s, _) -> Zarith_shim.z_max Zarith_shim.z_zero s
| TNamed (_, t0) -> sizeof t0
| _ -> Zarith_shim.z_one

(** val alignof : typ -> Zarith_shim.z **)

let rec alignof = function
| TInt k -> ik_size k
| TBitfield (k, _) -> ik_size k
| TEnum k -> ik_size k
| TFloat f -> fk_size f
| TPtr _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| TArray (t0, _) -> alignof t0
| TComp (_, _, a) -> Zarith_shim.z_max Zarith_shim.z_one a
| TNamed (_, t0) -> alignof t0
| _ -> Zarith_shim.z_one

(** val ty_int_kind : typ -> ikind option **)

let ty_int_kind t =
  match unroll t with
  | TInt k -> Some k
  | TBitfield (k, _) -> Some k
  | TEnum k -> Some k
  | _ -> None

(** val bits_bf : typ -> Zarith_shim.z **)

let bits_bf t =
  match unroll t with
  | TBitfield (_, w) -> w
  | x ->
    Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))) (sizeof x)

(** val is_ptr : typ -> bool **)

let is_ptr t =
  match unroll t with
  | TPtr _ -> true
  | _ -> false

(** val is_fun : typ -> bool **)

let is_fun t =
  match unroll t with
  | TFun _ -> true
  | _ -> false

(** val is_intptr_name : typ -> bool **)

let is_intptr_name = function
| TNamed (n0, _) -> (match n0 with
                     | NOther _ -> false
                     | _ -> true)
| _ -> false

(** val pointee : typ -> typ **)

let pointee t =
  match unroll t with
  | TPtr u -> u
  | _ -> TVoid

type var = { vid : Zarith_shim.z; vtype : typ; vglob : bool; vformal : 
             bool; vtemp : bool; vaddrof : bool }

type unop =
| Neg
| BNot
| LNot

type binop =
| PlusA
| MinusA
| Mult
| Div
| Mod
| Shiftlt
| Shiftrt
| Lt
| Gt
| Le
| Ge
| Eq
| Ne
| BAnd
| BXor
| BOr
| PlusPI
| MinusPI

type exp =
| EConst of Zarith_shim.z * ikind
| EFConst32 of float32
| EFConst64 of float
| ELval of lval
| ESizeOf of typ
| ESizeOfE of exp
| EAlignOf of typ
| EUnOp of unop * exp * typ
| EBinOp of binop * exp * exp * typ
| ECast of typ * exp
| EAddrOf of lval
| EStartOf of lval
and lval =
| LV of lhost * offset
and lhost =
| LVar of var
| LMem of exp
and offset =
| ONo
| OField of typ * Zarith_shim.z * offset
| OIndex of exp * offset

(** val offset_type : typ -> offset -> typ **)

let rec offset_type t = function
| ONo -> t
| OField (fty, _, o') -> offset_type fty o'
| OIndex (_, o') ->
  (match unroll t with
   | TArray (bt, _) -> offset_type bt o'
   | _ -> TVoid)

(** val typeof : exp -> typ **)

let rec typeof = function
| EConst (_, k) -> TInt k
| EFConst32 _ -> TFloat FFloat
| EFConst64 _ -> TFloat FDouble
| ELval lv -> typeof_lval lv
| EUnOp (_, _, t) -> t
| EBinOp (_, _, _, t) -> t
| ECast (t, _) -> t
| EAddrOf lv -> TPtr (typeof_lval lv)
| EStartOf lv ->
  (match unroll (typeof_lval lv) with
   | TArray (bt, _) -> TPtr bt
   | x -> TPtr x)
| _ -> TInt IULong

(** val typeof_lval : lval -> typ **)

and typeof_lval = function
| LV (h, o) ->
  (match h with
   | LVar v -> offset_type v.vtype o
   | LMem e -> offset_type (pointee (typeof e)) o)

type access =
| ForReading
| ForWriting

type okind =
| OSigned
| OUnsigned
| OSignedDowncast
| OUnsignedDowncast
| OPointerDowncast

type bkind =
| Lower
| Upper

type alarm =
| ADivByZero of exp
| AMemAccess of lval * access
| AIndexBound of exp * Zarith_shim.z option
| AInvalidShift of exp * Zarith_shim.z option
| AOverflow of okind * exp * Zarith_shim.z * bkind
| AFloatToInt of exp * Zarith_shim.z * bkind
| AUninitialized of lval
| AIsNanOrInf of exp * fkind
| AIsNan of exp * fkind
| AFunctionPointer of exp * int
| AInvalidBool of lval
| AInvalidPointer of exp
| AUnalignedPointer of exp * typ

type term =
| TmC of exp
| TmMath of exp
| TmRaw of exp
| TmZ of Zarith_shim.z
| TmUintptr of exp

type rel =
| RLt
| RLe
| REq
| RNe

type pred =
| PTrue
| PRel of rel * term * term
| PAnd of pred * pred
| POr of pred * pred
| PNot of pred
| PValid of lval
| PValidRead of lval
| PInitialized of lval
| PIsFinite of exp * fkind
| PIsNaN of exp * fkind
| PValidFunction of exp * int
| PObjectPointerOrNull of exp
| PAligned of exp * Zarith_shim.z

type flags = { f_remove_trivial : bool; f_initialized : bool;
               f_mem_access : bool; f_div_mod : bool; f_shift : bool;
               f_left_shift_negative : bool; f_right_shift_negative : 
               bool; f_signed_overflow : bool; f_unsigned_overflow : 
               bool; f_signed_downcast : bool; f_unsigned_downcast : 
               bool; f_pointer_downcast : bool; f_float_to_int : bool;
               f_finite_float : bool; f_pointer_call : bool;
               f_pointer_alignment : bool; f_pointer_value : bool;
               f_bool_value : bool; f_safe_arrays : bool; f_nan_only : 
               bool }

(** val flags_default : flags **)

let flags_default =
  { f_remove_trivial = true; f_initialized = false; f_mem_access = true;
    f_div_mod = true; f_shift = true; f_left_shift_negative = true;
    f_right_shift_negative = false; f_signed_overflow = true;
    f_unsigned_overflow = false; f_signed_downcast = false;
    f_unsigned_downcast = false; f_pointer_downcast = true; f_float_to_int =
    true; f_finite_float = true; f_pointer_call = true; f_pointer_alignment =
    true; f_pointer_value = false; f_bool_value = true; f_safe_arrays = true;
    f_nan_only = false }

type quirks = { q_f2i_raw_dst : bool; q_f2i_no_enum : bool;
                q_f2i_real_pred : bool; q_zero_len_no_valid : bool;
                q_shift_ge : bool; q_shift_crash : bool }

(** val q_verified : quirks **)

let q_verified =
  { q_f2i_raw_dst = false; q_f2i_no_enum = false; q_f2i_real_pred = false;
    q_zero_len_no_valid = false; q_shift_ge = false; q_shift_crash = false }

(** val b2z : bool -> Zarith_shim.z **)

let b2z = function
| true -> Zarith_shim.z_one
| false -> Zarith_shim.z_zero

(** val dst_range :
    typ -> (((bool * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) option **)

let dst_range t =
  match unroll t with
  | TInt k -> Some ((((ik_signed k), (ik_bits k)), (ik_min k)), (ik_max k))
  | TBitfield (k, w) ->
    Some ((((ik_signed k), w), (rng_min (ik_signed k) w)),
      (rng_max (ik_signed k) w))
  | TEnum k -> Some ((((ik_signed k), (ik_bits k)), (ik_min k)), (ik_max k))
  | _ -> None

(** val is_bool_ty : typ -> bool **)

let is_bool_ty t =
  match unroll t with
  | TInt k -> (match k with
               | IBool -> true
               | _ -> false)
  | TBitfield (k, _) -> (match k with
                         | IBool -> true
                         | _ -> false)
  | TEnum k -> (match k with
                | IBool -> true
                | _ -> false)
  | _ -> false

(** val is_signed_int : typ -> bool **)

let is_signed_int t =
  match ty_int_kind t with
  | Some k -> ik_signed k
  | None -> false

(** val is_narrowing : typ -> typ -> bool **)

let is_narrowing src dst =
  let ds = bits_bf dst in
  let ss =
    Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))) (sizeof src)
  in
  (||) (Zarith_shim.z_ltb ds ss)
    ((&&) (Zarith_shim.z_eqb ds ss)
      (negb (eqb (is_signed_int dst) (is_signed_int src))))

(** val zcmp : binop -> Zarith_shim.z -> Zarith_shim.z -> bool option **)

let zcmp op a b =
  match op with
  | Lt -> Some (Zarith_shim.z_ltb a b)
  | Gt -> Some (Zarith_shim.z_ltb b a)
  | Le -> Some (Zarith_shim.z_leb a b)
  | Ge -> Some (Zarith_shim.z_leb b a)
  | Eq -> Some (Zarith_shim.z_eqb a b)
  | Ne -> Some (negb (Zarith_shim.z_eqb a b))
  | _ -> None

(** val bound_rel : bkind -> Zarith_shim.z -> term -> pred **)

let bound_rel b n0 t =
  match b with
  | Lower -> PRel (RLe, (TmZ n0), t)
  | Upper -> PRel (RLe, t, (TmZ n0))

(** val create_pred : quirks -> alarm -> pred **)

let create_pred q = function
| ADivByZero e -> PRel (RNe, (TmC e), (TmZ Zarith_shim.z_zero))
| AMemAccess (lv, a0) ->
  (match a0 with
   | ForReading -> PValidRead lv
   | ForWriting -> PValid lv)
| AIndexBound (i, sz) ->
  (match sz with
   | Some n0 -> PRel (RLt, (TmC i), (TmZ n0))
   | None -> PRel (RLe, (TmZ Zarith_shim.z_zero), (TmC i)))
| AInvalidShift (e, ub) ->
  (match ub with
   | Some n0 ->
     PAnd ((PRel (RLe, (TmZ Zarith_shim.z_zero), (TmC e))), (PRel (RLt, (TmC
       e), (TmZ n0))))
   | None -> PRel (RLe, (TmZ Zarith_shim.z_zero), (TmC e)))
| AOverflow (k, e, n0, b) ->
  (match k with
   | OSigned -> bound_rel b n0 (TmMath e)
   | OUnsigned -> bound_rel b n0 (TmMath e)
   | OPointerDowncast -> bound_rel b n0 (TmUintptr e)
   | _ -> bound_rel b n0 (TmC e))
| AFloatToInt (e, n0, b) ->
  let t = if q.q_f2i_real_pred then TmMath e else TmC e in
  (match b with
   | Lower -> PRel (RLt, (TmZ (Zarith_shim.z_sub n0 Zarith_shim.z_one)), t)
   | Upper -> PRel (RLt, t, (TmZ (Zarith_shim.z_add n0 Zarith_shim.z_one))))
| AUninitialized lv -> PInitialized lv
| AIsNanOrInf (e, fk) -> PIsFinite (e, fk)
| AIsNan (e, fk) -> PNot (PIsNaN (e, fk))
| AFunctionPointer (e, n0) -> PValidFunction (e, n0)
| AInvalidBool lv ->
  POr ((PRel (REq, (TmRaw (ELval lv)), (TmZ Zarith_shim.z_zero))), (PRel (REq,
    (TmRaw (ELval lv)), (TmZ Zarith_shim.z_one))))
| AInvalidPointer e -> PObjectPointerOrNull e
| AUnalignedPointer (e, t) -> PAligned (e, (alignof t))

type gen = (alarm * bool) list

(** val gate : bool -> gen -> gen **)

let gate b l =
  if b then l else []

(** val flit : exp -> Zarith_shim.z option option **)

let flit = function
| EFConst32 x ->
  Some
    (zofB (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) x)
| EFConst64 x ->
  Some
    (zofB (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x)
| EUnOp (op, e0, _) ->
  (match op with
   | Neg ->
     (match e0 with
      | EFConst32 x ->
        Some
          (zofB (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one))))))) (Float32.neg x))
      | EFConst64 x ->
        Some
          (zofB (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
            (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) (Float.neg x))
      | _ -> None)
   | _ -> None)
| _ -> None

(** val is_zero_opt : Zarith_shim.z option -> bool **)

let is_zero_opt = function
| Some z0 ->
  (Zarith_shim.z_case
     (fun _ -> true)
     (fun _ -> false)
     (fun _ -> false)
     z0)
| None -> false

(** val cfold : exp -> Zarith_shim.z option **)

let rec cfold = function
| EConst (z0, _) -> Some z0
| ESizeOf t -> Some (sizeof t)
| ESizeOfE e1 -> Some (sizeof (typeof e1))
| EAlignOf t -> Some (alignof t)
| EUnOp (op, e1, t) ->
  (match ty_int_kind t with
   | Some k ->
     (match cfold e1 with
      | Some c ->
        (match op with
         | Neg -> Some (wrap (ik_signed k) (ik_bits k) (Zarith_shim.z_opp c))
         | BNot ->
           Some (wrap (ik_signed k) (ik_bits k) (Zarith_shim.z_lnot c))
         | LNot -> Some (b2z (Zarith_shim.z_eqb c Zarith_shim.z_zero)))
      | None -> None)
   | None -> None)
| EBinOp (op, e1, e2, t) ->
  (match ty_int_kind t with
   | Some k ->
     let s = ik_signed k in
     let w = ik_bits k in
     let c1 = cfold e1 in
     let c2 = cfold e2 in
     (match op with
      | PlusA ->
        (match c1 with
         | Some a ->
           (match c2 with
            | Some b -> Some (wrap s w (Zarith_shim.z_add a b))
            | None -> None)
         | None -> None)
      | MinusA ->
        (match c1 with
         | Some a ->
           (match c2 with
            | Some b -> Some (wrap s w (Zarith_shim.z_sub a b))
            | None -> None)
         | None -> None)
      | Mult ->
        if (||) (is_zero_opt c1) (is_zero_opt c2)
        then Some Zarith_shim.z_zero
        else (match c1 with
              | Some a ->
                (match c2 with
                 | Some b -> Some (wrap s w (Zarith_shim.z_mul a b))
                 | None -> None)
              | None -> None)
      | Div ->
        (match c1 with
         | Some a ->
           (match c2 with
            | Some b ->
              if Zarith_shim.z_eqb b Zarith_shim.z_zero
              then None
              else Some (wrap s w (Zarith_shim.z_quot a b))
            | None -> None)
         | None -> None)
      | Mod ->
        (match c1 with
         | Some a ->
           (match c2 with
            | Some b ->
              if Zarith_shim.z_eqb b Zarith_shim.z_zero
              then None
              else Some (wrap s w (Zarith_shim.z_rem a b))
            | None -> None)
         | None -> None)
      | Shiftlt ->
        (match c1 with
         | Some a ->
           (Zarith_shim.z_case
              (fun _ ->
              match c2 with
              | Some b ->
                if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero b)
                     (Zarith_shim.z_ltb b
                       (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p Zarith_shim.z_one)))
                         (sizeof (typeof e1))))
                then Some
                       (wrap s w
                         (match op with
                          | Shiftlt ->
                            Zarith_shim.z_mul a
                              (Zarith_shim.z_pow (Zarith_shim.z_2p
                                Zarith_shim.z_one) b)
                          | _ -> Zarith_shim.z_shiftr a b))
                else if Zarith_shim.z_eqb a Zarith_shim.z_zero
                     then Some Zarith_shim.z_zero
                     else None
              | None -> Some Zarith_shim.z_zero)
              (fun _ ->
              match c2 with
              | Some b ->
                if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero b)
                     (Zarith_shim.z_ltb b
                       (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p Zarith_shim.z_one)))
                         (sizeof (typeof e1))))
                then Some
                       (wrap s w
                         (match op with
                          | Shiftlt ->
                            Zarith_shim.z_mul a
                              (Zarith_shim.z_pow (Zarith_shim.z_2p
                                Zarith_shim.z_one) b)
                          | _ -> Zarith_shim.z_shiftr a b))
                else if Zarith_shim.z_eqb a Zarith_shim.z_zero
                     then Some Zarith_shim.z_zero
                     else None
              | None -> None)
              (fun _ ->
              match c2 with
              | Some b ->
                if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero b)
                     (Zarith_shim.z_ltb b
                       (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p Zarith_shim.z_one)))
                         (sizeof (typeof e1))))
                then Some
                       (wrap s w
                         (match op with
                          | Shiftlt ->
                            Zarith_shim.z_mul a
                              (Zarith_shim.z_pow (Zarith_shim.z_2p
                                Zarith_shim.z_one) b)
                          | _ -> Zarith_shim.z_shiftr a b))
                else if Zarith_shim.z_eqb a Zarith_shim.z_zero
                     then Some Zarith_shim.z_zero
                     else None
              | None -> None)
              a)
         | None -> None)
      | Shiftrt ->
        (match c1 with
         | Some a ->
           (Zarith_shim.z_case
              (fun _ ->
              match c2 with
              | Some b ->
                if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero b)
                     (Zarith_shim.z_ltb b
                       (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p Zarith_shim.z_one)))
                         (sizeof (typeof e1))))
                then Some
                       (wrap s w
                         (match op with
                          | Shiftlt ->
                            Zarith_shim.z_mul a
                              (Zarith_shim.z_pow (Zarith_shim.z_2p
                                Zarith_shim.z_one) b)
                          | _ -> Zarith_shim.z_shiftr a b))
                else if Zarith_shim.z_eqb a Zarith_shim.z_zero
                     then Some Zarith_shim.z_zero
                     else None
              | None -> Some Zarith_shim.z_zero)
              (fun _ ->
              match c2 with
              | Some b ->
                if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero b)
                     (Zarith_shim.z_ltb b
                       (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p Zarith_shim.z_one)))
                         (sizeof (typeof e1))))
                then Some
                       (wrap s w
                         (match op with
                          | Shiftlt ->
                            Zarith_shim.z_mul a
                              (Zarith_shim.z_pow (Zarith_shim.z_2p
                                Zarith_shim.z_one) b)
                          | _ -> Zarith_shim.z_shiftr a b))
                else if Zarith_shim.z_eqb a Zarith_shim.z_zero
                     then Some Zarith_shim.z_zero
                     else None
              | None -> None)
              (fun _ ->
              match c2 with
              | Some b ->
                if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero b)
                     (Zarith_shim.z_ltb b
                       (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p Zarith_shim.z_one)))
                         (sizeof (typeof e1))))
                then Some
                       (wrap s w
                         (match op with
                          | Shiftlt ->
                            Zarith_shim.z_mul a
                              (Zarith_shim.z_pow (Zarith_shim.z_2p
                                Zarith_shim.z_one) b)
                          | _ -> Zarith_shim.z_shiftr a b))
                else if Zarith_shim.z_eqb a Zarith_shim.z_zero
                     then Some Zarith_shim.z_zero
                     else None
              | None -> None)
              a)
         | None -> None)
      | BAnd ->
        (match c1 with
         | Some a ->
           (match c2 with
            | Some b -> Some (wrap s w (Zarith_shim.z_land a b))
            | None ->
              if (||) (is_zero_opt c1) (is_zero_opt c2)
              then Some Zarith_shim.z_zero
              else None)
         | None ->
           if (||) (is_zero_opt c1) (is_zero_opt c2)
           then Some Zarith_shim.z_zero
           else None)
      | BXor ->
        (match c1 with
         | Some a ->
           (match c2 with
            | Some b -> Some (wrap s w (Zarith_shim.z_lxor a b))
            | None -> None)
         | None -> None)
      | BOr ->
        (match c1 with
         | Some a ->
           (match c2 with
            | Some b -> Some (wrap s w (Zarith_shim.z_lor a b))
            | None -> None)
         | None -> None)
      | PlusPI -> None
      | MinusPI -> None
      | _ ->
        (match c1 with
         | Some a ->
           (match c2 with
            | Some b -> option_map b2z (zcmp op a b)
            | None -> None)
         | None -> None))
   | None -> None)
| ECast (t, e1) ->
  (match dst_range t with
   | Some p ->
     let (p0, hi) = p in
     let (p1, lo) = p0 in
     let (s, w) = p1 in
     (match cfold e1 with
      | Some c ->
        if is_bool_ty t
        then Some (b2z (negb (Zarith_shim.z_eqb c Zarith_shim.z_zero)))
        else Some (wrap s w c)
      | None ->
        (match flit e1 with
         | Some o ->
           (match o with
            | Some i ->
              if (&&) ((&&) (negb (is_bool_ty t)) (Zarith_shim.z_leb lo i))
                   (Zarith_shim.z_leb i hi)
              then Some i
              else None
            | None -> None)
         | None -> None))
   | None -> if is_ptr t then cfold e1 else None)
| _ -> None

(** val is_unsigned_ty : typ -> bool **)

let is_unsigned_ty t =
  match ty_int_kind t with
  | Some k -> negb (ik_signed k)
  | None -> false

(** val valid_index : quirks -> bool -> exp -> Zarith_shim.z -> gen * bool **)

let valid_index q rt e n0 =
  let up =
    if Zarith_shim.z_eqb n0 Zarith_shim.z_zero
    then []
    else ((AIndexBound (e, (Some n0))), false) :: []
  in
  let lo = ((AIndexBound (e, None)), false) :: [] in
  let al =
    if rt
    then let ve = cfold e in
         let neg_ok =
           (||)
             (match ve with
              | Some c -> Zarith_shim.z_leb Zarith_shim.z_zero c
              | None -> false)
             (is_unsigned_ty (typeof e))
         in
         let pos_ok =
           match ve with
           | Some c -> Zarith_shim.z_ltb c n0
           | None -> false
         in
         app (if neg_ok then [] else lo) (if pos_ok then [] else up)
    else app lo up
  in
  (al,
  ((&&) (negb q.q_zero_len_no_valid)
    (Zarith_shim.z_leb n0 Zarith_shim.z_zero)))

(** val check_access :
    quirks -> flags -> lval -> access -> bool -> offset -> typ -> bool -> gen **)

let rec check_access q fl lv acc def o t in_s =
  match o with
  | ONo -> if def then ((AMemAccess (lv, acc)), false) :: [] else []
  | OField (fty, _, o') -> check_access q fl lv acc def o' fty true
  | OIndex (i, o') ->
    (match unroll t with
     | TArray (bt, n0) ->
       (match n0 with
        | Some n1 ->
          if (||) fl.f_safe_arrays (negb in_s)
          then let (al, fb) = valid_index q fl.f_remove_trivial i n1 in
               app al (check_access q fl lv acc ((||) def fb) o' bt in_s)
          else check_access q fl lv acc true o' bt in_s
        | None -> check_access q fl lv acc true o' bt in_s)
     | _ -> [])

(** val lval_assertion : quirks -> flags -> lval -> access -> gen **)

let lval_assertion q fl lv acc =
  let LV (h, o) = lv in
  (match h with
   | LVar v -> check_access q fl lv acc false o v.vtype false
   | LMem e ->
     if is_fun (typeof_lval lv)
     then []
     else check_access q fl lv acc true o (pointee (typeof e)) false)

(** val shl_exceeds :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let shl_exceeds strict l r maxv =
  if Zarith_shim.z_ltb r (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))))
  then if strict
       then Zarith_shim.z_ltb maxv
              (Zarith_shim.z_mul l
                (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) r))
       else Zarith_shim.z_leb maxv
              (Zarith_shim.z_mul l
                (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) r))
  else Zarith_shim.z_ltb Zarith_shim.z_zero l

(** val downcast : bool -> typ -> exp -> gen **)

let downcast rt dst e =
  let src = typeof e in
  if is_bool_ty dst
  then []
  else if (&&) (is_narrowing src dst)
            (negb ((&&) (is_ptr src) (is_intptr_name dst)))
       then let ds = is_signed_int dst in
            let w = bits_bf dst in
            let mn = rng_min ds w in
            let mx = rng_max ds w in
            let ok =
              if is_ptr src
              then OPointerDowncast
              else if ds then OSignedDowncast else OUnsignedDowncast
            in
            let src_signed = is_signed_int src in
            if rt
            then (match cfold e with
                  | Some c ->
                    if Zarith_shim.z_ltb c mn
                    then if src_signed
                         then ((AOverflow (ok, e, mn, Lower)), true) :: []
                         else []
                    else if Zarith_shim.z_ltb mx c
                         then ((AOverflow (ok, e, mx, Upper)), true) :: []
                         else []
                  | None ->
                    ((AOverflow (ok, e, mx, Upper)),
                      false) :: (if src_signed
                                 then ((AOverflow (ok, e, mn, Lower)),
                                        false) :: []
                                 else []))
            else ((AOverflow (ok, e, mx, Upper)),
                   false) :: (if src_signed
                              then ((AOverflow (ok, e, mn, Lower)),
                                     false) :: []
                              else [])
       else []

(** val f2i : quirks -> bool -> typ -> exp -> gen **)

let f2i q rt ty e =
  if is_bool_ty ty
  then []
  else let dst = if q.q_f2i_raw_dst then ty else unroll ty in
       let kind =
         match dst with
         | TVoid -> None
         | TInt k -> Some k
         | TBitfield (k, _) -> Some k
         | TEnum k -> if q.q_f2i_no_enum then None else Some k
         | _ -> None
       in
       (match kind with
        | Some k ->
          let s = ik_signed k in
          let w = bits_bf ty in
          let mn = rng_min s w in
          let mx = rng_max s w in
          let al = fun b inv -> ((AFloatToInt (e,
            (match b with
             | Lower -> mn
             | Upper -> mx),
            b)), inv)
          in
          if rt
          then (match flit e with
                | Some o ->
                  (match o with
                   | Some i ->
                     if Zarith_shim.z_ltb i mn
                     then (al Lower true) :: []
                     else if Zarith_shim.z_ltb mx i
                          then (al Upper true) :: []
                          else []
                   | None -> (al Upper false) :: ((al Lower false) :: []))
                | None -> (al Upper false) :: ((al Lower false) :: []))
          else (al Upper false) :: ((al Lower false) :: [])
        | None -> [])

(** val finite_alarm : flags -> exp -> fkind -> gen **)

let finite_alarm fl e fk =
  if fl.f_nan_only
  then ((AIsNan (e, fk)), false) :: []
  else ((AIsNanOrInf (e, fk)), false) :: []

(** val is_safe_pointer_value : exp -> bool **)

let is_safe_pointer_value = function
| ELval lv ->
  let LV (h, o) = lv in
  (match h with
   | LVar v -> (match o with
                | ONo -> negb v.vaddrof
                | _ -> false)
   | LMem _ -> false)
| ECast (_, e1) ->
  (match cfold e1 with
   | Some z0 ->
     (Zarith_shim.z_case
        (fun _ -> true)
        (fun _ -> false)
        (fun _ -> false)
        z0)
   | None -> false)
| EAddrOf lv -> let LV (_, o) = lv in (match o with
                                       | ONo -> true
                                       | _ -> false)
| EStartOf lv -> let LV (_, o) = lv in (match o with
                                        | ONo -> true
                                        | _ -> false)
| _ -> false

(** val pointer_value : bool -> exp -> gen **)

let pointer_value rt e =
  if (&&) rt (is_safe_pointer_value e)
  then []
  else ((AInvalidPointer e), false) :: []

(** val strip_casts : exp -> exp **)

let rec strip_casts e = match e with
| ECast (_, e1) -> strip_casts e1
| _ -> e

(** val is_void_or_fun_ptr : typ -> bool **)

let is_void_or_fun_ptr t =
  match unroll t with
  | TPtr u -> (match unroll u with
               | TVoid -> true
               | TFun _ -> true
               | _ -> false)
  | _ -> false

(** val trivially_aligned : exp -> typ -> bool option **)

let trivially_aligned e target =
  match unroll target with
  | TVoid -> Some true
  | TFun _ -> Some true
  | _ ->
    let ta = alignof target in
    let e' = strip_casts e in
    let ot = typeof e' in
    if is_void_or_fun_ptr ot
    then None
    else (match ty_int_kind ot with
          | Some _ ->
            (match cfold e' with
             | Some v ->
               Some
                 (Zarith_shim.z_eqb (Zarith_shim.z_fmod v ta)
                   Zarith_shim.z_zero)
             | None -> None)
          | None ->
            (match e' with
             | ELval lv ->
               let LV (h, o) = lv in
               (match h with
                | LVar v ->
                  (match o with
                   | ONo ->
                     if (&&) ((&&) (negb v.vglob) (negb v.vaddrof))
                          (Zarith_shim.z_eqb
                            (Zarith_shim.z_fmod (alignof (pointee ot)) ta)
                            Zarith_shim.z_zero)
                     then Some true
                     else None
                   | _ -> None)
                | LMem _ -> None)
             | EAddrOf lv ->
               let LV (h, o) = lv in
               (match h with
                | LVar v ->
                  (match o with
                   | ONo ->
                     if Zarith_shim.z_eqb
                          (Zarith_shim.z_fmod (alignof v.vtype) ta)
                          Zarith_shim.z_zero
                     then Some true
                     else None
                   | _ -> None)
                | LMem _ -> None)
             | EStartOf lv ->
               let LV (h, o) = lv in
               (match h with
                | LVar v ->
                  (match o with
                   | ONo ->
                     if Zarith_shim.z_eqb
                          (Zarith_shim.z_fmod (alignof v.vtype) ta)
                          Zarith_shim.z_zero
                     then Some true
                     else None
                   | _ -> None)
                | LMem _ -> None)
             | _ -> None))

(** val pointer_alignment : bool -> exp -> typ -> gen **)

let pointer_alignment rt e t =
  let pt = pointee t in
  let a = AUnalignedPointer ((strip_casts e), pt) in
  if negb rt
  then (a, false) :: []
  else (match trivially_aligned e pt with
        | Some b -> if b then [] else (a, true) :: []
        | None -> (a, false) :: [])

(** val fk_rank : fkind -> Zarith_shim.z **)

let fk_rank = function
| FFloat -> Zarith_shim.z_zero
| FDouble -> Zarith_shim.z_one

(** val intlike : quirks -> typ -> bool **)

let intlike q t =
  match unroll t with
  | TInt _ -> true
  | TBitfield (_, _) -> true
  | TEnum _ -> negb q.q_f2i_no_enum
  | _ -> false

(** val cast_node : quirks -> flags -> exp -> typ -> exp -> gen **)

let cast_node q fl e ty e1 =
  let rt = fl.f_remove_trivial in
  let src = typeof e1 in
  if intlike q ty
  then (match unroll src with
        | TFloat _ -> gate fl.f_float_to_int (f2i q rt ty e1)
        | TPtr _ -> gate fl.f_pointer_downcast (downcast rt ty e1)
        | _ ->
          if intlike q src
          then let s = is_signed_int ty in
               gate
                 ((||) ((&&) s fl.f_signed_downcast)
                   ((&&) (negb s) fl.f_unsigned_downcast))
                 (downcast rt ty e1)
          else [])
  else (match unroll ty with
        | TFloat tf ->
          (match unroll src with
           | TFloat ff ->
             gate
               ((&&) fl.f_finite_float
                 (Zarith_shim.z_ltb (fk_rank tf) (fk_rank ff)))
               (finite_alarm fl e tf)
           | _ -> [])
        | TPtr _ ->
          (match unroll src with
           | TInt _ ->
             app (gate fl.f_pointer_value (pointer_value rt e))
               (gate fl.f_pointer_alignment (pointer_alignment rt e ty))
           | TBitfield (_, _) ->
             app (gate fl.f_pointer_value (pointer_value rt e))
               (gate fl.f_pointer_alignment (pointer_alignment rt e ty))
           | TEnum _ ->
             app (gate fl.f_pointer_value (pointer_value rt e))
               (gate fl.f_pointer_alignment (pointer_alignment rt e ty))
           | TPtr _ ->
             gate fl.f_pointer_alignment (pointer_alignment rt e1 ty)
           | _ -> [])
        | _ -> [])

(** val api_flags_default : flags **)

let api_flags_default =
  flags_default

(** val api_f2i : flags -> typ -> exp -> gen **)

let api_f2i fl ty e =
  f2i q_verified fl.f_remove_trivial ty e

(** val api_cast_node : flags -> typ -> exp -> gen **)

let api_cast_node fl ty e =
  cast_node q_verified fl (ECast (ty, e)) ty e

(** val api_lval_assertion : flags -> lval -> gen **)

let api_lval_assertion fl lv =
  lval_assertion q_verified fl lv ForReading

(** val api_shl_exceeds :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_shl_exceeds l r mx =
  shl_exceeds true l r mx

(** val api_create_pred : alarm -> pred **)

let api_create_pred a =
  create_pred q_verified a

(** val api_f64_of_bits : Zarith_shim.z -> float **)

let api_f64_of_bits z0 =
  let x = Float.of_bits (Int64.repr z0) in
  (match b2BSN (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x with
   | B754_zero s -> B754_zero0 s
   | B754_infinity s -> B754_infinity0 s
   | B754_nan -> x
   | B754_finite (s, m, e) -> B754_finite0 (s, m, e))

(** val api_f32_of_bits : Zarith_shim.z -> float32 **)

let api_f32_of_bits z0 =
  Float32.of_bits (Int.repr z0)
