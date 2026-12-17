
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val fst : ('a1 * 'a2) -> 'a1 **)

let fst = function
| (x, _) -> x

(** val snd : ('a1 * 'a2) -> 'a2 **)

let snd = function
| (_, y) -> y

(** val length : 'a1 list -> int **)

let rec length = function
| [] -> 0
| _ :: l' -> Stdlib.succ (length l')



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

  let rec iter f x n =
    Zarith_shim.z_pos_case
      (fun n' -> f (iter f (iter f x n') n'))
      (fun n' -> iter f (iter f x n') n')
      (fun _ -> f x)
      n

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

  (** val sqrtrem_step :
      (Zarith_shim.z -> Zarith_shim.z) -> (Zarith_shim.z -> Zarith_shim.z) ->
      (Zarith_shim.z * mask) -> Zarith_shim.z * mask **)

  let sqrtrem_step f g = function
  | (s, y) ->
    (match y with
     | IsPos r ->
       let s' = Zarith_shim.z_2p1 (Zarith_shim.z_2p s) in
       let r' = g (f r) in
       if Zarith_shim.z_leb s' r'
       then ((Zarith_shim.z_2p1 s), (sub_mask r' s'))
       else ((Zarith_shim.z_2p s), (IsPos r'))
     | _ ->
       ((Zarith_shim.z_2p s),
         (sub_mask (g (f Zarith_shim.z_one)) (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))

  (** val sqrtrem : Zarith_shim.z -> Zarith_shim.z * mask **)

  let rec sqrtrem p =
    Zarith_shim.z_pos_case
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun p1 ->
        sqrtrem_step (fun x -> Zarith_shim.z_2p1 x) (fun x ->
          Zarith_shim.z_2p1 x) (sqrtrem p1))
        (fun p1 ->
        sqrtrem_step (fun x -> Zarith_shim.z_2p x) (fun x -> Zarith_shim.z_2p1
          x) (sqrtrem p1))
        (fun _ -> (Zarith_shim.z_one, (IsPos (Zarith_shim.z_2p
        Zarith_shim.z_one))))
        p0)
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun p1 ->
        sqrtrem_step (fun x -> Zarith_shim.z_2p1 x) (fun x -> Zarith_shim.z_2p
          x) (sqrtrem p1))
        (fun p1 ->
        sqrtrem_step (fun x -> Zarith_shim.z_2p x) (fun x -> Zarith_shim.z_2p
          x) (sqrtrem p1))
        (fun _ -> (Zarith_shim.z_one, (IsPos Zarith_shim.z_one)))
        p0)
      (fun _ -> (Zarith_shim.z_one, IsNul))
      p

  (** val of_succ_nat : int -> Zarith_shim.z **)

  let rec of_succ_nat n =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun x -> Zarith_shim.z_succ (of_succ_nat x))
      n
 end

module Coq_Pos =
 struct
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
 end

module Z =
 struct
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

  (** val sqrtrem : Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

  let sqrtrem n =
    Zarith_shim.z_case
      (fun _ -> (Zarith_shim.z_zero, Zarith_shim.z_zero))
      (fun p ->
      let (s, m) = Pos.sqrtrem p in
      (match m with
       | Pos.IsPos r -> (s, r)
       | _ -> (s, Zarith_shim.z_zero)))
      (fun _ -> (Zarith_shim.z_zero, Zarith_shim.z_zero))
      n
 end

module Coq_Z =
 struct
  (** val of_nat : int -> Zarith_shim.z **)

  let of_nat n =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_zero)
      (fun n0 -> (Pos.of_succ_nat n0))
      n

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
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

type fprec =
| Single
| Double
| Long_Double
| Real

(** val prec_of : fprec -> Zarith_shim.z **)

let prec_of = function
| Single ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one))))
| _ ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val emax_of : fprec -> Zarith_shim.z **)

let emax_of = function
| Single ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))
| _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))

(** val is_exact_prec : fprec -> bool **)

let is_exact_prec = function
| Single -> true
| Double -> true
| _ -> false

type flt = float

(** val flt_pos_zero : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_pos_zero prec emax =
  (fun _ _ -> Float_shim.f_zero) prec emax false

(** val flt_neg_zero : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_neg_zero prec emax =
  (fun _ _ -> Float_shim.f_zero) prec emax true

(** val flt_pos_inf : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_pos_inf prec emax =
  (fun _ _ -> Float_shim.f_inf) prec emax false

(** val flt_neg_inf : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_neg_inf prec emax =
  (fun _ _ -> Float_shim.f_inf) prec emax true

(** val flt_min_fin : Zarith_shim.z -> Zarith_shim.z -> flt **)

let flt_min_fin prec emax =
  (fun _ _ -> Float_shim.f_neg) prec emax (Float_shim.f_max_fin prec emax)

(** val flt_leb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_leb prec emax x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> true)
    (fun _ -> false)
    ((fun _ _ -> Float_shim.f_total_compare) prec emax x y)

(** val flt_ltb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_ltb prec emax x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> false)
    (fun _ -> true)
    (fun _ -> false)
    ((fun _ _ -> Float_shim.f_total_compare) prec emax x y)

(** val flt_eqb : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_eqb prec emax x y =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> false)
    (fun _ -> false)
    ((fun _ _ -> Float_shim.f_total_compare) prec emax x y)

(** val flt_min : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt **)

let flt_min prec emax x y =
  if flt_leb prec emax x y then x else y

(** val flt_max : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt **)

let flt_max prec emax x y =
  if flt_leb prec emax x y then y else x



type fval =
| FNaN
| FItv of flt * flt * bool

type 'a or_bottom =
| Bottom
| Value of 'a

(** val neg : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let neg prec emax = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  FItv (((fun _ _ -> Float_shim.f_neg) prec emax hi),
    ((fun _ _ -> Float_shim.f_neg) prec emax lo), hn)

(** val sqrt_outward : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let sqrt_outward prec emax = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  if flt_ltb prec emax hi (flt_neg_zero prec emax)
  then FNaN
  else let hn' = (||) hn (flt_ltb prec emax lo (flt_neg_zero prec emax)) in
       let lo' = flt_max prec emax lo (flt_neg_zero prec emax) in
       FItv ((Float_shim.f_sqrt prec emax Float_shim.DN lo'),
       (Float_shim.f_sqrt prec emax Float_shim.UP hi), hn')

type un_fn = flt -> flt

type bin_fn = flt -> flt -> flt

(** val f_one : Zarith_shim.z -> Zarith_shim.z -> flt **)

let f_one prec emax =
  Float_shim.f_of_Z prec emax Float_shim.NE Zarith_shim.z_one

(** val f_minus_one : Zarith_shim.z -> Zarith_shim.z -> flt **)

let f_minus_one prec emax =
  (fun _ _ -> Float_shim.f_neg) prec emax (f_one prec emax)

(** val is_zero_flt : Zarith_shim.z -> Zarith_shim.z -> flt -> bool **)

let is_zero_flt prec emax x =
  (||) (flt_eqb prec emax x (flt_pos_zero prec emax))
    (flt_eqb prec emax x (flt_neg_zero prec emax))

(** val mk_itv :
    Zarith_shim.z -> Zarith_shim.z -> bool -> flt -> flt -> fval **)

let mk_itv prec emax has_nan lo hi =
  if (||) ((fun _ _ -> Float_shim.f_is_nan) prec emax lo)
       ((fun _ _ -> Float_shim.f_is_nan) prec emax hi)
  then FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)
  else if flt_leb prec emax lo hi
       then FItv (lo, hi, has_nan)
       else FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)

type special_float_mode =
| SF_None
| SF_NaN
| SF_NonFinite

(** val flt_int_val :
    Zarith_shim.z -> Zarith_shim.z -> flt -> Zarith_shim.z **)

let flt_int_val prec emax x =
  match (fun _ _ -> Float_shim.f_trunc_to_Z) prec emax x with
  | Some z0 -> z0
  | None -> Zarith_shim.z_zero

(** val flt_is_int : Zarith_shim.z -> Zarith_shim.z -> flt -> bool **)

let flt_is_int prec emax x =
  (&&) ((fun _ _ -> Float_shim.f_is_finite) prec emax x)
    (flt_eqb prec emax ((fun _ _ -> Float_shim.f_ceil) prec emax x) x)

(** val flt_is_odd : Zarith_shim.z -> Zarith_shim.z -> flt -> bool **)

let flt_is_odd prec emax x =
  (&&) (flt_is_int prec emax x)
    (Zarith_shim.z_eqb
      (Zarith_shim.z_fmod (flt_int_val prec emax x) (Zarith_shim.z_2p
        Zarith_shim.z_one))
      Zarith_shim.z_one)

(** val f_max_odd : Zarith_shim.z -> Zarith_shim.z -> flt **)

let f_max_odd prec emax =
  Float_shim.f_of_Z prec emax Float_shim.NE
    (Zarith_shim.z_sub
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) prec)
      Zarith_shim.z_one)

(** val f_half_int : Zarith_shim.z -> Zarith_shim.z -> flt **)

let f_half_int prec emax =
  Float_shim.f_of_Z prec emax Float_shim.NE
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub prec Zarith_shim.z_one))

(** val flt_eq_ieee : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_eq_ieee prec emax x y =
  (||) (flt_eqb prec emax x y)
    ((&&) (is_zero_flt prec emax x) (is_zero_flt prec emax y))

(** val flt_lt_ieee : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_lt_ieee prec emax x y =
  (&&) (flt_ltb prec emax x y)
    (negb ((&&) (is_zero_flt prec emax x) (is_zero_flt prec emax y)))

(** val split_by_parity :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> (flt * flt)
    option * (flt * flt) option **)

let split_by_parity prec emax yb ye =
  let b = (fun _ _ -> Float_shim.f_ceil) prec emax yb in
  let e = (fun _ _ -> Float_shim.f_floor) prec emax ye in
  if flt_lt_ieee prec emax e b
  then (None, None)
  else if flt_eq_ieee prec emax b e
       then if flt_is_odd prec emax b
            then (None, (Some (b, e)))
            else ((Some (b, e)), None)
       else let one = f_one prec emax in
            let mo = f_max_odd prec emax in
            let ob = flt_is_odd prec emax b in
            let oe = flt_is_odd prec emax e in
            let min_even =
              if ob then Float_shim.f_add prec emax Float_shim.NE b one else b
            in
            let min_odd =
              if ob
              then b
              else flt_max prec emax
                     ((fun _ _ -> Float_shim.f_neg) prec emax mo)
                     (Float_shim.f_add prec emax Float_shim.NE b one)
            in
            let max_even =
              if oe then Float_shim.f_sub prec emax Float_shim.NE e one else e
            in
            let max_odd =
              if oe
              then e
              else flt_min prec emax mo
                     (Float_shim.f_sub prec emax Float_shim.NE e one)
            in
            ((Some (min_even, max_even)),
            (if flt_lt_ieee prec emax max_odd min_odd
             then None
             else Some (min_odd, max_odd)))

(** val contains_finite_nonint :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let contains_finite_nonint prec emax yb ye =
  let c = f_half_int prec emax in
  negb
    ((||)
      ((||)
        ((&&)
          (flt_eq_ieee prec emax ((fun _ _ -> Float_shim.f_ceil) prec emax yb)
            yb)
          (flt_eq_ieee prec emax yb ye))
        (flt_leb prec emax ye ((fun _ _ -> Float_shim.f_neg) prec emax c)))
      (flt_leb prec emax c yb))

(** val approx_un :
    Zarith_shim.z -> Zarith_shim.z -> un_fn -> fval -> fval **)

let approx_un prec emax f = function
| FNaN -> FNaN
| FItv (b, e, n) -> mk_itv prec emax n (f b) (f e)

(** val log_aux : Zarith_shim.z -> Zarith_shim.z -> un_fn -> fval -> fval **)

let log_aux prec emax f = function
| FNaN -> FNaN
| FItv (b, e, n) ->
  if flt_ltb prec emax e (flt_neg_zero prec emax)
  then FNaN
  else let n' = (||) n (flt_ltb prec emax b (flt_neg_zero prec emax)) in
       let b' = flt_max prec emax b (flt_neg_zero prec emax) in
       mk_itv prec emax n' (f b') (f e)

(** val clip_unit :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool -> (bool * flt) * flt **)

let clip_unit prec emax b e n =
  let m1 = f_minus_one prec emax in
  let p1 = f_one prec emax in
  let n' = (||) ((||) n (flt_ltb prec emax b m1)) (flt_ltb prec emax p1 e) in
  let b' = if flt_ltb prec emax b m1 then m1 else b in
  let e' = if flt_ltb prec emax p1 e then p1 else e in ((n', b'), e')

(** val acos_asin :
    Zarith_shim.z -> Zarith_shim.z -> bool -> un_fn -> fval -> fval **)

let acos_asin prec emax is_acos f = function
| FNaN -> FNaN
| FItv (b, e, n) ->
  if (||) (flt_ltb prec emax e (f_minus_one prec emax))
       (flt_ltb prec emax (f_one prec emax) b)
  then FNaN
  else let (p, e') = clip_unit prec emax b e n in
       let (n', b') = p in
       if is_acos
       then mk_itv prec emax n' (f e') (f b')
       else mk_itv prec emax n' (f b') (f e')

(** val with_nan : Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval **)

let with_nan _ _ n v =
  if n
  then (match v with
        | FNaN -> FNaN
        | FItv (lo, hi, _) -> FItv (lo, hi, true))
  else v

(** val cos_sin :
    Zarith_shim.z -> Zarith_shim.z -> flt -> un_fn -> fval -> fval **)

let cos_sin prec emax sec f = function
| FNaN -> FNaN
| FItv (b, e, n) ->
  if (||) ((fun _ _ -> Float_shim.f_is_inf) prec emax b)
       ((fun _ _ -> Float_shim.f_is_inf) prec emax e)
  then if flt_eqb prec emax b e
       then FNaN
       else mk_itv prec emax true (f_minus_one prec emax) (f_one prec emax)
  else if flt_eqb prec emax b e
       then with_nan prec emax n
              (let x = f b in
               if (fun _ _ -> Float_shim.f_is_nan) prec emax x
               then FNaN
               else FItv (x, x, false))
       else if (||)
                 (flt_leb prec emax b
                   ((fun _ _ -> Float_shim.f_neg) prec emax sec))
                 (flt_leb prec emax sec e)
            then mk_itv prec emax n (f_minus_one prec emax) (f_one prec emax)
            else let lo = flt_min prec emax (f b) (f e) in
                 let hi = flt_max prec emax (f b) (f e) in
                 let z0 = flt_pos_zero prec emax in
                 if (&&) (flt_ltb prec emax b z0) (flt_ltb prec emax z0 e)
                 then mk_itv prec emax n (flt_min prec emax lo (f z0))
                        (flt_max prec emax hi (f z0))
                 else mk_itv prec emax n lo hi

(** val extrema :
    Zarith_shim.z -> Zarith_shim.z -> bin_fn -> flt -> flt -> flt -> flt ->
    flt * flt **)

let extrema prec emax op b1 e1 b2 e2 =
  let a = op b1 b2 in
  let b = op b1 e2 in
  let c = op e1 b2 in
  let d = op e1 e2 in
  ((flt_min prec emax a (flt_min prec emax b (flt_min prec emax c d))),
  (flt_max prec emax a (flt_max prec emax b (flt_max prec emax c d))))

(** val atan2 :
    Zarith_shim.z -> Zarith_shim.z -> flt -> bool -> bin_fn -> fval -> fval ->
    fval **)

let atan2 prec emax pi_up0 precise at2 x y =
  match x with
  | FNaN -> FNaN
  | FItv (b1, e1, n1) ->
    (match y with
     | FNaN -> FNaN
     | FItv (b2, e2, n2) ->
       if (&&) (flt_eqb prec emax b1 e1) (flt_eqb prec emax b2 e2)
       then with_nan prec emax ((||) n1 n2)
              (let x0 = at2 b1 b2 in
               if (fun _ _ -> Float_shim.f_is_nan) prec emax x0
               then FNaN
               else FItv (x0, x0, false))
       else if (||) (negb precise)
                 ((&&) (flt_ltb prec emax b1 (flt_pos_zero prec emax))
                   (flt_ltb prec emax (flt_neg_zero prec emax) e1))
            then mk_itv prec emax ((||) n1 n2)
                   ((fun _ _ -> Float_shim.f_neg) prec emax pi_up0) pi_up0
            else let (mn, mx) = extrema prec emax at2 b1 e1 b2 e2 in
                 mk_itv prec emax ((||) n1 n2) mn mx)

(** val fabs : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let fabs prec emax = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  if (fun _ _ -> Float_shim.f_sign) prec emax hi
  then FItv (((fun _ _ -> Float_shim.f_abs) prec emax hi),
         ((fun _ _ -> Float_shim.f_abs) prec emax lo), hn)
  else if negb ((fun _ _ -> Float_shim.f_sign) prec emax lo)
       then FItv (lo, hi, hn)
       else FItv ((flt_pos_zero prec emax),
              (flt_max prec emax ((fun _ _ -> Float_shim.f_abs) prec emax lo)
                ((fun _ _ -> Float_shim.f_abs) prec emax hi)),
              hn)

(** val one_v : Zarith_shim.z -> Zarith_shim.z -> fval **)

let one_v prec emax =
  FItv ((f_one prec emax), (f_one prec emax), false)

(** val is_one : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let is_one prec emax = function
| FNaN -> false
| FItv (b, e, n) ->
  (&&) ((&&) (negb n) (flt_eqb prec emax b (f_one prec emax)))
    (flt_eqb prec emax e (f_one prec emax))

(** val is_a_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let is_a_zero prec emax = function
| FNaN -> false
| FItv (b, e, n) ->
  (&&) ((&&) (negb n) (is_zero_flt prec emax b)) (is_zero_flt prec emax e)

(** val contains_one : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let contains_one prec emax = function
| FNaN -> false
| FItv (b, e, _) ->
  (&&) (flt_leb prec emax b (f_one prec emax))
    (flt_leb prec emax (f_one prec emax) e)

(** val join_opt :
    Zarith_shim.z -> Zarith_shim.z -> fval option -> fval option -> fval
    option **)

let join_opt prec emax a b =
  match a with
  | Some u ->
    (match b with
     | Some v ->
       Some
         (match u with
          | FNaN ->
            (match v with
             | FNaN -> FNaN
             | FItv (lo, hi, _) -> FItv (lo, hi, true))
          | FItv (lo1, hi1, n1) ->
            (match v with
             | FNaN -> FItv (lo1, hi1, true)
             | FItv (lo2, hi2, n2) ->
               FItv ((flt_min prec emax lo1 lo2), (flt_max prec emax hi1 hi2),
                 ((||) n1 n2))))
     | None -> a)
  | None -> b

(** val join_all :
    Zarith_shim.z -> Zarith_shim.z -> fval option list -> fval option **)

let rec join_all prec emax = function
| [] -> None
| o :: r -> join_opt prec emax o (join_all prec emax r)

(** val split_by_sign :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> (flt * flt)
    option * (flt * flt) option **)

let split_by_sign prec emax b e =
  if flt_leb prec emax e (flt_neg_zero prec emax)
  then ((Some (b, e)), None)
  else if flt_leb prec emax (flt_pos_zero prec emax) b
       then (None, (Some (b, e)))
       else ((Some (b, (flt_neg_zero prec emax))), (Some
              ((flt_pos_zero prec emax), e)))

(** val pow_pos_x :
    Zarith_shim.z -> Zarith_shim.z -> bin_fn -> flt -> flt -> flt -> flt ->
    fval **)

let pow_pos_x prec emax pw bx ex yb ye =
  let (mn, mx) = extrema prec emax pw bx ex yb ye in
  mk_itv prec emax false mn mx

(** val pow_neg_main :
    Zarith_shim.z -> Zarith_shim.z -> bin_fn -> flt -> flt -> flt -> flt ->
    fval option **)

let pow_neg_main prec emax pw bx ex yb ye =
  let sp = split_by_parity prec emax yb ye in
  (match fst sp with
   | Some p ->
     let (l1, h1) = p in
     (match snd sp with
      | Some p0 ->
        let (l2, h2) = p0 in
        let p1 = ((fst (extrema prec emax pw bx ex l2 h2)),
          (snd (extrema prec emax pw bx ex l1 h1)))
        in
        let (mn, mx) = p1 in
        if flt_leb prec emax mn mx
        then Some (mk_itv prec emax false mn mx)
        else None
      | None ->
        let p0 = extrema prec emax pw bx ex l1 h1 in
        let (mn, mx) = p0 in
        if flt_leb prec emax mn mx
        then Some (mk_itv prec emax false mn mx)
        else None)
   | None ->
     (match snd sp with
      | Some p ->
        let (l, h) = p in
        let p0 = extrema prec emax pw bx ex l h in
        let (mn, mx) = p0 in
        if flt_leb prec emax mn mx
        then Some (mk_itv prec emax false mn mx)
        else None
      | None -> None))

(** val pow_neg_x :
    Zarith_shim.z -> Zarith_shim.z -> bin_fn -> flt -> flt -> flt -> flt ->
    fval option **)

let pow_neg_x prec emax pw bx ex yb ye =
  let nonint = contains_finite_nonint prec emax yb ye in
  let nan =
    (&&)
      ((&&) (flt_ltb prec emax (flt_neg_inf prec emax) ex)
        (flt_ltb prec emax bx (flt_neg_zero prec emax)))
      nonint
  in
  let neg_nonint = (&&) nonint (flt_ltb prec emax yb (flt_neg_zero prec emax))
  in
  let pos_nonint = (&&) nonint (flt_ltb prec emax (flt_pos_zero prec emax) ye)
  in
  let ninf = flt_eqb prec emax bx (flt_neg_inf prec emax) in
  let zx = flt_eqb prec emax ex (flt_neg_zero prec emax) in
  join_all prec emax
    ((pow_neg_main prec emax pw bx ex yb ye) :: ((if nan
                                                  then Some FNaN
                                                  else None) :: ((if 
                                                                    (&&) ninf
                                                                    neg_nonint
                                                                  then 
                                                                    Some
                                                                    (
                                                                    let x =
                                                                    flt_pos_zero
                                                                    prec emax
                                                                    in
                                                                    if 
                                                                    (fun _ _ -> Float_shim.f_is_nan)
                                                                    prec emax
                                                                    x
                                                                    then FNaN
                                                                    else 
                                                                    FItv (x,
                                                                    x, false))
                                                                  else None) :: ((
    if (&&) ninf pos_nonint
    then Some
           (let x = flt_pos_inf prec emax in
            if (fun _ _ -> Float_shim.f_is_nan) prec emax x
            then FNaN
            else FItv (x, x, false))
    else None) :: ((if (&&) zx neg_nonint
                    then Some
                           (let x = flt_pos_inf prec emax in
                            if (fun _ _ -> Float_shim.f_is_nan) prec emax x
                            then FNaN
                            else FItv (x, x, false))
                    else None) :: ((if (&&) zx pos_nonint
                                    then Some
                                           (let x = flt_pos_zero prec emax in
                                            if (fun _ _ -> Float_shim.f_is_nan)
                                                 prec emax x
                                            then FNaN
                                            else FItv (x, x, false))
                                    else None) :: []))))))

(** val pow_itv :
    Zarith_shim.z -> Zarith_shim.z -> bin_fn -> bool -> flt -> flt -> flt ->
    flt -> fval **)

let pow_itv prec emax pw nan bx ex yb ye =
  let (neg0, pos) = split_by_sign prec emax bx ex in
  let pos_r =
    match pos with
    | Some p -> let (b, e) = p in Some (pow_pos_x prec emax pw b e yb ye)
    | None -> None
  in
  let neg_r =
    match neg0 with
    | Some p -> let (b, e) = p in pow_neg_x prec emax pw b e yb ye
    | None -> None
  in
  let nan_r = if nan then Some FNaN else None in
  (match join_all prec emax (pos_r :: (neg_r :: (nan_r :: []))) with
   | Some v -> v
   | None -> FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true))

(** val pow_shape :
    Zarith_shim.z -> Zarith_shim.z -> bin_fn -> fval -> fval -> fval **)

let pow_shape prec emax pw x y =
  if (||) (is_one prec emax x) (is_a_zero prec emax y)
  then one_v prec emax
  else (match x with
        | FNaN -> FNaN
        | FItv (b1, e1, n1) ->
          (match y with
           | FNaN -> FNaN
           | FItv (b2, e2, n2) ->
             pow_itv prec emax pw ((||) n1 n2) b1 e1 b2 e2))

(** val add_one : Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval **)

let add_one prec emax c r =
  if c
  then (match r with
        | FNaN ->
          (match one_v prec emax with
           | FNaN -> FNaN
           | FItv (lo, hi, _) -> FItv (lo, hi, true))
        | FItv (lo1, hi1, n1) ->
          (match one_v prec emax with
           | FNaN -> FItv (lo1, hi1, true)
           | FItv (lo2, hi2, n2) ->
             FItv ((flt_min prec emax lo1 lo2), (flt_max prec emax hi1 hi2),
               ((||) n1 n2))))
  else r

(** val pow :
    Zarith_shim.z -> Zarith_shim.z -> bin_fn -> fval -> fval -> fval **)

let pow prec emax pw x y =
  let r = pow_shape prec emax pw x y in
  let r0 =
    add_one prec emax
      ((&&) (match x with
             | FNaN -> true
             | FItv (_, _, has_nan) -> has_nan)
        ((||)
          (match y with
           | FNaN -> false
           | FItv (lo, hi, _) ->
             (&&) (flt_leb prec emax lo (flt_neg_zero prec emax))
               (flt_leb prec emax (flt_neg_zero prec emax) hi))
          (match y with
           | FNaN -> false
           | FItv (lo, hi, _) ->
             (&&) (flt_leb prec emax lo (flt_pos_zero prec emax))
               (flt_leb prec emax (flt_pos_zero prec emax) hi))))
      r
  in
  add_one prec emax
    ((&&) (match y with
           | FNaN -> true
           | FItv (_, _, has_nan) -> has_nan)
      (contains_one prec emax x))
    r0

(** val fmod_max_i : Zarith_shim.z -> Zarith_shim.z -> flt **)

let fmod_max_i prec emax =
  Float_shim.f_of_Z prec emax Float_shim.NE
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub prec (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val fmod_continuous :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> bool **)

let fmod_continuous prec emax b1 e1 b2 e2 =
  let f1 =
    (fun _ _ -> Float_shim.f_floor) prec emax
      (Float_shim.f_div prec emax Float_shim.ZR b1 e2)
  in
  let f2 =
    (fun _ _ -> Float_shim.f_floor) prec emax
      (Float_shim.f_div prec emax Float_shim.ZR e1 b2)
  in
  (&&)
    ((&&)
      ((&&) ((fun _ _ -> Float_shim.f_is_finite) prec emax e1)
        (flt_ltb prec emax (flt_pos_zero prec emax) b2))
      (flt_eqb prec emax f1 f2))
    (flt_leb prec emax f1 (fmod_max_i prec emax))

(** val positive_fmod_gen :
    Zarith_shim.z -> Zarith_shim.z -> bool -> bin_fn -> flt -> flt -> flt ->
    flt -> flt * flt **)

let positive_fmod_gen prec emax exact fm b1 e1 b2 e2 =
  if (&&) (flt_eqb prec emax b1 e1) (flt_eqb prec emax b2 e2)
  then ((fm b1 b2), (fm b1 b2))
  else if flt_lt_ieee prec emax e1 b2
       then (b1, e1)
       else if (&&) exact (fmod_continuous prec emax b1 e1 b2 e2)
            then ((fm b1 e2), (fm e1 b2))
            else ((flt_pos_zero prec emax),
                   (flt_min prec emax e1
                     (if exact then Float_shim.f_prev prec emax e2 else e2)))

(** val fmod_part_gen :
    Zarith_shim.z -> Zarith_shim.z -> bool -> bin_fn -> bool -> flt -> flt ->
    flt -> flt -> fval **)

let fmod_part_gen prec emax exact fm n b e b2 e2 =
  let (lo, hi) = positive_fmod_gen prec emax exact fm b e b2 e2 in
  mk_itv prec emax n lo hi

(** val fmod_gen :
    Zarith_shim.z -> Zarith_shim.z -> bool -> bin_fn -> fval -> fval -> fval **)

let fmod_gen prec emax exact fm x y =
  match x with
  | FNaN -> FNaN
  | FItv (b1, e1, n1) ->
    (match y with
     | FNaN -> FNaN
     | FItv (lo, hi, hn) ->
       if (fun _ _ -> Float_shim.f_sign) prec emax hi
       then let b2 = (fun _ _ -> Float_shim.f_abs) prec emax hi in
            let e2 = (fun _ _ -> Float_shim.f_abs) prec emax lo in
            if (||)
                 ((&&) (flt_eqb prec emax b1 e1)
                   ((fun _ _ -> Float_shim.f_is_inf) prec emax b1))
                 ((&&) (flt_eqb prec emax b2 e2) (is_zero_flt prec emax b2))
            then FNaN
            else let n =
                   (||)
                     ((||) ((||) n1 hn)
                       ((||) (flt_eqb prec emax e1 (flt_pos_inf prec emax))
                         (flt_eqb prec emax b1 (flt_neg_inf prec emax))))
                     ((&&) (flt_leb prec emax b2 (flt_pos_zero prec emax))
                       (flt_leb prec emax (flt_neg_zero prec emax) e2))
                 in
                 let (neg0, pos) = split_by_sign prec emax b1 e1 in
                 let neg_r =
                   match neg0 with
                   | Some p ->
                     let (b, e) = p in
                     Some
                     (neg prec emax
                       (fmod_part_gen prec emax exact fm n
                         ((fun _ _ -> Float_shim.f_neg) prec emax e)
                         ((fun _ _ -> Float_shim.f_neg) prec emax b) b2 e2))
                   | None -> None
                 in
                 let pos_r =
                   match pos with
                   | Some p ->
                     let (b, e) = p in
                     Some (fmod_part_gen prec emax exact fm n b e b2 e2)
                   | None -> None
                 in
                 (match join_opt prec emax neg_r pos_r with
                  | Some v -> v
                  | None ->
                    FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax),
                      true))
       else if negb ((fun _ _ -> Float_shim.f_sign) prec emax lo)
            then if (||)
                      ((&&) (flt_eqb prec emax b1 e1)
                        ((fun _ _ -> Float_shim.f_is_inf) prec emax b1))
                      ((&&) (flt_eqb prec emax lo hi)
                        (is_zero_flt prec emax lo))
                 then FNaN
                 else let n =
                        (||)
                          ((||) ((||) n1 hn)
                            ((||)
                              (flt_eqb prec emax e1 (flt_pos_inf prec emax))
                              (flt_eqb prec emax b1 (flt_neg_inf prec emax))))
                          ((&&)
                            (flt_leb prec emax lo (flt_pos_zero prec emax))
                            (flt_leb prec emax (flt_neg_zero prec emax) hi))
                      in
                      let (neg0, pos) = split_by_sign prec emax b1 e1 in
                      let neg_r =
                        match neg0 with
                        | Some p ->
                          let (b, e) = p in
                          Some
                          (neg prec emax
                            (fmod_part_gen prec emax exact fm n
                              ((fun _ _ -> Float_shim.f_neg) prec emax e)
                              ((fun _ _ -> Float_shim.f_neg) prec emax b) lo
                              hi))
                        | None -> None
                      in
                      let pos_r =
                        match pos with
                        | Some p ->
                          let (b, e) = p in
                          Some (fmod_part_gen prec emax exact fm n b e lo hi)
                        | None -> None
                      in
                      (match join_opt prec emax neg_r pos_r with
                       | Some v -> v
                       | None ->
                         FItv ((flt_neg_inf prec emax),
                           (flt_pos_inf prec emax), true))
            else let b2 = flt_pos_zero prec emax in
                 let e2 =
                   flt_max prec emax
                     ((fun _ _ -> Float_shim.f_abs) prec emax lo)
                     ((fun _ _ -> Float_shim.f_abs) prec emax hi)
                 in
                 if (||)
                      ((&&) (flt_eqb prec emax b1 e1)
                        ((fun _ _ -> Float_shim.f_is_inf) prec emax b1))
                      ((&&) (flt_eqb prec emax b2 e2)
                        (is_zero_flt prec emax b2))
                 then FNaN
                 else let n =
                        (||)
                          ((||) ((||) n1 hn)
                            ((||)
                              (flt_eqb prec emax e1 (flt_pos_inf prec emax))
                              (flt_eqb prec emax b1 (flt_neg_inf prec emax))))
                          ((&&)
                            (flt_leb prec emax b2 (flt_pos_zero prec emax))
                            (flt_leb prec emax (flt_neg_zero prec emax) e2))
                      in
                      let (neg0, pos) = split_by_sign prec emax b1 e1 in
                      let neg_r =
                        match neg0 with
                        | Some p ->
                          let (b, e) = p in
                          Some
                          (neg prec emax
                            (fmod_part_gen prec emax exact fm n
                              ((fun _ _ -> Float_shim.f_neg) prec emax e)
                              ((fun _ _ -> Float_shim.f_neg) prec emax b) b2
                              e2))
                        | None -> None
                      in
                      let pos_r =
                        match pos with
                        | Some p ->
                          let (b, e) = p in
                          Some (fmod_part_gen prec emax exact fm n b e b2 e2)
                        | None -> None
                      in
                      (match join_opt prec emax neg_r pos_r with
                       | Some v -> v
                       | None ->
                         FItv ((flt_neg_inf prec emax),
                           (flt_pos_inf prec emax), true)))

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type int_set = Zarith_shim.z list

type ival =
| ISet of int_set
| IFloat32 of fval
| IFloat64 of fval
| ITop of itv

type base_id = Zarith_shim.z

(** val base_null : base_id **)

let base_null =
  Zarith_shim.z_zero

type base_set =
| BSTop
| BSFin of base_id list

type origin = Zarith_shim.z

type cval =
| CVTop of base_set * origin
| CVMap of (base_id * ival) list

(** val cv_map_bases_list : (base_id * ival) list -> base_id list **)

let rec cv_map_bases_list = function
| [] -> []
| p :: rest ->
  let (k, _) = p in
  if Zarith_shim.z_ltb Zarith_shim.z_zero k
  then k :: (cv_map_bases_list rest)
  else cv_map_bases_list rest

(** val cv_map_bases : (base_id * ival) list -> base_set **)

let cv_map_bases m =
  BSFin (cv_map_bases_list m)

(** val cv_bottom : cval **)

let cv_bottom =
  CVMap []

(** val cv_top : cval **)

let cv_top =
  CVTop (BSTop, Zarith_shim.z_zero)

(** val cv_topify_with_origin : origin -> cval -> cval **)

let cv_topify_with_origin org = function
| CVTop (bs, _) -> CVTop (bs, org)
| CVMap m ->
  (match m with
   | [] -> cv_bottom
   | _ :: _ -> CVTop ((cv_map_bases m), org))

type farg =
| FA_Float of fval
| FA_Bottom
| FA_NotNull

(** val project_arg :
    Zarith_shim.z -> Zarith_shim.z -> (ival -> farg) -> cval -> farg **)

let project_arg _ _ prj = function
| CVTop (_, _) -> FA_NotNull
| CVMap m ->
  (match m with
   | [] -> FA_Bottom
   | p :: l ->
     let (k, iv) = p in
     (match l with
      | [] -> if Zarith_shim.z_eqb k base_null then prj iv else FA_NotNull
      | _ :: _ -> FA_NotNull))

(** val prj64 : ival -> farg **)

let prj64 = function
| ISet s ->
  (match s with
   | [] -> FA_Bottom
   | z0 :: l ->
     (Zarith_shim.z_case
        (fun _ ->
        match l with
        | [] ->
          FA_Float (FItv
            ((flt_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
               (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
               Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p
               Zarith_shim.z_one))))))))))),
            (flt_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
              Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))),
            false))
        | _ :: _ ->
          FA_Float
            (let prec = (Zarith_shim.z_2p1 (Zarith_shim.z_2p
               (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
               Zarith_shim.z_one)))))
             in
             let emax = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
             in
             FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)))
        (fun _ -> FA_Float
        (let prec = (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         in
         let emax = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
         in
         FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)))
        (fun _ -> FA_Float
        (let prec = (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         in
         let emax = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
         in
         FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)))
        z0))
| IFloat64 v -> FA_Float v
| _ ->
  FA_Float
    (let prec = (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
       (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
     in
     let emax = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one))))))))))
     in
     FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true))

(** val prj32 : ival -> farg **)

let prj32 = function
| ISet s ->
  (match s with
   | [] -> FA_Bottom
   | z0 :: l ->
     (Zarith_shim.z_case
        (fun _ ->
        match l with
        | [] ->
          FA_Float (FItv
            ((flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p Zarith_shim.z_one)))))))),
            (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one)))))))),
            false))
        | _ :: _ ->
          FA_Float
            (let prec = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p1 Zarith_shim.z_one))))
             in
             let emax = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p Zarith_shim.z_one)))))))
             in
             FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)))
        (fun _ -> FA_Float
        (let prec = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one))))
         in
         let emax = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))
         in
         FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)))
        (fun _ -> FA_Float
        (let prec = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one))))
         in
         let emax = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))
         in
         FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)))
        z0))
| IFloat32 v -> FA_Float v
| _ ->
  FA_Float
    (let prec = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p1 Zarith_shim.z_one))))
     in
     let emax = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))))
     in
     FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true))

(** val inj64 : fval -> cval **)

let inj64 v =
  CVMap ((base_null, (IFloat64 v)) :: [])

(** val inj32 : fval -> cval **)

let inj32 v =
  CVMap ((base_null, (IFloat32 v)) :: [])

(** val remove_special :
    Zarith_shim.z -> Zarith_shim.z -> special_float_mode -> fval -> fval
    option **)

let remove_special prec emax m v =
  match m with
  | SF_None -> Some v
  | SF_NaN ->
    (match v with
     | FNaN -> None
     | FItv (b, e, _) -> Some (FItv (b, e, false)))
  | SF_NonFinite ->
    (match match v with
           | FNaN -> let n2 = false in if n2 then Value FNaN else Bottom
           | FItv (lo1, hi1, n1) ->
             let lo2 = flt_min_fin prec emax in
             let hi2 = Float_shim.f_max_fin prec emax in
             let n2 = false in
             let lo = flt_max prec emax lo1 lo2 in
             let hi = flt_min prec emax hi1 hi2 in
             let hn = (&&) n1 n2 in
             if flt_leb prec emax lo hi
             then Value (FItv (lo, hi, hn))
             else if hn then Value FNaN else Bottom with
     | Bottom -> None
     | Value w -> Some w)

(** val arity1 :
    Zarith_shim.z -> Zarith_shim.z -> (ival -> farg) -> (fval -> cval) ->
    special_float_mode -> (fval -> fval) -> cval -> cval list **)

let arity1 prec emax prj inj m f arg =
  match project_arg prec emax prj arg with
  | FA_Float v ->
    (match remove_special prec emax m (f v) with
     | Some r -> (inj r) :: []
     | None -> [])
  | FA_Bottom -> []
  | FA_NotNull -> (cv_topify_with_origin Zarith_shim.z_zero arg) :: []

(** val arity2 :
    Zarith_shim.z -> Zarith_shim.z -> (ival -> farg) -> (fval -> cval) ->
    special_float_mode -> (fval -> fval -> fval) -> cval -> cval -> cval list **)

let arity2 prec emax prj inj m f a1 a2 =
  match project_arg prec emax prj a1 with
  | FA_Float v1 ->
    (match project_arg prec emax prj a2 with
     | FA_Float v2 ->
       (match remove_special prec emax m (f v1 v2) with
        | Some r -> (inj r) :: []
        | None -> [])
     | FA_Bottom -> []
     | FA_NotNull -> cv_top :: [])
  | FA_Bottom -> []
  | FA_NotNull ->
    (match project_arg prec emax prj a2 with
     | FA_Bottom -> []
     | _ -> cv_top :: [])

type split_val = { sv_set : Zarith_shim.z list; sv_uninit : bool }

(** val split_v : Zarith_shim.z -> split_val -> split_val list **)

let split_v max_card s =
  match s.sv_set with
  | [] -> s :: []
  | z0 :: l0 ->
    let l = z0 :: l0 in
    if Zarith_shim.z_leb (Coq_Z.of_nat (length l)) max_card
    then map (fun z1 -> { sv_set = (z1 :: []); sv_uninit = s.sv_uninit }) l
    else s :: []

type split_outcome =
| SplitCrash
| SplitStates of split_val list

(** val ocaml_max_int : Zarith_shim.z **)

let ocaml_max_int =
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
    Zarith_shim.z_one

(** val ocaml_min_int : Zarith_shim.z **)

let ocaml_min_int =
  Zarith_shim.z_opp
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val aux_split_upstream : Zarith_shim.z -> split_val -> split_outcome **)

let aux_split_upstream card s =
  if (||) (Zarith_shim.z_ltb ocaml_max_int card)
       (Zarith_shim.z_ltb card ocaml_min_int)
  then SplitCrash
  else SplitStates (split_v card s)

(** val aux_split : Zarith_shim.z -> split_val -> split_outcome **)

let aux_split card s =
  SplitStates (split_v card s)

type 's watch_outcome =
| WatchFatal
| WatchStates of 's list

(** val add_watch_upstream :
    Zarith_shim.z option -> Zarith_shim.z option -> 'a1 -> 'a1 watch_outcome **)

let add_watch_upstream size count st =
  match size with
  | Some _ ->
    (match count with
     | Some _ -> WatchStates (st :: [])
     | None -> WatchFatal)
  | None -> WatchFatal

(** val add_watch :
    Zarith_shim.z option -> Zarith_shim.z option -> 'a1 -> 'a1 watch_outcome **)

let add_watch _ _ st =
  WatchStates (st :: [])

(** val list_min : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec list_min z0 = function
| [] -> z0
| y :: r -> list_min (Zarith_shim.z_min z0 y) r

(** val list_max : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec list_max z0 = function
| [] -> z0
| y :: r -> list_max (Zarith_shim.z_max z0 y) r

(** val abstract_min : Zarith_shim.z list -> Zarith_shim.z option **)

let abstract_min = function
| [] -> None
| z0 :: r -> Some (list_min z0 r)

(** val abstract_max : Zarith_shim.z list -> Zarith_shim.z option **)

let abstract_max = function
| [] -> None
| z0 :: r -> Some (list_max z0 r)

(** val interval_contract :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option **)

let interval_contract mn mx =
  if Zarith_shim.z_leb mn mx then Some (mn, mx) else None

type fcontract =
| FC_Alarm
| FC_Result of fval

(** val flt_ieee_le : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_ieee_le prec emax x y =
  (&&)
    ((&&) (negb ((fun _ _ -> Float_shim.f_is_nan) prec emax x))
      (negb ((fun _ _ -> Float_shim.f_is_nan) prec emax y)))
    ((||) (flt_leb prec emax x y)
      ((&&) (is_zero_flt prec emax x) (is_zero_flt prec emax y)))

(** val widen_zero_lo : Zarith_shim.z -> Zarith_shim.z -> flt -> flt **)

let widen_zero_lo prec emax x =
  if is_zero_flt prec emax x then flt_neg_zero prec emax else x

(** val widen_zero_hi : Zarith_shim.z -> Zarith_shim.z -> flt -> flt **)

let widen_zero_hi prec emax x =
  if is_zero_flt prec emax x then flt_pos_zero prec emax else x

(** val float_interval_contract :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> fcontract **)

let float_interval_contract prec emax mn mx =
  if (||) ((fun _ _ -> Float_shim.f_is_nan) prec emax mn)
       ((fun _ _ -> Float_shim.f_is_nan) prec emax mx)
  then FC_Result (FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax),
         true))
  else if flt_ieee_le prec emax mn mx
       then FC_Result (FItv ((widen_zero_lo prec emax mn),
              (widen_zero_hi prec emax mx), false))
       else FC_Alarm

type fl = flt

type fv = fval

(** val pi_up : fprec -> fl **)

let pi_up p =
  Float_shim.f_div (prec_of p) (emax_of p) Float_shim.NE
    (Float_shim.f_of_Z (prec_of p) (emax_of p) Float_shim.NE (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p1
      Zarith_shim.z_one))))))))))))))))))))))))
    (Float_shim.f_of_Z (prec_of p) (emax_of p) Float_shim.NE (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))))))))))))

(** val cos_sin_sec : fprec -> fl **)

let cos_sin_sec p =
  Float_shim.f_div (prec_of p) (emax_of p) Float_shim.NE
    (Float_shim.f_of_Z (prec_of p) (emax_of p) Float_shim.NE (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p1
      Zarith_shim.z_one))))))))))))))))))))))))
    (Float_shim.f_of_Z (prec_of p) (emax_of p) Float_shim.NE (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)))))))))))))))))))))))))

(** val atan2_precise : fprec -> bool **)

let atan2_precise = function
| Single -> false
| _ -> true

(** val api_exp : fprec -> (fl -> fl) -> fv -> fv **)

let api_exp p f v =
  approx_un (prec_of p) (emax_of p) f v

(** val api_atan : fprec -> (fl -> fl) -> fv -> fv **)

let api_atan p f v =
  approx_un (prec_of p) (emax_of p) f v

(** val api_log : fprec -> (fl -> fl) -> fv -> fv **)

let api_log p f v =
  log_aux (prec_of p) (emax_of p) f v

(** val api_log10 : fprec -> (fl -> fl) -> fv -> fv **)

let api_log10 p f v =
  log_aux (prec_of p) (emax_of p) f v

(** val api_asin : fprec -> (fl -> fl) -> fv -> fv **)

let api_asin p f v =
  acos_asin (prec_of p) (emax_of p) false f v

(** val api_acos : fprec -> (fl -> fl) -> fv -> fv **)

let api_acos p f v =
  acos_asin (prec_of p) (emax_of p) true f v

(** val api_cos : fprec -> (fl -> fl) -> fv -> fv **)

let api_cos p f v =
  cos_sin (prec_of p) (emax_of p) (cos_sin_sec p) f v

(** val api_sin : fprec -> (fl -> fl) -> fv -> fv **)

let api_sin p f v =
  cos_sin (prec_of p) (emax_of p) (cos_sin_sec p) f v

(** val api_pow : fprec -> (fl -> fl -> fl) -> fv -> fv -> fv **)

let api_pow p f x y =
  pow (prec_of p) (emax_of p) f x y

(** val api_pow_upstream : fprec -> (fl -> fl -> fl) -> fv -> fv -> fv **)

let api_pow_upstream p f x y =
  pow_shape (prec_of p) (emax_of p) f x y

(** val api_fmod : fprec -> (fl -> fl -> fl) -> fv -> fv -> fv **)

let api_fmod p f x y =
  fmod_gen (prec_of p) (emax_of p) (is_exact_prec p) f x y

(** val api_atan2 : fprec -> (fl -> fl -> fl) -> fv -> fv -> fv **)

let api_atan2 p f x y =
  atan2 (prec_of p) (emax_of p) (pi_up p) (atan2_precise p) f x y

(** val api_sqrt : fprec -> fv -> fv **)

let api_sqrt p v =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       (match v with
        | FNaN -> FNaN
        | FItv (lo, hi, hn) ->
          if flt_ltb prec emax hi (flt_neg_zero prec emax)
          then FNaN
          else let hn' =
                 (||) hn (flt_ltb prec emax lo (flt_neg_zero prec emax))
               in
               let lo' = flt_max prec emax lo (flt_neg_zero prec emax) in
               FItv ((Float_shim.f_sqrt prec emax Float_shim.NE lo'),
               (Float_shim.f_sqrt prec emax Float_shim.NE hi), hn'))
  else sqrt_outward (prec_of p) (emax_of p) v

(** val api_fabs : fprec -> fv -> fv **)

let api_fabs p v =
  fabs (prec_of p) (emax_of p) v

(** val api_floor : fprec -> fv -> fv **)

let api_floor p v =
  let prec = prec_of p in
  let emax = emax_of p in
  let rm = 0 in
  (match v with
   | FNaN -> FNaN
   | FItv (lo, hi, hn) ->
     FItv
       (((fun _ _ rm x -> if rm = 0 then Float_shim.f_floor x else if rm = 1 then Float_shim.f_ceil x else if rm = 2 then Float_shim.f_trunc x else Float_shim.f_round x)
          prec emax rm lo),
       ((fun _ _ rm x -> if rm = 0 then Float_shim.f_floor x else if rm = 1 then Float_shim.f_ceil x else if rm = 2 then Float_shim.f_trunc x else Float_shim.f_round x)
         prec emax rm hi),
       hn))

(** val api_ceil : fprec -> fv -> fv **)

let api_ceil p v =
  let prec = prec_of p in
  let emax = emax_of p in
  let rm = 1 in
  (match v with
   | FNaN -> FNaN
   | FItv (lo, hi, hn) ->
     FItv
       (((fun _ _ rm x -> if rm = 0 then Float_shim.f_floor x else if rm = 1 then Float_shim.f_ceil x else if rm = 2 then Float_shim.f_trunc x else Float_shim.f_round x)
          prec emax rm lo),
       ((fun _ _ rm x -> if rm = 0 then Float_shim.f_floor x else if rm = 1 then Float_shim.f_ceil x else if rm = 2 then Float_shim.f_trunc x else Float_shim.f_round x)
         prec emax rm hi),
       hn))

(** val api_trunc : fprec -> fv -> fv **)

let api_trunc p v =
  let prec = prec_of p in
  let emax = emax_of p in
  let rm = 2 in
  (match v with
   | FNaN -> FNaN
   | FItv (lo, hi, hn) ->
     FItv
       (((fun _ _ rm x -> if rm = 0 then Float_shim.f_floor x else if rm = 1 then Float_shim.f_ceil x else if rm = 2 then Float_shim.f_trunc x else Float_shim.f_round x)
          prec emax rm lo),
       ((fun _ _ rm x -> if rm = 0 then Float_shim.f_floor x else if rm = 1 then Float_shim.f_ceil x else if rm = 2 then Float_shim.f_trunc x else Float_shim.f_round x)
         prec emax rm hi),
       hn))

(** val api_round : fprec -> fv -> fv **)

let api_round p v =
  let prec = prec_of p in
  let emax = emax_of p in
  let rm = 3 in
  (match v with
   | FNaN -> FNaN
   | FItv (lo, hi, hn) ->
     FItv
       (((fun _ _ rm x -> if rm = 0 then Float_shim.f_floor x else if rm = 1 then Float_shim.f_ceil x else if rm = 2 then Float_shim.f_trunc x else Float_shim.f_round x)
          prec emax rm lo),
       ((fun _ _ rm x -> if rm = 0 then Float_shim.f_floor x else if rm = 1 then Float_shim.f_ceil x else if rm = 2 then Float_shim.f_trunc x else Float_shim.f_round x)
         prec emax rm hi),
       hn))

(** val api_next_float : fprec -> fl -> fl **)

let api_next_float p x =
  Float_shim.f_next (prec_of p) (emax_of p) x

(** val api_prev_float : fprec -> fl -> fl **)

let api_prev_float p x =
  Float_shim.f_prev (prec_of p) (emax_of p) x

(** val api_pi_up : fprec -> fl **)

let api_pi_up =
  pi_up

(** val api_remove_special :
    fprec -> special_float_mode -> fv -> fv option **)

let api_remove_special p m v =
  remove_special (prec_of p) (emax_of p) m v

(** val api_builtin_arity1_double :
    special_float_mode -> (fv -> fv) -> cval -> cval list **)

let api_builtin_arity1_double m f arg =
  arity1 (prec_of Double) (emax_of Double) prj64 inj64 m f arg

(** val api_builtin_arity2_double :
    special_float_mode -> (fv -> fv -> fv) -> cval -> cval -> cval list **)

let api_builtin_arity2_double m f a1 a2 =
  arity2 (prec_of Double) (emax_of Double) prj64 inj64 m f a1 a2

(** val api_builtin_arity1_float :
    special_float_mode -> (fv -> fv) -> cval -> cval list **)

let api_builtin_arity1_float m f arg =
  arity1 (prec_of Single) (emax_of Single) prj32 inj32 m f arg

(** val api_builtin_arity2_float :
    special_float_mode -> (fv -> fv -> fv) -> cval -> cval -> cval list **)

let api_builtin_arity2_float m f a1 a2 =
  arity2 (prec_of Single) (emax_of Single) prj32 inj32 m f a1 a2

(** val api_split_v : Zarith_shim.z -> split_val -> split_val list **)

let api_split_v =
  split_v

(** val api_aux_split : Zarith_shim.z -> split_val -> split_outcome **)

let api_aux_split =
  aux_split

(** val api_aux_split_upstream :
    Zarith_shim.z -> split_val -> split_outcome **)

let api_aux_split_upstream =
  aux_split_upstream

(** val api_add_watch :
    Zarith_shim.z option -> Zarith_shim.z option -> split_val -> split_val
    watch_outcome **)

let api_add_watch =
  add_watch

(** val api_add_watch_upstream :
    Zarith_shim.z option -> Zarith_shim.z option -> split_val -> split_val
    watch_outcome **)

let api_add_watch_upstream =
  add_watch_upstream

(** val api_abstract_min : Zarith_shim.z list -> Zarith_shim.z option **)

let api_abstract_min =
  abstract_min

(** val api_abstract_max : Zarith_shim.z list -> Zarith_shim.z option **)

let api_abstract_max =
  abstract_max

(** val api_interval_contract :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option **)

let api_interval_contract =
  interval_contract

(** val api_float_interval_contract : fprec -> fl -> fl -> fcontract **)

let api_float_interval_contract p mn mx =
  float_interval_contract (prec_of p) (emax_of p) mn mx

(** val api_exported_ops : Zarith_shim.z **)

let api_exported_ops =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
