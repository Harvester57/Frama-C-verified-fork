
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



module Pos =
 struct
  type mask =
  | IsNul
  | IsPos of Zarith_shim.z
  | IsNeg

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
        (fun q0 -> compare_cont r p q0)
        (fun q0 -> compare_cont 1 p q0)
        (fun _ -> 1)
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q0 -> compare_cont (-1) p q0)
        (fun q0 -> compare_cont r p q0)
        (fun _ -> 1)
        y)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun _ -> (-1))
        (fun _ -> (-1))
        (fun _ -> r)
        y)
      x

  (** val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1 **)

  let rec iter_op op p a =
    Zarith_shim.z_pos_case
      (fun p0 -> op a (iter_op op p0 (op a a)))
      (fun p0 -> iter_op op p0 (op a a))
      (fun _ -> a)
      p

  (** val to_nat : Zarith_shim.z -> int **)

  let to_nat x =
    iter_op (+) x (Stdlib.succ 0)
 end

module Coq_Pos =
 struct
  type mask = Pos.mask =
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
        (fun q0 -> double_mask (sub_mask p q0))
        (fun q0 -> succ_double_mask (sub_mask p q0))
        (fun _ -> IsPos (Zarith_shim.z_2p p))
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q0 -> succ_double_mask (sub_mask_carry p q0))
        (fun q0 -> double_mask (sub_mask p q0))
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
        (fun q0 -> succ_double_mask (sub_mask_carry p q0))
        (fun q0 -> double_mask (sub_mask p q0))
        (fun _ -> IsPos (Zarith_shim.z_pred_double p))
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q0 -> double_mask (sub_mask_carry p q0))
        (fun q0 -> succ_double_mask (sub_mask_carry p q0))
        (fun _ -> double_pred_mask p)
        y)
      (fun _ -> IsNeg)
      x

  (** val compare_cont : int -> Zarith_shim.z -> Zarith_shim.z -> int **)

  let rec compare_cont r x y =
    Zarith_shim.z_pos_case
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q0 -> compare_cont r p q0)
        (fun q0 -> compare_cont 1 p q0)
        (fun _ -> 1)
        y)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun q0 -> compare_cont (-1) p q0)
        (fun q0 -> compare_cont r p q0)
        (fun _ -> 1)
        y)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun _ -> (-1))
        (fun _ -> (-1))
        (fun _ -> r)
        y)
      x

  (** val size_nat : Zarith_shim.z -> int **)

  let rec size_nat p =
    Zarith_shim.z_pos_case
      (fun p0 -> Stdlib.succ (size_nat p0))
      (fun p0 -> Stdlib.succ (size_nat p0))
      (fun _ -> Stdlib.succ 0)
      p

  (** val gcdn : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let rec gcdn n a b =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun n0 ->
      Zarith_shim.z_pos_case
        (fun a' ->
        Zarith_shim.z_pos_case
          (fun b' ->
          (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
            (fun _ -> a)
            (fun _ ->
            gcdn n0
              ((fun a b -> Zarith_shim.z_max Zarith_shim.z_one (Zarith_shim.z_sub a b))
                b' a')
              a)
            (fun _ ->
            gcdn n0
              ((fun a b -> Zarith_shim.z_max Zarith_shim.z_one (Zarith_shim.z_sub a b))
                a' b')
              b)
            (Zarith_shim.z_compare a' b'))
          (fun b0 -> gcdn n0 a b0)
          (fun _ -> Zarith_shim.z_one)
          b)
        (fun a0 ->
        Zarith_shim.z_pos_case
          (fun _ -> gcdn n0 a0 b)
          (fun b0 -> Zarith_shim.z_2p (gcdn n0 a0 b0))
          (fun _ -> Zarith_shim.z_one)
          b)
        (fun _ -> Zarith_shim.z_one)
        a)
      n
 end

module Z =
 struct
 end

module Coq_Z =
 struct
  (** val to_nat : Zarith_shim.z -> int **)

  let to_nat z0 =
    Zarith_shim.z_case
      (fun _ -> 0)
      (fun p -> Pos.to_nat p)
      (fun _ -> 0)
      z0

  (** val pos_div_eucl :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

  let rec pos_div_eucl a b =
    Zarith_shim.z_pos_case
      (fun a' ->
      let (q0, r) = pos_div_eucl a' b in
      let r' =
        Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r)
          Zarith_shim.z_one
      in
      if Zarith_shim.z_ltb r' b
      then ((Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q0), r')
      else ((Zarith_shim.z_add
              (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q0)
              Zarith_shim.z_one),
             (Zarith_shim.z_sub r' b)))
      (fun a' ->
      let (q0, r) = pos_div_eucl a' b in
      let r' = Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r in
      if Zarith_shim.z_ltb r' b
      then ((Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q0), r')
      else ((Zarith_shim.z_add
              (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) q0)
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

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x :: l0 -> app (f x) (flat_map f l0)

(** val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1 **)

let rec fold_right f a0 = function
| [] -> a0
| b :: l0 -> f b (fold_right f a0 l0)

(** val existsb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec existsb f = function
| [] -> false
| a :: l0 -> (||) (f a) (existsb f l0)

(** val forallb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec forallb f = function
| [] -> true
| a :: l0 -> (&&) (f a) (forallb f l0)

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

(** val inject_Z : Zarith_shim.z -> q **)

let inject_Z x =
  { qnum = x; qden = Zarith_shim.z_one }

(** val qeq_bool : q -> q -> bool **)

let qeq_bool x y =
  Zarith_shim.z_eqb (Zarith_shim.z_mul x.qnum y.qden)
    (Zarith_shim.z_mul y.qnum x.qden)

(** val qle_bool : q -> q -> bool **)

let qle_bool x y =
  Zarith_shim.z_leb (Zarith_shim.z_mul x.qnum y.qden)
    (Zarith_shim.z_mul y.qnum x.qden)

(** val qplus : q -> q -> q **)

let qplus x y =
  { qnum =
    (Zarith_shim.z_add (Zarith_shim.z_mul x.qnum y.qden)
      (Zarith_shim.z_mul y.qnum x.qden));
    qden = (Zarith_shim.z_mul x.qden y.qden) }

(** val qmult : q -> q -> q **)

let qmult x y =
  { qnum = (Zarith_shim.z_mul x.qnum y.qnum); qden =
    (Zarith_shim.z_mul x.qden y.qden) }

(** val qopp : q -> q **)

let qopp x =
  { qnum = (Zarith_shim.z_opp x.qnum); qden = x.qden }

(** val qminus : q -> q -> q **)

let qminus x y =
  qplus x (qopp y)

(** val qinv : q -> q **)

let qinv x =
  Zarith_shim.z_case
    (fun _ -> { qnum = Zarith_shim.z_zero; qden =
    Zarith_shim.z_one })
    (fun p -> { qnum = x.qden; qden = p })
    (fun p -> { qnum = (Zarith_shim.z_opp x.qden); qden = p })
    x.qnum

(** val qdiv : q -> q -> q **)

let qdiv x y =
  qmult x (qinv y)

type fprec =
| Single
| Double

(** val prec_of : fprec -> Zarith_shim.z **)

let prec_of = function
| Single ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one))))
| Double ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val emax_of : fprec -> Zarith_shim.z **)

let emax_of = function
| Single ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))
| Double ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))

type flt = float

type relation =
| Lt
| Le
| Gt
| Ge
| Eq
| Ne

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

type truth =
| True
| False
| Unknown

(** val top_finite : Zarith_shim.z -> Zarith_shim.z -> fval **)

let top_finite prec emax =
  FItv ((flt_min_fin prec emax), (Float_shim.f_max_fin prec emax), false)

(** val is_finite : Zarith_shim.z -> Zarith_shim.z -> fval -> truth **)

let is_finite prec emax = function
| FNaN -> False
| FItv (lo, hi, has_nan) ->
  if (||) (flt_eqb prec emax hi (flt_neg_inf prec emax))
       (flt_eqb prec emax lo (flt_pos_inf prec emax))
  then False
  else if (||) ((||) has_nan (flt_eqb prec emax lo (flt_neg_inf prec emax)))
            (flt_eqb prec emax hi (flt_pos_inf prec emax))
       then Unknown
       else True

(** val is_infinite : Zarith_shim.z -> Zarith_shim.z -> fval -> truth **)

let is_infinite prec emax = function
| FNaN -> False
| FItv (lo, hi, has_nan) ->
  if (||) ((fun _ _ -> Float_shim.f_is_inf) prec emax lo)
       ((fun _ _ -> Float_shim.f_is_inf) prec emax hi)
  then if (&&) (flt_eqb prec emax lo hi) (negb has_nan) then True else Unknown
  else False

(** val is_not_nan : Zarith_shim.z -> Zarith_shim.z -> fval -> truth **)

let is_not_nan _ _ = function
| FNaN -> False
| FItv (_, _, has_nan) -> if has_nan then Unknown else True

type status =
| STrue
| SFalse
| SUnknown

(** val status_eqb : status -> status -> bool **)

let status_eqb a b =
  match a with
  | STrue -> (match b with
              | STrue -> true
              | _ -> false)
  | SFalse -> (match b with
               | SFalse -> true
               | _ -> false)
  | SUnknown -> (match b with
                 | SUnknown -> true
                 | _ -> false)

(** val st_not : status -> status **)

let st_not = function
| STrue -> SFalse
| SFalse -> STrue
| SUnknown -> SUnknown

(** val st_implies : status -> status -> status **)

let st_implies a p =
  match a with
  | STrue -> p
  | SFalse -> STrue
  | SUnknown -> (match p with
                 | STrue -> STrue
                 | _ -> SUnknown)

(** val st_weaken : status -> status **)

let st_weaken s = match s with
| SFalse -> SUnknown
| _ -> s

(** val of_truth : truth -> status **)

let of_truth = function
| True -> STrue
| False -> SFalse
| Unknown -> SUnknown

type consolidated =
| CValid
| CInvalid
| CUnknown
| CNone

type emission = { em_status : status; em_hyps : bool list }

(** val consolidate : emission option -> consolidated **)

let consolidate = function
| Some em ->
  (match em.em_status with
   | STrue -> if forallb (fun h -> h) em.em_hyps then CValid else CUnknown
   | SFalse -> CInvalid
   | SUnknown -> CUnknown)
| None -> CNone

(** val narrow :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom **)

let narrow prec emax v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> Value FNaN
     | FItv (_, _, n2) -> if n2 then Value FNaN else Bottom)
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> if n1 then Value FNaN else Bottom
     | FItv (lo2, hi2, n2) ->
       let lo = flt_max prec emax lo1 lo2 in
       let hi = flt_min prec emax hi1 hi2 in
       let hn = (&&) n1 n2 in
       if flt_leb prec emax lo hi
       then Value (FItv (lo, hi, hn))
       else if hn then Value FNaN else Bottom)

(** val flt_ieee_ltb :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_ieee_ltb prec emax x y =
  match (fun _ _ -> Float_shim.f_ieee_compare) prec emax x y with
  | Some c ->
    ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
       (fun _ -> false)
       (fun _ -> true)
       (fun _ -> false)
       c)
  | None -> false

(** val flt_ieee_leb :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_ieee_leb prec emax x y =
  match (fun _ _ -> Float_shim.f_ieee_compare) prec emax x y with
  | Some c ->
    ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
       (fun _ -> true)
       (fun _ -> true)
       (fun _ -> false)
       c)
  | None -> false

(** val flt_ieee_eqb :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> bool **)

let flt_ieee_eqb prec emax x y =
  match (fun _ _ -> Float_shim.f_ieee_compare) prec emax x y with
  | Some c ->
    ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
       (fun _ -> true)
       (fun _ -> false)
       (fun _ -> false)
       c)
  | None -> false

(** val inv_truth : truth -> truth **)

let inv_truth = function
| True -> False
| False -> True
| Unknown -> Unknown

(** val forward_eq :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth **)

let forward_eq prec emax b1 e1 b2 e2 =
  if (||) (flt_ieee_ltb prec emax e2 b1) (flt_ieee_ltb prec emax e1 b2)
  then False
  else if (&&) (flt_ieee_eqb prec emax b1 e1) (flt_ieee_eqb prec emax b2 e2)
       then True
       else Unknown

(** val forward_le :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth **)

let forward_le prec emax b1 e1 b2 e2 =
  if flt_ieee_leb prec emax e1 b2
  then True
  else if flt_ieee_ltb prec emax e2 b1 then False else Unknown

(** val forward_lt :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth **)

let forward_lt prec emax b1 e1 b2 e2 =
  if flt_ieee_ltb prec emax e1 b2
  then True
  else if flt_ieee_leb prec emax e2 b1 then False else Unknown

(** val forward_comp :
    Zarith_shim.z -> Zarith_shim.z -> relation -> fval -> fval -> truth **)

let forward_comp prec emax op v1 v2 =
  match v1 with
  | FNaN -> (match op with
             | Ne -> True
             | _ -> False)
  | FItv (b1, e1, n1) ->
    (match v2 with
     | FNaN -> (match op with
                | Ne -> True
                | _ -> False)
     | FItv (b2, e2, n2) ->
       let r =
         match op with
         | Lt -> forward_lt prec emax b1 e1 b2 e2
         | Le -> forward_le prec emax b1 e1 b2 e2
         | Gt -> forward_lt prec emax b2 e2 b1 e1
         | Ge -> forward_le prec emax b2 e2 b1 e1
         | Eq -> forward_eq prec emax b1 e1 b2 e2
         | Ne -> inv_truth (forward_eq prec emax b1 e1 b2 e2)
       in
       if (||) n1 n2
       then (match op with
             | Ne -> (match r with
                      | True -> True
                      | _ -> Unknown)
             | _ -> (match r with
                     | True -> Unknown
                     | x -> x))
       else r)

(** val backward_is_nan :
    Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval or_bottom **)

let backward_is_nan _ _ positive0 = function
| FNaN -> if positive0 then Value FNaN else Bottom
| FItv (b, e, b0) ->
  if b0
  then if positive0 then Value FNaN else Value (FItv (b, e, false))
  else if positive0 then Bottom else Value (FItv (b, e, false))

(** val backward_is_finite :
    Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval or_bottom **)

let backward_is_finite prec emax positive0 v = match v with
| FNaN -> if positive0 then Bottom else Value FNaN
| FItv (b, e, hn) ->
  if positive0
  then narrow prec emax (top_finite prec emax) v
  else if (fun _ _ -> Float_shim.f_is_inf) prec emax b
       then if (fun _ _ -> Float_shim.f_is_inf) prec emax e
            then Value (FItv (b, e, hn))
            else Value (FItv (b, b, hn))
       else if (fun _ _ -> Float_shim.f_is_inf) prec emax e
            then Value (FItv (e, e, hn))
            else if hn then Value FNaN else Bottom

(** val pinf_itv : Zarith_shim.z -> Zarith_shim.z -> fval **)

let pinf_itv prec emax =
  FItv ((flt_pos_inf prec emax), (flt_pos_inf prec emax), false)

(** val minf_itv : Zarith_shim.z -> Zarith_shim.z -> fval **)

let minf_itv prec emax =
  FItv ((flt_neg_inf prec emax), (flt_neg_inf prec emax), false)

(** val a_is_finite : Zarith_shim.z -> Zarith_shim.z -> fval -> status **)

let a_is_finite prec emax v =
  of_truth (is_finite prec emax v)

(** val a_is_infinite : Zarith_shim.z -> Zarith_shim.z -> fval -> status **)

let a_is_infinite prec emax v =
  of_truth (is_infinite prec emax v)

(** val a_is_nan : Zarith_shim.z -> Zarith_shim.z -> fval -> status **)

let a_is_nan prec emax v =
  st_not (of_truth (is_not_nan prec emax v))

(** val a_is_plus_infinity :
    Zarith_shim.z -> Zarith_shim.z -> fval -> status **)

let a_is_plus_infinity prec emax v =
  of_truth (forward_comp prec emax Eq v (pinf_itv prec emax))

(** val a_is_minus_infinity :
    Zarith_shim.z -> Zarith_shim.z -> fval -> status **)

let a_is_minus_infinity prec emax v =
  of_truth (forward_comp prec emax Eq v (minf_itv prec emax))

(** val reduce_is_finite :
    Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval or_bottom **)

let reduce_is_finite =
  backward_is_finite

(** val reduce_is_nan :
    Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval or_bottom **)

let reduce_is_nan =
  backward_is_nan

(** val qmin : q -> q -> q **)

let qmin a b =
  if qle_bool a b then a else b

(** val qmax : q -> q -> q **)

let qmax a b =
  if qle_bool a b then b else a

(** val qabs : q -> q **)

let qabs x =
  qmax x (qopp x)

type ritv =
| RBot
| RItv of q option * q option

(** val r_top : ritv **)

let r_top =
  RItv (None, None)

(** val r_single : q -> ritv **)

let r_single q0 =
  RItv ((Some q0), (Some q0))

(** val r_range : q -> q -> ritv **)

let r_range lo hi =
  RItv ((Some lo), (Some hi))

(** val omap2 : (q -> q -> q) -> q option -> q option -> q option **)

let omap2 f a b =
  match a with
  | Some x -> (match b with
               | Some y -> Some (f x y)
               | None -> None)
  | None -> None

(** val r_add : ritv -> ritv -> ritv **)

let r_add a b =
  match a with
  | RBot -> RBot
  | RItv (l1, h1) ->
    (match b with
     | RBot -> RBot
     | RItv (l2, h2) -> RItv ((omap2 qplus l1 l2), (omap2 qplus h1 h2)))

(** val r_neg : ritv -> ritv **)

let r_neg = function
| RBot -> RBot
| RItv (l, h) -> RItv ((option_map qopp h), (option_map qopp l))

(** val r_sub : ritv -> ritv -> ritv **)

let r_sub a b =
  r_add a (r_neg b)

(** val r_scale_nonneg : q -> ritv -> ritv **)

let r_scale_nonneg c = function
| RBot -> RBot
| RItv (l, h) -> RItv ((option_map (qmult c) l), (option_map (qmult c) h))

(** val r_scale : q -> ritv -> ritv **)

let r_scale c a =
  if qle_bool { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one } c
  then r_scale_nonneg c a
  else r_neg (r_scale_nonneg (qopp c) a)

(** val omin : q option -> q option -> q option **)

let omin a b =
  match a with
  | Some x -> (match b with
               | Some y -> Some (qmin x y)
               | None -> None)
  | None -> None

(** val omax : q option -> q option -> q option **)

let omax a b =
  match a with
  | Some x -> (match b with
               | Some y -> Some (qmax x y)
               | None -> None)
  | None -> None

(** val omin_hi : q option -> q option -> q option **)

let omin_hi a b =
  match a with
  | Some x -> (match b with
               | Some y -> Some (qmin x y)
               | None -> Some x)
  | None -> b

(** val omax_lo : q option -> q option -> q option **)

let omax_lo a b =
  match a with
  | Some x -> (match b with
               | Some y -> Some (qmax x y)
               | None -> Some x)
  | None -> b

(** val r_min : ritv -> ritv -> ritv **)

let r_min a b =
  match a with
  | RBot -> RBot
  | RItv (l1, h1) ->
    (match b with
     | RBot -> RBot
     | RItv (l2, h2) -> RItv ((omin l1 l2), (omin_hi h1 h2)))

(** val r_max : ritv -> ritv -> ritv **)

let r_max a b =
  match a with
  | RBot -> RBot
  | RItv (l1, h1) ->
    (match b with
     | RBot -> RBot
     | RItv (l2, h2) -> RItv ((omax_lo l1 l2), (omax h1 h2)))

(** val r_abs : ritv -> ritv **)

let r_abs a =
  r_max a (r_neg a)

(** val r_divc : ritv -> q -> ritv **)

let r_divc a c =
  if qeq_bool c { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  then (match a with
        | RBot -> RBot
        | RItv (_, _) -> r_top)
  else r_scale (qinv c) a

(** val q_div : q -> q -> q option **)

let q_div x c =
  if qeq_bool c { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  then None
  else Some (qdiv x c)

type rrel =
| QLt
| QLe
| QGt
| QGe
| QEq
| QNe

(** val qlt_b : q -> q -> bool **)

let qlt_b a b =
  negb (qle_bool b a)

(** val r_lt : ritv -> ritv -> status **)

let r_lt a b =
  match a with
  | RBot -> SUnknown
  | RItv (lo, hi) ->
    (match lo with
     | Some l1 ->
       (match hi with
        | Some h1 ->
          (match b with
           | RBot -> SUnknown
           | RItv (lo0, hi0) ->
             (match lo0 with
              | Some l2 ->
                if qlt_b h1 l2
                then STrue
                else (match a with
                      | RBot -> SUnknown
                      | RItv (lo1, _) ->
                        (match lo1 with
                         | Some l3 ->
                           (match b with
                            | RBot -> SUnknown
                            | RItv (_, hi1) ->
                              (match hi1 with
                               | Some h2 ->
                                 if qle_bool h2 l3 then SFalse else SUnknown
                               | None -> SUnknown))
                         | None -> SUnknown))
              | None ->
                (match hi0 with
                 | Some h2 -> if qle_bool h2 l1 then SFalse else SUnknown
                 | None -> SUnknown)))
        | None ->
          (match b with
           | RBot -> SUnknown
           | RItv (_, hi0) ->
             (match hi0 with
              | Some h2 -> if qle_bool h2 l1 then SFalse else SUnknown
              | None -> SUnknown)))
     | None ->
       (match hi with
        | Some h1 ->
          (match b with
           | RBot -> SUnknown
           | RItv (lo0, _) ->
             (match lo0 with
              | Some l2 ->
                if qlt_b h1 l2
                then STrue
                else (match a with
                      | RBot -> SUnknown
                      | RItv (lo1, _) ->
                        (match lo1 with
                         | Some l1 ->
                           (match b with
                            | RBot -> SUnknown
                            | RItv (_, hi0) ->
                              (match hi0 with
                               | Some h2 ->
                                 if qle_bool h2 l1 then SFalse else SUnknown
                               | None -> SUnknown))
                         | None -> SUnknown))
              | None -> SUnknown))
        | None -> SUnknown))

(** val r_le : ritv -> ritv -> status **)

let r_le a b =
  match a with
  | RBot -> SUnknown
  | RItv (lo, hi) ->
    (match lo with
     | Some l1 ->
       (match hi with
        | Some h1 ->
          (match b with
           | RBot -> SUnknown
           | RItv (lo0, hi0) ->
             (match lo0 with
              | Some l2 ->
                if qle_bool h1 l2
                then STrue
                else (match a with
                      | RBot -> SUnknown
                      | RItv (lo1, _) ->
                        (match lo1 with
                         | Some l3 ->
                           (match b with
                            | RBot -> SUnknown
                            | RItv (_, hi1) ->
                              (match hi1 with
                               | Some h2 ->
                                 if qlt_b h2 l3 then SFalse else SUnknown
                               | None -> SUnknown))
                         | None -> SUnknown))
              | None ->
                (match hi0 with
                 | Some h2 -> if qlt_b h2 l1 then SFalse else SUnknown
                 | None -> SUnknown)))
        | None ->
          (match b with
           | RBot -> SUnknown
           | RItv (_, hi0) ->
             (match hi0 with
              | Some h2 -> if qlt_b h2 l1 then SFalse else SUnknown
              | None -> SUnknown)))
     | None ->
       (match hi with
        | Some h1 ->
          (match b with
           | RBot -> SUnknown
           | RItv (lo0, _) ->
             (match lo0 with
              | Some l2 ->
                if qle_bool h1 l2
                then STrue
                else (match a with
                      | RBot -> SUnknown
                      | RItv (lo1, _) ->
                        (match lo1 with
                         | Some l1 ->
                           (match b with
                            | RBot -> SUnknown
                            | RItv (_, hi0) ->
                              (match hi0 with
                               | Some h2 ->
                                 if qlt_b h2 l1 then SFalse else SUnknown
                               | None -> SUnknown))
                         | None -> SUnknown))
              | None -> SUnknown))
        | None -> SUnknown))

(** val r_eq : ritv -> ritv -> status **)

let r_eq a b =
  match a with
  | RBot -> SUnknown
  | RItv (lo, hi) ->
    (match lo with
     | Some l1 ->
       (match hi with
        | Some h1 ->
          (match b with
           | RBot -> SUnknown
           | RItv (lo0, hi0) ->
             (match lo0 with
              | Some l2 ->
                (match hi0 with
                 | Some h2 ->
                   if (&&) ((&&) (qeq_bool l1 h1) (qeq_bool l2 h2))
                        (qeq_bool h1 l2)
                   then STrue
                   else if (||) (qlt_b h1 l2) (qlt_b h2 l1)
                        then SFalse
                        else SUnknown
                 | None -> if qlt_b h1 l2 then SFalse else SUnknown)
              | None ->
                (match hi0 with
                 | Some h2 -> if qlt_b h2 l1 then SFalse else SUnknown
                 | None -> SUnknown)))
        | None ->
          (match b with
           | RBot -> SUnknown
           | RItv (_, hi0) ->
             (match hi0 with
              | Some h2 -> if qlt_b h2 l1 then SFalse else SUnknown
              | None -> SUnknown)))
     | None ->
       (match hi with
        | Some h1 ->
          (match b with
           | RBot -> SUnknown
           | RItv (lo0, _) ->
             (match lo0 with
              | Some l2 -> if qlt_b h1 l2 then SFalse else SUnknown
              | None -> SUnknown))
        | None -> SUnknown))

(** val r_cmp : rrel -> ritv -> ritv -> status **)

let r_cmp r a b =
  match r with
  | QLt -> r_lt a b
  | QLe -> r_le a b
  | QGt -> r_lt b a
  | QGe -> r_le b a
  | QEq -> r_eq a b
  | QNe -> st_not (r_eq a b)

type rexpr =
| EVar
| EConst of q
| EAdd of rexpr * rexpr
| ESub of rexpr * rexpr
| EScale of q * rexpr
| EDivC of rexpr * q

(** val ceval : rexpr -> Zarith_shim.z -> q option **)

let rec ceval e i =
  match e with
  | EVar -> Some (inject_Z i)
  | EConst q0 -> Some q0
  | EAdd (e1, e2) ->
    (match ceval e1 i with
     | Some x ->
       (match ceval e2 i with
        | Some y -> Some (qplus x y)
        | None -> None)
     | None -> None)
  | ESub (e1, e2) ->
    (match ceval e1 i with
     | Some x ->
       (match ceval e2 i with
        | Some y -> Some (qminus x y)
        | None -> None)
     | None -> None)
  | EScale (c, e1) -> option_map (qmult c) (ceval e1 i)
  | EDivC (e1, c) ->
    (match ceval e1 i with
     | Some x -> q_div x c
     | None -> None)

type nval =
| NBot
| NReal of ritv
| NTop

(** val lift1 : bool -> (ritv -> ritv) -> nval -> nval **)

let lift1 upstream f = function
| NBot -> if upstream then NTop else NBot
| NReal r -> NReal (f r)
| NTop -> NTop

(** val lift2 : bool -> (ritv -> ritv -> ritv) -> nval -> nval -> nval **)

let lift2 upstream f a b =
  match a with
  | NBot -> if upstream then NTop else NBot
  | NReal x ->
    (match b with
     | NBot -> if upstream then NTop else NBot
     | NReal y -> NReal (f x y)
     | NTop -> NTop)
  | NTop -> (match b with
             | NBot -> if upstream then NTop else NBot
             | _ -> NTop)

(** val aeval : bool -> Zarith_shim.z -> Zarith_shim.z -> rexpr -> nval **)

let rec aeval upstream lo hi = function
| EVar ->
  if Zarith_shim.z_leb lo hi
  then NReal (r_range (inject_Z lo) (inject_Z hi))
  else NBot
| EConst q0 -> NReal (r_single q0)
| EAdd (e1, e2) ->
  lift2 upstream r_add (aeval upstream lo hi e1) (aeval upstream lo hi e2)
| ESub (e1, e2) ->
  lift2 upstream r_sub (aeval upstream lo hi e1) (aeval upstream lo hi e2)
| EScale (c, e1) -> lift1 upstream (r_scale c) (aeval upstream lo hi e1)
| EDivC (e1, c) ->
  lift1 upstream (fun r -> r_divc r c) (aeval upstream lo hi e1)

(** val backward_left : nval -> nval -> nval option **)

let backward_left v _ =
  match v with
  | NTop -> None
  | _ -> Some v

(** val extremum_upstream :
    Zarith_shim.z -> Zarith_shim.z -> rexpr -> nval option **)

let extremum_upstream lo hi e =
  let r = aeval true lo hi e in
  let below = aeval true lo (Zarith_shim.z_sub lo Zarith_shim.z_one) e in
  let above = aeval true (Zarith_shim.z_add hi Zarith_shim.z_one) hi e in
  (match backward_left below r with
   | Some _ ->
     (match backward_left above r with
      | Some _ -> Some r
      | None -> None)
   | None -> None)

(** val extremum_fixed :
    Zarith_shim.z -> Zarith_shim.z -> rexpr -> nval option **)

let extremum_fixed lo hi e =
  Some (aeval false lo hi e)

(** val cmax_from : rexpr -> Zarith_shim.z -> int -> q -> q option **)

let rec cmax_from e i n acc =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> Some acc)
    (fun n' ->
    match ceval e i with
    | Some q0 ->
      cmax_from e (Zarith_shim.z_add i Zarith_shim.z_one) n' (qmax acc q0)
    | None -> None)
    n

(** val cmax : rexpr -> Zarith_shim.z -> Zarith_shim.z -> q option **)

let cmax e lo hi =
  match ceval e lo with
  | Some q0 ->
    cmax_from e (Zarith_shim.z_add lo Zarith_shim.z_one)
      (Coq_Z.to_nat (Zarith_shim.z_sub hi lo)) q0
  | None -> None

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

(** val opt_map2 :
    ('a1 -> 'a2 -> 'a3) -> 'a1 option -> 'a2 option -> 'a3 option **)

let opt_map2 f o1 o2 =
  match o1 with
  | Some a -> (match o2 with
               | Some b -> Some (f a b)
               | None -> None)
  | None -> None

(** val min_le_elt : Zarith_shim.z option -> Zarith_shim.z -> bool **)

let min_le_elt mn elt =
  match mn with
  | Some m -> Zarith_shim.z_leb m elt
  | None -> true

(** val max_ge_elt : Zarith_shim.z option -> Zarith_shim.z -> bool **)

let max_ge_elt mx elt =
  match mx with
  | Some m -> Zarith_shim.z_geb m elt
  | None -> true

(** val top : itv **)

let top =
  { min = None; max = None; rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val inject_singleton : Zarith_shim.z -> itv **)

let inject_singleton e =
  { min = (Some e); max = (Some e); rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv **)

let inject_range mn mx =
  { min = mn; max = mx; rem = Zarith_shim.z_zero; modu = Zarith_shim.z_one }

(** val mem : Zarith_shim.z -> itv -> bool **)

let mem x t =
  (&&)
    ((&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod x t.modu) t.rem)
      (min_le_elt t.min x))
    (max_ge_elt t.max x)

type bkind =
| KHeap
| KStack
| KGlobal

(** val bkind_eqb : bkind -> bkind -> bool **)

let bkind_eqb a b =
  match a with
  | KHeap -> (match b with
              | KHeap -> true
              | _ -> false)
  | KStack -> (match b with
               | KStack -> true
               | _ -> false)
  | KGlobal -> (match b with
                | KGlobal -> true
                | _ -> false)

type alife = { may_alive : bool; may_dead : bool }

type astate = { a_kind : (Zarith_shim.z -> bkind);
                a_life : (Zarith_shim.z -> alife);
                a_alloc : Zarith_shim.z list }

type aptr = (Zarith_shim.z * itv) list

(** val itv_is_zero : itv -> bool **)

let itv_is_zero t =
  match t.min with
  | Some z0 ->
    (Zarith_shim.z_case
       (fun _ ->
       match t.max with
       | Some z1 ->
         (Zarith_shim.z_case
            (fun _ -> true)
            (fun _ -> false)
            (fun _ -> false)
            z1)
       | None -> false)
       (fun _ -> false)
       (fun _ -> false)
       z0)
  | None -> false

(** val itv_contains_zero : itv -> bool **)

let itv_contains_zero t =
  mem Zarith_shim.z_zero t

(** val result_of : (bool * bool) -> status **)

let result_of = function
| (b, b0) -> if b then STrue else if b0 then SUnknown else SFalse

(** val freeable_step_upstream :
    astate -> (Zarith_shim.z * itv) -> (bool * bool) -> bool * bool **)

let freeable_step_upstream a bt acc =
  let (b, t) = bt in
  let (all_ok, one_ok) = acc in
  if (&&) (bkind_eqb (a.a_kind b) KHeap)
       (existsb (Zarith_shim.z_eqb b) a.a_alloc)
  then (((&&) all_ok (itv_is_zero t)), ((||) one_ok (itv_contains_zero t)))
  else (false, one_ok)

(** val freeable_upstream : astate -> aptr -> status **)

let freeable_upstream a p =
  result_of (fold_right (freeable_step_upstream a) (true, false) p)

(** val freeable_step :
    astate -> (Zarith_shim.z * itv) -> (bool * bool) -> bool * bool **)

let freeable_step a bt acc =
  let (b, t) = bt in
  let (all_ok, one_ok) = acc in
  let l = a.a_life b in
  if (&&)
       ((&&) (bkind_eqb (a.a_kind b) KHeap)
         (existsb (Zarith_shim.z_eqb b) a.a_alloc))
       l.may_alive
  then (((&&) ((&&) all_ok (itv_is_zero t)) (negb l.may_dead)),
         ((||) one_ok (itv_contains_zero t)))
  else (false, one_ok)

(** val freeable_fixed : astate -> aptr -> status **)

let freeable_fixed a p =
  result_of (fold_right (freeable_step a) (true, false) p)

(** val allocable_fixed : astate -> Zarith_shim.z list -> status **)

let allocable_fixed a bs =
  if forallb (fun b -> negb (a.a_life b).may_alive) bs
  then STrue
  else if forallb (fun b -> negb (a.a_life b).may_dead) bs
       then (match bs with
             | [] -> STrue
             | _ :: _ -> SFalse)
       else SUnknown

(** val fresh_fixed : astate -> astate -> Zarith_shim.z -> status **)

let fresh_fixed old here b =
  let lo = old.a_life b in
  let lh = here.a_life b in
  if (&&) (negb lo.may_alive) (negb lh.may_dead)
  then STrue
  else if (||) (negb lo.may_dead) (negb lh.may_alive)
       then SFalse
       else SUnknown

type abyte = { ab_val : bool; ab_uninit : bool; ab_esc : bool }

(** val a_initialized : abyte list -> status **)

let a_initialized bs =
  if forallb (fun b -> negb b.ab_uninit) bs
  then STrue
  else if existsb (fun b ->
            (&&) ((&&) b.ab_uninit (negb b.ab_val)) (negb b.ab_esc)) bs
       then SFalse
       else SUnknown

(** val a_dangling : abyte list -> status **)

let a_dangling bs = match bs with
| [] -> STrue
| _ :: _ ->
  if forallb (fun b ->
       (&&) ((&&) b.ab_esc (negb b.ab_val)) (negb b.ab_uninit)) bs
  then STrue
  else if existsb (fun b -> negb b.ab_esc) bs then SFalse else SUnknown

(** val reduce_byte_init : abyte -> abyte option **)

let reduce_byte_init b =
  if (||) b.ab_val b.ab_esc
  then Some { ab_val = b.ab_val; ab_uninit = false; ab_esc = b.ab_esc }
  else None

(** val reduce_byte_dangling : abyte -> abyte option **)

let reduce_byte_dangling b =
  if b.ab_esc
  then Some { ab_val = false; ab_uninit = false; ab_esc = true }
  else None

(** val map_opt :
    (abyte -> abyte option) -> abyte list -> abyte list option **)

let rec map_opt f = function
| [] -> Some []
| x :: r ->
  (match f x with
   | Some y ->
     (match map_opt f r with
      | Some r' -> Some (y :: r')
      | None -> None)
   | None -> None)

(** val apply_frees : astate -> Zarith_shim.z list -> astate **)

let apply_frees a bs =
  { a_kind = a.a_kind; a_life = (fun b ->
    if existsb (Zarith_shim.z_eqb b) bs
    then { may_alive =
           ((&&) (a.a_life b).may_alive
             (negb
               (match bs with
                | [] -> false
                | _ :: l -> (match l with
                             | [] -> true
                             | _ :: _ -> false))));
           may_dead = true }
    else a.a_life b); a_alloc = a.a_alloc }

type binding = { b_start : Zarith_shim.z; b_stop : Zarith_shim.z;
                 b_value : Zarith_shim.z; b_vsize : Zarith_shim.z;
                 b_voffset : Zarith_shim.z }

type offsetmap = binding list

(** val overlaps : Zarith_shim.z -> Zarith_shim.z -> binding -> bool **)

let overlaps mn mx bd =
  (&&) (Zarith_shim.z_leb mn bd.b_stop) (Zarith_shim.z_leb bd.b_start mx)

(** val under_upstream :
    offsetmap -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z list **)

let under_upstream om mn mx modu0 size =
  fold_right (fun bd acc ->
    if (&&)
         ((&&)
           ((&&) (overlaps mn mx bd)
             (Zarith_shim.z_eqb bd.b_voffset Zarith_shim.z_zero))
           (Zarith_shim.z_eqb bd.b_vsize size))
         (Zarith_shim.z_eqb
           (Zarith_shim.z_fmod (Zarith_shim.z_sub bd.b_start mn) modu0)
           Zarith_shim.z_zero)
    then bd.b_value :: acc
    else acc) [] om

(** val first_read :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let first_read mn modu0 start =
  if Zarith_shim.z_leb start mn
  then mn
  else Zarith_shim.z_add mn
         (Zarith_shim.z_mul
           (Zarith_shim.z_fdiv
             (Zarith_shim.z_sub
               (Zarith_shim.z_add (Zarith_shim.z_sub start mn) modu0)
               Zarith_shim.z_one)
             modu0)
           modu0)

(** val binding_ok :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    binding -> bool **)

let binding_ok mn mx modu0 size bd =
  let o = first_read mn modu0 bd.b_start in
  (&&)
    ((&&)
      ((&&)
        ((&&) (Zarith_shim.z_eqb bd.b_voffset Zarith_shim.z_zero)
          (Zarith_shim.z_eqb bd.b_vsize size))
        (Zarith_shim.z_leb o mx))
      (Zarith_shim.z_leb
        (Zarith_shim.z_sub (Zarith_shim.z_add o size) Zarith_shim.z_one)
        bd.b_stop))
    (Zarith_shim.z_eqb
      (Zarith_shim.z_fmod (Zarith_shim.z_sub o bd.b_start) size)
      Zarith_shim.z_zero)

(** val under_fixed :
    offsetmap -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z list **)

let under_fixed om mn mx modu0 size =
  fold_right (fun bd acc ->
    if binding_ok mn mx modu0 size bd then bd.b_value :: acc else acc) [] om

(** val add : itv -> itv -> itv **)

let add t1 t2 =
  let m = Zarith_shim.z_gcd t1.modu t2.modu in
  let r = Zarith_shim.z_fmod (Zarith_shim.z_add t1.rem t2.rem) m in
  let mn = opt_map2 Zarith_shim.z_add t1.min t2.min in
  let mx = opt_map2 Zarith_shim.z_add t1.max t2.max in
  { min = mn; max = mx; rem = r; modu = m }

type label =
| LHere
| LPre
| LOld
| LPost
| LLoopEntry
| LLoopCurrent
| LInit
| LC of int

type term =
| TConst of Zarith_shim.z
| TCell of Zarith_shim.z
| TAdd of term * term
| TAt of label * term

type cmem = Zarith_shim.z -> Zarith_shim.z

type cenv = label -> cmem option

(** val ceval0 : cenv -> label -> term -> Zarith_shim.z option **)

let rec ceval0 e here = function
| TConst z0 -> Some z0
| TCell x -> (match e here with
              | Some m -> Some (m x)
              | None -> None)
| TAdd (t1, t2) ->
  (match ceval0 e here t1 with
   | Some a ->
     (match ceval0 e here t2 with
      | Some b -> Some (Zarith_shim.z_add a b)
      | None -> None)
   | None -> None)
| TAt (l, t1) -> ceval0 e l t1

type amem = Zarith_shim.z -> itv

type aenv = label -> amem option

(** val aeval0 : aenv -> label -> term -> itv option **)

let rec aeval0 a here = function
| TConst z0 -> Some (inject_singleton z0)
| TCell x -> (match a here with
              | Some am -> Some (am x)
              | None -> None)
| TAdd (t1, t2) ->
  (match aeval0 a here t1 with
   | Some i1 ->
     (match aeval0 a here t2 with
      | Some i2 -> Some (add i1 i2)
      | None -> None)
   | None -> None)
| TAt (l, t1) -> aeval0 a l t1

(** val a_le : itv option -> itv option -> status **)

let a_le o1 o2 =
  match o1 with
  | Some t1 ->
    (match o2 with
     | Some t2 ->
       (match t1.max with
        | Some h1 ->
          (match t2.min with
           | Some l2 ->
             if Zarith_shim.z_leb h1 l2
             then STrue
             else (match t1.min with
                   | Some l1 ->
                     (match t2.max with
                      | Some h2 ->
                        if Zarith_shim.z_ltb h2 l1 then SFalse else SUnknown
                      | None -> SUnknown)
                   | None -> SUnknown)
           | None ->
             (match t1.min with
              | Some l1 ->
                (match t2.max with
                 | Some h2 ->
                   if Zarith_shim.z_ltb h2 l1 then SFalse else SUnknown
                 | None -> SUnknown)
              | None -> SUnknown))
        | None ->
          (match t1.min with
           | Some l1 ->
             (match t2.max with
              | Some h2 ->
                if Zarith_shim.z_ltb h2 l1 then SFalse else SUnknown
              | None -> SUnknown)
           | None -> SUnknown))
     | None -> SUnknown)
  | None -> SUnknown

(** val eval_le_at : aenv -> term -> term -> status **)

let eval_le_at a t1 t2 =
  a_le (aeval0 a LHere t1) (aeval0 a LHere t2)

(** val havoc : amem -> Zarith_shim.z list -> amem **)

let havoc a cells x =
  if existsb (Zarith_shim.z_eqb x) cells then top else a x

(** val active_behaviors : status list -> bool list **)

let active_behaviors assumes =
  map (fun s -> negb (status_eqb s SFalse)) assumes

(** val behavior_clause_status : status -> status -> status **)

let behavior_clause_status =
  st_implies

(** val refine_active : bool -> status -> bool option **)

let refine_active per_behavior = function
| STrue -> Some true
| SFalse -> None
| SUnknown -> Some per_behavior

(** val per_behavior_status_upstream : status -> status -> status **)

let per_behavior_status_upstream a p =
  match refine_active true a with
  | Some b -> if b then p else st_weaken p
  | None -> STrue

(** val for_behavior_annot_upstream : status -> status -> status **)

let for_behavior_annot_upstream in_behavior p =
  match in_behavior with
  | SFalse -> STrue
  | _ -> p

(** val for_behavior_annot : status -> status -> status **)

let for_behavior_annot =
  st_implies

(** val use_spec_post_upstream : status -> bool -> emission option **)

let use_spec_post_upstream e _ =
  Some { em_status = e; em_hyps = [] }

(** val use_spec_post : status -> bool -> emission option **)

let use_spec_post e assigns_verified =
  Some { em_status = e; em_hyps = (assigns_verified :: []) }

(** val incl_b : Zarith_shim.z list -> Zarith_shim.z list -> bool **)

let incl_b l1 l2 =
  forallb (fun x -> existsb (Zarith_shim.z_eqb x) l2) l1

(** val found_deps :
    (Zarith_shim.z -> Zarith_shim.z list) -> Zarith_shim.z list ->
    Zarith_shim.z list **)

let found_deps =
  flat_map

(** val check_from_upstream :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list ->
    (Zarith_shim.z -> Zarith_shim.z list) -> status **)

let check_from_upstream under _ stated deps =
  if incl_b (found_deps deps under) stated then STrue else SUnknown

(** val check_from :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list ->
    (Zarith_shim.z -> Zarith_shim.z list) -> status **)

let check_from _ over stated deps =
  if incl_b (found_deps deps over) stated then STrue else SUnknown

type rtype =
| RInt
| RFloat
| RPtr
| RStructArith
| RStructPtr

type rval = { rv_int : bool; rv_bases : Zarith_shim.z list }

(** val returned_value : rtype -> rval **)

let returned_value = function
| RPtr -> { rv_int = false; rv_bases = (Zarith_shim.z_zero :: []) }
| RStructPtr -> { rv_int = false; rv_bases = (Zarith_shim.z_zero :: []) }
| _ -> { rv_int = true; rv_bases = [] }

(** val result_after_from : rtype -> rval list -> rval **)

let result_after_from t from_vals =
  let init = returned_value t in
  { rv_int =
  ((||) ((||) init.rv_int (existsb (fun r -> r.rv_int) from_vals))
    (negb (match t with
           | RPtr -> true
           | RStructPtr -> true
           | _ -> false)));
  rv_bases = (app init.rv_bases (flat_map (fun r -> r.rv_bases) from_vals)) }

(** val dprec : Zarith_shim.z **)

let dprec =
  prec_of Double

(** val demax : Zarith_shim.z **)

let demax =
  emax_of Double

type dfval = fval

(** val api_is_finite : dfval -> status **)

let api_is_finite v =
  a_is_finite dprec demax v

(** val api_is_infinite : dfval -> status **)

let api_is_infinite v =
  a_is_infinite dprec demax v

(** val api_is_nan : dfval -> status **)

let api_is_nan v =
  a_is_nan dprec demax v

(** val api_is_plus_infinity : dfval -> status **)

let api_is_plus_infinity v =
  a_is_plus_infinity dprec demax v

(** val api_is_minus_infinity : dfval -> status **)

let api_is_minus_infinity v =
  a_is_minus_infinity dprec demax v

(** val api_reduce_is_finite : bool -> dfval -> dfval or_bottom **)

let api_reduce_is_finite positive0 v =
  reduce_is_finite dprec demax positive0 v

(** val api_reduce_is_nan : bool -> dfval -> dfval or_bottom **)

let api_reduce_is_nan positive0 v =
  reduce_is_nan dprec demax positive0 v

(** val api_q : Zarith_shim.z -> Zarith_shim.z -> q **)

let api_q num den =
  { qnum = num; qden =
    ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x) den) }

(** val api_r_range : q option -> q option -> ritv **)

let api_r_range lo hi =
  RItv (lo, hi)

(** val api_r_mem : ritv -> q -> bool **)

let api_r_mem r q0 =
  match r with
  | RBot -> false
  | RItv (lo, hi) ->
    (&&) (match lo with
          | Some l -> qle_bool l q0
          | None -> true)
      (match hi with
       | Some h -> qle_bool q0 h
       | None -> true)

(** val api_r_add : ritv -> ritv -> ritv **)

let api_r_add =
  r_add

(** val api_r_sub : ritv -> ritv -> ritv **)

let api_r_sub =
  r_sub

(** val api_r_neg : ritv -> ritv **)

let api_r_neg =
  r_neg

(** val api_r_scale : q -> ritv -> ritv **)

let api_r_scale =
  r_scale

(** val api_r_divc : ritv -> q -> ritv **)

let api_r_divc =
  r_divc

(** val api_r_min : ritv -> ritv -> ritv **)

let api_r_min =
  r_min

(** val api_r_max : ritv -> ritv -> ritv **)

let api_r_max =
  r_max

(** val api_r_abs : ritv -> ritv **)

let api_r_abs =
  r_abs

(** val api_r_cmp : rrel -> ritv -> ritv -> status **)

let api_r_cmp =
  r_cmp

(** val api_qmin : q -> q -> q **)

let api_qmin =
  qmin

(** val api_qmax : q -> q -> q **)

let api_qmax =
  qmax

(** val api_qabs : q -> q **)

let api_qabs =
  qabs

(** val api_qle : q -> q -> bool **)

let api_qle =
  qle_bool

(** val api_qeq : q -> q -> bool **)

let api_qeq =
  qeq_bool

(** val api_ceval : rexpr -> Zarith_shim.z -> q option **)

let api_ceval =
  ceval

(** val api_aeval : Zarith_shim.z -> Zarith_shim.z -> rexpr -> nval **)

let api_aeval lo hi e =
  aeval false lo hi e

(** val api_extremum :
    Zarith_shim.z -> Zarith_shim.z -> rexpr -> nval option **)

let api_extremum =
  extremum_fixed

(** val api_extremum_upstream :
    Zarith_shim.z -> Zarith_shim.z -> rexpr -> nval option **)

let api_extremum_upstream =
  extremum_upstream

(** val api_cmax : rexpr -> Zarith_shim.z -> Zarith_shim.z -> q option **)

let api_cmax =
  cmax

(** val api_itv_single : Zarith_shim.z -> itv **)

let api_itv_single =
  inject_singleton

(** val api_itv_range :
    Zarith_shim.z option -> Zarith_shim.z option -> itv **)

let api_itv_range =
  inject_range

(** val api_itv_mem : Zarith_shim.z -> itv -> bool **)

let api_itv_mem =
  mem

(** val api_freeable : astate -> aptr -> status **)

let api_freeable =
  freeable_fixed

(** val api_freeable_upstream : astate -> aptr -> status **)

let api_freeable_upstream =
  freeable_upstream

(** val api_allocable : astate -> Zarith_shim.z list -> status **)

let api_allocable =
  allocable_fixed

(** val api_fresh : astate -> astate -> Zarith_shim.z -> status **)

let api_fresh =
  fresh_fixed

(** val api_initialized : abyte list -> status **)

let api_initialized =
  a_initialized

(** val api_dangling : abyte list -> status **)

let api_dangling =
  a_dangling

(** val api_reduce_initialized : abyte list -> abyte list option **)

let api_reduce_initialized bs =
  map_opt reduce_byte_init bs

(** val api_reduce_dangling : abyte list -> abyte list option **)

let api_reduce_dangling bs =
  map_opt reduce_byte_dangling bs

(** val api_apply_frees : astate -> Zarith_shim.z list -> astate **)

let api_apply_frees =
  apply_frees

(** val api_under :
    offsetmap -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z list **)

let api_under =
  under_fixed

(** val api_under_upstream :
    offsetmap -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z list **)

let api_under_upstream =
  under_upstream

(** val api_aeval_at : aenv -> label -> term -> itv option **)

let api_aeval_at =
  aeval0

(** val api_ceval_at : cenv -> label -> term -> Zarith_shim.z option **)

let api_ceval_at =
  ceval0

(** val api_le_at : aenv -> term -> term -> status **)

let api_le_at =
  eval_le_at

(** val api_havoc : amem -> Zarith_shim.z list -> amem **)

let api_havoc =
  havoc

(** val api_active_behaviors : status list -> bool list **)

let api_active_behaviors =
  active_behaviors

(** val api_behavior_clause : status -> status -> status **)

let api_behavior_clause =
  behavior_clause_status

(** val api_per_behavior_upstream : status -> status -> status **)

let api_per_behavior_upstream =
  per_behavior_status_upstream

(** val api_for_behavior : status -> status -> status **)

let api_for_behavior =
  for_behavior_annot

(** val api_for_behavior_upstream : status -> status -> status **)

let api_for_behavior_upstream =
  for_behavior_annot_upstream

(** val api_use_spec_post : status -> bool -> consolidated **)

let api_use_spec_post e assigns_verified =
  consolidate (use_spec_post e assigns_verified)

(** val api_use_spec_post_upstream : status -> bool -> consolidated **)

let api_use_spec_post_upstream e assigns_verified =
  consolidate (use_spec_post_upstream e assigns_verified)

(** val api_check_from :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list ->
    (Zarith_shim.z -> Zarith_shim.z list) -> status **)

let api_check_from =
  check_from

(** val api_check_from_upstream :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list ->
    (Zarith_shim.z -> Zarith_shim.z list) -> status **)

let api_check_from_upstream =
  check_from_upstream

(** val api_result_after_from : rtype -> rval list -> rval **)

let api_result_after_from =
  result_after_from

(** val api_st_implies : status -> status -> status **)

let api_st_implies =
  st_implies

(** val api_st_not : status -> status **)

let api_st_not =
  st_not
