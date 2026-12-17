
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true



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
 end

module Coq_Pos =
 struct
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

  (** val shiftl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let shiftl p n0 =
    Zarith_shim.z_n_case
      (fun _ -> p)
      (fun n1 -> iter (fun x -> Zarith_shim.z_2p x) p n1)
      n0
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

  let sqrtrem n0 =
    Zarith_shim.z_case
      (fun _ -> (Zarith_shim.z_zero, Zarith_shim.z_zero))
      (fun p ->
      let (s, m) = Pos.sqrtrem p in
      (match m with
       | Pos.IsPos r -> (s, r)
       | _ -> (s, Zarith_shim.z_zero)))
      (fun _ -> (Zarith_shim.z_zero, Zarith_shim.z_zero))
      n0
 end

module Coq_Z =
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
 end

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

type relation =
| Lt
| Le
| Gt
| Ge
| Eq
| Ne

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

(** val flt_next_ieee : Zarith_shim.z -> Zarith_shim.z -> flt -> flt **)

let flt_next_ieee prec emax x =
  if flt_eqb prec emax x (flt_neg_zero prec emax)
  then Float_shim.f_next prec emax (flt_pos_zero prec emax)
  else Float_shim.f_next prec emax x

(** val flt_prev_ieee : Zarith_shim.z -> Zarith_shim.z -> flt -> flt **)

let flt_prev_ieee prec emax x =
  if flt_eqb prec emax x (flt_pos_zero prec emax)
  then Float_shim.f_prev prec emax (flt_neg_zero prec emax)
  else Float_shim.f_prev prec emax x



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

(** val add_nan : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let add_nan _ _ = function
| FNaN -> FNaN
| FItv (lo, hi, _) -> FItv (lo, hi, true)

(** val add_pos_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let add_pos_infinity prec emax = function
| FNaN -> FItv ((flt_pos_inf prec emax), (flt_pos_inf prec emax), true)
| FItv (lo, _, has_nan) -> FItv (lo, (flt_pos_inf prec emax), has_nan)

(** val add_neg_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let add_neg_infinity prec emax = function
| FNaN -> FItv ((flt_neg_inf prec emax), (flt_neg_inf prec emax), true)
| FItv (_, hi, has_nan) -> FItv ((flt_neg_inf prec emax), hi, has_nan)

(** val nearest_le_flt_acc :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt option -> flt list -> flt
    option **)

let rec nearest_le_flt_acc prec emax target best = function
| [] -> best
| h :: tl ->
  if (&&) (negb ((fun _ _ -> Float_shim.f_is_nan) prec emax h))
       (flt_leb prec emax h target)
  then let best' =
         match best with
         | Some b -> Some (flt_max prec emax b h)
         | None -> Some h
       in
       nearest_le_flt_acc prec emax target best' tl
  else nearest_le_flt_acc prec emax target best tl

(** val nearest_le_flt :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt list -> flt option **)

let nearest_le_flt prec emax target hs =
  nearest_le_flt_acc prec emax target None hs

(** val nearest_ge_flt_acc :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt option -> flt list -> flt
    option **)

let rec nearest_ge_flt_acc prec emax target best = function
| [] -> best
| h :: tl ->
  if (&&) (negb ((fun _ _ -> Float_shim.f_is_nan) prec emax h))
       (flt_leb prec emax target h)
  then let best' =
         match best with
         | Some b -> Some (flt_min prec emax b h)
         | None -> Some h
       in
       nearest_ge_flt_acc prec emax target best' tl
  else nearest_ge_flt_acc prec emax target best tl

(** val nearest_ge_flt :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt list -> flt option **)

let nearest_ge_flt prec emax target hs =
  nearest_ge_flt_acc prec emax target None hs

(** val widen_down_bound :
    Zarith_shim.z -> Zarith_shim.z -> flt list -> flt -> flt **)

let widen_down_bound prec emax hints b =
  if flt_eqb prec emax b (flt_neg_inf prec emax)
  then flt_neg_inf prec emax
  else (match nearest_le_flt prec emax b hints with
        | Some h -> h
        | None ->
          let mf = flt_min_fin prec emax in
          if flt_ltb prec emax mf b then mf else flt_neg_inf prec emax)

(** val widen_up_bound :
    Zarith_shim.z -> Zarith_shim.z -> flt list -> flt -> flt **)

let widen_up_bound prec emax hints e =
  if flt_eqb prec emax e (flt_pos_inf prec emax)
  then flt_pos_inf prec emax
  else (match nearest_ge_flt prec emax e hints with
        | Some h -> h
        | None ->
          let mf = Float_shim.f_max_fin prec emax in
          if flt_ltb prec emax e mf then mf else flt_pos_inf prec emax)

(** val join_opt :
    Zarith_shim.z -> Zarith_shim.z -> fval option -> fval option -> fval
    option **)

let join_opt prec emax o1 o2 =
  match o1 with
  | Some v1 ->
    (match o2 with
     | Some v2 ->
       Some
         (match v1 with
          | FNaN ->
            (match v2 with
             | FNaN -> FNaN
             | FItv (lo, hi, _) -> FItv (lo, hi, true))
          | FItv (lo1, hi1, n1) ->
            (match v2 with
             | FNaN -> FItv (lo1, hi1, true)
             | FItv (lo2, hi2, n2) ->
               FItv ((flt_min prec emax lo1 lo2), (flt_max prec emax hi1 hi2),
                 ((||) n1 n2))))
     | None -> o1)
  | None -> o2

(** val round_integral_fval :
    Zarith_shim.z -> Zarith_shim.z -> int -> fval -> fval **)

let round_integral_fval prec emax rm = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  FItv
    (((fun _ _ rm x -> if rm = 0 then Float_shim.f_floor x else if rm = 1 then Float_shim.f_ceil x else if rm = 2 then Float_shim.f_trunc x else Float_shim.f_round x)
       prec emax rm lo),
    ((fun _ _ rm x -> if rm = 0 then Float_shim.f_floor x else if rm = 1 then Float_shim.f_ceil x else if rm = 2 then Float_shim.f_trunc x else Float_shim.f_round x)
      prec emax rm hi),
    hn)

(** val split_sign_bounds :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> (flt * flt)
    option * (flt * flt) option **)

let split_sign_bounds prec emax lo hi =
  let neg_p =
    if (fun _ _ -> Float_shim.f_sign) prec emax lo
    then Some (lo, (flt_min prec emax hi (flt_neg_zero prec emax)))
    else None
  in
  let pos_p =
    if negb ((fun _ _ -> Float_shim.f_sign) prec emax hi)
    then Some ((flt_max prec emax lo (flt_pos_zero prec emax)), hi)
    else None
  in
  (neg_p, pos_p)

(** val combine_quadrants :
    Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval) ->
    fval -> fval -> fval **)

let combine_quadrants prec emax op_pp v1 v2 =
  match v1 with
  | FNaN -> FNaN
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> FNaN
     | FItv (lo2, hi2, n2) ->
       let (neg1, pos1) = split_sign_bounds prec emax lo1 hi1 in
       let (neg2, pos2) = split_sign_bounds prec emax lo2 hi2 in
       let q_pp =
         match pos1 with
         | Some p ->
           let (a, b) = p in
           (match pos2 with
            | Some p0 -> let (c, d) = p0 in Some (op_pp a b c d)
            | None -> None)
         | None -> None
       in
       let q_nn =
         match neg1 with
         | Some p ->
           let (a, b) = p in
           (match neg2 with
            | Some p0 ->
              let (c, d) = p0 in
              Some
              (op_pp ((fun _ _ -> Float_shim.f_neg) prec emax b)
                ((fun _ _ -> Float_shim.f_neg) prec emax a)
                ((fun _ _ -> Float_shim.f_neg) prec emax d)
                ((fun _ _ -> Float_shim.f_neg) prec emax c))
            | None -> None)
         | None -> None
       in
       let q_np =
         match neg1 with
         | Some p ->
           let (a, b) = p in
           (match pos2 with
            | Some p0 ->
              let (c, d) = p0 in
              Some
              (match op_pp ((fun _ _ -> Float_shim.f_neg) prec emax b)
                       ((fun _ _ -> Float_shim.f_neg) prec emax a) c d with
               | FNaN -> FNaN
               | FItv (lo, hi, hn) ->
                 FItv (((fun _ _ -> Float_shim.f_neg) prec emax hi),
                   ((fun _ _ -> Float_shim.f_neg) prec emax lo), hn))
            | None -> None)
         | None -> None
       in
       let q_pn =
         match pos1 with
         | Some p ->
           let (a, b) = p in
           (match neg2 with
            | Some p0 ->
              let (c, d) = p0 in
              Some
              (match op_pp a b ((fun _ _ -> Float_shim.f_neg) prec emax d)
                       ((fun _ _ -> Float_shim.f_neg) prec emax c) with
               | FNaN -> FNaN
               | FItv (lo, hi, hn) ->
                 FItv (((fun _ _ -> Float_shim.f_neg) prec emax hi),
                   ((fun _ _ -> Float_shim.f_neg) prec emax lo), hn))
            | None -> None)
         | None -> None
       in
       let joined =
         join_opt prec emax (join_opt prec emax q_pp q_nn)
           (join_opt prec emax q_np q_pn)
       in
       (match joined with
        | Some r -> if (||) n1 n2 then add_nan prec emax r else r
        | None -> FNaN))

(** val mul_pp :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> fval **)

let mul_pp prec emax a b c d =
  let a_z = flt_eqb prec emax a (flt_pos_zero prec emax) in
  let b_z = flt_eqb prec emax b (flt_pos_zero prec emax) in
  let a_i = flt_eqb prec emax a (flt_pos_inf prec emax) in
  let b_i = flt_eqb prec emax b (flt_pos_inf prec emax) in
  let c_z = flt_eqb prec emax c (flt_pos_zero prec emax) in
  let d_z = flt_eqb prec emax d (flt_pos_zero prec emax) in
  let c_i = flt_eqb prec emax c (flt_pos_inf prec emax) in
  let d_i = flt_eqb prec emax d (flt_pos_inf prec emax) in
  if (||) ((&&) b_z c_i) ((&&) a_i d_z)
  then FNaN
  else let hn = (||) ((&&) a_z d_i) ((&&) b_i c_z) in
       let lo =
         if (||) b_z d_z
         then flt_pos_zero prec emax
         else if (||) a_i c_i
              then flt_pos_inf prec emax
              else Float_shim.f_mul prec emax Float_shim.NE a c
       in
       let hi =
         if (||) b_z d_z
         then flt_pos_zero prec emax
         else if (||) a_i c_i
              then flt_pos_inf prec emax
              else Float_shim.f_mul prec emax Float_shim.NE b d
       in
       FItv (lo, hi, hn)

(** val div_pp :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> fval **)

let div_pp prec emax a b c d =
  let a_z = flt_eqb prec emax a (flt_pos_zero prec emax) in
  let b_z = flt_eqb prec emax b (flt_pos_zero prec emax) in
  let a_i = flt_eqb prec emax a (flt_pos_inf prec emax) in
  let b_i = flt_eqb prec emax b (flt_pos_inf prec emax) in
  let c_z = flt_eqb prec emax c (flt_pos_zero prec emax) in
  let d_z = flt_eqb prec emax d (flt_pos_zero prec emax) in
  let c_i = flt_eqb prec emax c (flt_pos_inf prec emax) in
  let d_i = flt_eqb prec emax d (flt_pos_inf prec emax) in
  if (||) ((&&) b_z d_z) ((&&) a_i c_i)
  then FNaN
  else let hn = (||) ((&&) a_z c_z) ((&&) b_i d_i) in
       let lo =
         if (||) ((&&) a_z d_z) ((&&) a_i d_i)
         then flt_pos_inf prec emax
         else Float_shim.f_div prec emax Float_shim.NE a d
       in
       let hi =
         if (||) ((&&) b_z c_z) ((&&) b_i c_i)
         then flt_pos_zero prec emax
         else Float_shim.f_div prec emax Float_shim.NE b c
       in
       FItv (lo, hi, hn)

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

(** val add_outward :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let add_outward prec emax v1 v2 =
  match v1 with
  | FNaN -> FNaN
  | FItv (b1, e1, n1) ->
    (match v2 with
     | FNaN -> FNaN
     | FItv (b2, e2, n2) ->
       let b1_ni = flt_eqb prec emax b1 (flt_neg_inf prec emax) in
       let e1_ni = flt_eqb prec emax e1 (flt_neg_inf prec emax) in
       let b1_pi = flt_eqb prec emax b1 (flt_pos_inf prec emax) in
       let e1_pi = flt_eqb prec emax e1 (flt_pos_inf prec emax) in
       let b2_ni = flt_eqb prec emax b2 (flt_neg_inf prec emax) in
       let e2_ni = flt_eqb prec emax e2 (flt_neg_inf prec emax) in
       let b2_pi = flt_eqb prec emax b2 (flt_pos_inf prec emax) in
       let e2_pi = flt_eqb prec emax e2 (flt_pos_inf prec emax) in
       if (||) ((&&) b1_pi e2_ni) ((&&) e1_ni b2_pi)
       then FNaN
       else let hn =
              (||) ((||) ((||) n1 n2) ((&&) b1_ni e2_pi)) ((&&) e1_pi b2_ni)
            in
            let lo =
              if (||) ((&&) b1_ni b2_pi) ((&&) b1_pi b2_ni)
              then flt_pos_inf prec emax
              else Float_shim.f_add prec emax Float_shim.DN b1 b2
            in
            let hi =
              if (||) ((&&) e1_ni e2_pi) ((&&) e1_pi e2_ni)
              then flt_neg_inf prec emax
              else Float_shim.f_add prec emax Float_shim.UP e1 e2
            in
            FItv (lo, hi, hn))

(** val sub_outward :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let sub_outward prec emax v1 v2 =
  add_outward prec emax v1
    (match v2 with
     | FNaN -> FNaN
     | FItv (lo, hi, hn) ->
       FItv (((fun _ _ -> Float_shim.f_neg) prec emax hi),
         ((fun _ _ -> Float_shim.f_neg) prec emax lo), hn))

(** val mul_pp_outward :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> fval **)

let mul_pp_outward prec emax a b c d =
  let a_z = flt_eqb prec emax a (flt_pos_zero prec emax) in
  let b_z = flt_eqb prec emax b (flt_pos_zero prec emax) in
  let a_i = flt_eqb prec emax a (flt_pos_inf prec emax) in
  let b_i = flt_eqb prec emax b (flt_pos_inf prec emax) in
  let c_z = flt_eqb prec emax c (flt_pos_zero prec emax) in
  let d_z = flt_eqb prec emax d (flt_pos_zero prec emax) in
  let c_i = flt_eqb prec emax c (flt_pos_inf prec emax) in
  let d_i = flt_eqb prec emax d (flt_pos_inf prec emax) in
  if (||) ((&&) b_z c_i) ((&&) a_i d_z)
  then FNaN
  else let hn = (||) ((&&) a_z d_i) ((&&) b_i c_z) in
       let lo =
         if (||) b_z d_z
         then flt_pos_zero prec emax
         else if (||) a_i c_i
              then flt_pos_inf prec emax
              else Float_shim.f_mul prec emax Float_shim.DN a c
       in
       let hi =
         if (||) b_z d_z
         then flt_pos_zero prec emax
         else if (||) a_i c_i
              then flt_pos_inf prec emax
              else Float_shim.f_mul prec emax Float_shim.UP b d
       in
       FItv (lo, hi, hn)

(** val mul_outward :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let mul_outward prec emax v1 v2 =
  combine_quadrants prec emax (mul_pp_outward prec emax) v1 v2

(** val div_pp_outward :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> fval **)

let div_pp_outward prec emax a b c d =
  let a_z = flt_eqb prec emax a (flt_pos_zero prec emax) in
  let b_z = flt_eqb prec emax b (flt_pos_zero prec emax) in
  let a_i = flt_eqb prec emax a (flt_pos_inf prec emax) in
  let b_i = flt_eqb prec emax b (flt_pos_inf prec emax) in
  let c_z = flt_eqb prec emax c (flt_pos_zero prec emax) in
  let d_z = flt_eqb prec emax d (flt_pos_zero prec emax) in
  let c_i = flt_eqb prec emax c (flt_pos_inf prec emax) in
  let d_i = flt_eqb prec emax d (flt_pos_inf prec emax) in
  if (||) ((&&) b_z d_z) ((&&) a_i c_i)
  then FNaN
  else let hn = (||) ((&&) a_z c_z) ((&&) b_i d_i) in
       let lo =
         if (||) ((&&) a_z d_z) ((&&) a_i d_i)
         then flt_pos_inf prec emax
         else Float_shim.f_div prec emax Float_shim.DN a d
       in
       let hi =
         if (||) ((&&) b_z c_z) ((&&) b_i c_i)
         then flt_pos_zero prec emax
         else Float_shim.f_div prec emax Float_shim.UP b c
       in
       FItv (lo, hi, hn)

(** val div_outward :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let div_outward prec emax v1 v2 =
  combine_quadrants prec emax (div_pp_outward prec emax) v1 v2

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

(** val flt_is_a_zero : Zarith_shim.z -> Zarith_shim.z -> flt -> bool **)

let flt_is_a_zero prec emax x =
  (||) (flt_eqb prec emax x (flt_neg_zero prec emax))
    (flt_eqb prec emax x (flt_pos_zero prec emax))

(** val inv_truth : truth -> truth **)

let inv_truth = function
| True -> False
| False -> True
| Unknown -> Unknown

(** val opposite_rel : relation -> relation **)

let opposite_rel = function
| Lt -> Ge
| Le -> Gt
| Gt -> Le
| Ge -> Lt
| Eq -> Ne
| Ne -> Eq

(** val ob_join :
    Zarith_shim.z -> Zarith_shim.z -> fval or_bottom -> fval or_bottom -> fval
    or_bottom **)

let ob_join prec emax o1 o2 =
  match o1 with
  | Bottom -> o2
  | Value v1 ->
    (match o2 with
     | Bottom -> o1
     | Value v2 ->
       Value
         (match v1 with
          | FNaN ->
            (match v2 with
             | FNaN -> FNaN
             | FItv (lo, hi, _) -> FItv (lo, hi, true))
          | FItv (lo1, hi1, n1) ->
            (match v2 with
             | FNaN -> FItv (lo1, hi1, true)
             | FItv (lo2, hi2, n2) ->
               FItv ((flt_min prec emax lo1 lo2), (flt_max prec emax hi1 hi2),
                 ((||) n1 n2)))))

(** val bwd_neg_fval : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let bwd_neg_fval prec emax = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  FItv (((fun _ _ -> Float_shim.f_neg) prec emax hi),
    ((fun _ _ -> Float_shim.f_neg) prec emax lo), hn)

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

(** val backward_le_aux :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom **)

let backward_le_aux prec emax b1 e1 e2 =
  if negb (flt_leb prec emax b1 e2)
  then Bottom
  else if flt_leb prec emax e1 e2
       then Value (FItv (b1, e1, false))
       else Value (FItv (b1, e2, false))

(** val backward_le :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom **)

let backward_le prec emax b1 e1 e2 =
  let e2' = if flt_is_a_zero prec emax e2 then flt_pos_zero prec emax else e2
  in
  backward_le_aux prec emax b1 e1 e2'

(** val backward_lt :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom **)

let backward_lt prec emax b1 e1 e2 =
  if flt_ieee_leb prec emax e2 b1
  then Bottom
  else backward_le prec emax b1 e1 (flt_prev_ieee prec emax e2)

(** val backward_ge_aux :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom **)

let backward_ge_aux prec emax b1 e1 b2 =
  if negb (flt_leb prec emax b2 e1)
  then Bottom
  else if flt_leb prec emax b2 b1
       then Value (FItv (b1, e1, false))
       else Value (FItv (b2, e1, false))

(** val backward_ge :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom **)

let backward_ge prec emax b1 e1 b2 =
  let b2' = if flt_is_a_zero prec emax b2 then flt_neg_zero prec emax else b2
  in
  backward_ge_aux prec emax b1 e1 b2'

(** val backward_gt :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom **)

let backward_gt prec emax b1 e1 b2 =
  if flt_ieee_leb prec emax e1 b2
  then Bottom
  else backward_ge prec emax b1 e1 (flt_next_ieee prec emax b2)

(** val backward_comp_left_true_finite :
    Zarith_shim.z -> Zarith_shim.z -> relation -> flt -> flt -> flt -> flt ->
    fval or_bottom **)

let backward_comp_left_true_finite prec emax op b1 e1 b2 e2 =
  match op with
  | Lt -> backward_lt prec emax b1 e1 e2
  | Le -> backward_le prec emax b1 e1 e2
  | Gt -> backward_gt prec emax b1 e1 b2
  | Ge -> backward_ge prec emax b1 e1 b2
  | Eq ->
    let v2 = FItv (b2, e2, false) in
    let v2' =
      if (||)
           (match v2 with
            | FNaN -> false
            | FItv (lo, hi, _) ->
              (&&) (flt_leb prec emax lo (flt_neg_zero prec emax))
                (flt_leb prec emax (flt_neg_zero prec emax) hi))
           (match v2 with
            | FNaN -> false
            | FItv (lo, hi, _) ->
              (&&) (flt_leb prec emax lo (flt_pos_zero prec emax))
                (flt_leb prec emax (flt_pos_zero prec emax) hi))
      then (match v2 with
            | FNaN ->
              let lo = flt_neg_zero prec emax in
              let hi = flt_pos_zero prec emax in FItv (lo, hi, true)
            | FItv (lo1, hi1, n1) ->
              let lo2 = flt_neg_zero prec emax in
              let hi2 = flt_pos_zero prec emax in
              let n2 = false in
              FItv ((flt_min prec emax lo1 lo2), (flt_max prec emax hi1 hi2),
              ((||) n1 n2)))
      else v2
    in
    let n1 = false in
    (match v2' with
     | FNaN -> if n1 then Value FNaN else Bottom
     | FItv (lo2, hi2, n2) ->
       let lo = flt_max prec emax b1 lo2 in
       let hi = flt_min prec emax e1 hi2 in
       let hn = (&&) n1 n2 in
       if flt_leb prec emax lo hi
       then Value (FItv (lo, hi, hn))
       else if hn then Value FNaN else Bottom)
  | Ne ->
    if flt_ieee_eqb prec emax b2 e2
    then ob_join prec emax (backward_lt prec emax b1 e1 b2)
           (backward_gt prec emax b1 e1 e2)
    else Value (FItv (b1, e1, false))

(** val backward_comp_no_nan :
    Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval
    or_bottom) -> fval -> fval -> fval or_bottom **)

let backward_comp_no_nan _ _ bf v1 v2 =
  match v1 with
  | FNaN -> Bottom
  | FItv (b1, e1, _) ->
    (match v2 with
     | FNaN -> Bottom
     | FItv (b2, e2, _) -> bf b1 e1 b2 e2)

(** val backward_comp_with_nan :
    Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval
    or_bottom) -> fval -> fval -> fval or_bottom **)

let backward_comp_with_nan prec emax bf v1 v2 =
  if match v2 with
     | FNaN -> true
     | FItv (_, _, has_nan) -> has_nan
  then Value v1
  else (match v1 with
        | FNaN -> Value FNaN
        | FItv (b1, e1, n1) ->
          (match v2 with
           | FNaN -> Value v1
           | FItv (b2, e2, _) ->
             let r_nan = if n1 then Value FNaN else Bottom in
             ob_join prec emax (bf b1 e1 b2 e2) r_nan))

(** val contains_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let contains_infinity prec emax v =
  (||)
    (match v with
     | FNaN -> false
     | FItv (lo, _, _) -> flt_eqb prec emax lo (flt_neg_inf prec emax))
    (match v with
     | FNaN -> false
     | FItv (_, hi, _) -> flt_eqb prec emax hi (flt_pos_inf prec emax))

(** val backward_add_one :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom **)

let backward_add_one prec emax other result =
  if (||) (contains_infinity prec emax result)
       ((&&) (match other with
              | FNaN -> true
              | FItv (_, _, has_nan) -> has_nan)
         (match result with
          | FNaN -> true
          | FItv (_, _, has_nan) -> has_nan))
  then Value (FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true))
  else let reduced_for_nan =
         if match result with
            | FNaN -> true
            | FItv (_, _, has_nan) -> has_nan
         then let t0 = FNaN in
              let t1 =
                if match other with
                   | FNaN -> false
                   | FItv (_, hi, _) ->
                     flt_eqb prec emax hi (flt_pos_inf prec emax)
                then add_neg_infinity prec emax t0
                else t0
              in
              let t2 =
                if match other with
                   | FNaN -> false
                   | FItv (lo, _, _) ->
                     flt_eqb prec emax lo (flt_neg_inf prec emax)
                then add_pos_infinity prec emax t1
                else t1
              in
              Value t2
         else Bottom
       in
       let reduced_for_finite =
         match result with
         | FNaN -> Bottom
         | FItv (bres, eres, _) ->
           (match let lo1 = flt_min_fin prec emax in
                  let hi1 = Float_shim.f_max_fin prec emax in
                  let n1 = false in
                  (match other with
                   | FNaN -> if n1 then Value FNaN else Bottom
                   | FItv (lo2, hi2, n2) ->
                     let lo = flt_max prec emax lo1 lo2 in
                     let hi = flt_min prec emax hi1 hi2 in
                     let hn = (&&) n1 n2 in
                     if flt_leb prec emax lo hi
                     then Value (FItv (lo, hi, hn))
                     else if hn then Value FNaN else Bottom) with
            | Bottom -> Bottom
            | Value f ->
              (match f with
               | FNaN -> Bottom
               | FItv (bother, eother, _) ->
                 let bres' = flt_prev_ieee prec emax bres in
                 let eres' = flt_next_ieee prec emax eres in
                 let b = Float_shim.f_sub prec emax Float_shim.UP bres' eother
                 in
                 let e = Float_shim.f_sub prec emax Float_shim.DN eres' bother
                 in
                 if (||) ((fun _ _ -> Float_shim.f_is_nan) prec emax b)
                      ((fun _ _ -> Float_shim.f_is_nan) prec emax e)
                 then Bottom
                 else if flt_leb prec emax b e
                      then Value (FItv (b, e, false))
                      else Bottom))
       in
       ob_join prec emax reduced_for_finite reduced_for_nan

(** val backward_lt_inexact :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom **)

let backward_lt_inexact prec emax b1 e1 e2 =
  if flt_ieee_leb prec emax e2 b1
  then Bottom
  else let e2' =
         if flt_is_a_zero prec emax e2 then flt_neg_zero prec emax else e2
       in
       backward_le_aux prec emax b1 e1 e2'

(** val backward_gt_inexact :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom **)

let backward_gt_inexact prec emax b1 e1 b2 =
  if flt_ieee_leb prec emax e1 b2
  then Bottom
  else let b2' =
         if flt_is_a_zero prec emax b2 then flt_pos_zero prec emax else b2
       in
       backward_ge_aux prec emax b1 e1 b2'

(** val backward_comp_left_true_finite_inexact :
    Zarith_shim.z -> Zarith_shim.z -> relation -> flt -> flt -> flt -> flt ->
    fval or_bottom **)

let backward_comp_left_true_finite_inexact prec emax op b1 e1 b2 e2 =
  match op with
  | Lt -> backward_lt_inexact prec emax b1 e1 e2
  | Le -> backward_le prec emax b1 e1 e2
  | Gt -> backward_gt_inexact prec emax b1 e1 b2
  | Ge -> backward_ge prec emax b1 e1 b2
  | Eq ->
    let v2 = FItv (b2, e2, false) in
    let v2' =
      if (||)
           (match v2 with
            | FNaN -> false
            | FItv (lo, hi, _) ->
              (&&) (flt_leb prec emax lo (flt_neg_zero prec emax))
                (flt_leb prec emax (flt_neg_zero prec emax) hi))
           (match v2 with
            | FNaN -> false
            | FItv (lo, hi, _) ->
              (&&) (flt_leb prec emax lo (flt_pos_zero prec emax))
                (flt_leb prec emax (flt_pos_zero prec emax) hi))
      then (match v2 with
            | FNaN ->
              let lo = flt_neg_zero prec emax in
              let hi = flt_pos_zero prec emax in FItv (lo, hi, true)
            | FItv (lo1, hi1, n1) ->
              let lo2 = flt_neg_zero prec emax in
              let hi2 = flt_pos_zero prec emax in
              let n2 = false in
              FItv ((flt_min prec emax lo1 lo2), (flt_max prec emax hi1 hi2),
              ((||) n1 n2)))
      else v2
    in
    let n1 = false in
    (match v2' with
     | FNaN -> if n1 then Value FNaN else Bottom
     | FItv (lo2, hi2, n2) ->
       let lo = flt_max prec emax b1 lo2 in
       let hi = flt_min prec emax e1 hi2 in
       let hn = (&&) n1 n2 in
       if flt_leb prec emax lo hi
       then Value (FItv (lo, hi, hn))
       else if hn then Value FNaN else Bottom)
  | Ne ->
    if flt_ieee_eqb prec emax b2 e2
    then ob_join prec emax (backward_lt_inexact prec emax b1 e1 b2)
           (backward_gt_inexact prec emax b1 e1 e2)
    else Value (FItv (b1, e1, false))

(** val backward_comp_left_true_inexact :
    Zarith_shim.z -> Zarith_shim.z -> relation -> fval -> fval -> fval
    or_bottom **)

let backward_comp_left_true_inexact prec emax op v1 v2 =
  let bf = backward_comp_left_true_finite_inexact prec emax op in
  (match op with
   | Ne -> backward_comp_with_nan prec emax bf v1 v2
   | _ -> backward_comp_no_nan prec emax bf v1 v2)

(** val backward_comp_left_false_inexact :
    Zarith_shim.z -> Zarith_shim.z -> relation -> fval -> fval -> fval
    or_bottom **)

let backward_comp_left_false_inexact prec emax op v1 v2 =
  let bf = backward_comp_left_true_finite_inexact prec emax (opposite_rel op)
  in
  (match op with
   | Ne -> backward_comp_no_nan prec emax bf v1 v2
   | _ -> backward_comp_with_nan prec emax bf v1 v2)

(** val backward_is_finite_inexact :
    Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval or_bottom **)

let backward_is_finite_inexact prec emax positive0 v = match v with
| FNaN -> if positive0 then Bottom else Value FNaN
| FItv (b, e, hn) ->
  if positive0
  then if (&&) (flt_eqb prec emax b e)
            ((fun _ _ -> Float_shim.f_is_inf) prec emax b)
       then Bottom
       else Value (FItv (b, e, false))
  else if (fun _ _ -> Float_shim.f_is_inf) prec emax b
       then if (fun _ _ -> Float_shim.f_is_inf) prec emax e
            then Value v
            else Value (FItv (b, b, hn))
       else if (fun _ _ -> Float_shim.f_is_inf) prec emax e
            then Value (FItv (e, e, hn))
            else if hn then Value FNaN else Bottom

(** val backward_is_infinite_inexact :
    Zarith_shim.z -> Zarith_shim.z -> bool -> fval -> fval or_bottom **)

let backward_is_infinite_inexact prec emax positive0 v =
  if positive0
  then (match v with
        | FNaN -> Bottom
        | FItv (b, e, _) ->
          if (fun _ _ -> Float_shim.f_is_inf) prec emax b
          then if (fun _ _ -> Float_shim.f_is_inf) prec emax e
               then Value (FItv (b, e, false))
               else Value (FItv (b, b, false))
          else if (fun _ _ -> Float_shim.f_is_inf) prec emax e
               then Value (FItv (e, e, false))
               else Bottom)
  else Value v

(** val backward_add_one_inexact :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom **)

let backward_add_one_inexact prec emax other result =
  if (||) (contains_infinity prec emax result)
       ((&&) (match other with
              | FNaN -> true
              | FItv (_, _, has_nan) -> has_nan)
         (match result with
          | FNaN -> true
          | FItv (_, _, has_nan) -> has_nan))
  then Value (FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true))
  else let reduced_for_nan =
         if match result with
            | FNaN -> true
            | FItv (_, _, has_nan) -> has_nan
         then let t0 = FNaN in
              let t1 =
                if match other with
                   | FNaN -> false
                   | FItv (_, hi, _) ->
                     flt_eqb prec emax hi (flt_pos_inf prec emax)
                then add_neg_infinity prec emax t0
                else t0
              in
              let t2 =
                if match other with
                   | FNaN -> false
                   | FItv (lo, _, _) ->
                     flt_eqb prec emax lo (flt_neg_inf prec emax)
                then add_pos_infinity prec emax t1
                else t1
              in
              Value t2
         else Bottom
       in
       let reduced_for_finite =
         match result with
         | FNaN -> Bottom
         | FItv (bres, eres, _) ->
           (match backward_is_finite_inexact prec emax true other with
            | Bottom -> Bottom
            | Value f ->
              (match f with
               | FNaN -> Bottom
               | FItv (bother, eother, _) ->
                 let bres' = flt_prev_ieee prec emax bres in
                 let eres' = flt_next_ieee prec emax eres in
                 let b = Float_shim.f_sub prec emax Float_shim.DN bres' eother
                 in
                 let e = Float_shim.f_sub prec emax Float_shim.UP eres' bother
                 in
                 if (||) ((fun _ _ -> Float_shim.f_is_nan) prec emax b)
                      ((fun _ _ -> Float_shim.f_is_nan) prec emax e)
                 then Bottom
                 else if flt_leb prec emax b e
                      then Value (FItv (b, e, false))
                      else Bottom))
       in
       ob_join prec emax reduced_for_finite reduced_for_nan

(** val backward_add_inexact :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval -> (fval * fval)
    or_bottom **)

let backward_add_inexact prec emax left right result =
  match backward_add_one_inexact prec emax right result with
  | Bottom -> Bottom
  | Value l_pre ->
    (match match left with
           | FNaN ->
             (match l_pre with
              | FNaN -> Value FNaN
              | FItv (_, _, n2) -> if n2 then Value FNaN else Bottom)
           | FItv (lo1, hi1, n1) ->
             (match l_pre with
              | FNaN -> if n1 then Value FNaN else Bottom
              | FItv (lo2, hi2, n2) ->
                let lo = flt_max prec emax lo1 lo2 in
                let hi = flt_min prec emax hi1 hi2 in
                let hn = (&&) n1 n2 in
                if flt_leb prec emax lo hi
                then Value (FItv (lo, hi, hn))
                else if hn then Value FNaN else Bottom) with
     | Bottom -> Bottom
     | Value left' ->
       (match backward_add_one_inexact prec emax left result with
        | Bottom -> Bottom
        | Value r_pre ->
          (match match right with
                 | FNaN ->
                   (match r_pre with
                    | FNaN -> Value FNaN
                    | FItv (_, _, n2) -> if n2 then Value FNaN else Bottom)
                 | FItv (lo1, hi1, n1) ->
                   (match r_pre with
                    | FNaN -> if n1 then Value FNaN else Bottom
                    | FItv (lo2, hi2, n2) ->
                      let lo = flt_max prec emax lo1 lo2 in
                      let hi = flt_min prec emax hi1 hi2 in
                      let hn = (&&) n1 n2 in
                      if flt_leb prec emax lo hi
                      then Value (FItv (lo, hi, hn))
                      else if hn then Value FNaN else Bottom) with
           | Bottom -> Bottom
           | Value right' -> Value (left', right'))))

(** val backward_sub_inexact :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval -> (fval * fval)
    or_bottom **)

let backward_sub_inexact prec emax left right result =
  match backward_add_inexact prec emax left (bwd_neg_fval prec emax right)
          result with
  | Bottom -> Bottom
  | Value p ->
    let (left', nright') = p in
    Value (left', (bwd_neg_fval prec emax nright'))

(** val forward_cast_gen :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval
    -> fval **)

let forward_cast_gen p1 e1 p2 e2 = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  FItv ((Float_shim.f_conv p1 e1 p2 e2 Float_shim.NE lo),
    (Float_shim.f_conv p1 e1 p2 e2 Float_shim.NE hi), hn)

(** val forward_cast_d2s : fval -> fval **)

let forward_cast_d2s v =
  forward_cast_gen (prec_of Double) (emax_of Double) (prec_of Single)
    (emax_of Single) v

(** val forward_cast_id : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let forward_cast_id _ _ v =
  v

(** val backward_cast_narrow_gen :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval
    -> fval or_bottom **)

let backward_cast_narrow_gen p1 e1 p2 e2 = function
| FNaN -> Value FNaN
| FItv (lo, hi, hn) ->
  let lo' = Float_shim.f_conv p2 e2 p1 e1 Float_shim.UP lo in
  let hi' = Float_shim.f_conv p2 e2 p1 e1 Float_shim.DN hi in
  if flt_leb p1 e1 lo' hi'
  then Value (FItv (lo', hi', hn))
  else if hn then Value FNaN else Bottom

(** val backward_cast_s2d : fval -> fval or_bottom **)

let backward_cast_s2d v =
  backward_cast_narrow_gen (prec_of Single) (emax_of Single) (prec_of Double)
    (emax_of Double) v

(** val backward_cast_widen_gen :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval
    -> fval or_bottom **)

let backward_cast_widen_gen p1 e1 p2 e2 = function
| FNaN -> Value FNaN
| FItv (lo, hi, hn) ->
  let lo' =
    if flt_eqb p1 e1 lo (flt_neg_inf p1 e1)
    then flt_neg_inf p2 e2
    else Float_shim.f_next p2 e2
           (Float_shim.f_conv p1 e1 p2 e2 Float_shim.NE
             (Float_shim.f_prev p1 e1 lo))
  in
  let hi' =
    if flt_eqb p1 e1 hi (flt_pos_inf p1 e1)
    then flt_pos_inf p2 e2
    else Float_shim.f_prev p2 e2
           (Float_shim.f_conv p1 e1 p2 e2 Float_shim.NE
             (Float_shim.f_next p1 e1 hi))
  in
  Value (FItv (lo', hi', hn))

(** val backward_cast_d2s : fval -> fval or_bottom **)

let backward_cast_d2s v =
  backward_cast_widen_gen (prec_of Single) (emax_of Single) (prec_of Double)
    (emax_of Double) v

(** val backward_cast_id :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval or_bottom **)

let backward_cast_id _ _ v =
  Value v

(** val backward_cast_inexact_s : fval -> fval or_bottom **)

let backward_cast_inexact_s = function
| FNaN -> Value FNaN
| FItv (lo, hi, hn) ->
  let lo' =
    if flt_eqb (prec_of Single) (emax_of Single) lo
         (flt_neg_inf (prec_of Single) (emax_of Single))
    then flt_neg_inf (prec_of Double) (emax_of Double)
    else Float_shim.f_conv (prec_of Single) (emax_of Single) (prec_of Double)
           (emax_of Double) Float_shim.NE
           (Float_shim.f_prev (prec_of Single) (emax_of Single) lo)
  in
  let hi' =
    if flt_eqb (prec_of Single) (emax_of Single) hi
         (flt_pos_inf (prec_of Single) (emax_of Single))
    then flt_pos_inf (prec_of Double) (emax_of Double)
    else Float_shim.f_conv (prec_of Single) (emax_of Single) (prec_of Double)
           (emax_of Double) Float_shim.NE
           (Float_shim.f_next (prec_of Single) (emax_of Single) hi)
  in
  Value (FItv (lo', hi', hn))

(** val backward_cast_inexact_d : fval -> fval or_bottom **)

let backward_cast_inexact_d = function
| FNaN -> Value FNaN
| FItv (lo, hi, hn) ->
  let lo' =
    if flt_eqb (prec_of Double) (emax_of Double) lo
         (flt_neg_inf (prec_of Double) (emax_of Double))
    then flt_neg_inf (prec_of Double) (emax_of Double)
    else Float_shim.f_prev (prec_of Double) (emax_of Double) lo
  in
  let hi' =
    if flt_eqb (prec_of Double) (emax_of Double) hi
         (flt_pos_inf (prec_of Double) (emax_of Double))
    then flt_pos_inf (prec_of Double) (emax_of Double)
    else Float_shim.f_next (prec_of Double) (emax_of Double) hi
  in
  Value (FItv (lo', hi', hn))

(** val cast_int_to_float_outward :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z
    option -> fval **)

let cast_int_to_float_outward prec emax lo_opt hi_opt =
  let lo =
    match lo_opt with
    | Some z0 -> Float_shim.f_of_Z prec emax Float_shim.DN z0
    | None -> flt_neg_inf prec emax
  in
  let hi =
    match hi_opt with
    | Some z0 -> Float_shim.f_of_Z prec emax Float_shim.UP z0
    | None -> flt_pos_inf prec emax
  in
  FItv (lo, hi, false)

(** val widen_down_bound_d2s : flt list -> flt -> flt **)

let widen_down_bound_d2s hints b =
  if flt_eqb (prec_of Single) (emax_of Single) b
       (flt_neg_inf (prec_of Single) (emax_of Single))
  then flt_neg_inf (prec_of Single) (emax_of Single)
  else let b_d =
         Float_shim.f_conv (prec_of Single) (emax_of Single) (prec_of Double)
           (emax_of Double) Float_shim.NE b
       in
       (match nearest_le_flt (prec_of Double) (emax_of Double) b_d hints with
        | Some h ->
          Float_shim.f_conv (prec_of Double) (emax_of Double) (prec_of Single)
            (emax_of Single) Float_shim.DN h
        | None ->
          let mf = flt_min_fin (prec_of Single) (emax_of Single) in
          if flt_ltb (prec_of Single) (emax_of Single) mf b
          then mf
          else flt_neg_inf (prec_of Single) (emax_of Single))

(** val widen_up_bound_d2s : flt list -> flt -> flt **)

let widen_up_bound_d2s hints e =
  if flt_eqb (prec_of Single) (emax_of Single) e
       (flt_pos_inf (prec_of Single) (emax_of Single))
  then flt_pos_inf (prec_of Single) (emax_of Single)
  else let e_d =
         Float_shim.f_conv (prec_of Single) (emax_of Single) (prec_of Double)
           (emax_of Double) Float_shim.NE e
       in
       (match nearest_ge_flt (prec_of Double) (emax_of Double) e_d hints with
        | Some h ->
          Float_shim.f_conv (prec_of Double) (emax_of Double) (prec_of Single)
            (emax_of Single) Float_shim.UP h
        | None ->
          let mf = Float_shim.f_max_fin (prec_of Single) (emax_of Single) in
          if flt_ltb (prec_of Single) (emax_of Single) e mf
          then mf
          else flt_pos_inf (prec_of Single) (emax_of Single))

(** val widen_hints_single : flt list -> fval -> fval -> fval **)

let widen_hints_single hints v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> FNaN
     | FItv (lo2, hi2, _) -> FItv (lo2, hi2, true))
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> FItv (lo1, hi1, true)
     | FItv (lo2, hi2, n2) ->
       let lo_base = flt_min (prec_of Single) (emax_of Single) lo1 lo2 in
       let hi_base = flt_max (prec_of Single) (emax_of Single) hi1 hi2 in
       let lo =
         if flt_eqb (prec_of Single) (emax_of Single) lo1 lo_base
         then lo_base
         else widen_down_bound_d2s hints lo_base
       in
       let hi =
         if flt_eqb (prec_of Single) (emax_of Single) hi1 hi_base
         then hi_base
         else widen_up_bound_d2s hints hi_base
       in
       FItv (lo, hi, ((||) n1 n2)))

(** val subdiv_avg_candidate :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt **)

let subdiv_avg_candidate prec emax b e =
  let sb = (fun _ _ -> Float_shim.f_sign) prec emax b in
  let se = (fun _ _ -> Float_shim.f_sign) prec emax e in
  if (&&) sb (negb se)
  then flt_neg_zero prec emax
  else let two =
         Float_shim.f_of_Z prec emax Float_shim.NE (Zarith_shim.z_2p
           Zarith_shim.z_one)
       in
       if (&&) sb se
       then let diff = Float_shim.f_sub prec emax Float_shim.DN b e in
            let half = Float_shim.f_div prec emax Float_shim.DN diff two in
            Float_shim.f_add prec emax Float_shim.DN e half
       else let diff = Float_shim.f_sub prec emax Float_shim.DN e b in
            let half = Float_shim.f_div prec emax Float_shim.DN diff two in
            Float_shim.f_add prec emax Float_shim.DN b half

(** val fb32_sign_bit : Zarith_shim.z **)

let fb32_sign_bit =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))))))))))))))))))))))))))

(** val fb32_max_int : Zarith_shim.z **)

let fb32_max_int =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))))))))))))))))))))))))))

(** val fb32_pos_inf_bits : Zarith_shim.z **)

let fb32_pos_inf_bits =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))))))))))))))))))))))))))

(** val fb32_neg_inf_sbits : Zarith_shim.z **)

let fb32_neg_inf_sbits =
  Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))))))))))))))))))

(** val fb32_mod_bits : Zarith_shim.z **)

let fb32_mod_bits =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))))))))))))))))))))))))

(** val fb64_sign_bit : Zarith_shim.z **)

let fb64_sign_bit =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val fb64_max_int : Zarith_shim.z **)

let fb64_max_int =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val fb64_pos_inf_bits : Zarith_shim.z **)

let fb64_pos_inf_bits =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val fb64_neg_inf_sbits : Zarith_shim.z **)

let fb64_neg_inf_sbits =
  Zarith_shim.z_opp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val fb64_mod_bits : Zarith_shim.z **)

let fb64_mod_bits =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val fb_sbits32 : Zarith_shim.z -> Zarith_shim.z **)

let fb_sbits32 u =
  if Zarith_shim.z_ltb u fb32_sign_bit
  then u
  else Zarith_shim.z_sub u fb32_mod_bits

(** val fb_sbits64 : Zarith_shim.z -> Zarith_shim.z **)

let fb_sbits64 u =
  if Zarith_shim.z_ltb u fb64_sign_bit
  then u
  else Zarith_shim.z_sub u fb64_mod_bits

(** val fb_flt32_to_sbits : flt -> Zarith_shim.z **)

let fb_flt32_to_sbits f =
  fb_sbits32
    ((fun f -> let b = Int32.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int32.logand (Int32.shift_right_logical b i) 1l in go (i - 1) (if bit = 0l then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 31 Zarith_shim.z_zero)
      f)

(** val fb_flt64_to_sbits : flt -> Zarith_shim.z **)

let fb_flt64_to_sbits f =
  fb_sbits64
    ((fun f -> let b = Int64.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int64.logand (Int64.shift_right_logical b i) 1L in go (i - 1) (if bit = 0L then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 63 Zarith_shim.z_zero)
      f)

(** val fb_split_by_sign :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> (flt * flt)
    option * (flt * flt) option **)

let fb_split_by_sign prec emax b e =
  if flt_leb prec emax e (flt_neg_zero prec emax)
  then ((Some (b, e)), None)
  else if flt_leb prec emax (flt_pos_zero prec emax) b
       then (None, (Some (b, e)))
       else ((Some (b, (flt_neg_zero prec emax))), (Some
              ((flt_pos_zero prec emax), e)))

(** val fb_prepend_opt : 'a1 option -> 'a1 list -> 'a1 list **)

let fb_prepend_opt o l =
  match o with
  | Some x -> x :: l
  | None -> l

(** val fb32_nan_ranges : (Zarith_shim.z * Zarith_shim.z) list **)

let fb32_nan_ranges =
  ((Zarith_shim.z_add fb32_neg_inf_sbits Zarith_shim.z_one),
    (Zarith_shim.z_opp
    Zarith_shim.z_one)) :: (((Zarith_shim.z_add fb32_pos_inf_bits
                               Zarith_shim.z_one),
    fb32_max_int) :: [])

(** val fb64_nan_ranges : (Zarith_shim.z * Zarith_shim.z) list **)

let fb64_nan_ranges =
  ((Zarith_shim.z_add fb64_neg_inf_sbits Zarith_shim.z_one),
    (Zarith_shim.z_opp
    Zarith_shim.z_one)) :: (((Zarith_shim.z_add fb64_pos_inf_bits
                               Zarith_shim.z_one),
    fb64_max_int) :: [])

(** val default_prec : Zarith_shim.z **)

let default_prec =
  prec_of Double

(** val default_emax : Zarith_shim.z **)

let default_emax =
  emax_of Double

(** val nan : fval **)

let nan =
  FNaN

(** val pos_infinity : fprec -> fval **)

let pos_infinity p =
  let prec = prec_of p in
  let emax = emax_of p in
  FItv ((flt_pos_inf prec emax), (flt_pos_inf prec emax), false)

(** val neg_infinity : fprec -> fval **)

let neg_infinity p =
  let prec = prec_of p in
  let emax = emax_of p in
  FItv ((flt_neg_inf prec emax), (flt_neg_inf prec emax), false)

(** val singleton : fprec -> flt -> fval **)

let singleton p x =
  if (fun _ _ -> Float_shim.f_is_nan) (prec_of p) (emax_of p) x
  then FNaN
  else FItv (x, x, false)

(** val inject : fprec -> bool -> flt -> flt -> fval or_bottom **)

let inject p has_nan lo hi =
  let prec = prec_of p in
  let emax = emax_of p in
  if (||) ((fun _ _ -> Float_shim.f_is_nan) prec emax lo)
       ((fun _ _ -> Float_shim.f_is_nan) prec emax hi)
  then Bottom
  else if flt_leb prec emax lo hi
       then Value (FItv (lo, hi, has_nan))
       else Bottom

(** val top : fprec -> fval **)

let top p =
  let prec = prec_of p in
  let emax = emax_of p in
  FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)

(** val top_finite : fprec -> fval **)

let top_finite p =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       FItv ((flt_min_fin prec emax), (Float_shim.f_max_fin prec emax), false)
  else FItv ((flt_neg_inf (prec_of p) (emax_of p)),
         (flt_pos_inf (prec_of p) (emax_of p)), false)

(** val is_included : fval -> fval -> bool **)

let is_included v1 v2 =
  match v1 with
  | FNaN -> (match v2 with
             | FNaN -> true
             | FItv (_, _, n2) -> n2)
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> false
     | FItv (lo2, hi2, n2) ->
       (&&)
         ((&&) (flt_leb default_prec default_emax lo2 lo1)
           (flt_leb default_prec default_emax hi1 hi2))
         ((||) (negb n1) n2))

(** val join : fval -> fval -> fval **)

let join v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> FNaN
     | FItv (lo, hi, _) -> FItv (lo, hi, true))
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> FItv (lo1, hi1, true)
     | FItv (lo2, hi2, n2) ->
       FItv ((flt_min default_prec default_emax lo1 lo2),
         (flt_max default_prec default_emax hi1 hi2), ((||) n1 n2)))

(** val narrow : fval -> fval -> fval or_bottom **)

let narrow v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> Value FNaN
     | FItv (_, _, n2) -> if n2 then Value FNaN else Bottom)
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> if n1 then Value FNaN else Bottom
     | FItv (lo2, hi2, n2) ->
       let lo = flt_max default_prec default_emax lo1 lo2 in
       let hi = flt_min default_prec default_emax hi1 hi2 in
       let hn = (&&) n1 n2 in
       if flt_leb default_prec default_emax lo hi
       then Value (FItv (lo, hi, hn))
       else if hn then Value FNaN else Bottom)

(** val is_finite : fval -> truth **)

let is_finite = function
| FNaN -> False
| FItv (lo, hi, has_nan) ->
  if (||)
       (flt_eqb default_prec default_emax hi
         (flt_neg_inf default_prec default_emax))
       (flt_eqb default_prec default_emax lo
         (flt_pos_inf default_prec default_emax))
  then False
  else if (||)
            ((||) has_nan
              (flt_eqb default_prec default_emax lo
                (flt_neg_inf default_prec default_emax)))
            (flt_eqb default_prec default_emax hi
              (flt_pos_inf default_prec default_emax))
       then Unknown
       else True

(** val is_infinite : fval -> truth **)

let is_infinite = function
| FNaN -> False
| FItv (lo, hi, has_nan) ->
  if (||) ((fun _ _ -> Float_shim.f_is_inf) default_prec default_emax lo)
       ((fun _ _ -> Float_shim.f_is_inf) default_prec default_emax hi)
  then if (&&) (flt_eqb default_prec default_emax lo hi) (negb has_nan)
       then True
       else Unknown
  else False

(** val is_not_nan : fval -> truth **)

let is_not_nan = function
| FNaN -> False
| FItv (_, _, has_nan) -> if has_nan then Unknown else True

(** val is_negative : fval -> truth **)

let is_negative = function
| FNaN -> Unknown
| FItv (lo, hi, has_nan) ->
  if has_nan
  then Unknown
  else if (fun _ _ -> Float_shim.f_sign) default_prec default_emax hi
       then True
       else if negb
                 ((fun _ _ -> Float_shim.f_sign) default_prec default_emax lo)
            then False
            else Unknown

(** val contains_a_zero : fval -> bool **)

let contains_a_zero v =
  (||)
    (match v with
     | FNaN -> false
     | FItv (lo, hi, _) ->
       (&&)
         (flt_leb default_prec default_emax lo
           (flt_neg_zero default_prec default_emax))
         (flt_leb default_prec default_emax
           (flt_neg_zero default_prec default_emax) hi))
    (match v with
     | FNaN -> false
     | FItv (lo, hi, _) ->
       (&&)
         (flt_leb default_prec default_emax lo
           (flt_pos_zero default_prec default_emax))
         (flt_leb default_prec default_emax
           (flt_pos_zero default_prec default_emax) hi))

(** val contains_pos_zero : fval -> bool **)

let contains_pos_zero = function
| FNaN -> false
| FItv (lo, hi, _) ->
  (&&)
    (flt_leb default_prec default_emax lo
      (flt_pos_zero default_prec default_emax))
    (flt_leb default_prec default_emax
      (flt_pos_zero default_prec default_emax) hi)

(** val contains_neg_zero : fval -> bool **)

let contains_neg_zero = function
| FNaN -> false
| FItv (lo, hi, _) ->
  (&&)
    (flt_leb default_prec default_emax lo
      (flt_neg_zero default_prec default_emax))
    (flt_leb default_prec default_emax
      (flt_neg_zero default_prec default_emax) hi)

(** val contains_non_zero : fval -> bool **)

let contains_non_zero = function
| FNaN -> true
| FItv (lo, hi, has_nan) ->
  (||)
    ((||) has_nan
      (flt_ltb default_prec default_emax lo
        (flt_neg_zero default_prec default_emax)))
    (flt_ltb default_prec default_emax
      (flt_pos_zero default_prec default_emax) hi)

(** val contains_pos_infinity : fval -> bool **)

let contains_pos_infinity = function
| FNaN -> false
| FItv (_, hi, _) ->
  flt_eqb default_prec default_emax hi (flt_pos_inf default_prec default_emax)

(** val contains_neg_infinity : fval -> bool **)

let contains_neg_infinity = function
| FNaN -> false
| FItv (lo, _, _) ->
  flt_eqb default_prec default_emax lo (flt_neg_inf default_prec default_emax)

(** val contains_nan : fval -> bool **)

let contains_nan = function
| FNaN -> true
| FItv (_, _, has_nan) -> has_nan

(** val neg : fval -> fval **)

let neg = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  FItv (((fun _ _ -> Float_shim.f_neg) default_prec default_emax hi),
    ((fun _ _ -> Float_shim.f_neg) default_prec default_emax lo), hn)

(** val abs : fprec -> fval -> fval **)

let abs p v =
  let prec = prec_of p in
  let emax = emax_of p in
  (match v with
   | FNaN -> FNaN
   | FItv (lo, hi, hn) ->
     if (fun _ _ -> Float_shim.f_sign) prec emax hi
     then FItv (((fun _ _ -> Float_shim.f_abs) prec emax hi),
            ((fun _ _ -> Float_shim.f_abs) prec emax lo), hn)
     else if negb ((fun _ _ -> Float_shim.f_sign) prec emax lo)
          then FItv (lo, hi, hn)
          else FItv ((flt_pos_zero prec emax),
                 (flt_max prec emax
                   ((fun _ _ -> Float_shim.f_abs) prec emax lo)
                   ((fun _ _ -> Float_shim.f_abs) prec emax hi)),
                 hn))

(** val add : fprec -> fval -> fval -> fval **)

let add p v1 v2 =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       (match v1 with
        | FNaN -> FNaN
        | FItv (b1, e1, n1) ->
          (match v2 with
           | FNaN -> FNaN
           | FItv (b2, e2, n2) ->
             let b1_ni = flt_eqb prec emax b1 (flt_neg_inf prec emax) in
             let e1_ni = flt_eqb prec emax e1 (flt_neg_inf prec emax) in
             let b1_pi = flt_eqb prec emax b1 (flt_pos_inf prec emax) in
             let e1_pi = flt_eqb prec emax e1 (flt_pos_inf prec emax) in
             let b2_ni = flt_eqb prec emax b2 (flt_neg_inf prec emax) in
             let e2_ni = flt_eqb prec emax e2 (flt_neg_inf prec emax) in
             let b2_pi = flt_eqb prec emax b2 (flt_pos_inf prec emax) in
             let e2_pi = flt_eqb prec emax e2 (flt_pos_inf prec emax) in
             if (||) ((&&) b1_pi e2_ni) ((&&) e1_ni b2_pi)
             then FNaN
             else let hn =
                    (||) ((||) ((||) n1 n2) ((&&) b1_ni e2_pi))
                      ((&&) e1_pi b2_ni)
                  in
                  let lo =
                    if (||) ((&&) b1_ni b2_pi) ((&&) b1_pi b2_ni)
                    then flt_pos_inf prec emax
                    else Float_shim.f_add prec emax Float_shim.NE b1 b2
                  in
                  let hi =
                    if (||) ((&&) e1_ni e2_pi) ((&&) e1_pi e2_ni)
                    then flt_neg_inf prec emax
                    else Float_shim.f_add prec emax Float_shim.NE e1 e2
                  in
                  FItv (lo, hi, hn)))
  else add_outward (prec_of p) (emax_of p) v1 v2

(** val sub : fprec -> fval -> fval -> fval **)

let sub p v1 v2 =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       (match v1 with
        | FNaN -> FNaN
        | FItv (b1, e1, n1) ->
          (match v2 with
           | FNaN -> FNaN
           | FItv (lo, hi, hn) ->
             let b2 = (fun _ _ -> Float_shim.f_neg) prec emax hi in
             let e2 = (fun _ _ -> Float_shim.f_neg) prec emax lo in
             let b1_ni = flt_eqb prec emax b1 (flt_neg_inf prec emax) in
             let e1_ni = flt_eqb prec emax e1 (flt_neg_inf prec emax) in
             let b1_pi = flt_eqb prec emax b1 (flt_pos_inf prec emax) in
             let e1_pi = flt_eqb prec emax e1 (flt_pos_inf prec emax) in
             let b2_ni = flt_eqb prec emax b2 (flt_neg_inf prec emax) in
             let e2_ni = flt_eqb prec emax e2 (flt_neg_inf prec emax) in
             let b2_pi = flt_eqb prec emax b2 (flt_pos_inf prec emax) in
             let e2_pi = flt_eqb prec emax e2 (flt_pos_inf prec emax) in
             if (||) ((&&) b1_pi e2_ni) ((&&) e1_ni b2_pi)
             then FNaN
             else let hn0 =
                    (||) ((||) ((||) n1 hn) ((&&) b1_ni e2_pi))
                      ((&&) e1_pi b2_ni)
                  in
                  let lo0 =
                    if (||) ((&&) b1_ni b2_pi) ((&&) b1_pi b2_ni)
                    then flt_pos_inf prec emax
                    else Float_shim.f_add prec emax Float_shim.NE b1 b2
                  in
                  let hi0 =
                    if (||) ((&&) e1_ni e2_pi) ((&&) e1_pi e2_ni)
                    then flt_neg_inf prec emax
                    else Float_shim.f_add prec emax Float_shim.NE e1 e2
                  in
                  FItv (lo0, hi0, hn0)))
  else sub_outward (prec_of p) (emax_of p) v1 v2

(** val mul : fprec -> fval -> fval -> fval **)

let mul p v1 v2 =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       combine_quadrants prec emax (mul_pp prec emax) v1 v2
  else mul_outward (prec_of p) (emax_of p) v1 v2

(** val div : fprec -> fval -> fval -> fval **)

let div p v1 v2 =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       combine_quadrants prec emax (div_pp prec emax) v1 v2
  else div_outward (prec_of p) (emax_of p) v1 v2

(** val sqrt : fprec -> fval -> fval **)

let sqrt p v =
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

(** val floor : fprec -> fval -> fval **)

let floor p v =
  round_integral_fval (prec_of p) (emax_of p) 0 v

(** val ceil : fprec -> fval -> fval **)

let ceil p v =
  round_integral_fval (prec_of p) (emax_of p) 1 v

(** val trunc : fprec -> fval -> fval **)

let trunc p v =
  round_integral_fval (prec_of p) (emax_of p) 2 v

(** val round : fprec -> fval -> fval **)

let round p v =
  round_integral_fval (prec_of p) (emax_of p) 3 v

(** val forward_comp : relation -> fval -> fval -> truth **)

let forward_comp op v1 v2 =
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
         | Lt -> forward_lt default_prec default_emax b1 e1 b2 e2
         | Le -> forward_le default_prec default_emax b1 e1 b2 e2
         | Gt -> forward_lt default_prec default_emax b2 e2 b1 e1
         | Ge -> forward_le default_prec default_emax b2 e2 b1 e1
         | Eq -> forward_eq default_prec default_emax b1 e1 b2 e2
         | Ne -> inv_truth (forward_eq default_prec default_emax b1 e1 b2 e2)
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

(** val backward_comp_left_true :
    relation -> fprec -> fval -> fval -> fval or_bottom **)

let backward_comp_left_true op p v1 v2 =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       let bf = backward_comp_left_true_finite prec emax op in
       (match op with
        | Ne -> backward_comp_with_nan prec emax bf v1 v2
        | _ -> backward_comp_no_nan prec emax bf v1 v2)
  else backward_comp_left_true_inexact (prec_of p) (emax_of p) op v1 v2

(** val backward_comp_left_false :
    relation -> fprec -> fval -> fval -> fval or_bottom **)

let backward_comp_left_false op p v1 v2 =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       let bf = backward_comp_left_true_finite prec emax (opposite_rel op) in
       (match op with
        | Ne -> backward_comp_no_nan prec emax bf v1 v2
        | _ -> backward_comp_with_nan prec emax bf v1 v2)
  else backward_comp_left_false_inexact (prec_of p) (emax_of p) op v1 v2

(** val backward_is_finite : fprec -> bool -> fval -> fval or_bottom **)

let backward_is_finite p positive0 v =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       (match v with
        | FNaN -> if positive0 then Bottom else Value FNaN
        | FItv (b, e, hn) ->
          if positive0
          then let lo1 = flt_min_fin prec emax in
               let hi1 = Float_shim.f_max_fin prec emax in
               let n1 = false in
               (match v with
                | FNaN -> if n1 then Value FNaN else Bottom
                | FItv (lo2, hi2, n2) ->
                  let lo = flt_max prec emax lo1 lo2 in
                  let hi = flt_min prec emax hi1 hi2 in
                  let hn0 = (&&) n1 n2 in
                  if flt_leb prec emax lo hi
                  then Value (FItv (lo, hi, hn0))
                  else if hn0 then Value FNaN else Bottom)
          else if (fun _ _ -> Float_shim.f_is_inf) prec emax b
               then if (fun _ _ -> Float_shim.f_is_inf) prec emax e
                    then Value (FItv (b, e, hn))
                    else Value (FItv (b, b, hn))
               else if (fun _ _ -> Float_shim.f_is_inf) prec emax e
                    then Value (FItv (e, e, hn))
                    else if hn then Value FNaN else Bottom)
  else backward_is_finite_inexact (prec_of p) (emax_of p) positive0 v

(** val backward_is_infinite : fprec -> bool -> fval -> fval or_bottom **)

let backward_is_infinite p positive0 v =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       (match v with
        | FNaN -> if positive0 then Bottom else Value FNaN
        | FItv (b, e, _) ->
          if positive0
          then if (fun _ _ -> Float_shim.f_is_inf) prec emax b
               then if (fun _ _ -> Float_shim.f_is_inf) prec emax e
                    then Value (FItv (b, e, false))
                    else Value (FItv (b, b, false))
               else if (fun _ _ -> Float_shim.f_is_inf) prec emax e
                    then Value (FItv (e, e, false))
                    else Bottom
          else (match add_nan prec emax (FItv ((flt_min_fin prec emax),
                        (Float_shim.f_max_fin prec emax), false)) with
                | FNaN ->
                  (match v with
                   | FNaN -> Value FNaN
                   | FItv (_, _, n2) -> if n2 then Value FNaN else Bottom)
                | FItv (lo1, hi1, n1) ->
                  (match v with
                   | FNaN -> if n1 then Value FNaN else Bottom
                   | FItv (lo2, hi2, n2) ->
                     let lo = flt_max prec emax lo1 lo2 in
                     let hi = flt_min prec emax hi1 hi2 in
                     let hn = (&&) n1 n2 in
                     if flt_leb prec emax lo hi
                     then Value (FItv (lo, hi, hn))
                     else if hn then Value FNaN else Bottom)))
  else backward_is_infinite_inexact (prec_of p) (emax_of p) positive0 v

(** val backward_is_nan : bool -> fval -> fval or_bottom **)

let backward_is_nan positive0 = function
| FNaN -> if positive0 then Value FNaN else Bottom
| FItv (b, e, b0) ->
  if b0
  then if positive0 then Value FNaN else Value (FItv (b, e, false))
  else if positive0 then Bottom else Value (FItv (b, e, false))

(** val backward_add :
    fprec -> fval -> fval -> fval -> (fval * fval) or_bottom **)

let backward_add p left right result =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       (match backward_add_one prec emax right result with
        | Bottom -> Bottom
        | Value l_pre ->
          (match match left with
                 | FNaN ->
                   (match l_pre with
                    | FNaN -> Value FNaN
                    | FItv (_, _, n2) -> if n2 then Value FNaN else Bottom)
                 | FItv (lo1, hi1, n1) ->
                   (match l_pre with
                    | FNaN -> if n1 then Value FNaN else Bottom
                    | FItv (lo2, hi2, n2) ->
                      let lo = flt_max prec emax lo1 lo2 in
                      let hi = flt_min prec emax hi1 hi2 in
                      let hn = (&&) n1 n2 in
                      if flt_leb prec emax lo hi
                      then Value (FItv (lo, hi, hn))
                      else if hn then Value FNaN else Bottom) with
           | Bottom -> Bottom
           | Value left' ->
             (match backward_add_one prec emax left result with
              | Bottom -> Bottom
              | Value r_pre ->
                (match match right with
                       | FNaN ->
                         (match r_pre with
                          | FNaN -> Value FNaN
                          | FItv (_, _, n2) ->
                            if n2 then Value FNaN else Bottom)
                       | FItv (lo1, hi1, n1) ->
                         (match r_pre with
                          | FNaN -> if n1 then Value FNaN else Bottom
                          | FItv (lo2, hi2, n2) ->
                            let lo = flt_max prec emax lo1 lo2 in
                            let hi = flt_min prec emax hi1 hi2 in
                            let hn = (&&) n1 n2 in
                            if flt_leb prec emax lo hi
                            then Value (FItv (lo, hi, hn))
                            else if hn then Value FNaN else Bottom) with
                 | Bottom -> Bottom
                 | Value right' -> Value (left', right')))))
  else backward_add_inexact (prec_of p) (emax_of p) left right result

(** val backward_sub :
    fprec -> fval -> fval -> fval -> (fval * fval) or_bottom **)

let backward_sub p left right result =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       (match let right0 = bwd_neg_fval prec emax right in
              (match backward_add_one prec emax right0 result with
               | Bottom -> Bottom
               | Value l_pre ->
                 (match match left with
                        | FNaN ->
                          (match l_pre with
                           | FNaN -> Value FNaN
                           | FItv (_, _, n2) ->
                             if n2 then Value FNaN else Bottom)
                        | FItv (lo1, hi1, n1) ->
                          (match l_pre with
                           | FNaN -> if n1 then Value FNaN else Bottom
                           | FItv (lo2, hi2, n2) ->
                             let lo = flt_max prec emax lo1 lo2 in
                             let hi = flt_min prec emax hi1 hi2 in
                             let hn = (&&) n1 n2 in
                             if flt_leb prec emax lo hi
                             then Value (FItv (lo, hi, hn))
                             else if hn then Value FNaN else Bottom) with
                  | Bottom -> Bottom
                  | Value left' ->
                    (match backward_add_one prec emax left result with
                     | Bottom -> Bottom
                     | Value r_pre ->
                       (match match right0 with
                              | FNaN ->
                                (match r_pre with
                                 | FNaN -> Value FNaN
                                 | FItv (_, _, n2) ->
                                   if n2 then Value FNaN else Bottom)
                              | FItv (lo1, hi1, n1) ->
                                (match r_pre with
                                 | FNaN -> if n1 then Value FNaN else Bottom
                                 | FItv (lo2, hi2, n2) ->
                                   let lo = flt_max prec emax lo1 lo2 in
                                   let hi = flt_min prec emax hi1 hi2 in
                                   let hn = (&&) n1 n2 in
                                   if flt_leb prec emax lo hi
                                   then Value (FItv (lo, hi, hn))
                                   else if hn then Value FNaN else Bottom) with
                        | Bottom -> Bottom
                        | Value right' -> Value (left', right'))))) with
        | Bottom -> Bottom
        | Value p0 ->
          let (left', nright') = p0 in
          Value (left', (bwd_neg_fval prec emax nright')))
  else backward_sub_inexact (prec_of p) (emax_of p) left right result

(** val backward_cast : fprec -> fprec -> fval -> fval or_bottom **)

let backward_cast src dst v =
  match src with
  | Single ->
    (match dst with
     | Single ->
       backward_cast_id (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))) v
     | _ -> backward_cast_s2d v)
  | Double ->
    (match dst with
     | Single -> backward_cast_d2s v
     | _ ->
       backward_cast_id (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) v)
  | _ ->
    (match dst with
     | Single -> backward_cast_inexact_s v
     | Double -> backward_cast_inexact_d v
     | _ ->
       backward_cast_id (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) v)

(** val cast_int_to_float :
    fprec -> Zarith_shim.z option -> Zarith_shim.z option -> fval **)

let cast_int_to_float p lo_opt hi_opt =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       let lo =
         match lo_opt with
         | Some z0 -> Float_shim.f_of_Z prec emax Float_shim.NE z0
         | None -> flt_neg_inf prec emax
       in
       let hi =
         match hi_opt with
         | Some z0 -> Float_shim.f_of_Z prec emax Float_shim.NE z0
         | None -> flt_pos_inf prec emax
       in
       FItv (lo, hi, false)
  else cast_int_to_float_outward (prec_of p) (emax_of p) lo_opt hi_opt

(** val is_singleton : fval -> bool **)

let is_singleton = function
| FNaN -> true
| FItv (lo, hi, has_nan) ->
  (&&) (flt_eqb default_prec default_emax lo hi) (negb has_nan)

(** val has_greater_min_bound : fval -> fval -> int **)

let has_greater_min_bound v1 v2 =
  match v1 with
  | FNaN -> (match v2 with
             | FNaN -> 0
             | FItv (_, _, _) -> 1)
  | FItv (m1, _, _) ->
    (match v2 with
     | FNaN -> (-1)
     | FItv (m2, _, _) ->
       (fun _ _ -> Float_shim.f_total_compare) default_prec default_emax m1 m2)

(** val has_smaller_max_bound : fval -> fval -> int **)

let has_smaller_max_bound v1 v2 =
  match v1 with
  | FNaN -> (match v2 with
             | FNaN -> 0
             | FItv (_, _, _) -> 1)
  | FItv (_, m1, _) ->
    (match v2 with
     | FNaN -> (-1)
     | FItv (_, m2, _) ->
       (fun _ _ -> Float_shim.f_total_compare) default_prec default_emax m2 m1)

(** val next_float_frama : fprec -> flt -> flt **)

let next_float_frama p x =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       if (fun _ _ -> Float_shim.f_is_inf) prec emax x
       then x
       else flt_next_ieee prec emax x
  else x

(** val prev_float_frama : fprec -> flt -> flt **)

let prev_float_frama p x =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       if (fun _ _ -> Float_shim.f_is_inf) prec emax x
       then x
       else flt_prev_ieee prec emax x
  else x

(** val widen_hints : fprec -> flt list -> fval -> fval -> fval **)

let widen_hints p hints v1 v2 =
  match p with
  | Single -> widen_hints_single hints v1 v2
  | _ ->
    let prec = (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    in
    let emax = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))))))))
    in
    (match v1 with
     | FNaN ->
       (match v2 with
        | FNaN -> FNaN
        | FItv (lo2, hi2, _) -> FItv (lo2, hi2, true))
     | FItv (lo1, hi1, n1) ->
       (match v2 with
        | FNaN -> FItv (lo1, hi1, true)
        | FItv (lo2, hi2, n2) ->
          let lo_base = flt_min prec emax lo1 lo2 in
          let hi_base = flt_max prec emax hi1 hi2 in
          let lo =
            if flt_eqb prec emax lo1 lo_base
            then lo_base
            else widen_down_bound prec emax hints lo_base
          in
          let hi =
            if flt_eqb prec emax hi1 hi_base
            then hi_base
            else widen_up_bound prec emax hints hi_base
          in
          FItv (lo, hi, ((||) n1 n2))))

(** val subdivide : fprec -> fval -> (fval * fval) option **)

let subdivide p v =
  if is_exact_prec p
  then let prec = prec_of p in
       let emax = emax_of p in
       (match v with
        | FNaN -> None
        | FItv (b, e, b0) ->
          if b0
          then Some ((FItv (b, e, false)), FNaN)
          else if flt_eqb prec emax b e
               then None
               else if flt_eqb prec emax b (flt_neg_inf prec emax)
                    then Some ((FItv ((flt_neg_inf prec emax),
                           (flt_neg_inf prec emax), false)), (FItv
                           ((flt_min_fin prec emax), e, false)))
                    else if flt_eqb prec emax e (flt_pos_inf prec emax)
                         then Some ((FItv (b,
                                (Float_shim.f_max_fin prec emax), false)),
                                (FItv ((flt_pos_inf prec emax),
                                (flt_pos_inf prec emax), false)))
                         else let nb = Float_shim.f_next prec emax b in
                              if flt_eqb prec emax nb e
                              then Some ((FItv (b, b, false)), (FItv (e, e,
                                     false)))
                              else let m0 = subdiv_avg_candidate prec emax b e
                                   in
                                   let mid =
                                     if (&&)
                                          ((&&)
                                            (negb
                                              ((fun _ _ -> Float_shim.f_is_nan)
                                                prec emax m0))
                                            (flt_leb prec emax b m0))
                                          (flt_ltb prec emax m0 e)
                                     then m0
                                     else b
                                   in
                                   let smid = Float_shim.f_next prec emax mid
                                   in
                                   Some ((FItv (b, mid, false)), (FItv (smid,
                                   e, false))))
  else None

(** val bits_of_float32_list :
    fval -> (Zarith_shim.z * Zarith_shim.z) list **)

let bits_of_float32_list = function
| FNaN -> fb32_nan_ranges
| FItv (b, e, has_nan) ->
  let nan_rs = if has_nan then fb32_nan_ranges else [] in
  let (neg_opt, pos_opt) =
    fb_split_by_sign (prec_of Single) (emax_of Single) b e
  in
  let neg_r =
    match neg_opt with
    | Some p ->
      let (bn, en) = p in
      Some ((fb_flt32_to_sbits en), (fb_flt32_to_sbits bn))
    | None -> None
  in
  let pos_r =
    match pos_opt with
    | Some p ->
      let (bp, ep) = p in
      Some ((fb_flt32_to_sbits bp), (fb_flt32_to_sbits ep))
    | None -> None
  in
  fb_prepend_opt pos_r (fb_prepend_opt neg_r nan_rs)

(** val bits_of_float64_list :
    fval -> (Zarith_shim.z * Zarith_shim.z) list **)

let bits_of_float64_list = function
| FNaN -> fb64_nan_ranges
| FItv (b, e, has_nan) ->
  let nan_rs = if has_nan then fb64_nan_ranges else [] in
  let (neg_opt, pos_opt) =
    fb_split_by_sign (prec_of Double) (emax_of Double) b e
  in
  let neg_r =
    match neg_opt with
    | Some p ->
      let (bn, en) = p in
      Some ((fb_flt64_to_sbits en), (fb_flt64_to_sbits bn))
    | None -> None
  in
  let pos_r =
    match pos_opt with
    | Some p ->
      let (bp, ep) = p in
      Some ((fb_flt64_to_sbits bp), (fb_flt64_to_sbits ep))
    | None -> None
  in
  fb_prepend_opt pos_r (fb_prepend_opt neg_r nan_rs)
