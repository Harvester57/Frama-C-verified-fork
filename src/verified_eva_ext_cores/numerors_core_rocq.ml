
(** val negb : bool -> bool **)

let negb = function
| true -> false
| false -> true

(** val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map f = function
| Some a -> Some (f a)
| None -> None

(** val fst : ('a1 * 'a2) -> 'a1 **)

let fst = function
| (x, _) -> x

(** val snd : ('a1 * 'a2) -> 'a2 **)

let snd = function
| (_, y) -> y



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

(** val qle : q -> q -> bool **)

let qle =
  qle_bool

(** val qlt : q -> q -> bool **)

let qlt a b =
  negb (qle b a)

(** val qeq : q -> q -> bool **)

let qeq =
  qeq_bool

(** val qmin : q -> q -> q **)

let qmin a b =
  if qle a b then a else b

(** val qmax : q -> q -> q **)

let qmax a b =
  if qle a b then b else a

(** val qabs : q -> q **)

let qabs a =
  if qle { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one } a
  then a
  else qopp a

(** val qnorm : q -> q **)

let qnorm q0 =
  let n = q0.qnum in
  let d = q0.qden in
  let g = Zarith_shim.z_gcd n d in
  { qnum = (Zarith_shim.z_fdiv n g); qden =
  ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x) (Zarith_shim.z_fdiv d g)) }

(** val qadd : q -> q -> q **)

let qadd a b =
  qnorm (qplus a b)

(** val qsub : q -> q -> q **)

let qsub a b =
  qnorm (qminus a b)

(** val qmul : q -> q -> q **)

let qmul a b =
  qnorm (qmult a b)

(** val qdiv0 : q -> q -> q **)

let qdiv0 a b =
  qnorm (qdiv a b)

(** val qneg : q -> q **)

let qneg =
  qopp

(** val pow2q : Zarith_shim.z -> q **)

let pow2q e =
  if Zarith_shim.z_leb Zarith_shim.z_zero e
  then { qnum = (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) e);
         qden = Zarith_shim.z_one }
  else { qnum = Zarith_shim.z_one; qden =
         ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x)
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
             (Zarith_shim.z_opp e))) }

(** val qlog2_floor : q -> Zarith_shim.z **)

let qlog2_floor q0 =
  let middle =
    Zarith_shim.z_sub (Zarith_shim.z_log2 q0.qnum)
      (Zarith_shim.z_log2 q0.qden)
  in
  if qle (pow2q middle) q0
  then middle
  else Zarith_shim.z_sub middle Zarith_shim.z_one

(** val isqrt_aux :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let rec isqrt_aux fuel n lo0 hi0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> (lo0, hi0))
    (fun k ->
    if Zarith_shim.z_leb (Zarith_shim.z_sub hi0 lo0) Zarith_shim.z_one
    then (lo0, hi0)
    else let mid =
           Zarith_shim.z_fdiv (Zarith_shim.z_add lo0 hi0) (Zarith_shim.z_2p
             Zarith_shim.z_one)
         in
         if Zarith_shim.z_leb (Zarith_shim.z_mul mid mid) n
         then isqrt_aux k n mid hi0
         else isqrt_aux k n lo0 mid)
    fuel

(** val nat_of_log : Zarith_shim.z -> int **)

let rec nat_of_log p =
  Zarith_shim.z_pos_case
    (fun q0 -> Stdlib.succ (nat_of_log q0))
    (fun q0 -> Stdlib.succ (nat_of_log q0))
    (fun _ -> Stdlib.succ 0)
    p

(** val isqrt : Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let isqrt n =
  Zarith_shim.z_case
    (fun _ -> (Zarith_shim.z_zero, Zarith_shim.z_one))
    (fun p ->
    isqrt_aux (Stdlib.succ (nat_of_log p)) n Zarith_shim.z_zero
      (Zarith_shim.z_add n Zarith_shim.z_one))
    (fun _ -> (Zarith_shim.z_zero, Zarith_shim.z_one))
    n

type itv = { lo : q option; hi : q option }

(** val singleton : q -> itv **)

let singleton q0 =
  { lo = (Some q0); hi = (Some q0) }

(** val zero : itv **)

let zero =
  singleton { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }

(** val top : itv **)

let top =
  { lo = None; hi = None }

(** val lo_min : q option -> q option -> q option **)

let lo_min a b =
  match a with
  | Some x -> (match b with
               | Some y -> Some (qmin x y)
               | None -> None)
  | None -> None

(** val hi_max : q option -> q option -> q option **)

let hi_max a b =
  match a with
  | Some x -> (match b with
               | Some y -> Some (qmax x y)
               | None -> None)
  | None -> None

(** val lo_max : q option -> q option -> q option **)

let lo_max a b =
  match a with
  | Some x -> (match b with
               | Some y -> Some (qmax x y)
               | None -> Some x)
  | None -> b

(** val hi_min : q option -> q option -> q option **)

let hi_min a b =
  match a with
  | Some x -> (match b with
               | Some y -> Some (qmin x y)
               | None -> Some x)
  | None -> b

(** val lo_le : q option -> q option -> bool **)

let lo_le a b =
  match a with
  | Some x -> (match b with
               | Some y -> qle x y
               | None -> false)
  | None -> true

(** val hi_le : q option -> q option -> bool **)

let hi_le a b =
  match a with
  | Some x -> (match b with
               | Some y -> qle x y
               | None -> true)
  | None -> (match b with
             | Some _ -> false
             | None -> true)

(** val join : itv -> itv -> itv **)

let join a b =
  { lo = (lo_min a.lo b.lo); hi = (hi_max a.hi b.hi) }

(** val is_included : itv -> itv -> bool **)

let is_included a b =
  (&&) (lo_le b.lo a.lo) (hi_le a.hi b.hi)

(** val nonempty : q option -> q option -> bool **)

let nonempty l h =
  match l with
  | Some x -> (match h with
               | Some y -> qle x y
               | None -> true)
  | None -> true

(** val narrow : itv -> itv -> itv option **)

let narrow a b =
  let l = lo_max a.lo b.lo in
  let h = hi_min a.hi b.hi in
  if nonempty l h then Some { lo = l; hi = h } else None

(** val is_top : itv -> bool **)

let is_top a =
  match a.lo with
  | Some _ -> false
  | None -> (match a.hi with
             | Some _ -> false
             | None -> true)

(** val lift2 : (q -> q -> q) -> q option -> q option -> q option **)

let lift2 f a b =
  match a with
  | Some x -> (match b with
               | Some y -> Some (f x y)
               | None -> None)
  | None -> None

(** val neg : itv -> itv **)

let neg a =
  { lo = (option_map qneg a.hi); hi = (option_map qneg a.lo) }

(** val add : itv -> itv -> itv **)

let add a b =
  { lo = (lift2 qadd a.lo b.lo); hi = (lift2 qadd a.hi b.hi) }

(** val sub : itv -> itv -> itv **)

let sub a b =
  { lo = (lift2 qsub a.lo b.hi); hi = (lift2 qsub a.hi b.lo) }

(** val nonneg : itv -> bool **)

let nonneg a =
  match a.lo with
  | Some l -> qle { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one } l
  | None -> false

(** val mul : itv -> itv -> itv **)

let mul a b =
  match a.lo with
  | Some l1 ->
    (match a.hi with
     | Some h1 ->
       (match b.lo with
        | Some l2 ->
          (match b.hi with
           | Some h2 ->
             let p1 = qmul l1 l2 in
             let p2 = qmul l1 h2 in
             let p3 = qmul h1 l2 in
             let p4 = qmul h1 h2 in
             { lo = (Some (qmin (qmin p1 p2) (qmin p3 p4))); hi = (Some
             (qmax (qmax p1 p2) (qmax p3 p4))) }
           | None ->
             if (&&) (nonneg a) (nonneg b)
             then { lo = (lift2 qmul a.lo b.lo); hi = (lift2 qmul a.hi b.hi) }
             else top)
        | None ->
          if (&&) (nonneg a) (nonneg b)
          then { lo = (lift2 qmul a.lo b.lo); hi = (lift2 qmul a.hi b.hi) }
          else top)
     | None ->
       if (&&) (nonneg a) (nonneg b)
       then { lo = (lift2 qmul a.lo b.lo); hi = (lift2 qmul a.hi b.hi) }
       else top)
  | None ->
    if (&&) (nonneg a) (nonneg b)
    then { lo = (lift2 qmul a.lo b.lo); hi = (lift2 qmul a.hi b.hi) }
    else top

(** val inv : itv -> itv **)

let inv b =
  match b.lo with
  | Some l ->
    if qlt { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one } l
    then { lo =
           (match b.hi with
            | Some h' ->
              Some
                (qdiv0 { qnum = Zarith_shim.z_one; qden = Zarith_shim.z_one }
                  h')
            | None ->
              Some { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one });
           hi = (Some
           (qdiv0 { qnum = Zarith_shim.z_one; qden = Zarith_shim.z_one } l)) }
    else (match b.hi with
          | Some h' ->
            if qlt h' { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
            then { lo = (Some
                   (qdiv0 { qnum = Zarith_shim.z_one; qden =
                     Zarith_shim.z_one } h'));
                   hi = (Some
                   (qdiv0 { qnum = Zarith_shim.z_one; qden =
                     Zarith_shim.z_one } l)) }
            else top
          | None -> top)
  | None ->
    (match b.hi with
     | Some h' ->
       if qlt h' { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
       then { lo = (Some
              (qdiv0 { qnum = Zarith_shim.z_one; qden = Zarith_shim.z_one }
                h'));
              hi = (Some { qnum = Zarith_shim.z_zero; qden =
              Zarith_shim.z_one }) }
       else top
     | None -> top)

(** val excludes_zero : itv -> bool **)

let excludes_zero b =
  match b.lo with
  | Some l ->
    (||) (qlt { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one } l)
      (match b.hi with
       | Some h ->
         qlt h { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
       | None -> false)
  | None ->
    (match b.hi with
     | Some h -> qlt h { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
     | None -> false)

(** val div : itv -> itv -> itv **)

let div a b =
  if excludes_zero b then mul a (inv b) else top

(** val sqrt_scale : Zarith_shim.z **)

let sqrt_scale =
  Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one))) (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))

(** val qsqrt_pair : q -> q * q **)

let qsqrt_pair q0 =
  let n =
    Zarith_shim.z_mul
      (Zarith_shim.z_mul (Zarith_shim.z_mul q0.qnum q0.qden) sqrt_scale)
      sqrt_scale
  in
  let d =
    (fun x -> Zarith_shim.z_max Zarith_shim.z_one x)
      (Zarith_shim.z_mul q0.qden sqrt_scale)
  in
  let (l, h) = isqrt n in ({ qnum = l; qden = d }, { qnum = h; qden = d })

(** val qsqrt_lo : q -> q **)

let qsqrt_lo q0 =
  if qle q0 { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  then { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  else fst (qsqrt_pair q0)

(** val qsqrt_hi : q -> q **)

let qsqrt_hi q0 =
  if qle q0 { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  then { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  else snd (qsqrt_pair q0)

(** val sqrt_itv : itv -> itv **)

let sqrt_itv a =
  match a.lo with
  | Some l ->
    if qle { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one } l
    then { lo = (Some (qsqrt_lo l)); hi = (option_map qsqrt_hi a.hi) }
    else top
  | None -> top

(** val backward_le : itv -> itv -> itv option **)

let backward_le left right =
  let h = hi_min left.hi right.hi in
  if nonempty left.lo h then Some { lo = left.lo; hi = h } else None

(** val backward_ge : itv -> itv -> itv option **)

let backward_ge left right =
  let l = lo_max left.lo right.lo in
  if nonempty l left.hi then Some { lo = l; hi = left.hi } else None

(** val abs_bounds : itv -> (q * q) option **)

let abs_bounds a =
  match a.lo with
  | Some l ->
    (match a.hi with
     | Some h ->
       let m = qmax (qabs l) (qabs h) in
       if (&&) (qle l { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one })
            (qle { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one } h)
       then Some ({ qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }, m)
       else Some ((qmin (qabs l) (qabs h)), m)
     | None -> None)
  | None -> None

type fmt =
| F32
| F64

(** val prec_of : fmt -> Zarith_shim.z **)

let prec_of = function
| F32 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one))))
| F64 ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))

(** val emax_of : fmt -> Zarith_shim.z **)

let emax_of = function
| F32 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))
| F64 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))

(** val emin_of : fmt -> Zarith_shim.z **)

let emin_of f =
  Zarith_shim.z_sub
    (Zarith_shim.z_sub (Zarith_shim.z_2p1 Zarith_shim.z_one) (emax_of f))
    (prec_of f)

(** val ulp_one_q : fmt -> q **)

let ulp_one_q f =
  pow2q (Zarith_shim.z_opp (prec_of f))

(** val delta_q : fmt -> q **)

let delta_q f =
  pow2q (emin_of f)

(** val smallest_normal_q : fmt -> q **)

let smallest_normal_q f =
  pow2q
    (Zarith_shim.z_sub (Zarith_shim.z_add (emin_of f) (prec_of f))
      Zarith_shim.z_one)

(** val max_float_q : fmt -> q **)

let max_float_q f =
  qsub (pow2q (emax_of f)) (pow2q (Zarith_shim.z_sub (emax_of f) (prec_of f)))

(** val elem_bound : fmt -> q -> q -> q **)

let elem_bound f l u =
  let eps =
    if qle (smallest_normal_q f) u
    then qmul (pow2q (qlog2_floor u)) (ulp_one_q f)
    else { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  in
  let del =
    if qlt l (smallest_normal_q f)
    then delta_q f
    else { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  in
  qmax eps del

(** val elementary_abs : fmt -> itv -> itv **)

let elementary_abs f a =
  match abs_bounds a with
  | Some p ->
    let (l, u) = p in
    if qlt (max_float_q f) u
    then top
    else if qle u { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
         then zero
         else let e = elem_bound f l u in
              { lo = (Some (qneg e)); hi = (Some e) }
  | None -> top

(** val linear_exact : itv -> itv -> bool **)

let linear_exact l r =
  match l.lo with
  | Some a ->
    (match l.hi with
     | Some b ->
       (match r.lo with
        | Some c ->
          (match r.hi with
           | Some d ->
             (||)
               ((||)
                 ((||)
                   ((&&)
                     (qle
                       (qdiv0 d { qnum = (Zarith_shim.z_2p Zarith_shim.z_one);
                         qden = Zarith_shim.z_one })
                       a)
                     (qle b
                       (qmul c { qnum = (Zarith_shim.z_2p Zarith_shim.z_one);
                         qden = Zarith_shim.z_one })))
                   ((&&)
                     (qle
                       (qdiv0 b { qnum = (Zarith_shim.z_2p Zarith_shim.z_one);
                         qden = Zarith_shim.z_one })
                       c)
                     (qle d
                       (qmul a { qnum = (Zarith_shim.z_2p Zarith_shim.z_one);
                         qden = Zarith_shim.z_one }))))
                 ((&&)
                   (qeq a { qnum = Zarith_shim.z_zero; qden =
                     Zarith_shim.z_one })
                   (qeq b { qnum = Zarith_shim.z_zero; qden =
                     Zarith_shim.z_one })))
               ((&&)
                 (qeq c { qnum = Zarith_shim.z_zero; qden =
                   Zarith_shim.z_one })
                 (qeq d { qnum = Zarith_shim.z_zero; qden =
                   Zarith_shim.z_one }))
           | None -> false)
        | None -> false)
     | None -> false)
  | None -> false

(** val sterbenz_pair : q -> q -> bool **)

let sterbenz_pair x y =
  if (||) (qeq x { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one })
       (qeq y { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one })
  then true
  else if (||)
            ((&&)
              (qlt x { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one })
              (qlt { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one } y))
            ((&&)
              (qlt { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one } x)
              (qlt y { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }))
       then false
       else let x' = qabs x in
            let y' = qabs y in
            let big = qmax x' y' in
            let small = qmin x' y' in
            qle big
              (qmul small { qnum = (Zarith_shim.z_2p Zarith_shim.z_one);
                qden = Zarith_shim.z_one })

(** val linear_exact_master : itv -> itv -> bool **)

let linear_exact_master l r =
  match l.lo with
  | Some a ->
    (match l.hi with
     | Some b ->
       (match r.lo with
        | Some c ->
          (match r.hi with
           | Some d -> (&&) (sterbenz_pair b c) (sterbenz_pair a d)
           | None -> false)
        | None -> false)
     | None -> false)
  | None -> false

(** val pow2_of : itv -> Zarith_shim.z option **)

let pow2_of a =
  match a.lo with
  | Some x ->
    (match a.hi with
     | Some y ->
       if (&&) (qeq x y)
            (negb
              (qeq x { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }))
       then let k = qlog2_floor (qabs x) in
            if qeq (pow2q k) (qabs x) then Some k else None
       else None
     | None -> None)
  | None -> None

type itv0 = { min : Zarith_shim.z option; max : Zarith_shim.z option;
              rem : Zarith_shim.z; modu : Zarith_shim.z }

type repr = { exact : itv; absolute : itv; relative : itv; format : fmt }

type value =
| VTop
| VFalse
| VRepr of repr

(** val approx : repr -> itv **)

let approx r =
  add r.exact r.absolute

(** val fmt_eqb : fmt -> fmt -> bool **)

let fmt_eqb a b =
  match a with
  | F32 -> (match b with
            | F32 -> true
            | F64 -> false)
  | F64 -> (match b with
            | F32 -> false
            | F64 -> true)

(** val relative_of : itv -> itv -> itv **)

let relative_of ex ab =
  if excludes_zero ex then div ab ex else top

(** val make : itv -> itv -> fmt -> value **)

let make ex ab fm =
  if is_top ex
  then VTop
  else VRepr { exact = ex; absolute = ab; relative = (relative_of ex ab);
         format = fm }

(** val add_v : value -> value -> value **)

let add_v v1 v2 =
  match v1 with
  | VRepr a ->
    (match v2 with
     | VRepr b ->
       if fmt_eqb a.format b.format
       then let prop = add a.absolute b.absolute in
            let ab =
              if linear_exact (approx a) (neg (approx b))
              then prop
              else add prop
                     (elementary_abs a.format (add (approx a) (approx b)))
            in
            make (add a.exact b.exact) ab a.format
       else VTop
     | _ -> VTop)
  | _ -> VTop

(** val sub_v : value -> value -> value **)

let sub_v v1 v2 =
  match v1 with
  | VRepr a ->
    (match v2 with
     | VRepr b ->
       if fmt_eqb a.format b.format
       then let prop = sub a.absolute b.absolute in
            let ab =
              if linear_exact (approx a) (approx b)
              then prop
              else add prop
                     (elementary_abs a.format (sub (approx a) (approx b)))
            in
            make (sub a.exact b.exact) ab a.format
       else VTop
     | _ -> VTop)
  | _ -> VTop

(** val normal_range : fmt -> itv -> bool **)

let normal_range fm ap =
  match abs_bounds ap with
  | Some p -> let (l, _) = p in qle (smallest_normal_q fm) l
  | None -> false

(** val mul_v : value -> value -> value **)

let mul_v v1 v2 =
  match v1 with
  | VRepr a ->
    (match v2 with
     | VRepr b ->
       if fmt_eqb a.format b.format
       then let prop =
              add (add (mul a.exact b.absolute) (mul b.exact a.absolute))
                (mul a.absolute b.absolute)
            in
            let ap = mul (approx a) (approx b) in
            let scaling =
              match pow2_of (approx a) with
              | Some _ -> normal_range a.format ap
              | None ->
                (match pow2_of (approx b) with
                 | Some _ -> normal_range a.format ap
                 | None -> false)
            in
            let ab =
              if scaling then prop else add prop (elementary_abs a.format ap)
            in
            make (mul a.exact b.exact) ab a.format
       else VTop
     | _ -> VTop)
  | _ -> VTop

(** val div_v : value -> value -> value **)

let div_v v1 v2 =
  match v1 with
  | VRepr a ->
    (match v2 with
     | VRepr b ->
       if (&&) ((&&) (fmt_eqb a.format b.format) (excludes_zero b.exact))
            (excludes_zero (approx b))
       then let prop =
              div (sub a.absolute (div (mul a.exact b.absolute) b.exact))
                (approx b)
            in
            let ap = div (approx a) (approx b) in
            let scaling =
              match pow2_of (approx b) with
              | Some _ -> normal_range a.format ap
              | None -> false
            in
            let ab =
              if scaling then prop else add prop (elementary_abs a.format ap)
            in
            make (div a.exact b.exact) ab a.format
       else VTop
     | _ -> VTop)
  | _ -> VTop

(** val neg_v : value -> value **)

let neg_v = function
| VRepr a -> make (neg a.exact) (neg a.absolute) a.format
| _ -> VTop

(** val sqrt_v : value -> value **)

let sqrt_v = function
| VRepr a ->
  (match a.exact.lo with
   | Some l ->
     if (&&) (qlt { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one } l)
          (nonneg (approx a))
     then let ex = sqrt_itv a.exact in
          let ap = sqrt_itv (approx a) in
          let prop = div a.absolute (add ap ex) in
          make ex (add prop (elementary_abs a.format ap)) a.format
     else VTop
   | None -> VTop)
| _ -> VTop

(** val cast_v : fmt -> value -> value **)

let cast_v dst = function
| VTop -> VTop
| VFalse ->
  VRepr { exact = zero; absolute = zero; relative = zero; format = dst }
| VRepr a ->
  (match a.format with
   | F32 ->
     VRepr { exact = a.exact; absolute = a.absolute; relative = a.relative;
       format = dst }
   | F64 ->
     (match dst with
      | F32 ->
        make a.exact (add a.absolute (elementary_abs F32 (approx a))) F32
      | F64 ->
        VRepr { exact = a.exact; absolute = a.absolute; relative = a.relative;
          format = dst }))

(** val qopt : Zarith_shim.z option -> q option **)

let qopt o =
  option_map inject_Z o

(** val small_int : fmt -> Zarith_shim.z option -> bool **)

let small_int fm = function
| Some n ->
  Zarith_shim.z_ltb (Zarith_shim.z_abs n)
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (prec_of fm))
| None -> false

(** val int_cast_v : fmt -> itv0 -> value **)

let int_cast_v fm iv =
  let ex = { lo = (qopt iv.min); hi = (qopt iv.max) } in
  let ab =
    if (&&) (small_int fm iv.min) (small_int fm iv.max)
    then zero
    else elementary_abs fm ex
  in
  make ex ab fm

(** val double_interval_v : value -> value -> value **)

let double_interval_v a b =
  match a with
  | VRepr p ->
    (match b with
     | VRepr q0 -> make { lo = (approx p).lo; hi = (approx q0).hi } zero F64
     | _ -> VTop)
  | _ -> VTop

(** val constant_v : fmt -> q -> value **)

let constant_v fm q0 =
  make (singleton q0) (elementary_abs fm (singleton q0)) fm

(** val with_exact : repr -> itv -> repr **)

let with_exact a e =
  { exact = e; absolute = a.absolute; relative = a.relative; format =
    a.format }

(** val backward_le_v : value -> value -> (value * value) option **)

let backward_le_v l r =
  match l with
  | VRepr a ->
    (match r with
     | VRepr b ->
       (match backward_le (approx a) (approx b) with
        | Some apl ->
          (match backward_ge (approx b) (approx a) with
           | Some apr ->
             (match narrow a.exact (sub apl a.absolute) with
              | Some ea ->
                (match narrow b.exact (sub apr b.absolute) with
                 | Some eb ->
                   Some ((VRepr (with_exact a ea)), (VRepr (with_exact b eb)))
                 | None -> None)
              | None -> None)
           | None -> None)
        | None -> None)
     | _ -> Some (l, r))
  | _ -> Some (l, r)

(** val backward_eq_v : value -> value -> (value * value) option **)

let backward_eq_v l r =
  match l with
  | VRepr a ->
    (match r with
     | VRepr b ->
       (match narrow (approx a) (approx b) with
        | Some ap ->
          (match narrow a.exact (sub ap a.absolute) with
           | Some ea ->
             (match narrow b.exact (sub ap b.absolute) with
              | Some eb ->
                Some ((VRepr (with_exact a ea)), (VRepr (with_exact b eb)))
              | None -> None)
           | None -> None)
        | None -> None)
     | _ -> Some (l, r))
  | _ -> Some (l, r)

(** val join_v : value -> value -> value **)

let join_v v1 v2 =
  match v1 with
  | VTop -> VTop
  | VFalse -> (match v2 with
               | VFalse -> VFalse
               | _ -> VTop)
  | VRepr a ->
    (match v2 with
     | VRepr b ->
       if fmt_eqb a.format b.format
       then VRepr { exact = (join a.exact b.exact); absolute =
              (join a.absolute b.absolute); relative =
              (join a.relative b.relative); format = a.format }
       else VTop
     | _ -> VTop)

(** val is_included_v : value -> value -> bool **)

let is_included_v v1 v2 =
  match v1 with
  | VTop -> (match v2 with
             | VTop -> true
             | _ -> false)
  | VFalse -> (match v2 with
               | VRepr _ -> false
               | _ -> true)
  | VRepr a ->
    (match v2 with
     | VTop -> true
     | VFalse -> false
     | VRepr b ->
       (&&)
         ((&&)
           ((&&) (fmt_eqb a.format b.format) (is_included a.exact b.exact))
           (is_included a.absolute b.absolute))
         (is_included a.relative b.relative))

(** val narrow_v : value -> value -> value option **)

let narrow_v v1 v2 =
  match v1 with
  | VTop -> Some v2
  | VFalse -> (match v2 with
               | VTop -> Some v1
               | x -> Some x)
  | VRepr a ->
    (match v2 with
     | VTop -> Some v1
     | VFalse -> Some (VRepr a)
     | VRepr b ->
       if fmt_eqb a.format b.format
       then (match narrow a.exact b.exact with
             | Some e ->
               (match narrow a.absolute b.absolute with
                | Some ab ->
                  let r =
                    match narrow a.relative b.relative with
                    | Some r -> r
                    | None -> top
                  in
                  Some (VRepr { exact = e; absolute = ab; relative = r;
                  format = a.format })
                | None -> None)
             | None -> None)
       else Some (VRepr a))

(** val last_le : q list -> q -> q option -> q option **)

let rec last_le hints m acc =
  match hints with
  | [] -> acc
  | h :: t ->
    last_le t m
      (if qle h m
       then (match acc with
             | Some a -> Some (qmax a h)
             | None -> Some h)
       else acc)

(** val first_ge : q list -> q -> q option -> q option **)

let rec first_ge hints m acc =
  match hints with
  | [] -> acc
  | h :: t ->
    first_ge t m
      (if qle m h
       then (match acc with
             | Some a -> Some (qmin a h)
             | None -> Some h)
       else acc)

(** val opt_eqb : q option -> q option -> bool **)

let opt_eqb a b =
  match a with
  | Some x -> (match b with
               | Some y -> qeq x y
               | None -> false)
  | None -> (match b with
             | Some _ -> false
             | None -> true)

(** val widen_itv : q list -> itv -> itv -> itv **)

let widen_itv hints before after =
  let l =
    if opt_eqb before.lo after.lo
    then after.lo
    else (match lo_min before.lo after.lo with
          | Some m -> last_le hints m None
          | None -> None)
  in
  let h =
    if opt_eqb before.hi after.hi
    then after.hi
    else (match hi_max before.hi after.hi with
          | Some m -> first_ge hints m None
          | None -> None)
  in
  { lo = l; hi = h }

(** val widen_v : q list -> q list -> value -> value -> value **)

let widen_v hints ehints before after =
  match before with
  | VRepr b ->
    (match after with
     | VRepr a ->
       if fmt_eqb b.format a.format
       then if is_included a.exact b.exact
            then VRepr { exact = b.exact; absolute =
                   (widen_itv ehints b.absolute a.absolute); relative =
                   (widen_itv ehints b.relative a.relative); format =
                   a.format }
            else join_v after
                   (make (widen_itv hints b.exact a.exact) zero a.format)
       else VTop
     | _ -> VTop)
  | _ -> VTop

type var = Zarith_shim.z

type env = (var * value) list

(** val find : var -> env -> value option **)

let rec find x = function
| [] -> None
| p :: t ->
  let (y, v) = p in if Zarith_shim.z_eqb x y then Some v else find x t

(** val remove : var -> env -> env **)

let rec remove x = function
| [] -> []
| p :: t ->
  let (y, v) = p in
  if Zarith_shim.z_eqb x y then remove x t else (y, v) :: (remove x t)

(** val assign : var -> value -> env -> env **)

let assign x v e =
  (x, v) :: (remove x e)

(** val join_env : env -> env -> env **)

let rec join_env e1 e2 =
  match e1 with
  | [] -> []
  | p :: t ->
    let (x, v) = p in
    (match find x e2 with
     | Some w -> (x, (join_v v w)) :: (join_env t e2)
     | None -> join_env t e2)

(** val is_included_env : env -> env -> bool **)

let is_included_env e1 e2 =
  forallb (fun pat ->
    let (x, w) = pat in
    (match find x e1 with
     | Some v -> is_included_v v w
     | None -> (match w with
                | VTop -> true
                | _ -> false)))
    e2

(** val rlog2_upstream : q -> Zarith_shim.z option **)

let rlog2_upstream q0 =
  if qle q0 { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  then None
  else Some (qlog2_floor q0)

(** val elementary_upstream : fmt -> itv -> itv option **)

let elementary_upstream f a =
  match abs_bounds a with
  | Some p ->
    let (_, u) = p in
    if qlt (max_float_q f) u
    then Some top
    else (match rlog2_upstream u with
          | Some k ->
            let e =
              qmax (qmul (pow2q k) (ulp_one_q f)) { qnum = Zarith_shim.z_zero;
                qden = Zarith_shim.z_one }
            in
            Some { lo = (Some (qneg e)); hi = (Some e) }
          | None -> None)
  | None -> Some top

(** val is_power_of_two_upstream : itv -> bool **)

let is_power_of_two_upstream a =
  match a.lo with
  | Some x ->
    (match a.hi with
     | Some y ->
       (&&) (qeq x y)
         ((||) (qeq x { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one })
           (qeq (pow2q (qlog2_floor (qabs x))) (qabs x)))
     | None -> false)
  | None -> false

(** val mul_exact_upstream : itv -> itv -> bool **)

let mul_exact_upstream exact_l exact_r =
  (||) (is_power_of_two_upstream exact_l) (is_power_of_two_upstream exact_r)

(** val backward_gt_false_upstream : repr -> repr -> (itv * itv) option **)

let backward_gt_false_upstream a b =
  match backward_le a.exact b.exact with
  | Some l ->
    (match backward_ge b.exact a.exact with
     | Some r -> Some (l, r)
     | None -> None)
  | None -> None

(** val backward_ne_false_upstream : repr -> repr -> itv option **)

let backward_ne_false_upstream a b =
  match narrow a.exact b.exact with
  | Some e ->
    (match narrow a.absolute b.absolute with
     | Some _ -> Some e
     | None -> None)
  | None -> None

(** val int_cast_upstream : fmt -> itv0 -> value **)

let int_cast_upstream fm iv =
  VRepr { exact = { lo = (qopt iv.min); hi = (qopt iv.max) }; absolute = zero;
    relative = zero; format = fm }

(** val double_interval_upstream : repr -> repr -> value **)

let double_interval_upstream a b =
  VRepr { exact = (join a.exact b.exact); absolute = zero; relative = zero;
    format = F64 }

(** val api_itv_singleton : q -> itv **)

let api_itv_singleton =
  singleton

(** val api_itv_top : itv **)

let api_itv_top =
  top

(** val api_itv_join : itv -> itv -> itv **)

let api_itv_join =
  join

(** val api_itv_is_included : itv -> itv -> bool **)

let api_itv_is_included =
  is_included

(** val api_itv_narrow : itv -> itv -> itv option **)

let api_itv_narrow =
  narrow

(** val api_itv_neg : itv -> itv **)

let api_itv_neg =
  neg

(** val api_itv_add : itv -> itv -> itv **)

let api_itv_add =
  add

(** val api_itv_sub : itv -> itv -> itv **)

let api_itv_sub =
  sub

(** val api_itv_mul : itv -> itv -> itv **)

let api_itv_mul =
  mul

(** val api_itv_div : itv -> itv -> itv **)

let api_itv_div =
  div

(** val api_itv_sqrt : itv -> itv **)

let api_itv_sqrt =
  sqrt_itv

(** val api_itv_backward_le : itv -> itv -> itv option **)

let api_itv_backward_le =
  backward_le

(** val api_itv_backward_ge : itv -> itv -> itv option **)

let api_itv_backward_ge =
  backward_ge

(** val api_itv_abs_bounds : itv -> (q * q) option **)

let api_itv_abs_bounds =
  abs_bounds

(** val api_qsqrt_lo : q -> q **)

let api_qsqrt_lo =
  qsqrt_lo

(** val api_qsqrt_hi : q -> q **)

let api_qsqrt_hi =
  qsqrt_hi

(** val api_qlog2_floor : q -> Zarith_shim.z **)

let api_qlog2_floor =
  qlog2_floor

(** val api_elementary_abs : fmt -> itv -> itv **)

let api_elementary_abs =
  elementary_abs

(** val api_linear_exact : itv -> itv -> bool **)

let api_linear_exact =
  linear_exact

(** val api_pow2_of : itv -> Zarith_shim.z option **)

let api_pow2_of =
  pow2_of

(** val api_normal_range : fmt -> itv -> bool **)

let api_normal_range =
  normal_range

(** val api_value_add : value -> value -> value **)

let api_value_add =
  add_v

(** val api_value_sub : value -> value -> value **)

let api_value_sub =
  sub_v

(** val api_value_mul : value -> value -> value **)

let api_value_mul =
  mul_v

(** val api_value_div : value -> value -> value **)

let api_value_div =
  div_v

(** val api_value_neg : value -> value **)

let api_value_neg =
  neg_v

(** val api_value_sqrt : value -> value **)

let api_value_sqrt =
  sqrt_v

(** val api_value_cast : fmt -> value -> value **)

let api_value_cast =
  cast_v

(** val api_value_int_cast : fmt -> itv0 -> value **)

let api_value_int_cast =
  int_cast_v

(** val api_value_double_interval : value -> value -> value **)

let api_value_double_interval =
  double_interval_v

(** val api_value_constant : fmt -> q -> value **)

let api_value_constant =
  constant_v

(** val api_value_backward_le : value -> value -> (value * value) option **)

let api_value_backward_le =
  backward_le_v

(** val api_value_backward_eq : value -> value -> (value * value) option **)

let api_value_backward_eq =
  backward_eq_v

(** val api_value_join : value -> value -> value **)

let api_value_join =
  join_v

(** val api_value_is_included : value -> value -> bool **)

let api_value_is_included =
  is_included_v

(** val api_value_narrow : value -> value -> value option **)

let api_value_narrow =
  narrow_v

(** val api_value_widen : q list -> q list -> value -> value -> value **)

let api_value_widen =
  widen_v

(** val api_value_make : itv -> itv -> fmt -> value **)

let api_value_make =
  make

(** val api_env_assign : Zarith_shim.z -> value -> env -> env **)

let api_env_assign =
  assign

(** val api_env_remove : Zarith_shim.z -> env -> env **)

let api_env_remove =
  remove

(** val api_env_join : env -> env -> env **)

let api_env_join =
  join_env

(** val api_env_is_included : env -> env -> bool **)

let api_env_is_included =
  is_included_env

(** val api_env_find : Zarith_shim.z -> env -> value option **)

let api_env_find =
  find

(** val api_elementary_upstream : fmt -> itv -> itv option **)

let api_elementary_upstream =
  elementary_upstream

(** val api_mul_exact_upstream : itv -> itv -> bool **)

let api_mul_exact_upstream =
  mul_exact_upstream

(** val api_linear_exact_master : itv -> itv -> bool **)

let api_linear_exact_master =
  linear_exact_master

(** val api_backward_gt_false_upstream :
    repr -> repr -> (itv * itv) option **)

let api_backward_gt_false_upstream =
  backward_gt_false_upstream

(** val api_backward_ne_false_upstream : repr -> repr -> itv option **)

let api_backward_ne_false_upstream =
  backward_ne_false_upstream

(** val api_int_cast_upstream : fmt -> itv0 -> value **)

let api_int_cast_upstream =
  int_cast_upstream

(** val api_double_interval_upstream : repr -> repr -> value **)

let api_double_interval_upstream =
  double_interval_upstream

(** val api_exported_ops : Zarith_shim.z **)

let api_exported_ops =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
