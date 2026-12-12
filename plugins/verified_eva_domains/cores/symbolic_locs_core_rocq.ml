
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

(** val length : 'a1 list -> int **)

let rec length = function
| [] -> 0
| _ :: l' -> Stdlib.succ (length l')

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)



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

  (** val size_nat : Zarith_shim.z -> int **)

  let rec size_nat p =
    Zarith_shim.z_pos_case
      (fun p0 -> Stdlib.succ (size_nat p0))
      (fun p0 -> Stdlib.succ (size_nat p0))
      (fun _ -> Stdlib.succ 0)
      p

  (** val gcdn : int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let rec gcdn n0 a b =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun n1 ->
      Zarith_shim.z_pos_case
        (fun a' ->
        Zarith_shim.z_pos_case
          (fun b' ->
          (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
            (fun _ -> a)
            (fun _ ->
            gcdn n1
              ((fun a b -> Zarith_shim.z_max Zarith_shim.z_one (Zarith_shim.z_sub a b))
                b' a')
              a)
            (fun _ ->
            gcdn n1
              ((fun a b -> Zarith_shim.z_max Zarith_shim.z_one (Zarith_shim.z_sub a b))
                a' b')
              b)
            (Zarith_shim.z_compare a' b'))
          (fun b0 -> gcdn n1 a b0)
          (fun _ -> Zarith_shim.z_one)
          b)
        (fun a0 ->
        Zarith_shim.z_pos_case
          (fun _ -> gcdn n1 a0 b)
          (fun b0 -> Zarith_shim.z_2p (gcdn n1 a0 b0))
          (fun _ -> Zarith_shim.z_one)
          b)
        (fun _ -> Zarith_shim.z_one)
        a)
      n0

  (** val shiftl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let shiftl p n0 =
    Zarith_shim.z_n_case
      (fun _ -> p)
      (fun n1 -> iter (fun x -> Zarith_shim.z_2p x) p n1)
      n0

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

  (** val coq_land : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let coq_land n0 m =
    Zarith_shim.z_n_case
      (fun _ -> Zarith_shim.z_zero)
      (fun p ->
      Zarith_shim.z_n_case
        (fun _ -> Zarith_shim.z_zero)
        (fun q -> Zarith_shim.z_land p q)
        m)
      n0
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

  (** val odd : Zarith_shim.z -> bool **)

  let odd z0 =
    Zarith_shim.z_case
      (fun _ -> false)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun _ -> true)
        (fun _ -> false)
        (fun _ -> true)
        p)
      (fun p ->
      Zarith_shim.z_pos_case
        (fun _ -> true)
        (fun _ -> false)
        (fun _ -> true)
        p)
      z0
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

(** val flat_map : ('a1 -> 'a2 list) -> 'a1 list -> 'a2 list **)

let rec flat_map f = function
| [] -> []
| x :: l0 -> app (f x) (flat_map f l0)

(** val fold_left : ('a1 -> 'a2 -> 'a1) -> 'a2 list -> 'a1 -> 'a1 **)

let rec fold_left f l a0 =
  match l with
  | [] -> a0
  | b :: l0 -> fold_left f l0 (f a0 b)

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

(** val filter : ('a1 -> bool) -> 'a1 list -> 'a1 list **)

let rec filter f = function
| [] -> []
| x :: l0 -> if f x then x :: (filter f l0) else filter f l0

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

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

(** val min_is_lower :
    Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let min_is_lower mn1 mn2 =
  match mn1 with
  | Some m1 ->
    (match mn2 with
     | Some m2 -> Zarith_shim.z_leb m1 m2
     | None -> false)
  | None -> true

(** val max_is_greater :
    Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let max_is_greater mx1 mx2 =
  match mx1 with
  | Some m1 ->
    (match mx2 with
     | Some m2 -> Zarith_shim.z_geb m1 m2
     | None -> false)
  | None -> true

(** val min_min :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let min_min x y =
  match x with
  | Some a ->
    (match y with
     | Some b -> Some (Zarith_shim.z_min a b)
     | None -> None)
  | None -> None

(** val max_max :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let max_max x y =
  match x with
  | Some a ->
    (match y with
     | Some b -> Some (Zarith_shim.z_max a b)
     | None -> None)
  | None -> None

(** val bound_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let bound_eqb x y =
  match x with
  | Some a -> (match y with
               | Some b -> Zarith_shim.z_eqb a b
               | None -> false)
  | None -> (match y with
             | Some _ -> false
             | None -> true)

(** val itv_eqb : itv -> itv -> bool **)

let itv_eqb t1 t2 =
  (&&)
    ((&&) ((&&) (bound_eqb t1.min t2.min) (bound_eqb t1.max t2.max))
      (Zarith_shim.z_eqb t1.rem t2.rem))
    (Zarith_shim.z_eqb t1.modu t2.modu)

(** val round_up_to_r :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_up_to_r z0 r m =
  Zarith_shim.z_add
    (Zarith_shim.z_add
      (Zarith_shim.z_mul
        (Zarith_shim.z_fdiv
          (Zarith_shim.z_sub (Zarith_shim.z_sub z0 r) Zarith_shim.z_one) m)
        m)
      r)
    m

(** val round_down_to_r :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_down_to_r z0 r m =
  Zarith_shim.z_add
    (Zarith_shim.z_mul (Zarith_shim.z_fdiv (Zarith_shim.z_sub z0 r) m) m) r

(** val top : itv **)

let top =
  { min = None; max = None; rem = Zarith_shim.z_zero; modu =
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

(** val rem_is_included :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rem_is_included r1 m1 r2 m2 =
  (&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod m1 m2) Zarith_shim.z_zero)
    (Zarith_shim.z_eqb (Zarith_shim.z_fmod r1 m2) r2)

(** val is_included : itv -> itv -> bool **)

let is_included t1 t2 =
  (&&) ((&&) (min_is_lower t2.min t1.min) (max_is_greater t2.max t1.max))
    (rem_is_included t1.rem t1.modu t2.rem t2.modu)

type flt = float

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

type cval_conc =
| CCInt of Zarith_shim.z
| CCFloat32 of flt
| CCFloat64 of flt
| CCPtr of base_id * Zarith_shim.z
| CCGarbled of base_set

(** val join : itv -> itv -> itv **)

let join t1 t2 =
  let m =
    Zarith_shim.z_gcd (Zarith_shim.z_gcd t1.modu t2.modu)
      (Zarith_shim.z_abs (Zarith_shim.z_sub t1.rem t2.rem))
  in
  let r = Zarith_shim.z_fmod t1.rem m in
  let mn = min_min t1.min t2.min in
  let mx = max_max t1.max t2.max in { min = mn; max = mx; rem = r; modu = m }

(** val nearest_le_acc :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list ->
    Zarith_shim.z option **)

let rec nearest_le_acc target best = function
| [] -> best
| h :: tl ->
  if Zarith_shim.z_leb h target
  then let best' =
         match best with
         | Some b -> Some (Zarith_shim.z_max b h)
         | None -> Some h
       in
       nearest_le_acc target best' tl
  else nearest_le_acc target best tl

(** val nearest_le :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option **)

let nearest_le target hs =
  nearest_le_acc target None hs

(** val nearest_ge_acc :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list ->
    Zarith_shim.z option **)

let rec nearest_ge_acc target best = function
| [] -> best
| h :: tl ->
  if Zarith_shim.z_leb target h
  then let best' =
         match best with
         | Some b -> Some (Zarith_shim.z_min b h)
         | None -> Some h
       in
       nearest_ge_acc target best' tl
  else nearest_ge_acc target best tl

(** val nearest_ge :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z option **)

let nearest_ge target hs =
  nearest_ge_acc target None hs

(** val widen : Zarith_shim.z list -> itv -> itv -> itv **)

let widen hints t1 t2 =
  if itv_eqb t1 t2
  then t2
  else let m =
         Zarith_shim.z_gcd (Zarith_shim.z_gcd t1.modu t2.modu)
           (Zarith_shim.z_abs (Zarith_shim.z_sub t1.rem t2.rem))
       in
       let r = Zarith_shim.z_fmod t1.rem m in
       let mn_base = min_min t1.min t2.min in
       let mx_base = max_max t1.max t2.max in
       let mn =
         if bound_eqb t1.min mn_base
         then mn_base
         else (match mn_base with
               | Some b ->
                 (match nearest_le b hints with
                  | Some v -> Some (round_up_to_r v r m)
                  | None -> None)
               | None -> None)
       in
       let mx =
         if bound_eqb t1.max mx_base
         then mx_base
         else (match mx_base with
               | Some b ->
                 (match nearest_ge b hints with
                  | Some v -> Some (round_down_to_r v r m)
                  | None -> None)
               | None -> None)
       in
       { min = mn; max = mx; rem = r; modu = m }

(** val is_included0 :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool **)

let is_included0 prec emax v1 v2 =
  match v1 with
  | FNaN -> (match v2 with
             | FNaN -> true
             | FItv (_, _, n2) -> n2)
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> false
     | FItv (lo2, hi2, n2) ->
       (&&) ((&&) (flt_leb prec emax lo2 lo1) (flt_leb prec emax hi1 hi2))
         ((||) (negb n1) n2))

(** val join0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let join0 prec emax v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> FNaN
     | FItv (lo, hi, _) -> FItv (lo, hi, true))
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> FItv (lo1, hi1, true)
     | FItv (lo2, hi2, n2) ->
       FItv ((flt_min prec emax lo1 lo2), (flt_max prec emax hi1 hi2),
         ((||) n1 n2)))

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

(** val widen0 :
    Zarith_shim.z -> Zarith_shim.z -> flt list -> fval -> fval -> fval **)

let widen0 prec emax hints v1 v2 =
  match v1 with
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
       FItv (lo, hi, ((||) n1 n2)))

(** val sorted_union :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec sorted_union l1 l2 =
  match l1 with
  | [] -> l2
  | x :: xs ->
    let rec aux = function
    | [] -> x :: xs
    | y :: ys ->
      if Zarith_shim.z_ltb x y
      then x :: (sorted_union xs (y :: ys))
      else if Zarith_shim.z_eqb x y
           then x :: (sorted_union xs ys)
           else y :: (aux ys)
    in aux l2

(** val sorted_subset_b : Zarith_shim.z list -> Zarith_shim.z list -> bool **)

let rec sorted_subset_b l1 l2 =
  match l1 with
  | [] -> true
  | x :: xs ->
    let rec aux = function
    | [] -> false
    | y :: ys ->
      if Zarith_shim.z_ltb x y
      then false
      else if Zarith_shim.z_eqb x y then sorted_subset_b xs ys else aux ys
    in aux l2

(** val bs_subset_b : base_set -> base_set -> bool **)

let bs_subset_b bs1 bs2 =
  match bs1 with
  | BSTop -> (match bs2 with
              | BSTop -> true
              | BSFin _ -> false)
  | BSFin l1 ->
    (match bs2 with
     | BSTop -> true
     | BSFin l2 -> sorted_subset_b l1 l2)

(** val bs_union : base_set -> base_set -> base_set **)

let bs_union bs1 bs2 =
  match bs1 with
  | BSTop -> BSTop
  | BSFin l1 ->
    (match bs2 with
     | BSTop -> BSTop
     | BSFin l2 -> BSFin (sorted_union l1 l2))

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

(** val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec list_last_Z d = function
| [] -> d
| x :: xs -> list_last_Z x xs

(** val int_set_to_itv : int_set -> itv **)

let int_set_to_itv = function
| [] -> top
| x :: xs -> inject_range (Some x) (Some (list_last_Z x xs))

(** val cv_inject_int : Zarith_shim.z -> cval **)

let cv_inject_int z0 =
  CVMap ((base_null, (ISet (z0 :: []))) :: [])

(** val iv_is_included : ival -> ival -> bool **)

let iv_is_included v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> true
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> false
           | _ :: _ -> sorted_subset_b s1 s2)
        | ITop iv2 -> forallb (fun z0 -> mem z0 iv2) s1
        | _ -> false))
  | IFloat32 fv1 ->
    (match v2 with
     | IFloat32 fv2 ->
       is_included0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))) fv1 fv2
     | _ -> false)
  | IFloat64 fv1 ->
    (match v2 with
     | IFloat64 fv2 ->
       is_included0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv1 fv2
     | _ -> false)
  | ITop iv1 -> (match v2 with
                 | ITop iv2 -> is_included iv1 iv2
                 | _ -> false)

(** val iv_join : Zarith_shim.z -> ival -> ival -> ival option **)

let iv_join sc v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> Some v2
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> Some v1
           | _ :: _ ->
             let u = sorted_union s1 s2 in
             if Zarith_shim.z_leb
                  ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                    (length u))
                  sc
             then Some (ISet u)
             else Some (ITop (join (int_set_to_itv s1) (int_set_to_itv s2))))
        | ITop iv2 -> Some (ITop (join (int_set_to_itv s1) iv2))
        | _ -> None))
  | IFloat32 fv1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat32 fv2 ->
       Some (IFloat32
         (join0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) fv1 fv2))
     | _ -> None)
  | IFloat64 fv1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat64 fv2 ->
       Some (IFloat64
         (join0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv1 fv2))
     | _ -> None)
  | ITop iv1 ->
    (match v2 with
     | ISet s2 ->
       (match s2 with
        | [] -> Some v1
        | _ :: _ -> Some (ITop (join iv1 (int_set_to_itv s2))))
     | ITop iv2 -> Some (ITop (join iv1 iv2))
     | _ -> None)

(** val iv_widen :
    Zarith_shim.z -> Zarith_shim.z list -> ival -> ival -> ival option **)

let iv_widen sc hints v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> Some v2
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> Some v1
           | _ :: _ ->
             let u = sorted_union s1 s2 in
             if Zarith_shim.z_leb
                  ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                    (length u))
                  sc
             then Some (ISet u)
             else Some (ITop
                    (widen hints (int_set_to_itv s1) (int_set_to_itv s2))))
        | ITop iv2 -> Some (ITop (widen hints (int_set_to_itv s1) iv2))
        | _ -> None))
  | IFloat32 fv1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat32 fv2 ->
       Some (IFloat32
         (widen0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) [] fv1 fv2))
     | _ -> None)
  | IFloat64 fv1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat64 fv2 ->
       Some (IFloat64
         (widen0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) [] fv1 fv2))
     | _ -> None)
  | ITop iv1 ->
    (match v2 with
     | ISet s2 ->
       (match s2 with
        | [] -> Some v1
        | _ :: _ -> Some (ITop (widen hints iv1 (int_set_to_itv s2))))
     | ITop iv2 -> Some (ITop (widen hints iv1 iv2))
     | _ -> None)

(** val cv_map_is_included :
    (base_id * ival) list -> (base_id * ival) list -> bool **)

let rec cv_map_is_included m1 m2 =
  match m1 with
  | [] -> true
  | p :: rest1 ->
    let (k1, v1) = p in
    let rec aux = function
    | [] -> false
    | p0 :: rest2 ->
      let (k2, v2) = p0 in
      if Zarith_shim.z_ltb k1 k2
      then false
      else if Zarith_shim.z_eqb k1 k2
           then (&&) (iv_is_included v1 v2) (cv_map_is_included rest1 rest2)
           else aux rest2
    in aux m2

(** val cv_map_merge_opt :
    (ival -> ival -> ival option) -> (base_id * ival) list -> (base_id * ival)
    list -> (base_id * ival) list option **)

let rec cv_map_merge_opt f m1 m2 =
  match m1 with
  | [] -> Some m2
  | p :: rest1 ->
    let (k1, v1) = p in
    let rec aux = function
    | [] -> Some ((k1, v1) :: rest1)
    | p0 :: rest2 ->
      let (k2, v2) = p0 in
      if Zarith_shim.z_ltb k1 k2
      then (match cv_map_merge_opt f rest1 ((k2, v2) :: rest2) with
            | Some r -> Some ((k1, v1) :: r)
            | None -> None)
      else if Zarith_shim.z_eqb k1 k2
           then (match f v1 v2 with
                 | Some v ->
                   (match cv_map_merge_opt f rest1 rest2 with
                    | Some r -> Some ((k1, v) :: r)
                    | None -> None)
                 | None -> None)
           else (match aux rest2 with
                 | Some r -> Some ((k2, v2) :: r)
                 | None -> None)
    in aux m2

(** val cv_is_included : cval -> cval -> bool **)

let cv_is_included v1 v2 =
  match v1 with
  | CVTop (bs1, _) ->
    (match v2 with
     | CVTop (bs2, _) -> bs_subset_b bs1 bs2
     | CVMap _ -> false)
  | CVMap m1 ->
    (match m1 with
     | [] -> true
     | _ :: _ ->
       (match v2 with
        | CVTop (bs2, _) -> bs_subset_b (cv_map_bases m1) bs2
        | CVMap m2 -> cv_map_is_included m1 m2))

(** val cv_join : Zarith_shim.z -> cval -> cval -> cval **)

let cv_join sc v1 v2 =
  match v1 with
  | CVTop (bs1, o1) ->
    (match v2 with
     | CVTop (bs2, _) -> CVTop ((bs_union bs1 bs2), o1)
     | CVMap m2 ->
       (match m2 with
        | [] -> v1
        | _ :: _ -> CVTop ((bs_union bs1 (cv_map_bases m2)), o1)))
  | CVMap m1 ->
    (match m1 with
     | [] -> v2
     | _ :: _ ->
       (match v2 with
        | CVTop (bs2, o2) -> CVTop ((bs_union (cv_map_bases m1) bs2), o2)
        | CVMap m2 ->
          (match m2 with
           | [] -> v1
           | _ :: _ ->
             (match cv_map_merge_opt (iv_join sc) m1 m2 with
              | Some m -> CVMap m
              | None ->
                CVTop ((bs_union (cv_map_bases m1) (cv_map_bases m2)),
                  Zarith_shim.z_zero)))))

(** val cv_widen :
    Zarith_shim.z -> Zarith_shim.z list -> cval -> cval -> cval **)

let cv_widen sc hints v1 v2 =
  match v1 with
  | CVTop (bs1, o1) ->
    (match v2 with
     | CVTop (bs2, _) -> CVTop ((bs_union bs1 bs2), o1)
     | CVMap m2 ->
       (match m2 with
        | [] -> v1
        | _ :: _ -> CVTop ((bs_union bs1 (cv_map_bases m2)), o1)))
  | CVMap m1 ->
    (match m1 with
     | [] -> v2
     | _ :: _ ->
       (match v2 with
        | CVTop (bs2, o2) -> CVTop ((bs_union (cv_map_bases m1) bs2), o2)
        | CVMap m2 ->
          (match m2 with
           | [] -> v1
           | _ :: _ ->
             (match cv_map_merge_opt (iv_widen sc hints) m1 m2 with
              | Some m -> CVMap m
              | None ->
                CVTop ((bs_union (cv_map_bases m1) (cv_map_bases m2)),
                  Zarith_shim.z_zero)))))

(** val encode_key : Zarith_shim.z -> Zarith_shim.z **)

let encode_key k =
  if Zarith_shim.z_leb Zarith_shim.z_zero k
  then Zarith_shim.z_double k
  else Zarith_shim.z_sub (Zarith_shim.z_opp (Zarith_shim.z_double k))
         Zarith_shim.z_one

(** val mask_prefix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let mask_prefix u b =
  Zarith_shim.z_shiftl
    (Zarith_shim.z_shiftr u (Zarith_shim.z_add b Zarith_shim.z_one))
    (Zarith_shim.z_add b Zarith_shim.z_one)

(** val match_prefix :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let match_prefix u p b =
  Zarith_shim.z_eqb (mask_prefix u b) p

(** val branch_bit : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let branch_bit p1 p2 =
  Zarith_shim.z_log2 (Zarith_shim.z_lxor p1 p2)

type 'v ptree =
| Empty
| Leaf of Zarith_shim.z * 'v
| Branch of Zarith_shim.z * Zarith_shim.z * 'v ptree * 'v ptree

(** val pt_find_aux :
    Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree -> 'a1 option **)

let rec pt_find_aux k u = function
| Empty -> None
| Leaf (k', v) -> if Zarith_shim.z_eqb k k' then Some v else None
| Branch (_, b, l, r) ->
  if (fun z n -> if Zarith_shim.z_ltb n Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr z n) Zarith_shim.z_one) Zarith_shim.z_one)
       u b
  then pt_find_aux k u r
  else pt_find_aux k u l

(** val pt_find : Zarith_shim.z -> 'a1 ptree -> 'a1 option **)

let pt_find k t =
  pt_find_aux k (encode_key k) t

(** val pt_empty : 'a1 ptree **)

let pt_empty =
  Empty

(** val pt_is_empty : 'a1 ptree -> bool **)

let pt_is_empty = function
| Empty -> true
| _ -> false

(** val mk_branch_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree ->
    'a1 ptree -> 'a1 ptree **)

let mk_branch_hc intern p b l r =
  match l with
  | Empty -> r
  | _ -> (match r with
          | Empty -> l
          | _ -> intern (Branch (p, b, l, r)))

(** val join_ne_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> Zarith_shim.z ->
    'a1 ptree -> 'a1 ptree **)

let join_ne_hc intern p1 t1 p2 t2 =
  let b = branch_bit p1 p2 in
  let p = mask_prefix p1 b in
  if (fun z n -> if Zarith_shim.z_ltb n Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr z n) Zarith_shim.z_one) Zarith_shim.z_one)
       p1 b
  then intern (Branch (p, b, t2, t1))
  else intern (Branch (p, b, t1, t2))

(** val join_opt_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> Zarith_shim.z ->
    'a1 ptree -> 'a1 ptree **)

let join_opt_hc intern p1 t1 p2 t2 =
  match t1 with
  | Empty -> t2
  | _ -> (match t2 with
          | Empty -> t1
          | _ -> join_ne_hc intern p1 t1 p2 t2)

(** val pt_add_aux :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 -> 'a1
    ptree -> 'a1 ptree **)

let rec pt_add_aux intern k u v t = match t with
| Empty -> intern (Leaf (k, v))
| Leaf (k', _) ->
  if Zarith_shim.z_eqb k k'
  then intern (Leaf (k, v))
  else join_ne_hc intern u (intern (Leaf (k, v))) (encode_key k') t
| Branch (p, b, l, r) ->
  if match_prefix u p b
  then if (fun z n -> if Zarith_shim.z_ltb n Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr z n) Zarith_shim.z_one) Zarith_shim.z_one)
            u b
       then intern (Branch (p, b, l, (pt_add_aux intern k u v r)))
       else intern (Branch (p, b, (pt_add_aux intern k u v l), r))
  else join_ne_hc intern u (intern (Leaf (k, v))) p t

(** val pt_add_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 -> 'a1 ptree -> 'a1 ptree **)

let pt_add_hc intern k v t =
  pt_add_aux intern k (encode_key k) v t

(** val pt_remove_aux :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> Zarith_shim.z -> 'a1 ptree ->
    'a1 ptree **)

let rec pt_remove_aux intern k u t = match t with
| Empty -> Empty
| Leaf (k', _) -> if Zarith_shim.z_eqb k k' then Empty else t
| Branch (p, b, l, r) ->
  if match_prefix u p b
  then if (fun z n -> if Zarith_shim.z_ltb n Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr z n) Zarith_shim.z_one) Zarith_shim.z_one)
            u b
       then mk_branch_hc intern p b l (pt_remove_aux intern k u r)
       else mk_branch_hc intern p b (pt_remove_aux intern k u l) r
  else t

(** val pt_remove_hc :
    ('a1 ptree -> 'a1 ptree) -> Zarith_shim.z -> 'a1 ptree -> 'a1 ptree **)

let pt_remove_hc intern k t =
  pt_remove_aux intern k (encode_key k) t

(** val pt_filter_map_hc :
    ('a2 ptree -> 'a2 ptree) -> (Zarith_shim.z -> 'a1 -> 'a2 option) -> 'a1
    ptree -> 'a2 ptree **)

let rec pt_filter_map_hc intern f = function
| Empty -> Empty
| Leaf (k, v) ->
  (match f k v with
   | Some w -> intern (Leaf (k, w))
   | None -> Empty)
| Branch (p, b, l, r) ->
  mk_branch_hc intern p b (pt_filter_map_hc intern f l)
    (pt_filter_map_hc intern f r)

(** val pt_filter_hc :
    ('a1 ptree -> 'a1 ptree) -> (Zarith_shim.z -> 'a1 -> bool) -> 'a1 ptree ->
    'a1 ptree **)

let rec pt_filter_hc intern pred t = match t with
| Empty -> Empty
| Leaf (k, v) -> if pred k v then t else Empty
| Branch (p, b, l, r) ->
  mk_branch_hc intern p b (pt_filter_hc intern pred l)
    (pt_filter_hc intern pred r)

(** val pt_filter :
    (Zarith_shim.z -> 'a1 -> bool) -> 'a1 ptree -> 'a1 ptree **)

let pt_filter pred t =
  pt_filter_hc (fun x -> x) pred t

(** val pt_fold :
    (Zarith_shim.z -> 'a1 -> 'a2 -> 'a2) -> 'a1 ptree -> 'a2 -> 'a2 **)

let rec pt_fold f t acc =
  match t with
  | Empty -> acc
  | Leaf (k, v) -> f k v acc
  | Branch (_, _, l, r) -> pt_fold f r (pt_fold f l acc)

(** val pt_to_list_acc :
    'a1 ptree -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list **)

let rec pt_to_list_acc t acc =
  match t with
  | Empty -> acc
  | Leaf (k, v) -> (k, v) :: acc
  | Branch (_, _, l, r) -> pt_to_list_acc l (pt_to_list_acc r acc)

(** val pt_to_list : 'a1 ptree -> (Zarith_shim.z * 'a1) list **)

let pt_to_list t =
  pt_to_list_acc t []

(** val pt_generic_merge_hc :
    ('a3 ptree -> 'a3 ptree) -> ('a1 ptree -> 'a2 ptree -> 'a3 ptree option)
    -> ('a1 ptree -> 'a3 ptree) -> ('a2 ptree -> 'a3 ptree) -> (Zarith_shim.z
    -> 'a1 -> 'a2 -> 'a3 option) -> 'a1 ptree -> 'a2 ptree -> 'a3 ptree **)

let rec pt_generic_merge_hc intern fast_same on_left on_right decide_both t1 =
  let rec go2 t2 =
    match fast_same t1 t2 with
    | Some res -> res
    | None ->
      (match t1 with
       | Empty -> on_right t2
       | Leaf (k1, v1) ->
         (match t2 with
          | Empty -> on_left t1
          | Leaf (k2, v2) ->
            if Zarith_shim.z_eqb k1 k2
            then (match decide_both k1 v1 v2 with
                  | Some c -> intern (Leaf (k1, c))
                  | None -> Empty)
            else join_opt_hc intern (encode_key k1) (on_left t1)
                   (encode_key k2) (on_right t2)
          | Branch (p2, b2, l2, r2) ->
            let u1 = encode_key k1 in
            if match_prefix u1 p2 b2
            then if (fun z n -> if Zarith_shim.z_ltb n Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr z n) Zarith_shim.z_one) Zarith_shim.z_one)
                      u1 b2
                 then mk_branch_hc intern p2 b2 (on_right l2) (go2 r2)
                 else mk_branch_hc intern p2 b2 (go2 l2) (on_right r2)
            else join_opt_hc intern u1 (on_left t1) p2 (on_right t2))
       | Branch (p1, b1, l1, r1) ->
         (match t2 with
          | Empty -> on_left t1
          | Leaf (k2, _) ->
            let u2 = encode_key k2 in
            if match_prefix u2 p1 b1
            then if (fun z n -> if Zarith_shim.z_ltb n Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr z n) Zarith_shim.z_one) Zarith_shim.z_one)
                      u2 b1
                 then mk_branch_hc intern p1 b1 (on_left l1)
                        (pt_generic_merge_hc intern fast_same on_left on_right
                          decide_both r1 t2)
                 else mk_branch_hc intern p1 b1
                        (pt_generic_merge_hc intern fast_same on_left on_right
                          decide_both l1 t2)
                        (on_left r1)
            else join_opt_hc intern p1 (on_left t1) u2 (on_right t2)
          | Branch (p2, b2, l2, r2) ->
            if (&&) (Zarith_shim.z_eqb b1 b2) (Zarith_shim.z_eqb p1 p2)
            then mk_branch_hc intern p1 b1
                   (pt_generic_merge_hc intern fast_same on_left on_right
                     decide_both l1 l2)
                   (pt_generic_merge_hc intern fast_same on_left on_right
                     decide_both r1 r2)
            else if (&&) (Zarith_shim.z_ltb b2 b1) (match_prefix p2 p1 b1)
                 then if (fun z n -> if Zarith_shim.z_ltb n Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr z n) Zarith_shim.z_one) Zarith_shim.z_one)
                           p2 b1
                      then mk_branch_hc intern p1 b1 (on_left l1)
                             (pt_generic_merge_hc intern fast_same on_left
                               on_right decide_both r1 t2)
                      else mk_branch_hc intern p1 b1
                             (pt_generic_merge_hc intern fast_same on_left
                               on_right decide_both l1 t2)
                             (on_left r1)
                 else if (&&) (Zarith_shim.z_ltb b1 b2)
                           (match_prefix p1 p2 b2)
                      then if (fun z n -> if Zarith_shim.z_ltb n Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr z n) Zarith_shim.z_one) Zarith_shim.z_one)
                                p1 b2
                           then mk_branch_hc intern p2 b2 (on_right l2)
                                  (go2 r2)
                           else mk_branch_hc intern p2 b2 (go2 l2)
                                  (on_right r2)
                      else join_opt_hc intern p1 (on_left t1) p2 (on_right t2)))
  in go2

(** val pt_join_hc :
    ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 ->
    'a1 -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1
    ptree -> 'a1 ptree **)

let pt_join_hc intern fast_eq val_fast_eq decide t1 t2 =
  pt_generic_merge_hc intern (fun a b -> if fast_eq a b then Some a else None)
    (fun t -> t) (fun t -> t) (fun k v1 v2 -> Some
    (if val_fast_eq v1 v2 then v1 else decide k v1 v2)) t1 t2

(** val pt_join :
    ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> bool) -> (Zarith_shim.z
    -> 'a1 -> 'a1 -> 'a1) -> 'a1 ptree -> 'a1 ptree -> 'a1 ptree **)

let pt_join fast_eq val_fast_eq decide t1 t2 =
  pt_join_hc (fun x -> x) fast_eq val_fast_eq decide t1 t2

(** val pt_inter_hc :
    ('a1 ptree -> 'a1 ptree) -> ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 ->
    'a1 -> bool) -> (Zarith_shim.z -> 'a1 -> 'a1 -> 'a1 option) -> 'a1 ptree
    -> 'a1 ptree -> 'a1 ptree **)

let pt_inter_hc intern fast_eq val_fast_eq decide t1 t2 =
  pt_generic_merge_hc intern (fun a b -> if fast_eq a b then Some a else None)
    (fun _ -> Empty) (fun _ -> Empty) (fun k v1 v2 ->
    if val_fast_eq v1 v2 then Some v1 else decide k v1 v2) t1 t2

type pred_mode =
| Pred_Universal
| Pred_Existential

type fast_decision =
| FD_True
| FD_False
| FD_Unknown

(** val combine_mode : pred_mode -> bool -> bool -> bool **)

let combine_mode mode b1 b2 =
  match mode with
  | Pred_Universal -> (&&) b1 b2
  | Pred_Existential -> (||) b1 b2

(** val pt_binary_predicate :
    pred_mode -> ('a1 ptree -> 'a2 ptree -> fast_decision) -> (Zarith_shim.z
    -> 'a1 -> 'a2 -> bool) -> ('a1 ptree -> bool) -> ('a2 ptree -> bool) ->
    'a1 ptree -> 'a2 ptree -> bool **)

let rec pt_binary_predicate mode decide_fast decide_both decide_left decide_right t1 =
  let rec go2 t2 =
    match decide_fast t1 t2 with
    | FD_True -> true
    | FD_False -> false
    | FD_Unknown ->
      (match t1 with
       | Empty -> decide_right t2
       | Leaf (k1, v1) ->
         (match t2 with
          | Empty -> decide_left t1
          | Leaf (k2, v2) ->
            if Zarith_shim.z_eqb k1 k2
            then decide_both k1 v1 v2
            else combine_mode mode (decide_left t1) (decide_right t2)
          | Branch (p2, b2, l2, r2) ->
            let u1 = encode_key k1 in
            if match_prefix u1 p2 b2
            then if (fun z n -> if Zarith_shim.z_ltb n Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr z n) Zarith_shim.z_one) Zarith_shim.z_one)
                      u1 b2
                 then combine_mode mode (decide_right l2) (go2 r2)
                 else combine_mode mode (go2 l2) (decide_right r2)
            else combine_mode mode (decide_left t1) (decide_right t2))
       | Branch (p1, b1, l1, r1) ->
         (match t2 with
          | Empty -> decide_left t1
          | Leaf (k2, _) ->
            let u2 = encode_key k2 in
            if match_prefix u2 p1 b1
            then if (fun z n -> if Zarith_shim.z_ltb n Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr z n) Zarith_shim.z_one) Zarith_shim.z_one)
                      u2 b1
                 then combine_mode mode (decide_left l1)
                        (pt_binary_predicate mode decide_fast decide_both
                          decide_left decide_right r1 t2)
                 else combine_mode mode
                        (pt_binary_predicate mode decide_fast decide_both
                          decide_left decide_right l1 t2)
                        (decide_left r1)
            else combine_mode mode (decide_left t1) (decide_right t2)
          | Branch (p2, b2, l2, r2) ->
            if (&&) (Zarith_shim.z_eqb b1 b2) (Zarith_shim.z_eqb p1 p2)
            then combine_mode mode
                   (pt_binary_predicate mode decide_fast decide_both
                     decide_left decide_right l1 l2)
                   (pt_binary_predicate mode decide_fast decide_both
                     decide_left decide_right r1 r2)
            else if (&&) (Zarith_shim.z_ltb b2 b1) (match_prefix p2 p1 b1)
                 then if (fun z n -> if Zarith_shim.z_ltb n Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr z n) Zarith_shim.z_one) Zarith_shim.z_one)
                           p2 b1
                      then combine_mode mode (decide_left l1)
                             (pt_binary_predicate mode decide_fast decide_both
                               decide_left decide_right r1 t2)
                      else combine_mode mode
                             (pt_binary_predicate mode decide_fast decide_both
                               decide_left decide_right l1 t2)
                             (decide_left r1)
                 else if (&&) (Zarith_shim.z_ltb b1 b2)
                           (match_prefix p1 p2 b2)
                      then if (fun z n -> if Zarith_shim.z_ltb n Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr z n) Zarith_shim.z_one) Zarith_shim.z_one)
                                p1 b2
                           then combine_mode mode (decide_right l2) (go2 r2)
                           else combine_mode mode (go2 l2) (decide_right r2)
                      else combine_mode mode (decide_left t1)
                             (decide_right t2)))
  in go2

(** val decide_fast_inclusion :
    ('a1 ptree -> 'a1 ptree -> bool) -> 'a1 ptree -> 'a1 ptree ->
    fast_decision **)

let decide_fast_inclusion fast_eq t1 t2 =
  if fast_eq t1 t2
  then FD_True
  else (match t1 with
        | Empty -> FD_True
        | _ -> FD_Unknown)

(** val pt_is_included :
    ('a1 ptree -> 'a1 ptree -> bool) -> ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 ->
    bool) -> 'a1 ptree -> 'a1 ptree -> bool **)

let pt_is_included fast_eq val_fast_eq val_le t1 t2 =
  pt_binary_predicate Pred_Universal (decide_fast_inclusion fast_eq)
    (fun _ v1 v2 -> if val_fast_eq v1 v2 then true else val_le v1 v2)
    pt_is_empty (fun _ -> true) t1 t2

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

(** val itv_is_bottom : int_intervals -> bool **)

let itv_is_bottom = function
| IItvBot -> true
| _ -> false

(** val insert_itv :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec insert_itv lo hi = function
| [] -> (lo, hi) :: []
| p :: tl ->
  let (a, b) = p in
  if Zarith_shim.z_ltb (Zarith_shim.z_add hi Zarith_shim.z_one) a
  then (lo, hi) :: ((a, b) :: tl)
  else if Zarith_shim.z_ltb (Zarith_shim.z_add b Zarith_shim.z_one) lo
       then (a, b) :: (insert_itv lo hi tl)
       else insert_itv (Zarith_shim.z_min lo a) (Zarith_shim.z_max hi b) tl

(** val itv_contained_in_list :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    bool **)

let itv_contained_in_list lo hi l =
  existsb (fun pat ->
    let (a, b) = pat in (&&) (Zarith_shim.z_leb a lo) (Zarith_shim.z_leb hi b))
    l

(** val itv_list_included :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let itv_list_included l1 l2 =
  forallb (fun pat -> let (lo, hi) = pat in itv_contained_in_list lo hi l2) l1

(** val itv_is_included : int_intervals -> int_intervals -> bool **)

let itv_is_included s1 s2 =
  match s1 with
  | IItvBot -> true
  | IItvTop -> (match s2 with
                | IItvTop -> true
                | _ -> false)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> false
     | IItvTop -> true
     | IItvList l2 -> itv_list_included l1 l2)

(** val itv_list_intersects :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> bool **)

let itv_list_intersects l1 l2 =
  existsb (fun pat ->
    let (a1, b1) = pat in
    existsb (fun pat0 ->
      let (a2, b2) = pat0 in
      (&&) (Zarith_shim.z_leb a1 b2) (Zarith_shim.z_leb a2 b1)) l2)
    l1

(** val itv_intersects : int_intervals -> int_intervals -> bool **)

let itv_intersects s1 s2 =
  match s1 with
  | IItvBot -> false
  | IItvTop -> (match s2 with
                | IItvBot -> false
                | _ -> true)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> false
     | IItvTop -> true
     | IItvList l2 -> itv_list_intersects l1 l2)

(** val itv_list_union :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> (Zarith_shim.z * Zarith_shim.z) list **)

let rec itv_list_union l1 l2 =
  match l1 with
  | [] -> l2
  | p :: tl -> let (lo, hi) = p in itv_list_union tl (insert_itv lo hi l2)

(** val itv_join : int_intervals -> int_intervals -> int_intervals **)

let itv_join s1 s2 =
  match s1 with
  | IItvBot -> s2
  | IItvTop -> (match s2 with
                | IItvBot -> s1
                | _ -> IItvTop)
  | IItvList l1 ->
    (match s2 with
     | IItvBot -> s1
     | IItvTop -> IItvTop
     | IItvList l2 -> IItvList (itv_list_union l1 l2))

type base_id0 = base_id

type origin0 = origin

type base_set0 = base_set

(** val am_find :
    Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> 'a1 option **)

let rec am_find k = function
| [] -> None
| p :: r ->
  let (k', v) = p in
  if Zarith_shim.z_eqb k' k
  then Some v
  else if Zarith_shim.z_ltb k k' then None else am_find k r

(** val am_filter_map :
    (Zarith_shim.z -> 'a1 -> 'a2 option) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a2) list **)

let rec am_filter_map f = function
| [] -> []
| p :: r ->
  let (k, v) = p in
  (match f k v with
   | Some w -> (k, w) :: (am_filter_map f r)
   | None -> am_filter_map f r)

(** val opt_cons :
    Zarith_shim.z -> 'a1 option -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a1) list **)

let opt_cons k o l =
  match o with
  | Some c -> (k, c) :: l
  | None -> l

(** val am_merge :
    (Zarith_shim.z -> 'a1 -> 'a2 -> 'a3 option) -> (Zarith_shim.z -> 'a1 ->
    'a3 option) -> (Zarith_shim.z -> 'a2 -> 'a3 option) ->
    (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a2) list ->
    (Zarith_shim.z * 'a3) list **)

let rec am_merge fb fl fr m1 m2 =
  match m1 with
  | [] -> am_filter_map fr m2
  | p :: r1 ->
    let (k1, a) = p in
    let rec merge_r m2' = match m2' with
    | [] -> am_filter_map fl m1
    | p0 :: r2 ->
      let (k2, b) = p0 in
      if Zarith_shim.z_ltb k1 k2
      then opt_cons k1 (fl k1 a) (am_merge fb fl fr r1 m2')
      else if Zarith_shim.z_ltb k2 k1
           then opt_cons k2 (fr k2 b) (merge_r r2)
           else opt_cons k1 (fb k1 a b) (am_merge fb fl fr r1 r2)
    in merge_r m2

(** val am_forall2 :
    (Zarith_shim.z -> 'a1 -> 'a2 -> bool) -> (Zarith_shim.z -> 'a1 -> bool) ->
    (Zarith_shim.z -> 'a2 -> bool) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a2) list -> bool **)

let am_forall2 pb pl pr m1 m2 =
  forallb snd
    (am_merge (fun k a b -> Some (pb k a b)) (fun k a -> Some (pl k a))
      (fun k b -> Some (pr k b)) m1 m2)

type zone =
| ZTop of base_set0 * origin0
| ZMap of (base_id0 * int_intervals) list

(** val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list **)

let tag l =
  map (fun b -> (b, ())) l

(** val ls_union :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_union l1 l2 =
  map fst
    (am_merge (fun _ _ _ -> Some ()) (fun _ _ -> Some ()) (fun _ _ -> Some ())
      (tag l1) (tag l2))

(** val bs_union0 : base_set0 -> base_set0 -> base_set0 **)

let bs_union0 s1 s2 =
  match s1 with
  | BSTop -> BSTop
  | BSFin l1 ->
    (match s2 with
     | BSTop -> BSTop
     | BSFin l2 -> BSFin (ls_union l1 l2))

(** val bs_included : base_set0 -> base_set0 -> bool **)

let bs_included s1 s2 =
  match s1 with
  | BSTop -> (match s2 with
              | BSTop -> true
              | BSFin _ -> false)
  | BSFin l1 ->
    (match s2 with
     | BSTop -> true
     | BSFin l2 -> forallb (fun b -> existsb (Zarith_shim.z_eqb b) l2) l1)

(** val bs_intersects : base_set0 -> base_set0 -> bool **)

let bs_intersects s1 s2 =
  match s1 with
  | BSTop -> true
  | BSFin l1 ->
    (match s2 with
     | BSTop -> true
     | BSFin l2 -> existsb (fun b -> existsb (Zarith_shim.z_eqb b) l2) l1)

(** val z_bottom : zone **)

let z_bottom =
  ZMap []

(** val z_inject : base_id0 -> int_intervals -> zone **)

let z_inject b s =
  if itv_is_bottom s then ZMap [] else ZMap ((b, s) :: [])

(** val z_is_included : zone -> zone -> bool **)

let z_is_included z1 z2 =
  match z1 with
  | ZTop (s1, _) ->
    (match z2 with
     | ZTop (s2, _) -> bs_included s1 s2
     | ZMap _ -> false)
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> true
        | BSFin l ->
          forallb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m1)
     | ZMap m2 ->
       am_forall2 (fun _ -> itv_is_included) (fun _ _ -> false) (fun _ _ ->
         true) m1 m2)

(** val z_join_map :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list ->
    (base_id0 * int_intervals) list **)

let z_join_map m1 m2 =
  am_merge (fun _ a b -> Some (itv_join a b)) (fun _ a -> Some a) (fun _ b ->
    Some b) m1 m2

(** val z_join : zone -> zone -> zone **)

let z_join z1 z2 =
  match z1 with
  | ZTop (s1, o) ->
    (match s1 with
     | BSTop ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_union0 s1 s2), o)
        | ZMap _ -> z1)
     | BSFin l ->
       (match z2 with
        | ZTop (s2, _) -> ZTop ((bs_union0 s1 s2), o)
        | ZMap m -> ZTop ((BSFin (ls_union l (map fst m))), o)))
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, o) ->
       (match bs with
        | BSTop -> z2
        | BSFin l -> ZTop ((BSFin (ls_union (map fst m1) l)), o))
     | ZMap m2 -> ZMap (z_join_map m1 m2))

(** val zmap_intersects :
    (base_id0 * int_intervals) list -> (base_id0 * int_intervals) list -> bool **)

let zmap_intersects m1 m2 =
  existsb (fun kv ->
    match am_find (fst kv) m2 with
    | Some s2 -> itv_intersects (snd kv) s2
    | None -> false) m1

(** val z_intersects : zone -> zone -> bool **)

let z_intersects z1 z2 =
  match z1 with
  | ZTop (s1, _) ->
    (match s1 with
     | BSTop ->
       (match z2 with
        | ZTop (s2, _) -> bs_intersects s1 s2
        | ZMap m -> (match m with
                     | [] -> false
                     | _ :: _ -> true))
     | BSFin l ->
       (match z2 with
        | ZTop (s2, _) -> bs_intersects s1 s2
        | ZMap m ->
          existsb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m))
  | ZMap m1 ->
    (match z2 with
     | ZTop (bs, _) ->
       (match bs with
        | BSTop -> (match m1 with
                    | [] -> false
                    | _ :: _ -> true)
        | BSFin l ->
          existsb (fun kv -> existsb (Zarith_shim.z_eqb (fst kv)) l) m1)
     | ZMap m2 -> zmap_intersects m1 m2)

type scalar_ty =
| TyInt of Zarith_shim.z * bool
| TyFloat of bool
| TyPtr

type unop =
| UNeg
| UBitNot
| ULNot

type binop =
| BAdd
| BSub
| BMul
| BDiv
| BMod
| BBitAnd
| BBitOr
| BBitXor
| BShl
| BShr
| BEq
| BNe
| BLt
| BLe
| BGt
| BGe

type sym_expr =
| EConstInt of Zarith_shim.z * Zarith_shim.z * bool
| EConstFloat of Zarith_shim.z * bool
| ELVar of Zarith_shim.z * scalar_ty * bool
| ELMem of sym_expr * scalar_ty * bool
| EAddrOf of sym_expr
| EUnOp of unop * sym_expr * scalar_ty
| EBinOp of binop * sym_expr * sym_expr * scalar_ty
| ECast of scalar_ty * sym_expr

(** val is_lval : sym_expr -> bool **)

let is_lval = function
| ELVar (_, _, _) -> true
| ELMem (_, _, _) -> true
| _ -> false

(** val expr_ty : sym_expr -> scalar_ty **)

let expr_ty = function
| EConstInt (_, bits, s) -> TyInt (bits, s)
| EConstFloat (_, d) -> TyFloat d
| ELVar (_, ty, _) -> ty
| ELMem (_, ty, _) -> ty
| EAddrOf _ -> TyPtr
| EUnOp (_, _, ty) -> ty
| EBinOp (_, _, _, ty) -> ty
| ECast (ty, _) -> ty

(** val expr_is_volatile : sym_expr -> bool **)

let rec expr_is_volatile = function
| ELVar (_, _, vol) -> vol
| ELMem (ptr, _, vol) -> (||) vol (expr_is_volatile ptr)
| EAddrOf lv ->
  (match lv with
   | ELMem (ptr, _, _) -> expr_is_volatile ptr
   | _ -> false)
| EUnOp (_, e1, _) -> expr_is_volatile e1
| EBinOp (_, e1, e2, _) -> (||) (expr_is_volatile e1) (expr_is_volatile e2)
| ECast (_, e1) -> expr_is_volatile e1
| _ -> false

(** val bool_cmp : bool -> bool -> int **)

let bool_cmp a b =
  if a then if b then 0 else 1 else if b then (-1) else 0

(** val lex_cmp : int -> int -> int **)

let lex_cmp c1 c2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> c2)
    (fun _ -> c1)
    (fun _ -> c1)
    c1

(** val scalar_ty_cmp : scalar_ty -> scalar_ty -> int **)

let scalar_ty_cmp t1 t2 =
  match t1 with
  | TyInt (b1, s1) ->
    (match t2 with
     | TyInt (b2, s2) ->
       lex_cmp (Zarith_shim.z_compare b1 b2) (bool_cmp s1 s2)
     | _ -> (-1))
  | TyFloat d1 ->
    (match t2 with
     | TyInt (_, _) -> 1
     | TyFloat d2 -> bool_cmp d1 d2
     | TyPtr -> (-1))
  | TyPtr -> (match t2 with
              | TyPtr -> 0
              | _ -> 1)

(** val unop_tag : unop -> Zarith_shim.z **)

let unop_tag = function
| UNeg -> Zarith_shim.z_zero
| UBitNot -> Zarith_shim.z_one
| ULNot -> (Zarith_shim.z_2p Zarith_shim.z_one)

(** val unop_cmp : unop -> unop -> int **)

let unop_cmp u1 u2 =
  Zarith_shim.z_compare (unop_tag u1) (unop_tag u2)

(** val binop_tag : binop -> Zarith_shim.z **)

let binop_tag = function
| BAdd -> Zarith_shim.z_zero
| BSub -> Zarith_shim.z_one
| BMul -> (Zarith_shim.z_2p Zarith_shim.z_one)
| BDiv -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| BMod -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| BBitAnd -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| BBitOr -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| BBitXor -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
| BShl ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| BShr ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| BEq ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| BNe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| BLt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| BLe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| BGt ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| BGe ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))

(** val binop_cmp : binop -> binop -> int **)

let binop_cmp b1 b2 =
  Zarith_shim.z_compare (binop_tag b1) (binop_tag b2)

(** val expr_ctor_tag : sym_expr -> Zarith_shim.z **)

let expr_ctor_tag = function
| EConstInt (_, _, _) -> Zarith_shim.z_zero
| EConstFloat (_, _) -> Zarith_shim.z_one
| ELVar (_, _, _) -> (Zarith_shim.z_2p Zarith_shim.z_one)
| ELMem (_, _, _) -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| EAddrOf _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| EUnOp (_, _, _) -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| EBinOp (_, _, _, _) ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| ECast (_, _) -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val sym_expr_cmp : sym_expr -> sym_expr -> int **)

let rec sym_expr_cmp e1 e2 =
  match e1 with
  | EConstInt (v1, b1, s1) ->
    (match e2 with
     | EConstInt (v2, b2, s2) ->
       lex_cmp (Zarith_shim.z_compare v1 v2)
         (lex_cmp (Zarith_shim.z_compare b1 b2) (bool_cmp s1 s2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EConstFloat (v1, d1) ->
    (match e2 with
     | EConstFloat (v2, d2) ->
       lex_cmp (Zarith_shim.z_compare v1 v2) (bool_cmp d1 d2)
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | ELVar (id1, t1, v1) ->
    (match e2 with
     | ELVar (id2, t2, v2) ->
       lex_cmp (Zarith_shim.z_compare id1 id2)
         (lex_cmp (scalar_ty_cmp t1 t2) (bool_cmp v1 v2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | ELMem (p1, t1, v1) ->
    (match e2 with
     | ELMem (p2, t2, v2) ->
       lex_cmp (sym_expr_cmp p1 p2)
         (lex_cmp (scalar_ty_cmp t1 t2) (bool_cmp v1 v2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EAddrOf l1 ->
    (match e2 with
     | EAddrOf l2 -> sym_expr_cmp l1 l2
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EUnOp (o1, a1, t1) ->
    (match e2 with
     | EUnOp (o2, a2, t2) ->
       lex_cmp (unop_cmp o1 o2)
         (lex_cmp (sym_expr_cmp a1 a2) (scalar_ty_cmp t1 t2))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | EBinOp (o1, a1, b1, t1) ->
    (match e2 with
     | EBinOp (o2, a2, b2, t2) ->
       lex_cmp (binop_cmp o1 o2)
         (lex_cmp (sym_expr_cmp a1 a2)
           (lex_cmp (sym_expr_cmp b1 b2) (scalar_ty_cmp t1 t2)))
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))
  | ECast (t1, a1) ->
    (match e2 with
     | ECast (t2, a2) -> lex_cmp (scalar_ty_cmp t1 t2) (sym_expr_cmp a1 a2)
     | _ -> Zarith_shim.z_compare (expr_ctor_tag e1) (expr_ctor_tag e2))

(** val sym_expr_eqb : sym_expr -> sym_expr -> bool **)

let sym_expr_eqb e1 e2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> false)
    (fun _ -> false)
    (sym_expr_cmp e1 e2)

(** val wrap_int : Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z **)

let wrap_int v bits signed =
  if Zarith_shim.z_leb bits Zarith_shim.z_zero
  then v
  else let m = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits in
       let u = Zarith_shim.z_fmod v m in
       if signed
       then let half =
              Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                (Zarith_shim.z_sub bits Zarith_shim.z_one)
            in
            if Zarith_shim.z_ltb u half then u else Zarith_shim.z_sub u m
       else u

(** val float_of_bits : Zarith_shim.z -> bool -> cval_conc **)

let float_of_bits bits = function
| true ->
  CCFloat64
    ((fun b -> let rec go i cur acc = if i = 64 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int64.shift_left 1L i else 0L in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int64.logor acc bit) in Int64.float_of_bits (go 0 b 0L))
      bits)
| false ->
  CCFloat32
    ((fun b -> let rec go i cur acc = if i = 32 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int32.shift_left 1l i else 0l in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int32.logor acc bit) in Int32.float_of_bits (go 0 b 0l))
      bits)

(** val conc_eq : cval_conc -> cval_conc -> bool option **)

let conc_eq v1 v2 =
  match v1 with
  | CCInt a ->
    (match v2 with
     | CCInt b -> Some (Zarith_shim.z_eqb a b)
     | _ -> None)
  | CCPtr (b1, o1) ->
    (match v2 with
     | CCPtr (b2, o2) ->
       if Zarith_shim.z_eqb b1 b2
       then Some (Zarith_shim.z_eqb o1 o2)
       else None
     | _ -> None)
  | _ -> None

(** val eval_unop : unop -> cval_conc -> scalar_ty -> cval_conc option **)

let eval_unop op v ty =
  match op with
  | UNeg ->
    (match v with
     | CCInt a ->
       (match ty with
        | TyInt (bits, s) ->
          Some (CCInt (wrap_int (Zarith_shim.z_opp a) bits s))
        | _ -> None)
     | _ -> None)
  | UBitNot ->
    (match v with
     | CCInt a ->
       (match ty with
        | TyInt (bits, s) ->
          Some (CCInt (wrap_int (Zarith_shim.z_lnot a) bits s))
        | _ -> None)
     | _ -> None)
  | ULNot ->
    (match v with
     | CCInt a ->
       (match ty with
        | TyInt (_, _) ->
          Some (CCInt
            (if Zarith_shim.z_eqb a Zarith_shim.z_zero
             then Zarith_shim.z_one
             else Zarith_shim.z_zero))
        | _ -> None)
     | _ -> None)

(** val eval_binop :
    binop -> cval_conc -> cval_conc -> scalar_ty -> cval_conc option **)

let eval_binop op v1 v2 ty =
  match op with
  | BAdd ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             Some (CCInt (wrap_int (Zarith_shim.z_add a b) bits s))
           | _ -> None)
        | _ -> None)
     | CCPtr (base, ofs) ->
       (match v2 with
        | CCInt d ->
          (match ty with
           | TyPtr -> Some (CCPtr (base, (Zarith_shim.z_add ofs d)))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BSub ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             Some (CCInt (wrap_int (Zarith_shim.z_sub a b) bits s))
           | _ -> None)
        | _ -> None)
     | CCPtr (base, ofs) ->
       (match v2 with
        | CCInt d ->
          (match ty with
           | TyPtr -> Some (CCPtr (base, (Zarith_shim.z_sub ofs d)))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BMul ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             Some (CCInt (wrap_int (Zarith_shim.z_mul a b) bits s))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BDiv ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             if Zarith_shim.z_eqb b Zarith_shim.z_zero
             then None
             else Some (CCInt (wrap_int (Zarith_shim.z_quot a b) bits s))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BMod ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             if Zarith_shim.z_eqb b Zarith_shim.z_zero
             then None
             else Some (CCInt (wrap_int (Zarith_shim.z_rem a b) bits s))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BBitAnd ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             Some (CCInt (wrap_int (Zarith_shim.z_land a b) bits s))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BBitOr ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             Some (CCInt (wrap_int (Zarith_shim.z_lor a b) bits s))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BBitXor ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (bits, s) ->
             Some (CCInt (wrap_int (Zarith_shim.z_lxor a b) bits s))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BEq ->
    (match ty with
     | TyInt (_, _) ->
       (match conc_eq v1 v2 with
        | Some b ->
          if b
          then Some (CCInt Zarith_shim.z_one)
          else Some (CCInt Zarith_shim.z_zero)
        | None -> None)
     | _ -> None)
  | BNe ->
    (match ty with
     | TyInt (_, _) ->
       (match conc_eq v1 v2 with
        | Some b ->
          if b
          then Some (CCInt Zarith_shim.z_zero)
          else Some (CCInt Zarith_shim.z_one)
        | None -> None)
     | _ -> None)
  | BLt ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (_, _) ->
             Some (CCInt
               (if Zarith_shim.z_ltb a b
                then Zarith_shim.z_one
                else Zarith_shim.z_zero))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BLe ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (_, _) ->
             Some (CCInt
               (if Zarith_shim.z_leb a b
                then Zarith_shim.z_one
                else Zarith_shim.z_zero))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BGt ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (_, _) ->
             Some (CCInt
               (if Zarith_shim.z_ltb b a
                then Zarith_shim.z_one
                else Zarith_shim.z_zero))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | BGe ->
    (match v1 with
     | CCInt a ->
       (match v2 with
        | CCInt b ->
          (match ty with
           | TyInt (_, _) ->
             Some (CCInt
               (if Zarith_shim.z_leb b a
                then Zarith_shim.z_one
                else Zarith_shim.z_zero))
           | _ -> None)
        | _ -> None)
     | _ -> None)
  | _ -> None

(** val eval_cast : scalar_ty -> cval_conc -> cval_conc option **)

let eval_cast ty v =
  match ty with
  | TyInt (bits, s) ->
    (match v with
     | CCInt a -> Some (CCInt (wrap_int a bits s))
     | _ -> None)
  | TyFloat is_double ->
    if is_double
    then (match v with
          | CCFloat64 f -> Some (CCFloat64 f)
          | _ -> None)
    else (match v with
          | CCFloat32 f -> Some (CCFloat32 f)
          | _ -> None)
  | TyPtr -> (match v with
              | CCPtr (b, o) -> Some (CCPtr (b, o))
              | _ -> None)

type cmem = { cm_cell : (base_id0 -> Zarith_shim.z -> cval_conc option);
              cm_live : (base_id0 -> bool) }

(** val cell : cmem -> base_id0 -> Zarith_shim.z -> cval_conc option **)

let cell st b p =
  if st.cm_live b then st.cm_cell b p else None

(** val cm_write : cmem -> base_id0 -> Zarith_shim.z -> cval_conc -> cmem **)

let cm_write st b p c =
  { cm_cell = (fun b' p' ->
    if (&&) (Zarith_shim.z_eqb b' b) (Zarith_shim.z_eqb p' p)
    then Some c
    else st.cm_cell b' p'); cm_live = st.cm_live }

(** val cm_kill : base_id0 list -> cmem -> cmem **)

let cm_kill d st =
  { cm_cell = st.cm_cell; cm_live = (fun b ->
    if existsb (Zarith_shim.z_eqb b) d then false else st.cm_live b) }

(** val raw_eval : cmem -> sym_expr -> cval_conc option **)

let rec raw_eval st = function
| EConstInt (v, bits, s) -> Some (CCInt (wrap_int v bits s))
| EConstFloat (bits64, d) -> Some (float_of_bits bits64 d)
| ELVar (vid, _, _) -> cell st vid Zarith_shim.z_zero
| ELMem (ptr, _, _) ->
  (match raw_eval st ptr with
   | Some c -> (match c with
                | CCPtr (b, ofs) -> cell st b ofs
                | _ -> None)
   | None -> None)
| EAddrOf lv ->
  (match lv with
   | ELVar (vid, _, _) -> Some (CCPtr (vid, Zarith_shim.z_zero))
   | ELMem (ptr, _, _) ->
     (match raw_eval st ptr with
      | Some c ->
        (match c with
         | CCPtr (b, ofs) -> Some (CCPtr (b, ofs))
         | _ -> None)
      | None -> None)
   | _ -> None)
| EUnOp (op, e1, ty) ->
  (match raw_eval st e1 with
   | Some v1 -> eval_unop op v1 ty
   | None -> None)
| EBinOp (op, e1, e2, ty) ->
  (match raw_eval st e1 with
   | Some v1 ->
     (match raw_eval st e2 with
      | Some v2 -> eval_binop op v1 v2 ty
      | None -> None)
   | None -> None)
| ECast (ty, e1) ->
  (match raw_eval st e1 with
   | Some v1 -> eval_cast ty v1
   | None -> None)

(** val eval_addr : cmem -> sym_expr -> (base_id0 * Zarith_shim.z) option **)

let eval_addr st = function
| ELVar (vid, _, _) -> Some (vid, Zarith_shim.z_zero)
| ELMem (ptr, _, _) ->
  (match raw_eval st ptr with
   | Some c -> (match c with
                | CCPtr (b, ofs) -> Some (b, ofs)
                | _ -> None)
   | None -> None)
| _ -> None

(** val key_vars : sym_expr -> base_id0 list **)

let rec key_vars = function
| ELVar (vid, _, _) -> vid :: []
| ELMem (ptr, _, _) -> key_vars ptr
| EAddrOf lv -> key_vars lv
| EUnOp (_, e1, _) -> key_vars e1
| EBinOp (_, e1, e2, _) -> app (key_vars e1) (key_vars e2)
| ECast (_, e1) -> key_vars e1
| _ -> []

(** val aval_base_list : cval -> base_id0 list **)

let aval_base_list = function
| CVTop (_, _) -> []
| CVMap m -> map fst m

(** val is_cvmap : cval -> bool **)

let is_cvmap = function
| CVTop (_, _) -> false
| CVMap _ -> true

(** val is_zmap : zone -> bool **)

let is_zmap = function
| ZTop (_, _) -> false
| ZMap _ -> true

(** val zone_base_list : zone -> base_id0 list **)

let zone_base_list = function
| ZTop (_, _) -> []
| ZMap m -> map fst m

(** val hash_mask : Zarith_shim.z **)

let hash_mask =
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))))))))))))))))))))))

(** val hash_mix : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let hash_mix h x =
  Zarith_shim.z_land
    (Zarith_shim.z_lxor
      (Zarith_shim.z_mul h (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))))))
      (Zarith_shim.z_land x hash_mask))
    hash_mask

(** val hash_z64 : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let hash_z64 h v =
  let h1 = hash_mix h v in
  let h2 =
    hash_mix h1
      (Zarith_shim.z_shiftr v (Zarith_shim.z_2p (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
  in
  hash_mix h2
    (Zarith_shim.z_shiftr v (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      Zarith_shim.z_one))))))

(** val hash_bool : bool -> Zarith_shim.z **)

let hash_bool = function
| true -> Zarith_shim.z_one
| false -> Zarith_shim.z_zero

(** val hash_scalar_ty : scalar_ty -> Zarith_shim.z **)

let hash_scalar_ty = function
| TyInt (bits, s) -> hash_mix (hash_mix Zarith_shim.z_one bits) (hash_bool s)
| TyFloat d -> hash_mix (Zarith_shim.z_2p Zarith_shim.z_one) (hash_bool d)
| TyPtr -> (Zarith_shim.z_2p1 Zarith_shim.z_one)

(** val sym_expr_hash : sym_expr -> Zarith_shim.z **)

let rec sym_expr_hash = function
| EConstInt (v, bits, s) ->
  hash_mix
    (hash_mix
      (hash_z64 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
        Zarith_shim.z_one))) v)
      bits)
    (hash_bool s)
| EConstFloat (bits64, d) ->
  hash_mix
    (hash_z64 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
      Zarith_shim.z_one))) bits64)
    (hash_bool d)
| ELVar (vid, ty, vol) ->
  hash_mix
    (hash_mix
      (hash_mix (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
        Zarith_shim.z_one))) vid)
      (hash_scalar_ty ty))
    (hash_bool vol)
| ELMem (ptr, ty, vol) ->
  hash_mix
    (hash_mix
      (hash_mix (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        Zarith_shim.z_one))) (sym_expr_hash ptr))
      (hash_scalar_ty ty))
    (hash_bool vol)
| EAddrOf lv ->
  hash_mix (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))) (sym_expr_hash lv)
| EUnOp (op, a, ty) ->
  hash_mix
    (hash_mix
      (hash_mix (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p Zarith_shim.z_one)))) (unop_tag op))
      (sym_expr_hash a))
    (hash_scalar_ty ty)
| EBinOp (op, a, b, ty) ->
  hash_mix
    (hash_mix
      (hash_mix
        (hash_mix (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p Zarith_shim.z_one)))) (binop_tag op))
        (sym_expr_hash a))
      (sym_expr_hash b))
    (hash_scalar_ty ty)
| ECast (ty, a) ->
  hash_mix
    (hash_mix (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one)))) (hash_scalar_ty ty))
    (sym_expr_hash a)

(** val list_eqb : ('a1 -> 'a1 -> bool) -> 'a1 list -> 'a1 list -> bool **)

let rec list_eqb eqA l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> true
           | _ :: _ -> false)
  | x :: r1 ->
    (match l2 with
     | [] -> false
     | y :: r2 -> (&&) (eqA x y) (list_eqb eqA r1 r2))

(** val opt_Z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let opt_Z_eqb o1 o2 =
  match o1 with
  | Some a -> (match o2 with
               | Some b -> Zarith_shim.z_eqb a b
               | None -> false)
  | None -> (match o2 with
             | Some _ -> false
             | None -> true)

(** val fval_eqb : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool **)

let fval_eqb prec emax f1 f2 =
  match f1 with
  | FNaN -> (match f2 with
             | FNaN -> true
             | FItv (_, _, _) -> false)
  | FItv (lo1, hi1, n1) ->
    (match f2 with
     | FNaN -> false
     | FItv (lo2, hi2, n2) ->
       (&&) ((&&) (flt_eqb prec emax lo1 lo2) (flt_eqb prec emax hi1 hi2))
         (eqb n1 n2))

(** val ival_eqb : ival -> ival -> bool **)

let ival_eqb v1 v2 =
  match v1 with
  | ISet s1 ->
    (match v2 with
     | ISet s2 -> list_eqb Zarith_shim.z_eqb s1 s2
     | _ -> false)
  | IFloat32 f1 ->
    (match v2 with
     | IFloat32 f2 ->
       fval_eqb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))) f1 f2
     | _ -> false)
  | IFloat64 f1 ->
    (match v2 with
     | IFloat64 f2 ->
       fval_eqb (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) f1 f2
     | _ -> false)
  | ITop iv1 ->
    (match v2 with
     | ITop iv2 ->
       (&&)
         ((&&) ((&&) (opt_Z_eqb iv1.min iv2.min) (opt_Z_eqb iv1.max iv2.max))
           (Zarith_shim.z_eqb iv1.rem iv2.rem))
         (Zarith_shim.z_eqb iv1.modu iv2.modu)
     | _ -> false)

(** val base_set_eqb : base_set -> base_set -> bool **)

let base_set_eqb b1 b2 =
  match b1 with
  | BSTop -> (match b2 with
              | BSTop -> true
              | BSFin _ -> false)
  | BSFin l1 ->
    (match b2 with
     | BSTop -> false
     | BSFin l2 -> list_eqb Zarith_shim.z_eqb l1 l2)

(** val pair_eqb :
    ('a1 -> 'a1 -> bool) -> ('a2 -> 'a2 -> bool) -> ('a1 * 'a2) -> ('a1 * 'a2)
    -> bool **)

let pair_eqb eqA eqB p1 p2 =
  (&&) (eqA (fst p1) (fst p2)) (eqB (snd p1) (snd p2))

(** val aval_eqb : cval -> cval -> bool **)

let aval_eqb v1 v2 =
  match v1 with
  | CVTop (bs1, o1) ->
    (match v2 with
     | CVTop (bs2, o2) ->
       (&&) (base_set_eqb bs1 bs2) (Zarith_shim.z_eqb o1 o2)
     | CVMap _ -> false)
  | CVMap m1 ->
    (match v2 with
     | CVTop (_, _) -> false
     | CVMap m2 -> list_eqb (pair_eqb Zarith_shim.z_eqb ival_eqb) m1 m2)

(** val itvs_eqb : int_intervals -> int_intervals -> bool **)

let itvs_eqb i1 i2 =
  match i1 with
  | IItvBot -> (match i2 with
                | IItvBot -> true
                | _ -> false)
  | IItvTop -> (match i2 with
                | IItvTop -> true
                | _ -> false)
  | IItvList l1 ->
    (match i2 with
     | IItvList l2 ->
       list_eqb (pair_eqb Zarith_shim.z_eqb Zarith_shim.z_eqb) l1 l2
     | _ -> false)

(** val zone_eqb : zone -> zone -> bool **)

let zone_eqb z1 z2 =
  match z1 with
  | ZTop (bs1, o1) ->
    (match z2 with
     | ZTop (bs2, o2) -> (&&) (base_set_eqb bs1 bs2) (Zarith_shim.z_eqb o1 o2)
     | ZMap _ -> false)
  | ZMap m1 ->
    (match z2 with
     | ZTop (_, _) -> false
     | ZMap m2 -> list_eqb (pair_eqb Zarith_shim.z_eqb itvs_eqb) m1 m2)

(** val klist_eqb : sym_expr list -> sym_expr list -> bool **)

let klist_eqb l1 l2 =
  list_eqb sym_expr_eqb l1 l2

(** val bkt_find : sym_expr -> (sym_expr * 'a1) list -> 'a1 option **)

let rec bkt_find k = function
| [] -> None
| p :: r ->
  let (k', a) = p in
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> Some a)
     (fun _ -> None)
     (fun _ -> bkt_find k r)
     (sym_expr_cmp k k'))

(** val bkt_add :
    sym_expr -> 'a1 -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list **)

let rec bkt_add k a = function
| [] -> (k, a) :: []
| p :: r ->
  let (k', a') = p in
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> (k, a) :: r)
     (fun _ -> (k, a) :: ((k', a') :: r))
     (fun _ -> (k', a') :: (bkt_add k a r))
     (sym_expr_cmp k k'))

(** val bkt_remove :
    sym_expr -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list option **)

let bkt_remove k b =
  match filter (fun e -> negb (sym_expr_eqb k (fst e))) b with
  | [] -> None
  | p :: l -> Some (p :: l)

(** val bkt_filter :
    (sym_expr -> bool) -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list
    option **)

let bkt_filter f b =
  match filter (fun e -> f (fst e)) b with
  | [] -> None
  | p :: l -> Some (p :: l)

(** val bkt_eqb :
    ('a1 -> 'a1 -> bool) -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list ->
    bool **)

let bkt_eqb eqA b1 b2 =
  list_eqb (pair_eqb sym_expr_eqb eqA) b1 b2

(** val bkt_inter_raw :
    (sym_expr -> 'a1 -> 'a1 -> 'a1 option) -> (sym_expr * 'a1) list ->
    (sym_expr * 'a1) list -> (sym_expr * 'a1) list **)

let rec bkt_inter_raw comb = function
| [] -> (fun _ -> [])
| p :: r1 ->
  let (k1, v1) = p in
  let rec go b2 = match b2 with
  | [] -> []
  | p0 :: r2 ->
    let (k2, v2) = p0 in
    ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
       (fun _ ->
       match comb k1 v1 v2 with
       | Some v -> (k1, v) :: (bkt_inter_raw comb r1 r2)
       | None -> bkt_inter_raw comb r1 r2)
       (fun _ -> bkt_inter_raw comb r1 b2)
       (fun _ -> go r2)
       (sym_expr_cmp k1 k2))
  in go

(** val bkt_inter_opt :
    ('a1 -> 'a1 -> bool) -> (sym_expr -> 'a1 -> 'a1 -> 'a1 option) ->
    (sym_expr * 'a1) list -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list
    option **)

let bkt_inter_opt eqA comb b1 b2 =
  if bkt_eqb eqA b1 b2
  then Some b1
  else (match bkt_inter_raw comb b1 b2 with
        | [] -> None
        | p :: l -> Some (p :: l))

(** val bkt_included :
    ('a1 -> 'a1 -> bool) -> ('a1 -> 'a1 -> bool) -> (sym_expr * 'a1) list ->
    (sym_expr * 'a1) list -> bool **)

let bkt_included eqA fle b_small b_big =
  if bkt_eqb eqA b_small b_big
  then true
  else forallb (fun e ->
         match bkt_find (fst e) b_big with
         | Some v_big -> (||) (eqA v_big (snd e)) (fle v_big (snd e))
         | None -> false) b_small

type 'a kmap = (sym_expr * 'a) list ptree

(** val kempty : 'a1 kmap **)

let kempty =
  pt_empty

(** val kfind : sym_expr -> 'a1 kmap -> 'a1 option **)

let kfind k m =
  match pt_find (sym_expr_hash k) m with
  | Some b -> bkt_find k b
  | None -> None

(** val kadd_hc :
    ('a1 kmap -> 'a1 kmap) -> sym_expr -> 'a1 -> 'a1 kmap -> 'a1 kmap **)

let kadd_hc intern k a m =
  let h = sym_expr_hash k in
  let b =
    match pt_find h m with
    | Some b0 -> bkt_add k a b0
    | None -> (k, a) :: []
  in
  pt_add_hc intern h b m

(** val kadd : sym_expr -> 'a1 -> 'a1 kmap -> 'a1 kmap **)

let kadd k a m =
  kadd_hc (fun x -> x) k a m

(** val kremove_hc :
    ('a1 kmap -> 'a1 kmap) -> sym_expr -> 'a1 kmap -> 'a1 kmap **)

let kremove_hc intern k m =
  let h = sym_expr_hash k in
  (match pt_find h m with
   | Some b0 ->
     (match bkt_remove k b0 with
      | Some b1 -> pt_add_hc intern h b1 m
      | None -> pt_remove_hc intern h m)
   | None -> m)

(** val kfilter_hc :
    ('a1 kmap -> 'a1 kmap) -> (sym_expr -> bool) -> 'a1 kmap -> 'a1 kmap **)

let kfilter_hc intern f m =
  pt_filter_map_hc intern (fun _ b -> bkt_filter f b) m

(** val kfilter : (sym_expr -> bool) -> 'a1 kmap -> 'a1 kmap **)

let kfilter f m =
  kfilter_hc (fun x -> x) f m

(** val kto_list : 'a1 kmap -> (sym_expr * 'a1) list **)

let kto_list m =
  flat_map snd (pt_to_list m)

(** val kcardinal : 'a1 kmap -> int **)

let kcardinal m =
  pt_fold (fun _ b acc -> (+) (length b) acc) m 0

(** val kmem : sym_expr -> sym_expr list -> bool **)

let kmem k l =
  existsb (sym_expr_eqb k) l

(** val klist_insert : sym_expr -> sym_expr list -> sym_expr list **)

let rec klist_insert k = function
| [] -> k :: []
| k' :: r ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> k' :: r)
     (fun _ -> k :: (k' :: r))
     (fun _ -> k' :: (klist_insert k r))
     (sym_expr_cmp k k'))

(** val klist_remove : sym_expr -> sym_expr list -> sym_expr list option **)

let klist_remove k l =
  match filter (fun k' -> negb (sym_expr_eqb k k')) l with
  | [] -> None
  | s :: l0 -> Some (s :: l0)

(** val klist_union_raw : sym_expr list -> sym_expr list -> sym_expr list **)

let rec klist_union_raw = function
| [] -> (fun l2 -> l2)
| x :: r1 ->
  let rec go = function
  | [] -> x :: r1
  | y :: r2 ->
    ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
       (fun _ -> x :: (klist_union_raw r1 r2))
       (fun _ -> x :: (klist_union_raw r1 (y :: r2)))
       (fun _ -> y :: (go r2))
       (sym_expr_cmp x y))
  in go

(** val klist_union : sym_expr list -> sym_expr list -> sym_expr list **)

let klist_union l1 l2 =
  if klist_eqb l1 l2 then l1 else klist_union_raw l1 l2

type bmap = sym_expr list ptree

(** val bempty : bmap **)

let bempty =
  pt_empty

(** val bfind : base_id0 -> bmap -> sym_expr list **)

let bfind b m =
  match pt_find b m with
  | Some l -> l
  | None -> []

(** val badd_hc : (bmap -> bmap) -> base_id0 -> sym_expr -> bmap -> bmap **)

let badd_hc intern b k m =
  match pt_find b m with
  | Some l -> if kmem k l then m else pt_add_hc intern b (klist_insert k l) m
  | None -> pt_add_hc intern b (k :: []) m

(** val badd_all_hc :
    (bmap -> bmap) -> base_id0 list -> sym_expr -> bmap -> bmap **)

let badd_all_hc intern bs k m =
  fold_left (fun acc b -> badd_hc intern b k acc) bs m

(** val bremove_at_hc :
    (bmap -> bmap) -> base_id0 -> sym_expr -> bmap -> bmap **)

let bremove_at_hc intern b k m =
  match pt_find b m with
  | Some l ->
    (match klist_remove k l with
     | Some l' -> pt_add_hc intern b l' m
     | None -> pt_remove_hc intern b m)
  | None -> m

(** val bremove_bases_hc :
    (bmap -> bmap) -> base_id0 list -> sym_expr -> bmap -> bmap **)

let bremove_bases_hc intern bs k m =
  fold_left (fun acc b -> bremove_at_hc intern b k acc) bs m

type sl_hc_hooks = { slhc_intern_val : (cval kmap -> cval kmap);
                     slhc_fast_eq_val : (cval kmap -> cval kmap -> bool);
                     slhc_val_eq_val : ((sym_expr * cval) list ->
                                       (sym_expr * cval) list -> bool);
                     slhc_intern_zone : (zone kmap -> zone kmap);
                     slhc_fast_eq_zone : (zone kmap -> zone kmap -> bool);
                     slhc_val_eq_zone : ((sym_expr * zone) list ->
                                        (sym_expr * zone) list -> bool);
                     slhc_intern_bmap : (bmap -> bmap);
                     slhc_fast_eq_bmap : (bmap -> bmap -> bool);
                     slhc_val_eq_bmap : (sym_expr list -> sym_expr list ->
                                        bool) }

(** val sl_hc_default : sl_hc_hooks **)

let sl_hc_default =
  { slhc_intern_val = (fun t -> t); slhc_fast_eq_val = (fun _ _ -> false);
    slhc_val_eq_val = (fun _ _ -> false); slhc_intern_zone = (fun t -> t);
    slhc_fast_eq_zone = (fun _ _ -> false); slhc_val_eq_zone = (fun _ _ ->
    false); slhc_intern_bmap = (fun t -> t); slhc_fast_eq_bmap = (fun _ _ ->
    false); slhc_val_eq_bmap = (fun _ _ -> false) }

type sl_state = { sl_values : cval kmap; sl_zones : zone kmap; sl_deps : 
                  bmap; sl_syn : bmap }

(** val sl_top : sl_state **)

let sl_top =
  { sl_values = kempty; sl_zones = kempty; sl_deps = bempty; sl_syn = bempty }

(** val sl_empty : sl_state **)

let sl_empty =
  sl_top

(** val sl_find : sym_expr -> sl_state -> cval option **)

let sl_find k s =
  kfind k s.sl_values

(** val sl_remove_key_hc : sl_hc_hooks -> sym_expr -> sl_state -> sl_state **)

let sl_remove_key_hc h k s =
  let ov = kfind k s.sl_values in
  let oz = kfind k s.sl_zones in
  (match ov with
   | Some _ ->
     let b_deps = match oz with
                  | Some z0 -> zone_base_list z0
                  | None -> [] in
     let b_syn =
       match ov with
       | Some v -> app (key_vars k) (aval_base_list v)
       | None -> []
     in
     { sl_values = (kremove_hc h.slhc_intern_val k s.sl_values); sl_zones =
     (kremove_hc h.slhc_intern_zone k s.sl_zones); sl_deps =
     (bremove_bases_hc h.slhc_intern_bmap b_deps k s.sl_deps); sl_syn =
     (bremove_bases_hc h.slhc_intern_bmap b_syn k s.sl_syn) }
   | None ->
     (match oz with
      | Some _ ->
        let b_deps = match oz with
                     | Some z0 -> zone_base_list z0
                     | None -> []
        in
        let b_syn =
          match ov with
          | Some v -> app (key_vars k) (aval_base_list v)
          | None -> []
        in
        { sl_values = (kremove_hc h.slhc_intern_val k s.sl_values); sl_zones =
        (kremove_hc h.slhc_intern_zone k s.sl_zones); sl_deps =
        (bremove_bases_hc h.slhc_intern_bmap b_deps k s.sl_deps); sl_syn =
        (bremove_bases_hc h.slhc_intern_bmap b_syn k s.sl_syn) }
      | None -> s))

(** val sl_remove_key : sym_expr -> sl_state -> sl_state **)

let sl_remove_key k s =
  sl_remove_key_hc sl_hc_default k s

(** val sl_remove_keys_hc :
    sl_hc_hooks -> sym_expr list -> sl_state -> sl_state **)

let rec sl_remove_keys_hc h ks s =
  match ks with
  | [] -> s
  | k :: r -> sl_remove_keys_hc h r (sl_remove_key_hc h k s)

(** val sl_add_key_hc :
    sl_hc_hooks -> sym_expr -> cval -> zone -> sl_state -> sl_state **)

let sl_add_key_hc h k v z0 s =
  if expr_is_volatile k
  then s
  else (match v with
        | CVTop (_, _) -> s
        | CVMap vm ->
          (match z0 with
           | ZTop (_, _) -> s
           | ZMap zm ->
             { sl_values = (kadd_hc h.slhc_intern_val k v s.sl_values);
               sl_zones = (kadd_hc h.slhc_intern_zone k z0 s.sl_zones);
               sl_deps =
               (badd_all_hc h.slhc_intern_bmap (map fst zm) k s.sl_deps);
               sl_syn =
               (badd_all_hc h.slhc_intern_bmap (app (key_vars k) (map fst vm))
                 k s.sl_syn) }))

(** val sl_add_key : sym_expr -> cval -> zone -> sl_state -> sl_state **)

let sl_add_key k v z0 s =
  sl_add_key_hc sl_hc_default k v z0 s

(** val sl_kill_candidates : zone -> sl_state -> sym_expr list **)

let sl_kill_candidates zw s =
  flat_map (fun b -> bfind b s.sl_deps) (zone_base_list zw)

(** val sl_overwritten : zone -> sl_state -> sym_expr -> bool **)

let sl_overwritten zw s k =
  match kfind k s.sl_zones with
  | Some z0 -> z_intersects zw z0
  | None -> false

(** val sl_kill_hc : sl_hc_hooks -> zone -> sl_state -> sl_state **)

let sl_kill_hc h zw s =
  if is_zmap zw
  then sl_remove_keys_hc h
         (filter (sl_overwritten zw s) (sl_kill_candidates zw s)) s
  else sl_top

(** val sl_kill : zone -> sl_state -> sl_state **)

let sl_kill zw s =
  sl_kill_hc sl_hc_default zw s

(** val sl_gather_keys : base_id0 list -> sl_state -> sym_expr list **)

let sl_gather_keys d s =
  flat_map (fun b -> app (bfind b s.sl_syn) (bfind b s.sl_deps)) d

(** val sl_gather_deps : base_id0 list -> sl_state -> sym_expr list **)

let sl_gather_deps d s =
  flat_map (fun b -> bfind b s.sl_deps) d

(** val sl_gather_syn : base_id0 list -> sl_state -> sym_expr list **)

let sl_gather_syn d s =
  flat_map (fun b -> bfind b s.sl_syn) d

(** val sl_remove_bases_hc :
    sl_hc_hooks -> base_id0 list -> sl_state -> sl_state **)

let sl_remove_bases_hc h d s =
  sl_remove_keys_hc h (sl_gather_keys d s) s

(** val sl_remove_bases : base_id0 list -> sl_state -> sl_state **)

let sl_remove_bases d s =
  sl_remove_bases_hc sl_hc_default d s

(** val sl_remove_by_deps_hc :
    sl_hc_hooks -> base_id0 list -> sl_state -> sl_state **)

let sl_remove_by_deps_hc h d s =
  sl_remove_keys_hc h (sl_gather_deps d s) s

(** val sl_remove_by_deps : base_id0 list -> sl_state -> sl_state **)

let sl_remove_by_deps d s =
  sl_remove_by_deps_hc sl_hc_default d s

(** val sl_remove_by_syn_hc :
    sl_hc_hooks -> base_id0 list -> sl_state -> sl_state **)

let sl_remove_by_syn_hc h d s =
  sl_remove_keys_hc h (sl_gather_syn d s) s

(** val sl_remove_by_syn : base_id0 list -> sl_state -> sl_state **)

let sl_remove_by_syn d s =
  sl_remove_by_syn_hc sl_hc_default d s

(** val sl_prune_hc :
    sl_hc_hooks -> (sym_expr -> bool) -> sl_state -> sl_state **)

let sl_prune_hc h keep s =
  sl_remove_keys_hc h
    (filter (fun k -> negb (keep k)) (map fst (kto_list s.sl_values))) s

(** val sl_prune : (sym_expr -> bool) -> sl_state -> sl_state **)

let sl_prune keep s =
  sl_prune_hc sl_hc_default keep s

(** val aval_combine_opt :
    (cval -> cval -> cval) -> sym_expr -> cval -> cval -> cval option **)

let aval_combine_opt fv _ v1 v2 =
  match fv v1 v2 with
  | CVTop (_, _) -> None
  | CVMap m -> Some (CVMap m)

(** val zone_combine_opt : sym_expr -> zone -> zone -> zone option **)

let zone_combine_opt _ z1 z2 =
  match z_join z1 z2 with
  | ZTop (_, _) -> None
  | ZMap m -> Some (ZMap m)

(** val sl_combine_hc :
    sl_hc_hooks -> (cval -> cval -> cval) -> sl_state -> sl_state -> sl_state **)

let sl_combine_hc h fv s1 s2 =
  { sl_values =
    (pt_inter_hc h.slhc_intern_val h.slhc_fast_eq_val h.slhc_val_eq_val
      (fun _ -> bkt_inter_opt aval_eqb (aval_combine_opt fv)) s1.sl_values
      s2.sl_values);
    sl_zones =
    (pt_inter_hc h.slhc_intern_zone h.slhc_fast_eq_zone h.slhc_val_eq_zone
      (fun _ -> bkt_inter_opt zone_eqb zone_combine_opt) s1.sl_zones
      s2.sl_zones);
    sl_deps =
    (pt_join_hc h.slhc_intern_bmap h.slhc_fast_eq_bmap h.slhc_val_eq_bmap
      (fun _ -> klist_union) s1.sl_deps s2.sl_deps);
    sl_syn =
    (pt_join_hc h.slhc_intern_bmap h.slhc_fast_eq_bmap h.slhc_val_eq_bmap
      (fun _ -> klist_union) s1.sl_syn s2.sl_syn) }

(** val sl_join_hc :
    sl_hc_hooks -> Zarith_shim.z -> sl_state -> sl_state -> sl_state **)

let sl_join_hc h sc s1 s2 =
  sl_combine_hc h (cv_join sc) s1 s2

(** val sl_join : Zarith_shim.z -> sl_state -> sl_state -> sl_state **)

let sl_join sc s1 s2 =
  sl_join_hc sl_hc_default sc s1 s2

(** val sl_widen_hc :
    sl_hc_hooks -> Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state
    -> sl_state **)

let sl_widen_hc h sc hints s1 s2 =
  sl_combine_hc h (cv_widen sc hints) s1 s2

(** val sl_widen :
    Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state **)

let sl_widen sc hints s1 s2 =
  sl_widen_hc sl_hc_default sc hints s1 s2

(** val sl_narrow : sl_state -> sl_state -> sl_state **)

let sl_narrow s1 _ =
  s1

(** val sl_is_included_hc : sl_hc_hooks -> sl_state -> sl_state -> bool **)

let sl_is_included_hc h s1 s2 =
  (&&)
    (pt_is_included h.slhc_fast_eq_val h.slhc_val_eq_val
      (bkt_included aval_eqb cv_is_included) s2.sl_values s1.sl_values)
    (pt_is_included h.slhc_fast_eq_zone h.slhc_val_eq_zone
      (bkt_included zone_eqb z_is_included) s2.sl_zones s1.sl_zones)

(** val sl_is_included : sl_state -> sl_state -> bool **)

let sl_is_included s1 s2 =
  sl_is_included_hc sl_hc_default s1 s2

(** val is_comparison : binop -> bool **)

let is_comparison = function
| BEq -> true
| BNe -> true
| BLt -> true
| BLe -> true
| BGt -> true
| BGe -> true
| _ -> false

(** val has_imprecise_lvalue : (sym_expr -> bool) -> sym_expr -> bool **)

let rec has_imprecise_lvalue imprecise_val = function
| ELVar (vid, ty, vol) -> imprecise_val (ELVar (vid, ty, vol))
| ELMem (ptr, ty, vol) -> imprecise_val (ELMem (ptr, ty, vol))
| EUnOp (_, e1, _) -> has_imprecise_lvalue imprecise_val e1
| EBinOp (op, e1, e2, _) ->
  (&&) (negb (is_comparison op))
    ((||) (has_imprecise_lvalue imprecise_val e1)
      (has_imprecise_lvalue imprecise_val e2))
| ECast (_, e1) -> has_imprecise_lvalue imprecise_val e1
| _ -> false

(** val interesting_exp :
    (sym_expr -> bool) -> (sym_expr -> bool) -> sym_expr -> bool **)

let interesting_exp imprecise_loc imprecise_val = function
| ELVar (vid, ty, vol) -> imprecise_loc (ELVar (vid, ty, vol))
| ELMem (ptr, ty, vol) -> imprecise_loc (ELMem (ptr, ty, vol))
| EBinOp (op, e1, e2, _) ->
  (&&)
    ((&&) (negb (is_comparison op)) (has_imprecise_lvalue imprecise_val e1))
    (has_imprecise_lvalue imprecise_val e2)
| _ -> false

type val_entry = { ve_key : sym_expr; ve_val : cval; ve_zone : zone }

(** val sl_update_one : val_entry -> sl_state -> sl_state **)

let sl_update_one e s =
  sl_add_key e.ve_key e.ve_val e.ve_zone (sl_remove_key e.ve_key s)

(** val sl_update : val_entry list -> sl_state -> sl_state **)

let rec sl_update ents s =
  match ents with
  | [] -> s
  | e :: r -> sl_update r (sl_update_one e s)

(** val sl_assume : val_entry list -> sl_state -> sl_state **)

let sl_assume =
  sl_update

(** val sl_extract : sym_expr -> sl_state -> cval option **)

let sl_extract =
  sl_find

(** val sl_store_value :
    sym_expr -> zone -> zone -> cval -> bool -> sl_state -> sl_state **)

let sl_store_value lv z_lv z_ind v exact s =
  let s1 = sl_kill z_lv s in
  if exact
  then s1
  else if negb (is_lval lv)
       then s1
       else if z_intersects z_lv z_ind
            then s1
            else sl_add_key lv v (z_join z_lv z_ind) s1

(** val sl_store_indeterminate : zone -> sl_state -> sl_state **)

let sl_store_indeterminate =
  sl_kill

(** val sl_assign :
    val_entry list -> sym_expr -> zone -> zone -> cval option -> bool -> bool
    -> bool -> sl_state -> sl_state **)

let sl_assign ents lv z_lv z_ind ov exact volatile scalar s =
  let s0 = sl_update ents s in
  if (||) volatile (negb scalar)
  then sl_store_indeterminate z_lv s0
  else (match ov with
        | Some v -> sl_store_value lv z_lv z_ind v exact s0
        | None -> sl_store_indeterminate z_lv s0)

(** val sl_logic_assign : zone -> sl_state -> sl_state **)

let sl_logic_assign =
  sl_kill

(** val sl_enter_scope : base_id0 list -> sl_state -> sl_state **)

let sl_enter_scope =
  sl_remove_bases

(** val sl_leave_scope : base_id0 list -> sl_state -> sl_state **)

let sl_leave_scope =
  sl_remove_bases

(** val sl_leave_scope_upstream : base_id0 list -> sl_state -> sl_state **)

let sl_leave_scope_upstream =
  sl_remove_by_syn

(** val sl_free : base_id0 list -> sl_state -> sl_state **)

let sl_free =
  sl_remove_bases

(** val sl_free_upstream : base_id0 list -> sl_state -> sl_state **)

let sl_free_upstream _ s =
  s

(** val sl_overwrite : base_id0 list -> sl_state -> sl_state **)

let sl_overwrite =
  sl_remove_by_deps

(** val sl_start_call :
    val_entry list -> base_id0 list option -> sl_state -> sl_state **)

let sl_start_call ents rec_bases s =
  let s0 = sl_update ents s in
  (match rec_bases with
   | Some d -> sl_remove_bases d s0
   | None -> s0)

(** val sl_start_call_upstream :
    val_entry list -> base_id0 list option -> sl_state -> sl_state **)

let sl_start_call_upstream ents rec_bases s =
  let s0 = sl_update ents s in
  (match rec_bases with
   | Some d -> sl_remove_by_syn d s0
   | None -> s0)

(** val sl_finalize_call : base_id0 list option -> sl_state -> sl_state **)

let sl_finalize_call rec_bases post =
  match rec_bases with
  | Some d -> sl_remove_bases d post
  | None -> post

(** val sl_finalize_call_upstream :
    base_id0 list option -> sl_state -> sl_state **)

let sl_finalize_call_upstream _ post =
  post

(** val sl_filter_hc :
    sl_hc_hooks -> base_id0 list -> sl_state -> sl_state **)

let sl_filter_hc h b s =
  let keys = sl_gather_keys b s in
  { sl_values =
  (kfilter_hc h.slhc_intern_val (fun k -> kmem k keys) s.sl_values);
  sl_zones =
  (kfilter_hc h.slhc_intern_zone (fun k -> kmem k keys) s.sl_zones); sl_deps =
  bempty; sl_syn = bempty }

(** val sl_filter : base_id0 list -> sl_state -> sl_state **)

let sl_filter b s =
  sl_filter_hc sl_hc_default b s

(** val sl_rebuild_list_hc :
    sl_hc_hooks -> sl_state -> (sym_expr * cval) list -> sl_state **)

let rec sl_rebuild_list_hc h s = function
| [] -> sl_top
| e :: r ->
  let acc = sl_rebuild_list_hc h s r in
  (match kfind (fst e) s.sl_values with
   | Some v ->
     (match kfind (fst e) s.sl_zones with
      | Some z0 -> sl_add_key_hc h (fst e) v z0 acc
      | None -> acc)
   | None -> acc)

(** val sl_rebuild_hc : sl_hc_hooks -> sl_state -> sl_state **)

let sl_rebuild_hc h s =
  sl_rebuild_list_hc h s (kto_list s.sl_values)

(** val sl_rebuild : sl_state -> sl_state **)

let sl_rebuild s =
  sl_rebuild_hc sl_hc_default s

(** val base_mem : base_id0 -> base_id0 list -> bool **)

let base_mem b b0 =
  existsb (Zarith_shim.z_eqb b) b0

(** val zone_within : base_id0 list -> zone -> bool **)

let zone_within b z0 =
  (&&) (is_zmap z0) (forallb (fun b0 -> base_mem b0 b) (zone_base_list z0))

(** val aval_within : base_id0 list -> cval -> bool **)

let aval_within b v =
  (&&) (is_cvmap v) (forallb (fun b0 -> base_mem b0 b) (aval_base_list v))

(** val sl_reuse_list_hc :
    sl_hc_hooks -> base_id0 list -> sl_state -> (sym_expr * cval) list ->
    sl_state -> sl_state **)

let rec sl_reuse_list_hc h b prev l acc =
  match l with
  | [] -> acc
  | e :: r ->
    let acc' = sl_reuse_list_hc h b prev r acc in
    (match kfind (fst e) prev.sl_values with
     | Some v ->
       (match kfind (fst e) prev.sl_zones with
        | Some z0 ->
          if (&&) (zone_within b z0) (aval_within b v)
          then sl_add_key_hc h (fst e) v z0 (sl_remove_key_hc h (fst e) acc')
          else acc'
        | None -> acc')
     | None -> acc')

(** val sl_reuse_hc :
    sl_hc_hooks -> base_id0 list -> sl_state -> sl_state -> sl_state **)

let sl_reuse_hc h b current_input previous_output =
  sl_reuse_list_hc h b previous_output (kto_list previous_output.sl_values)
    (sl_remove_bases_hc h b current_input)

(** val sl_reuse : base_id0 list -> sl_state -> sl_state -> sl_state **)

let sl_reuse b current_input previous_output =
  sl_reuse_hc sl_hc_default b current_input previous_output

(** val sl_diff_upstream : base_id0 list -> sl_state -> sl_state **)

let sl_diff_upstream b s =
  let keys = sl_gather_keys b s in
  { sl_values = (kfilter (fun k -> negb (kmem k keys)) s.sl_values);
  sl_zones = (kfilter (fun k -> negb (kmem k keys)) s.sl_zones); sl_deps =
  (pt_filter (fun b0 _ -> negb (base_mem b0 b)) s.sl_deps); sl_syn =
  (pt_filter (fun b0 _ -> negb (base_mem b0 b)) s.sl_syn) }

(** val kmap_merge : 'a1 kmap -> 'a1 kmap -> 'a1 kmap **)

let kmap_merge into t =
  fold_right (fun e acc -> kadd (fst e) (snd e) acc) into (kto_list t)

(** val sl_merge_upstream : sl_state -> sl_state -> sl_state option **)

let sl_merge_upstream into t =
  if existsb (fun e ->
       match kfind (fst e) into.sl_values with
       | Some _ -> true
       | None -> false) (kto_list t.sl_values)
  then None
  else Some { sl_values = (kmap_merge into.sl_values t.sl_values); sl_zones =
         (kmap_merge into.sl_zones t.sl_zones); sl_deps =
         (pt_join (fun _ _ -> false) (fun _ _ -> false) (fun _ -> klist_union)
           into.sl_deps t.sl_deps);
         sl_syn =
         (pt_join (fun _ _ -> false) (fun _ _ -> false) (fun _ -> klist_union)
           into.sl_syn t.sl_syn) }

(** val sl_reuse_upstream :
    base_id0 list -> sl_state -> sl_state -> sl_state option **)

let sl_reuse_upstream b current_input previous_output =
  sl_merge_upstream (sl_diff_upstream b current_input)
    (sl_rebuild previous_output)

(** val sl_widen_upstream :
    Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state **)

let sl_widen_upstream sc hints s1 s2 =
  { sl_values =
    (fold_right (fun e acc ->
      match kfind (fst e) s1.sl_values with
      | Some v1 ->
        (match kfind (fst e) s2.sl_values with
         | Some v2 -> kadd (fst e) (cv_widen sc hints v1 v2) acc
         | None -> acc)
      | None -> acc) kempty (kto_list s1.sl_values));
    sl_zones = s2.sl_zones; sl_deps = s2.sl_deps; sl_syn = s2.sl_syn }

(** val sl_update_one_hc :
    sl_hc_hooks -> val_entry -> sl_state -> sl_state **)

let sl_update_one_hc h e s =
  sl_add_key_hc h e.ve_key e.ve_val e.ve_zone (sl_remove_key_hc h e.ve_key s)

(** val sl_update_hc :
    sl_hc_hooks -> val_entry list -> sl_state -> sl_state **)

let rec sl_update_hc h ents s =
  match ents with
  | [] -> s
  | e :: r -> sl_update_hc h r (sl_update_one_hc h e s)

(** val sl_assume_hc :
    sl_hc_hooks -> val_entry list -> sl_state -> sl_state **)

let sl_assume_hc =
  sl_update_hc

(** val sl_store_value_hc :
    sl_hc_hooks -> sym_expr -> zone -> zone -> cval -> bool -> sl_state ->
    sl_state **)

let sl_store_value_hc h lv z_lv z_ind v exact s =
  let s1 = sl_kill_hc h z_lv s in
  if exact
  then s1
  else if negb (is_lval lv)
       then s1
       else if z_intersects z_lv z_ind
            then s1
            else sl_add_key_hc h lv v (z_join z_lv z_ind) s1

(** val sl_store_indeterminate_hc :
    sl_hc_hooks -> zone -> sl_state -> sl_state **)

let sl_store_indeterminate_hc =
  sl_kill_hc

(** val sl_assign_hc :
    sl_hc_hooks -> val_entry list -> sym_expr -> zone -> zone -> cval option
    -> bool -> bool -> bool -> sl_state -> sl_state **)

let sl_assign_hc h ents lv z_lv z_ind ov exact volatile scalar s =
  let s0 = sl_update_hc h ents s in
  if (||) volatile (negb scalar)
  then sl_store_indeterminate_hc h z_lv s0
  else (match ov with
        | Some v -> sl_store_value_hc h lv z_lv z_ind v exact s0
        | None -> sl_store_indeterminate_hc h z_lv s0)

(** val sl_assign_lval_hc :
    sl_hc_hooks -> val_entry list -> sym_expr option -> zone -> zone -> cval
    option -> bool -> bool -> bool -> sl_state -> sl_state **)

let sl_assign_lval_hc h ents olv z_lv z_ind ov exact volatile scalar s =
  match olv with
  | Some lv -> sl_assign_hc h ents lv z_lv z_ind ov exact volatile scalar s
  | None -> sl_store_indeterminate_hc h z_lv (sl_update_hc h ents s)

(** val sl_logic_assign_hc : sl_hc_hooks -> zone -> sl_state -> sl_state **)

let sl_logic_assign_hc =
  sl_kill_hc

(** val sl_enter_scope_hc :
    sl_hc_hooks -> base_id0 list -> sl_state -> sl_state **)

let sl_enter_scope_hc =
  sl_remove_bases_hc

(** val sl_leave_scope_hc :
    sl_hc_hooks -> base_id0 list -> sl_state -> sl_state **)

let sl_leave_scope_hc =
  sl_remove_bases_hc

(** val sl_free_hc : sl_hc_hooks -> base_id0 list -> sl_state -> sl_state **)

let sl_free_hc =
  sl_remove_bases_hc

(** val sl_overwrite_hc :
    sl_hc_hooks -> base_id0 list -> sl_state -> sl_state **)

let sl_overwrite_hc =
  sl_remove_by_deps_hc

(** val sl_logic_assign_dispatch_hc :
    sl_hc_hooks -> bool -> base_id0 list option -> zone -> sl_state ->
    sl_state **)

let sl_logic_assign_dispatch_hc h is_free free_bases z0 s =
  if is_free
  then (match free_bases with
        | Some bs -> sl_free_hc h bs s
        | None -> sl_top)
  else sl_logic_assign_hc h z0 s

(** val sl_start_call_hc :
    sl_hc_hooks -> val_entry list -> base_id0 list option -> sl_state ->
    sl_state **)

let sl_start_call_hc h ents rec_bases s =
  let s0 = sl_update_hc h ents s in
  (match rec_bases with
   | Some d -> sl_remove_bases_hc h d s0
   | None -> s0)

(** val sl_finalize_call_hc :
    sl_hc_hooks -> base_id0 list option -> sl_state -> sl_state **)

let sl_finalize_call_hc h rec_bases post =
  match rec_bases with
  | Some d -> sl_remove_bases_hc h d post
  | None -> post

type sl_raw_typ =
| SRTInt of Zarith_shim.z * bool * bool
| SRTFloat of bool
| SRTPtr of Zarith_shim.z option
| SRTOther

type sl_raw_unop =
| SRUNeg
| SRUBNot
| SRULNot

type sl_raw_binop =
| SRBPlusA
| SRBMinusA
| SRBMult
| SRBDiv
| SRBMod
| SRBBAnd
| SRBBOr
| SRBBXor
| SRBLt
| SRBGt
| SRBLe
| SRBGe
| SRBEq
| SRBNe
| SRBPlusPI of Zarith_shim.z option
| SRBMinusPI of Zarith_shim.z option
| SRBOther

type sl_cexp =
| SCEConstInt of Zarith_shim.z * Zarith_shim.z * bool
| SCEConstFloat of Zarith_shim.z * bool * bool
| SCELval of Zarith_shim.z * sl_clval
| SCEUnOp of sl_raw_unop * sl_cexp * sl_raw_typ
| SCEBinOp of sl_raw_binop * sl_cexp * sl_cexp * sl_raw_typ
| SCECast of sl_raw_typ * sl_cexp
| SCEAddrOf of sl_clval
| SCEOther
and sl_clval =
| SCLVar of base_id0 * sl_raw_typ * bool * sl_coffset
| SCLMem of sl_cexp * bool * sl_raw_typ * bool * sl_coffset
and sl_coffset =
| SCONoOffset
| SCOField of bool * Zarith_shim.z option * sl_coffset
| SCOIndex of sl_cexp * Zarith_shim.z option * sl_coffset

(** val sl_i64 : scalar_ty **)

let sl_i64 =
  TyInt ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))), true)

(** val sl_zconst : Zarith_shim.z -> sym_expr **)

let sl_zconst n0 =
  EConstInt (n0, (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))), true)

(** val sl_scale : sym_expr -> Zarith_shim.z -> sym_expr **)

let sl_scale s n0 =
  EBinOp (BMul, (ECast (sl_i64, s)), (sl_zconst n0), sl_i64)

(** val is_int_scalar_ty : scalar_ty -> bool **)

let is_int_scalar_ty = function
| TyInt (_, _) -> true
| _ -> false

(** val is_ptr_scalar_ty : scalar_ty -> bool **)

let is_ptr_scalar_ty = function
| TyPtr -> true
| _ -> false

(** val sl_raw_typ_is_bool : sl_raw_typ -> bool **)

let sl_raw_typ_is_bool = function
| SRTInt (_, _, is_bool) -> is_bool
| _ -> false

(** val lower_raw_typ : sl_raw_typ -> scalar_ty option **)

let lower_raw_typ = function
| SRTInt (bits, signed, is_bool) ->
  Some
    (if is_bool
     then TyInt (Zarith_shim.z_one, false)
     else TyInt (bits, signed))
| SRTFloat d -> Some (TyFloat d)
| SRTPtr _ -> Some TyPtr
| SRTOther -> None

(** val lower_raw_unop : sl_raw_unop -> unop **)

let lower_raw_unop = function
| SRUNeg -> UNeg
| SRUBNot -> UBitNot
| SRULNot -> ULNot

(** val lower_arith_binop : sl_raw_binop -> binop option **)

let lower_arith_binop = function
| SRBPlusA -> Some BAdd
| SRBMinusA -> Some BSub
| SRBMult -> Some BMul
| SRBDiv -> Some BDiv
| SRBMod -> Some BMod
| SRBBAnd -> Some BBitAnd
| SRBBOr -> Some BBitOr
| SRBBXor -> Some BBitXor
| SRBLt -> Some BLt
| SRBGt -> Some BGt
| SRBLe -> Some BLe
| SRBGe -> Some BGe
| SRBEq -> Some BEq
| SRBNe -> Some BNe
| _ -> None

(** val lower_cexp_tagged :
    sl_cexp -> (sym_expr * (sym_expr * Zarith_shim.z) list) option **)

let rec lower_cexp_tagged = function
| SCEConstInt (v, bits, signed) -> Some ((EConstInt (v, bits, signed)), [])
| SCEConstFloat (bits, is_double, exact) ->
  if (||) is_double exact
  then Some ((EConstFloat (bits, is_double)), [])
  else None
| SCELval (tag0, lv) ->
  (match lower_clval_tagged lv with
   | Some p -> let (s, recs) = p in Some (s, ((s, tag0) :: recs))
   | None -> None)
| SCEUnOp (op, e1, t) ->
  (match lower_raw_typ t with
   | Some ty ->
     (match lower_cexp_tagged e1 with
      | Some p ->
        let (s1, r1) = p in
        if (&&) ((&&) (is_int_scalar_ty ty) (is_int_scalar_ty (expr_ty s1)))
             (negb (sl_raw_typ_is_bool t))
        then Some ((EUnOp ((lower_raw_unop op), s1, ty)), r1)
        else None
      | None -> None)
   | None -> None)
| SCEBinOp (op, e1, e2, t) ->
  (match op with
   | SRBPlusPI elt_bytes ->
     (match elt_bytes with
      | Some sz ->
        (match lower_cexp_tagged e1 with
         | Some p ->
           let (s1, r1) = p in
           (match lower_cexp_tagged e2 with
            | Some p0 ->
              let (s2, r2) = p0 in
              if (&&) (is_ptr_scalar_ty (expr_ty s1))
                   (is_int_scalar_ty (expr_ty s2))
              then Some ((EBinOp (BAdd, s1, (sl_scale s2 sz), TyPtr)),
                     (app r1 r2))
              else None
            | None -> None)
         | None -> None)
      | None ->
        (match lower_arith_binop op with
         | Some bop ->
           (match lower_raw_typ t with
            | Some ty ->
              (match lower_cexp_tagged e1 with
               | Some p ->
                 let (s1, r1) = p in
                 (match lower_cexp_tagged e2 with
                  | Some p0 ->
                    let (s2, r2) = p0 in
                    if (&&)
                         ((&&)
                           ((&&) (is_int_scalar_ty ty)
                             (negb (sl_raw_typ_is_bool t)))
                           (is_int_scalar_ty (expr_ty s1)))
                         (is_int_scalar_ty (expr_ty s2))
                    then Some ((EBinOp (bop, s1, s2, ty)), (app r1 r2))
                    else None
                  | None -> None)
               | None -> None)
            | None -> None)
         | None -> None))
   | SRBMinusPI elt_bytes ->
     (match elt_bytes with
      | Some sz ->
        (match lower_cexp_tagged e1 with
         | Some p ->
           let (s1, r1) = p in
           (match lower_cexp_tagged e2 with
            | Some p0 ->
              let (s2, r2) = p0 in
              if (&&) (is_ptr_scalar_ty (expr_ty s1))
                   (is_int_scalar_ty (expr_ty s2))
              then Some ((EBinOp (BSub, s1, (sl_scale s2 sz), TyPtr)),
                     (app r1 r2))
              else None
            | None -> None)
         | None -> None)
      | None ->
        (match lower_arith_binop op with
         | Some bop ->
           (match lower_raw_typ t with
            | Some ty ->
              (match lower_cexp_tagged e1 with
               | Some p ->
                 let (s1, r1) = p in
                 (match lower_cexp_tagged e2 with
                  | Some p0 ->
                    let (s2, r2) = p0 in
                    if (&&)
                         ((&&)
                           ((&&) (is_int_scalar_ty ty)
                             (negb (sl_raw_typ_is_bool t)))
                           (is_int_scalar_ty (expr_ty s1)))
                         (is_int_scalar_ty (expr_ty s2))
                    then Some ((EBinOp (bop, s1, s2, ty)), (app r1 r2))
                    else None
                  | None -> None)
               | None -> None)
            | None -> None)
         | None -> None))
   | _ ->
     (match lower_arith_binop op with
      | Some bop ->
        (match lower_raw_typ t with
         | Some ty ->
           (match lower_cexp_tagged e1 with
            | Some p ->
              let (s1, r1) = p in
              (match lower_cexp_tagged e2 with
               | Some p0 ->
                 let (s2, r2) = p0 in
                 if (&&)
                      ((&&)
                        ((&&) (is_int_scalar_ty ty)
                          (negb (sl_raw_typ_is_bool t)))
                        (is_int_scalar_ty (expr_ty s1)))
                      (is_int_scalar_ty (expr_ty s2))
                 then Some ((EBinOp (bop, s1, s2, ty)), (app r1 r2))
                 else None
               | None -> None)
            | None -> None)
         | None -> None)
      | None -> None))
| SCECast (t, e1) ->
  (match lower_raw_typ t with
   | Some ty ->
     (match lower_cexp_tagged e1 with
      | Some p ->
        let (s1, r1) = p in
        (match ty with
         | TyInt (_, _) ->
           (match expr_ty s1 with
            | TyInt (_, _) ->
              if negb (sl_raw_typ_is_bool t)
              then Some ((ECast (ty, s1)), r1)
              else None
            | _ -> None)
         | TyFloat d1 ->
           (match expr_ty s1 with
            | TyFloat d2 ->
              if eqb d1 d2 then Some ((ECast (ty, s1)), r1) else None
            | _ -> None)
         | TyPtr ->
           (match expr_ty s1 with
            | TyPtr -> Some ((ECast (ty, s1)), r1)
            | _ -> None))
      | None -> None)
   | None -> None)
| SCEAddrOf lv -> lower_caddr_tagged lv
| SCEOther -> None

(** val lower_caddr_tagged :
    sl_clval -> (sym_expr * (sym_expr * Zarith_shim.z) list) option **)

and lower_caddr_tagged = function
| SCLVar (bid, _, _, off) ->
  lower_coffset_tagged (EAddrOf (ELVar (bid, TyPtr, false))) [] off
| SCLMem (ptr, ptr_is_ptr, _, _, off) ->
  if ptr_is_ptr
  then (match lower_cexp_tagged ptr with
        | Some p ->
          let (sp, rp) = p in
          if is_ptr_scalar_ty (expr_ty sp)
          then lower_coffset_tagged sp rp off
          else None
        | None -> None)
  else None

(** val lower_coffset_tagged :
    sym_expr -> (sym_expr * Zarith_shim.z) list -> sl_coffset ->
    (sym_expr * (sym_expr * Zarith_shim.z) list) option **)

and lower_coffset_tagged base recs = function
| SCONoOffset -> Some (base, recs)
| SCOField (is_bf, obits, rest) ->
  if is_bf
  then None
  else (match obits with
        | Some bits ->
          if Zarith_shim.z_eqb
               (Zarith_shim.z_fmod bits (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p Zarith_shim.z_one))))
               Zarith_shim.z_zero
          then lower_coffset_tagged (EBinOp (BAdd, base,
                 (sl_zconst
                   (Zarith_shim.z_fdiv bits (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))),
                 TyPtr)) recs rest
          else None
        | None -> None)
| SCOIndex (idx, osz, rest) ->
  (match osz with
   | Some sz ->
     (match lower_cexp_tagged idx with
      | Some p ->
        let (si, ri) = p in
        if is_int_scalar_ty (expr_ty si)
        then lower_coffset_tagged (EBinOp (BAdd, base, (sl_scale si sz),
               TyPtr)) (app recs ri) rest
        else None
      | None -> None)
   | None -> None)

(** val lower_clval_tagged :
    sl_clval -> (sym_expr * (sym_expr * Zarith_shim.z) list) option **)

and lower_clval_tagged = function
| SCLVar (bid, t, vol, off) ->
  (match off with
   | SCONoOffset ->
     (match lower_raw_typ t with
      | Some ty -> Some ((ELVar (bid, ty, vol)), [])
      | None -> None)
   | _ ->
     (match lower_raw_typ t with
      | Some ty ->
        (match lower_coffset_tagged (EAddrOf (ELVar (bid, TyPtr, false))) []
                 off with
         | Some p -> let (a, recs) = p in Some ((ELMem (a, ty, vol)), recs)
         | None -> None)
      | None -> None))
| SCLMem (ptr, ptr_ok, t, vol, off) ->
  if ptr_ok
  then (match lower_raw_typ t with
        | Some ty ->
          (match lower_cexp_tagged ptr with
           | Some p ->
             let (sp, rp) = p in
             if is_ptr_scalar_ty (expr_ty sp)
             then (match lower_coffset_tagged sp rp off with
                   | Some p0 ->
                     let (a, recs) = p0 in Some ((ELMem (a, ty, vol)), recs)
                   | None -> None)
             else None
           | None -> None)
        | None -> None)
  else None

(** val lower_cexp : sl_cexp -> sym_expr option **)

let lower_cexp e =
  option_map fst (lower_cexp_tagged e)

(** val lower_clval : sl_clval -> sym_expr option **)

let lower_clval lv =
  option_map fst (lower_clval_tagged lv)

(** val byte_of_bit : Zarith_shim.z -> Zarith_shim.z **)

let byte_of_bit b =
  Zarith_shim.z_fdiv b (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))

(** val zone_of_bit_entry :
    base_id0 -> (Zarith_shim.z * Zarith_shim.z) list option -> zone **)

let zone_of_bit_entry b oranges =
  if Zarith_shim.z_ltb b Zarith_shim.z_zero
  then z_bottom
  else (match oranges with
        | Some rs ->
          fold_left (fun acc p ->
            let lo = byte_of_bit (fst p) in
            let hi = byte_of_bit (snd p) in
            if Zarith_shim.z_leb lo hi
            then z_join acc (z_inject b (IItvList ((lo, hi) :: [])))
            else acc) rs z_bottom
        | None -> z_inject b IItvTop)

(** val zone_of_bit_entries :
    (base_id0 * (Zarith_shim.z * Zarith_shim.z) list option) list -> zone **)

let zone_of_bit_entries entries =
  fold_left (fun acc e -> z_join acc (zone_of_bit_entry (fst e) (snd e)))
    entries z_bottom

(** val cmp_list : ('a1 -> 'a1 -> int) -> 'a1 list -> 'a1 list -> int **)

let rec cmp_list f l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> 0
           | _ :: _ -> (-1))
  | a :: r1 ->
    (match l2 with
     | [] -> 1
     | b :: r2 -> lex_cmp (f a b) (cmp_list f r1 r2))

(** val cmp_opt : ('a1 -> 'a1 -> int) -> 'a1 option -> 'a1 option -> int **)

let cmp_opt f o1 o2 =
  match o1 with
  | Some x -> (match o2 with
               | Some y -> f x y
               | None -> 1)
  | None -> (match o2 with
             | Some _ -> (-1)
             | None -> 0)

(** val cmp_pair :
    ('a1 -> 'a1 -> int) -> ('a2 -> 'a2 -> int) -> ('a1 * 'a2) -> ('a1 * 'a2)
    -> int **)

let cmp_pair f g p1 p2 =
  lex_cmp (f (fst p1) (fst p2)) (g (snd p1) (snd p2))

(** val fval_cmp : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> int **)

let fval_cmp prec emax f1 f2 =
  match f1 with
  | FNaN -> (match f2 with
             | FNaN -> 0
             | FItv (_, _, _) -> (-1))
  | FItv (lo1, hi1, n1) ->
    (match f2 with
     | FNaN -> 1
     | FItv (lo2, hi2, n2) ->
       lex_cmp ((fun _ _ -> Float_shim.f_total_compare) prec emax lo1 lo2)
         (lex_cmp ((fun _ _ -> Float_shim.f_total_compare) prec emax hi1 hi2)
           (bool_cmp n1 n2)))

(** val ival_tag : ival -> Zarith_shim.z **)

let ival_tag = function
| ISet _ -> Zarith_shim.z_zero
| IFloat32 _ -> Zarith_shim.z_one
| IFloat64 _ -> (Zarith_shim.z_2p Zarith_shim.z_one)
| ITop _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one)

(** val ival_cmp : ival -> ival -> int **)

let ival_cmp v1 v2 =
  match v1 with
  | ISet l1 ->
    (match v2 with
     | ISet l2 -> cmp_list Zarith_shim.z_compare l1 l2
     | _ -> Zarith_shim.z_compare (ival_tag v1) (ival_tag v2))
  | IFloat32 f1 ->
    (match v2 with
     | IFloat32 f2 ->
       fval_cmp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))) f1 f2
     | _ -> Zarith_shim.z_compare (ival_tag v1) (ival_tag v2))
  | IFloat64 f1 ->
    (match v2 with
     | IFloat64 f2 ->
       fval_cmp (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) f1 f2
     | _ -> Zarith_shim.z_compare (ival_tag v1) (ival_tag v2))
  | ITop i1 ->
    (match v2 with
     | ITop i2 ->
       lex_cmp (cmp_opt Zarith_shim.z_compare i1.min i2.min)
         (lex_cmp (cmp_opt Zarith_shim.z_compare i1.max i2.max)
           (lex_cmp (Zarith_shim.z_compare i1.rem i2.rem)
             (Zarith_shim.z_compare i1.modu i2.modu)))
     | _ -> Zarith_shim.z_compare (ival_tag v1) (ival_tag v2))

(** val base_set_cmp : base_set -> base_set -> int **)

let base_set_cmp b1 b2 =
  match b1 with
  | BSTop -> (match b2 with
              | BSTop -> 0
              | BSFin _ -> (-1))
  | BSFin l1 ->
    (match b2 with
     | BSTop -> 1
     | BSFin l2 -> cmp_list Zarith_shim.z_compare l1 l2)

(** val aval_cmp : cval -> cval -> int **)

let aval_cmp v1 v2 =
  match v1 with
  | CVTop (s1, o1) ->
    (match v2 with
     | CVTop (s2, o2) ->
       lex_cmp (base_set_cmp s1 s2) (Zarith_shim.z_compare o1 o2)
     | CVMap _ -> (-1))
  | CVMap m1 ->
    (match v2 with
     | CVTop (_, _) -> 1
     | CVMap m2 -> cmp_list (cmp_pair Zarith_shim.z_compare ival_cmp) m1 m2)

(** val itvs_cmp : int_intervals -> int_intervals -> int **)

let itvs_cmp i1 i2 =
  match i1 with
  | IItvBot -> (match i2 with
                | IItvBot -> 0
                | _ -> (-1))
  | IItvTop -> (match i2 with
                | IItvBot -> 1
                | IItvTop -> 0
                | IItvList _ -> (-1))
  | IItvList l1 ->
    (match i2 with
     | IItvList l2 ->
       cmp_list (cmp_pair Zarith_shim.z_compare Zarith_shim.z_compare) l1 l2
     | _ -> 1)

(** val zone_cmp : zone -> zone -> int **)

let zone_cmp z1 z2 =
  match z1 with
  | ZTop (s1, o1) ->
    (match z2 with
     | ZTop (s2, o2) ->
       lex_cmp (base_set_cmp s1 s2) (Zarith_shim.z_compare o1 o2)
     | ZMap _ -> (-1))
  | ZMap m1 ->
    (match z2 with
     | ZTop (_, _) -> 1
     | ZMap m2 -> cmp_list (cmp_pair Zarith_shim.z_compare itvs_cmp) m1 m2)

(** val sl_state_cmp : sl_state -> sl_state -> int **)

let sl_state_cmp s1 s2 =
  lex_cmp
    (cmp_list
      (cmp_pair Zarith_shim.z_compare
        (cmp_list (cmp_pair sym_expr_cmp aval_cmp)))
      (pt_to_list s1.sl_values) (pt_to_list s2.sl_values))
    (cmp_list
      (cmp_pair Zarith_shim.z_compare
        (cmp_list (cmp_pair sym_expr_cmp zone_cmp)))
      (pt_to_list s1.sl_zones) (pt_to_list s2.sl_zones))

(** val sl_state_eqb : sl_state -> sl_state -> bool **)

let sl_state_eqb s1 s2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> true)
    (fun _ -> false)
    (fun _ -> false)
    (sl_state_cmp s1 s2)

(** val sl_state_hash : sl_state -> Zarith_shim.z **)

let sl_state_hash s =
  pt_fold (fun hk b acc ->
    fold_left (fun h e -> hash_mix h (sym_expr_hash (fst e))) b
      (hash_mix acc hk))
    s.sl_values (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))))

(** val insert_sorted_kv :
    (sym_expr * 'a1) -> (sym_expr * 'a1) list -> (sym_expr * 'a1) list **)

let rec insert_sorted_kv e = function
| [] -> e :: []
| e' :: r ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> e :: (e' :: r))
     (fun _ -> e :: (e' :: r))
     (fun _ -> e' :: (insert_sorted_kv e r))
     (sym_expr_cmp (fst e) (fst e')))

(** val sl_values_sorted : sl_state -> (sym_expr * cval) list **)

let sl_values_sorted s =
  fold_left (fun acc e -> insert_sorted_kv e acc) (kto_list s.sl_values) []

(** val api_ty_int : Zarith_shim.z -> bool -> scalar_ty **)

let api_ty_int bits signed =
  TyInt (bits, signed)

(** val api_ty_float : bool -> scalar_ty **)

let api_ty_float is_double =
  TyFloat is_double

(** val api_ty_ptr : scalar_ty **)

let api_ty_ptr =
  TyPtr

(** val api_econst_int :
    Zarith_shim.z -> Zarith_shim.z -> bool -> sym_expr **)

let api_econst_int v bits signed =
  EConstInt (v, bits, signed)

(** val api_econst_float : Zarith_shim.z -> bool -> sym_expr **)

let api_econst_float bits64 is_double =
  EConstFloat (bits64, is_double)

(** val api_elvar : Zarith_shim.z -> scalar_ty -> bool -> sym_expr **)

let api_elvar vid ty vol =
  ELVar (vid, ty, vol)

(** val api_elmem : sym_expr -> scalar_ty -> bool -> sym_expr **)

let api_elmem ptr ty vol =
  ELMem (ptr, ty, vol)

(** val api_eaddrof : sym_expr -> sym_expr **)

let api_eaddrof lv =
  EAddrOf lv

(** val api_eunop : unop -> sym_expr -> scalar_ty -> sym_expr **)

let api_eunop op e ty =
  EUnOp (op, e, ty)

(** val api_ebinop :
    binop -> sym_expr -> sym_expr -> scalar_ty -> sym_expr **)

let api_ebinop op e1 e2 ty =
  EBinOp (op, e1, e2, ty)

(** val api_ecast : scalar_ty -> sym_expr -> sym_expr **)

let api_ecast ty e =
  ECast (ty, e)

(** val api_is_lval : sym_expr -> bool **)

let api_is_lval =
  is_lval

(** val api_expr_ty : sym_expr -> scalar_ty **)

let api_expr_ty =
  expr_ty

(** val api_expr_is_volatile : sym_expr -> bool **)

let api_expr_is_volatile =
  expr_is_volatile

(** val api_sym_expr_cmp : sym_expr -> sym_expr -> int **)

let api_sym_expr_cmp =
  sym_expr_cmp

(** val api_sym_expr_eqb : sym_expr -> sym_expr -> bool **)

let api_sym_expr_eqb =
  sym_expr_eqb

(** val api_sym_expr_hash : sym_expr -> Zarith_shim.z **)

let api_sym_expr_hash =
  sym_expr_hash

(** val api_key_vars : sym_expr -> Zarith_shim.z list **)

let api_key_vars =
  key_vars

(** val api_conc_int : Zarith_shim.z -> cval_conc **)

let api_conc_int z0 =
  CCInt z0

(** val api_conc_ptr : Zarith_shim.z -> Zarith_shim.z -> cval_conc **)

let api_conc_ptr b ofs =
  CCPtr (b, ofs)

(** val api_conc_float : Zarith_shim.z -> bool -> cval_conc **)

let api_conc_float =
  float_of_bits

(** val api_conc_view :
    cval_conc -> Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) **)

let api_conc_view = function
| CCInt z0 -> (Zarith_shim.z_zero, (z0, Zarith_shim.z_zero))
| CCFloat32 f ->
  (Zarith_shim.z_one,
    (((fun f -> let b = Int32.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int32.logand (Int32.shift_right_logical b i) 1l in go (i - 1) (if bit = 0l then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 31 Zarith_shim.z_zero)
       f),
    Zarith_shim.z_zero))
| CCFloat64 f ->
  ((Zarith_shim.z_2p Zarith_shim.z_one),
    (((fun f -> let b = Int64.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int64.logand (Int64.shift_right_logical b i) 1L in go (i - 1) (if bit = 0L then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 63 Zarith_shim.z_zero)
       f),
    Zarith_shim.z_zero))
| CCPtr (b, o) -> ((Zarith_shim.z_2p1 Zarith_shim.z_one), (b, o))
| CCGarbled _ ->
  ((Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)),
    (Zarith_shim.z_zero, Zarith_shim.z_zero))

(** val api_wrap_int :
    Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z **)

let api_wrap_int =
  wrap_int

(** val api_eval_unop : unop -> cval_conc -> scalar_ty -> cval_conc option **)

let api_eval_unop =
  eval_unop

(** val api_eval_binop :
    binop -> cval_conc -> cval_conc -> scalar_ty -> cval_conc option **)

let api_eval_binop =
  eval_binop

(** val api_eval_cast : scalar_ty -> cval_conc -> cval_conc option **)

let api_eval_cast =
  eval_cast

(** val api_conc_eq : cval_conc -> cval_conc -> bool option **)

let api_conc_eq =
  conc_eq

(** val mem_lookup :
    Zarith_shim.z -> Zarith_shim.z ->
    ((Zarith_shim.z * Zarith_shim.z) * cval_conc) list -> cval_conc option **)

let rec mem_lookup b p = function
| [] -> None
| p0 :: r ->
  let (p1, c) = p0 in
  let (b', p') = p1 in
  if (&&) (Zarith_shim.z_eqb b b') (Zarith_shim.z_eqb p p')
  then Some c
  else mem_lookup b p r

(** val api_mem_make :
    ((Zarith_shim.z * Zarith_shim.z) * cval_conc) list -> Zarith_shim.z list
    -> cmem **)

let api_mem_make cells dead =
  { cm_cell = (fun b p -> mem_lookup b p cells); cm_live = (fun b ->
    negb (existsb (Zarith_shim.z_eqb b) dead)) }

(** val api_mem_write :
    cmem -> Zarith_shim.z -> Zarith_shim.z -> cval_conc -> cmem **)

let api_mem_write =
  cm_write

(** val api_mem_kill : Zarith_shim.z list -> cmem -> cmem **)

let api_mem_kill =
  cm_kill

(** val api_mem_cell :
    cmem -> Zarith_shim.z -> Zarith_shim.z -> cval_conc option **)

let api_mem_cell =
  cell

(** val api_raw_eval : cmem -> sym_expr -> cval_conc option **)

let api_raw_eval =
  raw_eval

(** val api_eval_addr :
    cmem -> sym_expr -> (Zarith_shim.z * Zarith_shim.z) option **)

let api_eval_addr =
  eval_addr

(** val api_aval_int : Zarith_shim.z -> cval **)

let api_aval_int =
  cv_inject_int

(** val api_aval_ints : Zarith_shim.z list -> cval **)

let api_aval_ints zs =
  CVMap ((Zarith_shim.z_zero, (ISet zs)) :: [])

(** val api_aval_ptr : Zarith_shim.z -> Zarith_shim.z -> cval **)

let api_aval_ptr b ofs =
  CVMap ((b, (ISet (ofs :: []))) :: [])

(** val api_aval_join : Zarith_shim.z -> cval -> cval -> cval **)

let api_aval_join =
  cv_join

(** val api_aval_is_included : cval -> cval -> bool **)

let api_aval_is_included =
  cv_is_included

(** val api_aval_bases : cval -> Zarith_shim.z list **)

let api_aval_bases =
  aval_base_list

(** val api_zone_bottom : zone **)

let api_zone_bottom =
  z_bottom

(** val api_zone_base : Zarith_shim.z -> zone **)

let api_zone_base b =
  z_inject b IItvTop

(** val api_zone_range :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> zone **)

let api_zone_range b lo hi =
  z_inject b (IItvList ((lo, hi) :: []))

(** val api_zone_join : zone -> zone -> zone **)

let api_zone_join =
  z_join

(** val api_zone_intersects : zone -> zone -> bool **)

let api_zone_intersects =
  z_intersects

(** val api_zone_bases : zone -> Zarith_shim.z list **)

let api_zone_bases =
  zone_base_list

(** val api_top : sl_state **)

let api_top =
  sl_top

(** val api_empty : sl_state **)

let api_empty =
  sl_empty

(** val api_find : sym_expr -> sl_state -> cval option **)

let api_find =
  sl_find

(** val api_find_zone : sym_expr -> sl_state -> zone option **)

let api_find_zone k s =
  kfind k s.sl_zones

(** val api_keys : sl_state -> sym_expr list **)

let api_keys s =
  map fst (kto_list s.sl_values)

(** val api_cardinal : sl_state -> Zarith_shim.z **)

let api_cardinal s =
  (let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
    (kcardinal s.sl_values)

(** val api_deps_of : Zarith_shim.z -> sl_state -> sym_expr list **)

let api_deps_of b s =
  bfind b s.sl_deps

(** val api_syn_of : Zarith_shim.z -> sl_state -> sym_expr list **)

let api_syn_of b s =
  bfind b s.sl_syn

(** val api_add_key : sym_expr -> cval -> zone -> sl_state -> sl_state **)

let api_add_key =
  sl_add_key

(** val api_remove_key : sym_expr -> sl_state -> sl_state **)

let api_remove_key =
  sl_remove_key

(** val api_kill : zone -> sl_state -> sl_state **)

let api_kill =
  sl_kill

(** val api_remove_bases : Zarith_shim.z list -> sl_state -> sl_state **)

let api_remove_bases =
  sl_remove_bases

(** val api_prune : (sym_expr -> bool) -> sl_state -> sl_state **)

let api_prune =
  sl_prune

(** val api_join : Zarith_shim.z -> sl_state -> sl_state -> sl_state **)

let api_join =
  sl_join

(** val api_widen :
    Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state **)

let api_widen =
  sl_widen

(** val api_narrow : sl_state -> sl_state -> sl_state **)

let api_narrow =
  sl_narrow

(** val api_is_included : sl_state -> sl_state -> bool **)

let api_is_included =
  sl_is_included

(** val api_entry : sym_expr -> cval -> zone -> val_entry **)

let api_entry k v z0 =
  { ve_key = k; ve_val = v; ve_zone = z0 }

(** val api_interesting_exp :
    (sym_expr -> bool) -> (sym_expr -> bool) -> sym_expr -> bool **)

let api_interesting_exp =
  interesting_exp

(** val api_update : val_entry list -> sl_state -> sl_state **)

let api_update =
  sl_update

(** val api_assume : val_entry list -> sl_state -> sl_state **)

let api_assume =
  sl_assume

(** val api_extract : sym_expr -> sl_state -> cval option **)

let api_extract =
  sl_extract

(** val api_store_value :
    sym_expr -> zone -> zone -> cval -> bool -> sl_state -> sl_state **)

let api_store_value =
  sl_store_value

(** val api_store_indeterminate : zone -> sl_state -> sl_state **)

let api_store_indeterminate =
  sl_store_indeterminate

(** val api_assign :
    val_entry list -> sym_expr -> zone -> zone -> cval option -> bool -> bool
    -> bool -> sl_state -> sl_state **)

let api_assign =
  sl_assign

(** val api_logic_assign : zone -> sl_state -> sl_state **)

let api_logic_assign =
  sl_logic_assign

(** val api_enter_scope : Zarith_shim.z list -> sl_state -> sl_state **)

let api_enter_scope =
  sl_enter_scope

(** val api_leave_scope : Zarith_shim.z list -> sl_state -> sl_state **)

let api_leave_scope =
  sl_leave_scope

(** val api_free : Zarith_shim.z list -> sl_state -> sl_state **)

let api_free =
  sl_free

(** val api_overwrite : Zarith_shim.z list -> sl_state -> sl_state **)

let api_overwrite =
  sl_overwrite

(** val api_start_call :
    val_entry list -> Zarith_shim.z list option -> sl_state -> sl_state **)

let api_start_call =
  sl_start_call

(** val api_finalize_call :
    Zarith_shim.z list option -> sl_state -> sl_state **)

let api_finalize_call =
  sl_finalize_call

(** val api_filter : Zarith_shim.z list -> sl_state -> sl_state **)

let api_filter =
  sl_filter

(** val api_rebuild : sl_state -> sl_state **)

let api_rebuild =
  sl_rebuild

(** val api_reuse : Zarith_shim.z list -> sl_state -> sl_state -> sl_state **)

let api_reuse =
  sl_reuse

(** val api_leave_scope_upstream :
    Zarith_shim.z list -> sl_state -> sl_state **)

let api_leave_scope_upstream =
  sl_leave_scope_upstream

(** val api_free_upstream : Zarith_shim.z list -> sl_state -> sl_state **)

let api_free_upstream =
  sl_free_upstream

(** val api_start_call_upstream :
    val_entry list -> Zarith_shim.z list option -> sl_state -> sl_state **)

let api_start_call_upstream =
  sl_start_call_upstream

(** val api_finalize_call_upstream :
    Zarith_shim.z list option -> sl_state -> sl_state **)

let api_finalize_call_upstream =
  sl_finalize_call_upstream

(** val api_reuse_upstream :
    Zarith_shim.z list -> sl_state -> sl_state -> sl_state option **)

let api_reuse_upstream =
  sl_reuse_upstream

(** val api_widen_upstream :
    Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state **)

let api_widen_upstream =
  sl_widen_upstream

(** val api_hc_default : sl_hc_hooks **)

let api_hc_default =
  sl_hc_default

(** val api_add_key_hc :
    sl_hc_hooks -> sym_expr -> cval -> zone -> sl_state -> sl_state **)

let api_add_key_hc =
  sl_add_key_hc

(** val api_remove_key_hc :
    sl_hc_hooks -> sym_expr -> sl_state -> sl_state **)

let api_remove_key_hc =
  sl_remove_key_hc

(** val api_kill_hc : sl_hc_hooks -> zone -> sl_state -> sl_state **)

let api_kill_hc =
  sl_kill_hc

(** val api_remove_bases_hc :
    sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state **)

let api_remove_bases_hc =
  sl_remove_bases_hc

(** val api_prune_hc :
    sl_hc_hooks -> (sym_expr -> bool) -> sl_state -> sl_state **)

let api_prune_hc =
  sl_prune_hc

(** val api_join_hc :
    sl_hc_hooks -> Zarith_shim.z -> sl_state -> sl_state -> sl_state **)

let api_join_hc =
  sl_join_hc

(** val api_widen_hc :
    sl_hc_hooks -> Zarith_shim.z -> Zarith_shim.z list -> sl_state -> sl_state
    -> sl_state **)

let api_widen_hc =
  sl_widen_hc

(** val api_is_included_hc : sl_hc_hooks -> sl_state -> sl_state -> bool **)

let api_is_included_hc =
  sl_is_included_hc

(** val api_update_hc :
    sl_hc_hooks -> val_entry list -> sl_state -> sl_state **)

let api_update_hc =
  sl_update_hc

(** val api_assume_hc :
    sl_hc_hooks -> val_entry list -> sl_state -> sl_state **)

let api_assume_hc =
  sl_assume_hc

(** val api_store_value_hc :
    sl_hc_hooks -> sym_expr -> zone -> zone -> cval -> bool -> sl_state ->
    sl_state **)

let api_store_value_hc =
  sl_store_value_hc

(** val api_store_indeterminate_hc :
    sl_hc_hooks -> zone -> sl_state -> sl_state **)

let api_store_indeterminate_hc =
  sl_store_indeterminate_hc

(** val api_assign_hc :
    sl_hc_hooks -> val_entry list -> sym_expr -> zone -> zone -> cval option
    -> bool -> bool -> bool -> sl_state -> sl_state **)

let api_assign_hc =
  sl_assign_hc

(** val api_assign_lval_hc :
    sl_hc_hooks -> val_entry list -> sym_expr option -> zone -> zone -> cval
    option -> bool -> bool -> bool -> sl_state -> sl_state **)

let api_assign_lval_hc =
  sl_assign_lval_hc

(** val api_logic_assign_hc : sl_hc_hooks -> zone -> sl_state -> sl_state **)

let api_logic_assign_hc =
  sl_logic_assign_hc

(** val api_logic_assign_dispatch_hc :
    sl_hc_hooks -> bool -> Zarith_shim.z list option -> zone -> sl_state ->
    sl_state **)

let api_logic_assign_dispatch_hc =
  sl_logic_assign_dispatch_hc

(** val api_enter_scope_hc :
    sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state **)

let api_enter_scope_hc =
  sl_enter_scope_hc

(** val api_leave_scope_hc :
    sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state **)

let api_leave_scope_hc =
  sl_leave_scope_hc

(** val api_free_hc :
    sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state **)

let api_free_hc =
  sl_free_hc

(** val api_overwrite_hc :
    sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state **)

let api_overwrite_hc =
  sl_overwrite_hc

(** val api_start_call_hc :
    sl_hc_hooks -> val_entry list -> Zarith_shim.z list option -> sl_state ->
    sl_state **)

let api_start_call_hc =
  sl_start_call_hc

(** val api_finalize_call_hc :
    sl_hc_hooks -> Zarith_shim.z list option -> sl_state -> sl_state **)

let api_finalize_call_hc =
  sl_finalize_call_hc

(** val api_filter_hc :
    sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state **)

let api_filter_hc =
  sl_filter_hc

(** val api_rebuild_hc : sl_hc_hooks -> sl_state -> sl_state **)

let api_rebuild_hc =
  sl_rebuild_hc

(** val api_reuse_hc :
    sl_hc_hooks -> Zarith_shim.z list -> sl_state -> sl_state -> sl_state **)

let api_reuse_hc =
  sl_reuse_hc

(** val api_lower_cexp_tagged :
    sl_cexp -> (sym_expr * (sym_expr * Zarith_shim.z) list) option **)

let api_lower_cexp_tagged =
  lower_cexp_tagged

(** val api_lower_cexp : sl_cexp -> sym_expr option **)

let api_lower_cexp =
  lower_cexp

(** val api_lower_clval_tagged :
    sl_clval -> (sym_expr * (sym_expr * Zarith_shim.z) list) option **)

let api_lower_clval_tagged =
  lower_clval_tagged

(** val api_lower_clval : sl_clval -> sym_expr option **)

let api_lower_clval =
  lower_clval

(** val api_zone_of_bit_entries :
    (Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) list option) list -> zone **)

let api_zone_of_bit_entries =
  zone_of_bit_entries

(** val api_state_cmp : sl_state -> sl_state -> int **)

let api_state_cmp =
  sl_state_cmp

(** val api_state_eqb : sl_state -> sl_state -> bool **)

let api_state_eqb =
  sl_state_eqb

(** val api_state_hash : sl_state -> Zarith_shim.z **)

let api_state_hash =
  sl_state_hash

(** val api_values_sorted : sl_state -> (sym_expr * cval) list **)

let api_values_sorted =
  sl_values_sorted
