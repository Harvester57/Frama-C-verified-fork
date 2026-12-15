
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



(** val mul : int -> int -> int **)

let rec mul n0 m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> 0)
    (fun p -> (+) m (mul p m))
    n0

(** val sub : int -> int -> int **)

let rec sub n0 m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> n0)
    (fun k ->
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> n0)
      (fun l -> sub k l)
      m)
    n0

(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Nat =
 struct
  (** val add : int -> int -> int **)

  let rec add n0 m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> m)
      (fun p -> Stdlib.succ (add p m))
      n0

  (** val mul : int -> int -> int **)

  let rec mul n0 m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> 0)
      (fun p -> add m (mul p m))
      n0

  (** val leb : int -> int -> bool **)

  let rec leb n0 m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> true)
      (fun n' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> false)
        (fun m' -> leb n' m')
        m)
      n0

  (** val ltb : int -> int -> bool **)

  let ltb n0 m =
    leb (Stdlib.succ n0) m

  (** val pow : int -> int -> int **)

  let rec pow n0 m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Stdlib.succ 0)
      (fun m0 -> mul n0 (pow n0 m0))
      m

  (** val divmod : int -> int -> int -> int -> int * int **)

  let rec divmod x y q u =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> (q, u))
      (fun x' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> divmod x' y (Stdlib.succ q) y)
        (fun u' -> divmod x' y q u')
        u)
      x

  (** val div : int -> int -> int **)

  let div x y =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> y)
      (fun y' -> fst (divmod x y' 0 y'))
      y
 end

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

  (** val iter : Zarith_shim.z -> ('a1 -> 'a1) -> 'a1 -> 'a1 **)

  let iter n0 f x =
    Zarith_shim.z_case
      (fun _ -> x)
      (fun p -> Coq_Pos.iter f x p)
      (fun _ -> x)
      n0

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

  (** val testbit : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let testbit a n0 =
    Zarith_shim.z_case
      (fun _ -> odd a)
      (fun p ->
      Zarith_shim.z_case
        (fun _ -> false)
        (fun a0 -> Coq_Pos.testbit a0 p)
        (fun a0 -> negb (Coq_N.testbit (Coq_Pos.pred_N a0) p))
        a)
      (fun _ -> false)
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

(** val repeat : 'a1 -> int -> 'a1 list **)

let rec repeat x n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> x :: (repeat x k))
    n0

(** val firstn : int -> 'a1 list -> 'a1 list **)

let rec firstn n0 l =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun n1 -> match l with
               | [] -> []
               | a :: l0 -> a :: (firstn n1 l0))
    n0

(** val skipn : int -> 'a1 list -> 'a1 list **)

let rec skipn n0 l =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> l)
    (fun n1 -> match l with
               | [] -> []
               | _ :: l0 -> skipn n1 l0)
    n0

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

(** val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let emin prec emax =
  Zarith_shim.z_sub
    (Zarith_shim.z_sub (Zarith_shim.z_2p1 Zarith_shim.z_one) emax) prec

type itv = { min : Zarith_shim.z option; max : Zarith_shim.z option;
             rem : Zarith_shim.z; modu : Zarith_shim.z }

type 'a or_bottom =
| Bottom
| Value of 'a

type relation =
| Lt
| Le
| Gt
| Ge
| Eq
| Ne

type truth =
| True
| False
| Unknown

(** val z_cast : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z **)

let z_cast size0 signed0 v =
  let factor = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) size0 in
  if signed0
  then let mask0 =
         Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub size0 Zarith_shim.z_one)
       in
       Zarith_shim.z_sub
         (Zarith_shim.z_fmod (Zarith_shim.z_add v mask0) factor) mask0
  else Zarith_shim.z_fmod v factor

(** val option_map0 : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map0 f = function
| Some x -> Some (f x)
| None -> None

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

(** val inject_singleton : Zarith_shim.z -> itv **)

let inject_singleton e =
  { min = (Some e); max = (Some e); rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv **)

let inject_range mn mx =
  { min = mn; max = mx; rem = Zarith_shim.z_zero; modu = Zarith_shim.z_one }

(** val make_or_bottom :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> itv or_bottom **)

let make_or_bottom mn mx r m =
  match mn with
  | Some a ->
    (match mx with
     | Some b ->
       if Zarith_shim.z_gtb a b
       then Bottom
       else Value { min = mn; max = mx; rem = r; modu = m }
     | None -> Value { min = mn; max = mx; rem = r; modu = m })
  | None -> Value { min = mn; max = mx; rem = r; modu = m }

(** val make :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> itv or_bottom **)

let make mn mx r m =
  if Zarith_shim.z_leb m Zarith_shim.z_zero
  then Bottom
  else let r' = Zarith_shim.z_fmod r m in
       let mn' = option_map0 (fun a -> round_up_to_r a r' m) mn in
       let mx' = option_map0 (fun b -> round_down_to_r b r' m) mx in
       make_or_bottom mn' mx' r' m

(** val mem : Zarith_shim.z -> itv -> bool **)

let mem x t0 =
  (&&)
    ((&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod x t0.modu) t0.rem)
      (min_le_elt t0.min x))
    (max_ge_elt t0.max x)

(** val rem_is_included :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rem_is_included r1 m1 r2 m2 =
  (&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod m1 m2) Zarith_shim.z_zero)
    (Zarith_shim.z_eqb (Zarith_shim.z_fmod r1 m2) r2)

(** val is_included : itv -> itv -> bool **)

let is_included t1 t2 =
  (&&) ((&&) (min_is_lower t2.min t1.min) (max_is_greater t2.max t1.max))
    (rem_is_included t1.rem t1.modu t2.rem t2.modu)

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

type relation0 =
| Lt0
| Le0
| Gt0
| Ge0
| Eq0
| Ne0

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

type 'a or_bottom0 =
| Bottom0
| Value0 of 'a

type truth0 =
| True0
| False0
| Unknown0

(** val singleton : Zarith_shim.z -> Zarith_shim.z -> flt -> fval **)

let singleton prec emax x =
  if (fun _ _ -> Float_shim.f_is_nan) prec emax x
  then FNaN
  else FItv (x, x, false)

(** val inject :
    Zarith_shim.z -> Zarith_shim.z -> bool -> flt -> flt -> fval or_bottom0 **)

let inject prec emax has_nan lo hi =
  if (||) ((fun _ _ -> Float_shim.f_is_nan) prec emax lo)
       ((fun _ _ -> Float_shim.f_is_nan) prec emax hi)
  then Bottom0
  else if flt_leb prec emax lo hi
       then Value0 (FItv (lo, hi, has_nan))
       else Bottom0

(** val add_nan : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let add_nan _ _ = function
| FNaN -> FNaN
| FItv (lo, hi, _) -> FItv (lo, hi, true)

(** val contains_pos_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let contains_pos_zero prec emax = function
| FNaN -> false
| FItv (lo, hi, _) ->
  (&&) (flt_leb prec emax lo (flt_pos_zero prec emax))
    (flt_leb prec emax (flt_pos_zero prec emax) hi)

(** val contains_neg_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let contains_neg_zero prec emax = function
| FNaN -> false
| FItv (lo, hi, _) ->
  (&&) (flt_leb prec emax lo (flt_neg_zero prec emax))
    (flt_leb prec emax (flt_neg_zero prec emax) hi)

(** val contains_a_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let contains_a_zero prec emax v =
  (||) (contains_neg_zero prec emax v) (contains_pos_zero prec emax v)

(** val contains_non_zero : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let contains_non_zero prec emax = function
| FNaN -> true
| FItv (lo, hi, has_nan) ->
  (||) ((||) has_nan (flt_ltb prec emax lo (flt_neg_zero prec emax)))
    (flt_ltb prec emax (flt_pos_zero prec emax) hi)

(** val contains_pos_infinity :
    Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let contains_pos_infinity prec emax = function
| FNaN -> false
| FItv (_, hi, _) -> flt_eqb prec emax hi (flt_pos_inf prec emax)

(** val contains_neg_infinity :
    Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let contains_neg_infinity prec emax = function
| FNaN -> false
| FItv (lo, _, _) -> flt_eqb prec emax lo (flt_neg_inf prec emax)

(** val contains_nan : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let contains_nan _ _ = function
| FNaN -> true
| FItv (_, _, has_nan) -> has_nan

type full_float =
| F754_zero of bool
| F754_infinity of bool
| F754_nan of bool * Zarith_shim.z
| F754_finite of bool * Zarith_shim.z * Zarith_shim.z

type binary_float0 =
| B754_zero of bool
| B754_infinity of bool
| B754_nan of bool * Zarith_shim.z
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

(** val fF2B :
    Zarith_shim.z -> Zarith_shim.z -> full_float -> binary_float0 **)

let fF2B _ _ = function
| F754_zero s -> B754_zero s
| F754_infinity s -> B754_infinity s
| F754_nan (b, pl) -> B754_nan (b, pl)
| F754_finite (s, m, e) -> B754_finite (s, m, e)

(** val join_bits :
    Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z
    -> Zarith_shim.z **)

let join_bits mw ew s m e =
  Zarith_shim.z_add
    (Zarith_shim.z_shiftl
      (Zarith_shim.z_add
        (if s
         then Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew
         else Zarith_shim.z_zero)
        e)
      mw)
    m

(** val split_bits :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    (bool * Zarith_shim.z) * Zarith_shim.z **)

let split_bits mw ew x =
  let mm = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) mw in
  let em = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew in
  (((Zarith_shim.z_leb (Zarith_shim.z_mul mm em) x),
  (Zarith_shim.z_fmod x mm)),
  (Zarith_shim.z_fmod (Zarith_shim.z_fdiv x mm) em))

(** val bits_of_binary_float :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z **)

let bits_of_binary_float mw ew =
  let prec = Zarith_shim.z_add mw Zarith_shim.z_one in
  let emax =
    Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub ew Zarith_shim.z_one)
  in
  (fun x ->
  match x with
  | B754_zero sx -> join_bits mw ew sx Zarith_shim.z_zero Zarith_shim.z_zero
  | B754_infinity sx ->
    join_bits mw ew sx Zarith_shim.z_zero
      (Zarith_shim.z_sub
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew)
        Zarith_shim.z_one)
  | B754_nan (sx, plx) ->
    join_bits mw ew sx plx
      (Zarith_shim.z_sub
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew)
        Zarith_shim.z_one)
  | B754_finite (sx, mx, ex) ->
    let m =
      Zarith_shim.z_sub mx
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) mw)
    in
    if Zarith_shim.z_leb Zarith_shim.z_zero m
    then join_bits mw ew sx m
           (Zarith_shim.z_add (Zarith_shim.z_sub ex (emin prec emax))
             Zarith_shim.z_one)
    else join_bits mw ew sx mx Zarith_shim.z_zero)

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

(** val bits_of_b32 : binary32 -> Zarith_shim.z **)

let bits_of_b32 =
  bits_of_binary_float (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

type binary64 = binary_float0

(** val b64_of_bits : Zarith_shim.z -> binary64 **)

let b64_of_bits =
  binary_float_of_bits (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))

(** val bits_of_b64 : binary64 -> Zarith_shim.z **)

let bits_of_b64 =
  bits_of_binary_float (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
    Zarith_shim.z_one)))

(** val euclid_ext_aux :
    Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) **)

let rec euclid_ext_aux b a =
  if Zarith_shim.z_leb b Zarith_shim.z_zero
  then (a, (Zarith_shim.z_one, Zarith_shim.z_zero))
  else let q = Zarith_shim.z_fdiv a b in
       let r = Zarith_shim.z_fmod a b in
       let (g, p) = euclid_ext_aux r b in
       let (u, v) = p in
       (g, (v, (Zarith_shim.z_sub u (Zarith_shim.z_mul q v))))

(** val euclid_ext :
    Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * (Zarith_shim.z * Zarith_shim.z) **)

let euclid_ext a b =
  euclid_ext_aux b a

(** val join : itv -> itv -> itv **)

let join t1 t2 =
  let m =
    Zarith_shim.z_gcd (Zarith_shim.z_gcd t1.modu t2.modu)
      (Zarith_shim.z_abs (Zarith_shim.z_sub t1.rem t2.rem))
  in
  let r = Zarith_shim.z_fmod t1.rem m in
  let mn = min_min t1.min t2.min in
  let mx = max_max t1.max t2.max in { min = mn; max = mx; rem = r; modu = m }

(** val compute_first_common :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option **)

let compute_first_common mn1 mn2 r m =
  match mn1 with
  | Some a1 ->
    (match mn2 with
     | Some a2 -> Some (round_up_to_r (Zarith_shim.z_max a1 a2) r m)
     | None -> Some (round_up_to_r a1 r m))
  | None ->
    (match mn2 with
     | Some a -> Some (round_up_to_r a r m)
     | None -> None)

(** val compute_last_common :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option **)

let compute_last_common mx1 mx2 r m =
  match mx1 with
  | Some b1 ->
    (match mx2 with
     | Some b2 -> Some (round_down_to_r (Zarith_shim.z_min b1 b2) r m)
     | None -> Some (round_down_to_r b1 r m))
  | None ->
    (match mx2 with
     | Some b -> Some (round_down_to_r b r m)
     | None -> None)

(** val narrow : itv -> itv -> itv or_bottom **)

let narrow t1 t2 =
  let (g, p) = euclid_ext t1.modu t2.modu in
  let (u, _) = p in
  let diff = Zarith_shim.z_sub t2.rem t1.rem in
  if Zarith_shim.z_eqb (Zarith_shim.z_fmod diff g) Zarith_shim.z_zero
  then let k1 = Zarith_shim.z_mul u (Zarith_shim.z_fdiv diff g) in
       let x0 = Zarith_shim.z_add t1.rem (Zarith_shim.z_mul k1 t1.modu) in
       let m = Zarith_shim.z_lcm t1.modu t2.modu in
       let r = Zarith_shim.z_fmod x0 m in
       let mn = compute_first_common t1.min t2.min r m in
       let mx = compute_last_common t1.max t2.max r m in
       make_or_bottom mn mx r m
  else Bottom

(** val neg : itv -> itv **)

let neg t0 =
  { min = (option_map0 Zarith_shim.z_opp t0.max); max =
    (option_map0 Zarith_shim.z_opp t0.min); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_opp t0.rem) t0.modu); modu = t0.modu }

(** val add_singleton_int : Zarith_shim.z -> itv -> itv **)

let add_singleton_int i t0 =
  { min = (option_map0 (Zarith_shim.z_add i) t0.min); max =
    (option_map0 (Zarith_shim.z_add i) t0.max); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_add i t0.rem) t0.modu); modu =
    t0.modu }

(** val add0 : itv -> itv -> itv **)

let add0 t1 t2 =
  let m = Zarith_shim.z_gcd t1.modu t2.modu in
  let r = Zarith_shim.z_fmod (Zarith_shim.z_add t1.rem t2.rem) m in
  let mn = opt_map2 Zarith_shim.z_add t1.min t2.min in
  let mx = opt_map2 Zarith_shim.z_add t1.max t2.max in
  { min = mn; max = mx; rem = r; modu = m }

(** val sub0 : itv -> itv -> itv **)

let sub0 t1 t2 =
  add0 t1 (neg t2)

(** val scale : Zarith_shim.z -> itv -> itv **)

let scale f t0 =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then inject_singleton Zarith_shim.z_zero
  else if Zarith_shim.z_gtb f Zarith_shim.z_zero
       then let m = Zarith_shim.z_mul f t0.modu in
            { min = (option_map0 (Zarith_shim.z_mul f) t0.min); max =
            (option_map0 (Zarith_shim.z_mul f) t0.max); rem =
            (Zarith_shim.z_fmod (Zarith_shim.z_mul f t0.rem) m); modu = m }
       else let m = Zarith_shim.z_opp (Zarith_shim.z_mul f t0.modu) in
            { min = (option_map0 (Zarith_shim.z_mul f) t0.max); max =
            (option_map0 (Zarith_shim.z_mul f) t0.min); rem =
            (Zarith_shim.z_fmod (Zarith_shim.z_mul f t0.rem) m); modu = m }

type ext_value =
| Ninf
| Pinf
| Val of Zarith_shim.z

(** val inject_min : Zarith_shim.z option -> ext_value **)

let inject_min = function
| Some v -> Val v
| None -> Ninf

(** val inject_max : Zarith_shim.z option -> ext_value **)

let inject_max = function
| Some v -> Val v
| None -> Pinf

(** val ext_mul : ext_value -> ext_value -> ext_value **)

let ext_mul x y =
  match x with
  | Ninf ->
    (match y with
     | Ninf -> Pinf
     | Pinf -> Ninf
     | Val v ->
       if Zarith_shim.z_gtb v Zarith_shim.z_zero
       then Ninf
       else if Zarith_shim.z_ltb v Zarith_shim.z_zero
            then Pinf
            else Val Zarith_shim.z_zero)
  | Pinf ->
    (match y with
     | Val v ->
       if Zarith_shim.z_gtb v Zarith_shim.z_zero
       then Pinf
       else if Zarith_shim.z_ltb v Zarith_shim.z_zero
            then Ninf
            else Val Zarith_shim.z_zero
     | x0 -> x0)
  | Val v ->
    (match y with
     | Ninf ->
       if Zarith_shim.z_gtb v Zarith_shim.z_zero
       then Ninf
       else if Zarith_shim.z_ltb v Zarith_shim.z_zero
            then Pinf
            else Val Zarith_shim.z_zero
     | Pinf ->
       if Zarith_shim.z_gtb v Zarith_shim.z_zero
       then Pinf
       else if Zarith_shim.z_ltb v Zarith_shim.z_zero
            then Ninf
            else Val Zarith_shim.z_zero
     | Val v2 -> Val (Zarith_shim.z_mul v v2))

(** val ext_min : ext_value -> ext_value -> ext_value **)

let ext_min x y =
  match x with
  | Ninf -> Ninf
  | Pinf -> (match y with
             | Ninf -> Ninf
             | _ -> y)
  | Val a ->
    (match y with
     | Ninf -> Ninf
     | Pinf -> x
     | Val b -> Val (Zarith_shim.z_min a b))

(** val ext_max : ext_value -> ext_value -> ext_value **)

let ext_max x y =
  match x with
  | Ninf -> (match y with
             | Pinf -> Pinf
             | _ -> y)
  | Pinf -> Pinf
  | Val a ->
    (match y with
     | Ninf -> x
     | Pinf -> Pinf
     | Val b -> Val (Zarith_shim.z_max a b))

(** val ext_proj : ext_value -> Zarith_shim.z option **)

let ext_proj = function
| Val v -> Some v
| _ -> None

(** val mul0 : itv -> itv -> itv **)

let mul0 t1 t2 =
  let min1 = inject_min t1.min in
  let max1 = inject_max t1.max in
  let min2 = inject_min t2.min in
  let max2 = inject_max t2.max in
  let a = ext_mul min1 min2 in
  let b = ext_mul min1 max2 in
  let c = ext_mul max1 min2 in
  let d = ext_mul max1 max2 in
  let mn = ext_min (ext_min a b) (ext_min c d) in
  let mx = ext_max (ext_max a b) (ext_max c d) in
  let m =
    Zarith_shim.z_gcd
      (Zarith_shim.z_gcd (Zarith_shim.z_mul t1.modu t2.modu)
        (Zarith_shim.z_mul t1.rem t2.modu))
      (Zarith_shim.z_mul t2.rem t1.modu)
  in
  let r = Zarith_shim.z_fmod (Zarith_shim.z_mul t1.rem t2.rem) m in
  { min = (ext_proj mn); max = (ext_proj mx); rem = r; modu = m }

(** val div_range :
    (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> itv -> Zarith_shim.z
    -> Zarith_shim.z -> itv **)

let div_range op x ymin ymax =
  match x.min with
  | Some xmin ->
    (match x.max with
     | Some xmax ->
       let c1 = op xmin ymin in
       let c2 = op xmax ymin in
       let c3 = op xmin ymax in
       let c4 = op xmax ymax in
       let mn =
         Zarith_shim.z_min (Zarith_shim.z_min c1 c2) (Zarith_shim.z_min c3 c4)
       in
       let mx =
         Zarith_shim.z_max (Zarith_shim.z_max c1 c2) (Zarith_shim.z_max c3 c4)
       in
       inject_range (Some mn) (Some mx)
     | None -> top)
  | None -> top

(** val bottom_join : itv or_bottom -> itv or_bottom -> itv or_bottom **)

let bottom_join a b =
  match a with
  | Bottom -> b
  | Value u -> (match b with
                | Bottom -> a
                | Value v -> Value (join u v))

(** val div_generic :
    (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> itv -> itv -> itv
    or_bottom **)

let div_generic op x y =
  match y.min with
  | Some ymin ->
    (match y.max with
     | Some ymax ->
       let result_pos =
         if Zarith_shim.z_gtb ymax Zarith_shim.z_zero
         then let lpos =
                if Zarith_shim.z_gtb ymin Zarith_shim.z_zero
                then ymin
                else round_up_to_r Zarith_shim.z_one y.rem y.modu
              in
              Value (div_range op x lpos ymax)
         else Bottom
       in
       let result_neg =
         if Zarith_shim.z_ltb ymin Zarith_shim.z_zero
         then let gneg =
                if Zarith_shim.z_ltb ymax Zarith_shim.z_zero
                then ymax
                else round_down_to_r (Zarith_shim.z_opp Zarith_shim.z_one)
                       y.rem y.modu
              in
              Value (div_range op x ymin gneg)
         else Bottom
       in
       bottom_join result_neg result_pos
     | None -> Value top)
  | None -> Value top

(** val div0 : itv -> itv -> itv or_bottom **)

let div0 x y =
  div_generic Zarith_shim.z_quot x y

(** val c_rem : itv -> itv -> itv or_bottom **)

let c_rem t1 t2 =
  match t2.min with
  | Some min2 ->
    (match t2.max with
     | Some max2 ->
       if (&&) (Zarith_shim.z_eqb min2 Zarith_shim.z_zero)
            (Zarith_shim.z_eqb max2 Zarith_shim.z_zero)
       then Bottom
       else let is_neg =
              min_le_elt t1.min (Zarith_shim.z_opp Zarith_shim.z_one)
            in
            let is_pos = max_ge_elt t1.max Zarith_shim.z_one in
            let max_x =
              match t1.min with
              | Some mn ->
                (match t1.max with
                 | Some mx ->
                   Some
                     (Zarith_shim.z_max (Zarith_shim.z_abs mn)
                       (Zarith_shim.z_abs mx))
                 | None -> None)
              | None -> None
            in
            let pos_rem =
              Zarith_shim.z_max (Zarith_shim.z_abs min2)
                (Zarith_shim.z_abs max2)
            in
            let b0 = Zarith_shim.z_pred pos_rem in
            let bound =
              match max_x with
              | Some mx -> Zarith_shim.z_min b0 mx
              | None -> b0
            in
            let mn =
              if is_neg
              then Some (Zarith_shim.z_opp bound)
              else Some Zarith_shim.z_zero
            in
            let mx = if is_pos then Some bound else Some Zarith_shim.z_zero in
            Value (inject_range mn mx)
     | None -> Value top)
  | None -> Value top

(** val cast : Zarith_shim.z -> bool -> itv -> itv **)

let cast size0 signed0 t0 =
  if Zarith_shim.z_leb size0 Zarith_shim.z_zero
  then top
  else let factor =
         Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) size0
       in
       let mask0 =
         Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub size0 Zarith_shim.z_one)
       in
       let best_effort =
         let m = Zarith_shim.z_gcd factor t0.modu in
         let r = Zarith_shim.z_fmod t0.rem m in
         let lo =
           if signed0 then Zarith_shim.z_opp mask0 else Zarith_shim.z_zero
         in
         let hi =
           if signed0
           then Zarith_shim.z_sub mask0 Zarith_shim.z_one
           else Zarith_shim.z_sub factor Zarith_shim.z_one
         in
         { min = (Some (round_up_to_r lo r m)); max = (Some
         (round_down_to_r hi r m)); rem = r; modu = m }
       in
       (match t0.min with
        | Some mn ->
          (match t0.max with
           | Some mx ->
             let hb_mn =
               if signed0
               then Zarith_shim.z_fdiv (Zarith_shim.z_add mn mask0) factor
               else Zarith_shim.z_fdiv mn factor
             in
             let hb_mx =
               if signed0
               then Zarith_shim.z_fdiv (Zarith_shim.z_add mx mask0) factor
               else Zarith_shim.z_fdiv mx factor
             in
             if Zarith_shim.z_eqb hb_mn hb_mx
             then if Zarith_shim.z_eqb hb_mn Zarith_shim.z_zero
                  then t0
                  else let mn' = z_cast size0 signed0 mn in
                       let mx' = z_cast size0 signed0 mx in
                       let r' = Zarith_shim.z_fmod mn' t0.modu in
                       { min = (Some mn'); max = (Some mx'); rem = r'; modu =
                       t0.modu }
             else best_effort
           | None -> best_effort)
        | None -> best_effort)

(** val shift_cap : Zarith_shim.z **)

let shift_cap =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))

(** val bit_mask : Zarith_shim.z -> Zarith_shim.z **)

let bit_mask n0 =
  if Zarith_shim.z_leb n0 Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_add (Zarith_shim.z_log2 n0) Zarith_shim.z_one))
         Zarith_shim.z_one

(** val pow2_factor_aux : Zarith_shim.z -> Zarith_shim.z **)

let rec pow2_factor_aux m =
  if Zarith_shim.z_leb m Zarith_shim.z_zero
  then Zarith_shim.z_one
  else if Zarith_shim.z_eqb
            (Zarith_shim.z_fmod m (Zarith_shim.z_2p Zarith_shim.z_one))
            Zarith_shim.z_zero
       then Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one)
              (pow2_factor_aux
                (Zarith_shim.z_fdiv m (Zarith_shim.z_2p Zarith_shim.z_one)))
       else Zarith_shim.z_one

(** val pow2_factor : Zarith_shim.z -> Zarith_shim.z **)

let pow2_factor =
  pow2_factor_aux

(** val bitwise_signed_not : itv -> itv **)

let bitwise_signed_not t0 =
  add_singleton_int (Zarith_shim.z_opp Zarith_shim.z_one) (neg t0)

(** val is_singleton_val : itv -> Zarith_shim.z option **)

let is_singleton_val t0 =
  match t0.min with
  | Some a ->
    (match t0.max with
     | Some b -> if Zarith_shim.z_eqb a b then Some a else None
     | None -> None)
  | None -> None

(** val refine_with_mod : itv -> Zarith_shim.z -> Zarith_shim.z -> itv **)

let refine_with_mod base r m =
  match make None None r m with
  | Bottom -> base
  | Value cong ->
    (match narrow base cong with
     | Bottom -> base
     | Value res1 -> res1)

(** val opt_min_upper :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_min_upper u1 u2 =
  match u1 with
  | Some a ->
    (match u2 with
     | Some b -> Some (Zarith_shim.z_min a b)
     | None -> Some a)
  | None -> u2

(** val bitwise_and_quad : itv -> itv -> itv **)

let bitwise_and_quad t1 t2 =
  match t1.min with
  | Some a1 ->
    (match t2.min with
     | Some a2 ->
       if (&&) (Zarith_shim.z_geb a1 Zarith_shim.z_zero)
            (Zarith_shim.z_geb a2 Zarith_shim.z_zero)
       then inject_range (Some Zarith_shim.z_zero)
              (opt_min_upper t1.max t2.max)
       else (match t1.max with
             | Some b1 ->
               (match t2.max with
                | Some b2 ->
                  if (&&) (Zarith_shim.z_ltb b1 Zarith_shim.z_zero)
                       (Zarith_shim.z_ltb b2 Zarith_shim.z_zero)
                  then let lo =
                         Zarith_shim.z_sub
                           (Zarith_shim.z_opp
                             (bit_mask
                               (Zarith_shim.z_max
                                 (Zarith_shim.z_sub (Zarith_shim.z_opp a1)
                                   Zarith_shim.z_one)
                                 (Zarith_shim.z_sub (Zarith_shim.z_opp a2)
                                   Zarith_shim.z_one))))
                           Zarith_shim.z_one
                       in
                       inject_range (Some lo) (Some (Zarith_shim.z_min b1 b2))
                  else if Zarith_shim.z_geb a1 Zarith_shim.z_zero
                       then inject_range (Some Zarith_shim.z_zero) (Some b1)
                       else if Zarith_shim.z_geb a2 Zarith_shim.z_zero
                            then inject_range (Some Zarith_shim.z_zero) (Some
                                   b2)
                            else top
                | None ->
                  if Zarith_shim.z_geb a1 Zarith_shim.z_zero
                  then inject_range (Some Zarith_shim.z_zero) (Some b1)
                  else top)
             | None ->
               (match t2.max with
                | Some b2 ->
                  if Zarith_shim.z_geb a2 Zarith_shim.z_zero
                  then inject_range (Some Zarith_shim.z_zero) (Some b2)
                  else top
                | None ->
                  if (||) (Zarith_shim.z_geb a1 Zarith_shim.z_zero)
                       (Zarith_shim.z_geb a2 Zarith_shim.z_zero)
                  then inject_range (Some Zarith_shim.z_zero) None
                  else top))
     | None ->
       if Zarith_shim.z_geb a1 Zarith_shim.z_zero
       then inject_range (Some Zarith_shim.z_zero) t1.max
       else (match t1.max with
             | Some b1 ->
               (match t2.max with
                | Some b2 ->
                  if (&&) (Zarith_shim.z_ltb b1 Zarith_shim.z_zero)
                       (Zarith_shim.z_ltb b2 Zarith_shim.z_zero)
                  then inject_range None (Some (Zarith_shim.z_min b1 b2))
                  else top
                | None -> top)
             | None -> top))
  | None ->
    (match t2.min with
     | Some a2 ->
       if Zarith_shim.z_geb a2 Zarith_shim.z_zero
       then inject_range (Some Zarith_shim.z_zero) t2.max
       else (match t1.max with
             | Some b1 ->
               (match t2.max with
                | Some b2 ->
                  if (&&) (Zarith_shim.z_ltb b1 Zarith_shim.z_zero)
                       (Zarith_shim.z_ltb b2 Zarith_shim.z_zero)
                  then inject_range None (Some (Zarith_shim.z_min b1 b2))
                  else top
                | None -> top)
             | None -> top)
     | None ->
       (match t1.max with
        | Some b1 ->
          (match t2.max with
           | Some b2 ->
             if (&&) (Zarith_shim.z_ltb b1 Zarith_shim.z_zero)
                  (Zarith_shim.z_ltb b2 Zarith_shim.z_zero)
             then inject_range None (Some (Zarith_shim.z_min b1 b2))
             else top
           | None -> top)
        | None -> top))

(** val quad_app :
    (itv -> itv -> itv) -> itv or_bottom -> itv or_bottom -> itv or_bottom **)

let quad_app f a b =
  match a with
  | Bottom -> Bottom
  | Value u -> (match b with
                | Bottom -> Bottom
                | Value v -> Value (f u v))

(** val eval_quads : (itv -> itv -> itv) -> itv -> itv -> itv **)

let eval_quads f t1 t2 =
  let n1 =
    narrow t1 (inject_range None (Some (Zarith_shim.z_opp Zarith_shim.z_one)))
  in
  let p1 = narrow t1 (inject_range (Some Zarith_shim.z_zero) None) in
  let n2 =
    narrow t2 (inject_range None (Some (Zarith_shim.z_opp Zarith_shim.z_one)))
  in
  let p2 = narrow t2 (inject_range (Some Zarith_shim.z_zero) None) in
  (match bottom_join (bottom_join (quad_app f n1 n2) (quad_app f n1 p2))
           (bottom_join (quad_app f p1 n2) (quad_app f p1 p2)) with
   | Bottom -> top
   | Value res1 -> res1)

(** val bitwise_and : itv -> itv -> itv **)

let bitwise_and t1 t2 =
  match is_singleton_val t1 with
  | Some a ->
    (match is_singleton_val t2 with
     | Some b -> inject_singleton (Zarith_shim.z_land a b)
     | None ->
       if Zarith_shim.z_eqb a Zarith_shim.z_zero
       then inject_singleton Zarith_shim.z_zero
       else if Zarith_shim.z_eqb a (Zarith_shim.z_opp Zarith_shim.z_one)
            then t2
            else let base = eval_quads bitwise_and_quad t1 t2 in
                 let p = pow2_factor t2.modu in
                 let r =
                   Zarith_shim.z_land (Zarith_shim.z_fmod a p)
                     (Zarith_shim.z_fmod t2.rem p)
                 in
                 refine_with_mod base r p)
  | None ->
    (match is_singleton_val t2 with
     | Some b ->
       if Zarith_shim.z_eqb b Zarith_shim.z_zero
       then inject_singleton Zarith_shim.z_zero
       else if Zarith_shim.z_eqb b (Zarith_shim.z_opp Zarith_shim.z_one)
            then t1
            else let base = eval_quads bitwise_and_quad t1 t2 in
                 let p = pow2_factor t1.modu in
                 let r =
                   Zarith_shim.z_land (Zarith_shim.z_fmod t1.rem p)
                     (Zarith_shim.z_fmod b p)
                 in
                 refine_with_mod base r p
     | None ->
       let base = eval_quads bitwise_and_quad t1 t2 in
       let p = Zarith_shim.z_min (pow2_factor t1.modu) (pow2_factor t2.modu)
       in
       let r =
         Zarith_shim.z_land (Zarith_shim.z_fmod t1.rem p)
           (Zarith_shim.z_fmod t2.rem p)
       in
       refine_with_mod base r p)

(** val bitwise_or : itv -> itv -> itv **)

let bitwise_or t1 t2 =
  bitwise_signed_not
    (bitwise_and (bitwise_signed_not t1) (bitwise_signed_not t2))

(** val bitwise_xor_quad : itv -> itv -> itv **)

let bitwise_xor_quad t1 t2 =
  match t1.min with
  | Some a1 ->
    (match t1.max with
     | Some b1 ->
       (match t2.min with
        | Some a2 ->
          (match t2.max with
           | Some b2 ->
             if (&&) (Zarith_shim.z_geb a1 Zarith_shim.z_zero)
                  (Zarith_shim.z_geb a2 Zarith_shim.z_zero)
             then inject_range (Some Zarith_shim.z_zero) (Some
                    (bit_mask (Zarith_shim.z_max b1 b2)))
             else if (&&) (Zarith_shim.z_ltb b1 Zarith_shim.z_zero)
                       (Zarith_shim.z_ltb b2 Zarith_shim.z_zero)
                  then inject_range (Some Zarith_shim.z_zero) (Some
                         (bit_mask
                           (Zarith_shim.z_max
                             (Zarith_shim.z_sub (Zarith_shim.z_opp a1)
                               Zarith_shim.z_one)
                             (Zarith_shim.z_sub (Zarith_shim.z_opp a2)
                               Zarith_shim.z_one))))
                  else if (&&) (Zarith_shim.z_geb a1 Zarith_shim.z_zero)
                            (Zarith_shim.z_ltb b2 Zarith_shim.z_zero)
                       then let m =
                              bit_mask
                                (Zarith_shim.z_max b1
                                  (Zarith_shim.z_sub (Zarith_shim.z_opp a2)
                                    Zarith_shim.z_one))
                            in
                            inject_range (Some
                              (Zarith_shim.z_sub (Zarith_shim.z_opp m)
                                Zarith_shim.z_one))
                              (Some (Zarith_shim.z_opp Zarith_shim.z_one))
                       else if (&&) (Zarith_shim.z_ltb b1 Zarith_shim.z_zero)
                                 (Zarith_shim.z_geb a2 Zarith_shim.z_zero)
                            then let m =
                                   bit_mask
                                     (Zarith_shim.z_max
                                       (Zarith_shim.z_sub
                                         (Zarith_shim.z_opp a1)
                                         Zarith_shim.z_one)
                                       b2)
                                 in
                                 inject_range (Some
                                   (Zarith_shim.z_sub (Zarith_shim.z_opp m)
                                     Zarith_shim.z_one))
                                   (Some (Zarith_shim.z_opp
                                   Zarith_shim.z_one))
                            else top
           | None ->
             let p1 =
               match t1.min with
               | Some a -> Zarith_shim.z_geb a Zarith_shim.z_zero
               | None -> false
             in
             let n1 =
               match t1.max with
               | Some b -> Zarith_shim.z_ltb b Zarith_shim.z_zero
               | None -> false
             in
             let p2 =
               match t2.min with
               | Some a -> Zarith_shim.z_geb a Zarith_shim.z_zero
               | None -> false
             in
             let n2 =
               match t2.max with
               | Some b -> Zarith_shim.z_ltb b Zarith_shim.z_zero
               | None -> false
             in
             if (||) ((&&) p1 p2) ((&&) n1 n2)
             then inject_range (Some Zarith_shim.z_zero) None
             else if (||) ((&&) p1 n2) ((&&) n1 p2)
                  then inject_range None (Some (Zarith_shim.z_opp
                         Zarith_shim.z_one))
                  else top)
        | None ->
          let p1 =
            match t1.min with
            | Some a -> Zarith_shim.z_geb a Zarith_shim.z_zero
            | None -> false
          in
          let n1 =
            match t1.max with
            | Some b -> Zarith_shim.z_ltb b Zarith_shim.z_zero
            | None -> false
          in
          let p2 =
            match t2.min with
            | Some a -> Zarith_shim.z_geb a Zarith_shim.z_zero
            | None -> false
          in
          let n2 =
            match t2.max with
            | Some b -> Zarith_shim.z_ltb b Zarith_shim.z_zero
            | None -> false
          in
          if (||) ((&&) p1 p2) ((&&) n1 n2)
          then inject_range (Some Zarith_shim.z_zero) None
          else if (||) ((&&) p1 n2) ((&&) n1 p2)
               then inject_range None (Some (Zarith_shim.z_opp
                      Zarith_shim.z_one))
               else top)
     | None ->
       let p1 =
         match t1.min with
         | Some a -> Zarith_shim.z_geb a Zarith_shim.z_zero
         | None -> false
       in
       let n1 =
         match t1.max with
         | Some b -> Zarith_shim.z_ltb b Zarith_shim.z_zero
         | None -> false
       in
       let p2 =
         match t2.min with
         | Some a -> Zarith_shim.z_geb a Zarith_shim.z_zero
         | None -> false
       in
       let n2 =
         match t2.max with
         | Some b -> Zarith_shim.z_ltb b Zarith_shim.z_zero
         | None -> false
       in
       if (||) ((&&) p1 p2) ((&&) n1 n2)
       then inject_range (Some Zarith_shim.z_zero) None
       else if (||) ((&&) p1 n2) ((&&) n1 p2)
            then inject_range None (Some (Zarith_shim.z_opp
                   Zarith_shim.z_one))
            else top)
  | None ->
    let p1 =
      match t1.min with
      | Some a -> Zarith_shim.z_geb a Zarith_shim.z_zero
      | None -> false
    in
    let n1 =
      match t1.max with
      | Some b -> Zarith_shim.z_ltb b Zarith_shim.z_zero
      | None -> false
    in
    let p2 =
      match t2.min with
      | Some a -> Zarith_shim.z_geb a Zarith_shim.z_zero
      | None -> false
    in
    let n2 =
      match t2.max with
      | Some b -> Zarith_shim.z_ltb b Zarith_shim.z_zero
      | None -> false
    in
    if (||) ((&&) p1 p2) ((&&) n1 n2)
    then inject_range (Some Zarith_shim.z_zero) None
    else if (||) ((&&) p1 n2) ((&&) n1 p2)
         then inject_range None (Some (Zarith_shim.z_opp Zarith_shim.z_one))
         else top

(** val bitwise_xor : itv -> itv -> itv **)

let bitwise_xor t1 t2 =
  match is_singleton_val t1 with
  | Some a ->
    (match is_singleton_val t2 with
     | Some b -> inject_singleton (Zarith_shim.z_lxor a b)
     | None ->
       if Zarith_shim.z_eqb a Zarith_shim.z_zero
       then t2
       else if Zarith_shim.z_eqb a (Zarith_shim.z_opp Zarith_shim.z_one)
            then bitwise_signed_not t2
            else let base = eval_quads bitwise_xor_quad t1 t2 in
                 let p = pow2_factor t2.modu in
                 let r =
                   Zarith_shim.z_lxor (Zarith_shim.z_fmod a p)
                     (Zarith_shim.z_fmod t2.rem p)
                 in
                 refine_with_mod base r p)
  | None ->
    (match is_singleton_val t2 with
     | Some b ->
       if Zarith_shim.z_eqb b Zarith_shim.z_zero
       then t1
       else if Zarith_shim.z_eqb b (Zarith_shim.z_opp Zarith_shim.z_one)
            then bitwise_signed_not t1
            else let base = eval_quads bitwise_xor_quad t1 t2 in
                 let p = pow2_factor t1.modu in
                 let r =
                   Zarith_shim.z_lxor (Zarith_shim.z_fmod t1.rem p)
                     (Zarith_shim.z_fmod b p)
                 in
                 refine_with_mod base r p
     | None ->
       let base = eval_quads bitwise_xor_quad t1 t2 in
       let p = Zarith_shim.z_min (pow2_factor t1.modu) (pow2_factor t2.modu)
       in
       let r =
         Zarith_shim.z_lxor (Zarith_shim.z_fmod t1.rem p)
           (Zarith_shim.z_fmod t2.rem p)
       in
       refine_with_mod base r p)

(** val is_zero_singleton : itv -> bool **)

let is_zero_singleton t0 =
  match is_singleton_val t0 with
  | Some v -> Zarith_shim.z_eqb v Zarith_shim.z_zero
  | None -> false

(** val shift_left : itv -> itv -> itv or_bottom **)

let shift_left lhs rhs =
  match narrow rhs (inject_range (Some Zarith_shim.z_zero) None) with
  | Bottom -> Bottom
  | Value y' ->
    if is_zero_singleton lhs
    then Value (inject_singleton Zarith_shim.z_zero)
    else (match y'.min with
          | Some ymin ->
            if Zarith_shim.z_gtb ymin shift_cap
            then (match lhs.min with
                  | Some a ->
                    if Zarith_shim.z_geb a Zarith_shim.z_zero
                    then Value (inject_range (Some Zarith_shim.z_zero) None)
                    else (match lhs.max with
                          | Some b ->
                            if Zarith_shim.z_leb b Zarith_shim.z_zero
                            then Value
                                   (inject_range None (Some
                                     Zarith_shim.z_zero))
                            else Value top
                          | None -> Value top)
                  | None ->
                    (match lhs.max with
                     | Some b ->
                       if Zarith_shim.z_leb b Zarith_shim.z_zero
                       then Value
                              (inject_range None (Some Zarith_shim.z_zero))
                       else Value top
                     | None -> Value top))
            else let fmin =
                   Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ymin
                 in
                 (match y'.max with
                  | Some ymax ->
                    if Zarith_shim.z_eqb ymin ymax
                    then Value (scale fmin lhs)
                    else if Zarith_shim.z_leb ymax shift_cap
                         then let fmax =
                                Zarith_shim.z_pow (Zarith_shim.z_2p
                                  Zarith_shim.z_one) ymax
                              in
                              Value
                              (mul0 lhs { min = (Some fmin); max = (Some
                                fmax); rem = Zarith_shim.z_zero; modu =
                                fmin })
                         else Value
                                (mul0 lhs { min = (Some fmin); max = None;
                                  rem = Zarith_shim.z_zero; modu = fmin })
                  | None ->
                    Value
                      (mul0 lhs { min = (Some fmin); max = None; rem =
                        Zarith_shim.z_zero; modu = fmin }))
          | None -> Value top)

(** val shift_right_exact : itv -> Zarith_shim.z -> itv **)

let shift_right_exact lhs s =
  let mn = option_map0 (fun a -> Zarith_shim.z_shiftr a s) lhs.min in
  let mx = option_map0 (fun b -> Zarith_shim.z_shiftr b s) lhs.max in
  let f = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) s in
  if Zarith_shim.z_eqb (Zarith_shim.z_fmod lhs.modu f) Zarith_shim.z_zero
  then let m' = Zarith_shim.z_fdiv lhs.modu f in
       let r' = Zarith_shim.z_fmod (Zarith_shim.z_shiftr lhs.rem s) m' in
       { min = mn; max = mx; rem = r'; modu = m' }
  else inject_range mn mx

(** val shift_right : itv -> itv -> itv or_bottom **)

let shift_right lhs rhs =
  match narrow rhs (inject_range (Some Zarith_shim.z_zero) None) with
  | Bottom -> Bottom
  | Value y' ->
    (match y'.min with
     | Some ymin ->
       if Zarith_shim.z_gtb ymin shift_cap
       then let mn =
              option_map0 (fun a ->
                if Zarith_shim.z_ltb a Zarith_shim.z_zero
                then Zarith_shim.z_shiftr a shift_cap
                else Zarith_shim.z_zero) lhs.min
            in
            let mx =
              option_map0 (fun b ->
                if Zarith_shim.z_ltb b Zarith_shim.z_zero
                then Zarith_shim.z_opp Zarith_shim.z_one
                else Zarith_shim.z_shiftr b shift_cap) lhs.max
            in
            Value (inject_range mn mx)
       else (match y'.max with
             | Some ymax ->
               if Zarith_shim.z_eqb ymin ymax
               then Value (shift_right_exact lhs ymin)
               else if Zarith_shim.z_leb ymax shift_cap
                    then let mn =
                           option_map0 (fun a ->
                             if Zarith_shim.z_ltb a Zarith_shim.z_zero
                             then Zarith_shim.z_shiftr a ymin
                             else Zarith_shim.z_shiftr a ymax) lhs.min
                         in
                         let mx =
                           option_map0 (fun b ->
                             if Zarith_shim.z_ltb b Zarith_shim.z_zero
                             then Zarith_shim.z_shiftr b ymax
                             else Zarith_shim.z_shiftr b ymin) lhs.max
                         in
                         Value (inject_range mn mx)
                    else let mn =
                           option_map0 (fun a ->
                             if Zarith_shim.z_ltb a Zarith_shim.z_zero
                             then Zarith_shim.z_shiftr a ymin
                             else Zarith_shim.z_zero) lhs.min
                         in
                         let mx =
                           option_map0 (fun b ->
                             if Zarith_shim.z_ltb b Zarith_shim.z_zero
                             then Zarith_shim.z_opp Zarith_shim.z_one
                             else Zarith_shim.z_shiftr b ymin) lhs.max
                         in
                         Value (inject_range mn mx)
             | None ->
               let mn =
                 option_map0 (fun a ->
                   if Zarith_shim.z_ltb a Zarith_shim.z_zero
                   then Zarith_shim.z_shiftr a ymin
                   else Zarith_shim.z_zero) lhs.min
               in
               let mx =
                 option_map0 (fun b ->
                   if Zarith_shim.z_ltb b Zarith_shim.z_zero
                   then Zarith_shim.z_opp Zarith_shim.z_one
                   else Zarith_shim.z_shiftr b ymin) lhs.max
               in
               Value (inject_range mn mx))
     | None -> Value top)

(** val inv_truth : truth -> truth **)

let inv_truth = function
| True -> False
| False -> True
| Unknown -> Unknown

(** val forward_le : itv -> itv -> truth **)

let forward_le t1 t2 =
  match t1.max with
  | Some mx1 ->
    (match t2.min with
     | Some mn2 ->
       if Zarith_shim.z_leb mx1 mn2
       then True
       else (match t1.min with
             | Some mn1 ->
               (match t2.max with
                | Some mx2 ->
                  if Zarith_shim.z_gtb mn1 mx2 then False else Unknown
                | None -> Unknown)
             | None -> Unknown)
     | None ->
       (match t1.min with
        | Some mn1 ->
          (match t2.max with
           | Some mx2 -> if Zarith_shim.z_gtb mn1 mx2 then False else Unknown
           | None -> Unknown)
        | None -> Unknown))
  | None ->
    (match t1.min with
     | Some mn1 ->
       (match t2.max with
        | Some mx2 -> if Zarith_shim.z_gtb mn1 mx2 then False else Unknown
        | None -> Unknown)
     | None -> Unknown)

(** val forward_lt : itv -> itv -> truth **)

let forward_lt t1 t2 =
  match t1.max with
  | Some mx1 ->
    (match t2.min with
     | Some mn2 ->
       if Zarith_shim.z_ltb mx1 mn2
       then True
       else (match t1.min with
             | Some mn1 ->
               (match t2.max with
                | Some mx2 ->
                  if Zarith_shim.z_geb mn1 mx2 then False else Unknown
                | None -> Unknown)
             | None -> Unknown)
     | None ->
       (match t1.min with
        | Some mn1 ->
          (match t2.max with
           | Some mx2 -> if Zarith_shim.z_geb mn1 mx2 then False else Unknown
           | None -> Unknown)
        | None -> Unknown))
  | None ->
    (match t1.min with
     | Some mn1 ->
       (match t2.max with
        | Some mx2 -> if Zarith_shim.z_geb mn1 mx2 then False else Unknown
        | None -> Unknown)
     | None -> Unknown)

(** val forward_eq : itv -> itv -> truth **)

let forward_eq t1 t2 =
  match t1.min with
  | Some a1 ->
    (match t1.max with
     | Some b1 ->
       (match t2.min with
        | Some a2 ->
          (match t2.max with
           | Some b2 ->
             if (&&)
                  ((&&) (Zarith_shim.z_eqb a1 b1) (Zarith_shim.z_eqb a2 b2))
                  (Zarith_shim.z_eqb a1 a2)
             then True
             else (match narrow t1 t2 with
                   | Bottom -> False
                   | Value _ -> Unknown)
           | None ->
             (match narrow t1 t2 with
              | Bottom -> False
              | Value _ -> Unknown))
        | None ->
          (match narrow t1 t2 with
           | Bottom -> False
           | Value _ -> Unknown))
     | None -> (match narrow t1 t2 with
                | Bottom -> False
                | Value _ -> Unknown))
  | None -> (match narrow t1 t2 with
             | Bottom -> False
             | Value _ -> Unknown)

(** val forward_comp : relation -> itv -> itv -> truth **)

let forward_comp op t1 t2 =
  match op with
  | Lt -> forward_lt t1 t2
  | Le -> forward_le t1 t2
  | Gt -> forward_lt t2 t1
  | Ge -> forward_le t2 t1
  | Eq -> forward_eq t1 t2
  | Ne -> inv_truth (forward_eq t1 t2)

(** val diff_if_one : itv -> itv -> itv or_bottom **)

let diff_if_one l r =
  match r.min with
  | Some a ->
    (match r.max with
     | Some b ->
       if Zarith_shim.z_eqb a b
       then (match l.min with
             | Some mn ->
               if Zarith_shim.z_eqb mn a
               then make_or_bottom (Some (Zarith_shim.z_add mn l.modu)) l.max
                      l.rem l.modu
               else (match l.max with
                     | Some mx ->
                       if Zarith_shim.z_eqb mx a
                       then make_or_bottom l.min (Some
                              (Zarith_shim.z_sub mx l.modu)) l.rem l.modu
                       else Value l
                     | None -> Value l)
             | None ->
               (match l.max with
                | Some mx ->
                  if Zarith_shim.z_eqb mx a
                  then make_or_bottom l.min (Some
                         (Zarith_shim.z_sub mx l.modu)) l.rem l.modu
                  else Value l
                | None -> Value l))
       else Value l
     | None -> Value l)
  | None -> Value l

(** val backward_comp_left : relation -> itv -> itv -> itv or_bottom **)

let backward_comp_left op l r =
  match op with
  | Lt -> narrow l (inject_range None (option_map0 Zarith_shim.z_pred r.max))
  | Le -> narrow l (inject_range None r.max)
  | Gt -> narrow l (inject_range (option_map0 Zarith_shim.z_succ r.min) None)
  | Ge -> narrow l (inject_range r.min None)
  | Eq -> narrow l r
  | Ne -> diff_if_one l r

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

(** val narrow0 :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom0 **)

let narrow0 prec emax v1 v2 =
  match v1 with
  | FNaN ->
    (match v2 with
     | FNaN -> Value0 FNaN
     | FItv (_, _, n2) -> if n2 then Value0 FNaN else Bottom0)
  | FItv (lo1, hi1, n1) ->
    (match v2 with
     | FNaN -> if n1 then Value0 FNaN else Bottom0
     | FItv (lo2, hi2, n2) ->
       let lo = flt_max prec emax lo1 lo2 in
       let hi = flt_min prec emax hi1 hi2 in
       let hn = (&&) n1 n2 in
       if flt_leb prec emax lo hi
       then Value0 (FItv (lo, hi, hn))
       else if hn then Value0 FNaN else Bottom0)

(** val forward_cast_gen :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval
    -> fval **)

let forward_cast_gen p1 e1 p2 e2 = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  FItv ((Float_shim.f_conv p1 e1 p2 e2 Float_shim.NE lo),
    (Float_shim.f_conv p1 e1 p2 e2 Float_shim.NE hi), hn)

(** val forward_cast_s2d : fval -> fval **)

let forward_cast_s2d v =
  forward_cast_gen (prec_of Single) (emax_of Single) (prec_of Double)
    (emax_of Double) v

(** val forward_cast_d2s : fval -> fval **)

let forward_cast_d2s v =
  forward_cast_gen (prec_of Double) (emax_of Double) (prec_of Single)
    (emax_of Single) v

(** val forward_cast_id : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let forward_cast_id _ _ v =
  v

(** val cast_int_to_float :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z
    option -> fval **)

let cast_int_to_float prec emax lo_opt hi_opt =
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

(** val min_int : bool -> Zarith_shim.z -> Zarith_shim.z **)

let min_int signed0 size0 =
  if signed0
  then Zarith_shim.z_opp
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub size0 Zarith_shim.z_one))
  else Zarith_shim.z_zero

(** val max_int : bool -> Zarith_shim.z -> Zarith_shim.z **)

let max_int signed0 size0 =
  if signed0
  then Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub size0 Zarith_shim.z_one))
         Zarith_shim.z_one
  else Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) size0)
         Zarith_shim.z_one

type trunc_bound =
| TB_Underflow
| TB_InRange of Zarith_shim.z
| TB_Overflow

(** val classify_trunc_bound :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> flt ->
    trunc_bound **)

let classify_trunc_bound prec emax min_i max_i x =
  match (fun _ _ -> Float_shim.f_trunc_to_Z) prec emax x with
  | Some z0 ->
    if Zarith_shim.z_ltb z0 min_i
    then TB_Underflow
    else if Zarith_shim.z_ltb max_i z0 then TB_Overflow else TB_InRange z0
  | None ->
    if (fun _ _ -> Float_shim.f_sign) prec emax x
    then TB_Underflow
    else TB_Overflow

(** val cast_float_to_int :
    Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z -> fval ->
    (Zarith_shim.z * Zarith_shim.z) or_bottom0 **)

let cast_float_to_int prec emax signed0 size0 v =
  if Zarith_shim.z_leb size0 Zarith_shim.z_zero
  then Bottom0
  else (match v with
        | FNaN -> Bottom0
        | FItv (lo, hi, _) ->
          let min_i = min_int signed0 size0 in
          let max_i = max_int signed0 size0 in
          (match classify_trunc_bound prec emax min_i max_i lo with
           | TB_Underflow ->
             (match classify_trunc_bound prec emax min_i max_i hi with
              | TB_Underflow -> Bottom0
              | TB_InRange b -> Value0 (min_i, b)
              | TB_Overflow -> Value0 (min_i, max_i))
           | TB_InRange a ->
             (match classify_trunc_bound prec emax min_i max_i hi with
              | TB_Underflow -> Bottom0
              | TB_InRange b ->
                if Zarith_shim.z_leb a b then Value0 (a, b) else Bottom0
              | TB_Overflow -> Value0 (a, max_i))
           | TB_Overflow -> Bottom0))

type 'a or_bottom1 =
| Bottom1
| Value1 of 'a

type ival_in =
| IBot
| IRange of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z

(** val ival_in_is_bottom : ival_in -> bool **)

let ival_in_is_bottom = function
| IBot -> true
| IRange (_, _, _, _) -> false

(** val round_up_mod :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_up_mod x rem0 modu0 =
  Zarith_shim.z_add x (Zarith_shim.z_fmod (Zarith_shim.z_sub rem0 x) modu0)

(** val round_down_mod :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let round_down_mod x rem0 modu0 =
  Zarith_shim.z_sub x (Zarith_shim.z_fmod (Zarith_shim.z_sub x rem0) modu0)

(** val extract_shift :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let extract_shift le start stop size0 =
  if le
  then start
  else Zarith_shim.z_sub (Zarith_shim.z_sub size0 Zarith_shim.z_one) stop

(** val place_shift :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let place_shift le a b w_dst =
  if le
  then a
  else Zarith_shim.z_sub (Zarith_shim.z_sub w_dst Zarith_shim.z_one) b

type base_validity =
| VInvalid
| VEmpty
| VKnown of Zarith_shim.z * Zarith_shim.z
| VUnknown of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| VVariable of bool * Zarith_shim.z * Zarith_shim.z

type tr_offset =
| TrInvalid
| TrSet of Zarith_shim.z list
| TrInterval of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| TrOverlap of Zarith_shim.z * Zarith_shim.z

(** val size_from_validity : base_validity -> Zarith_shim.z or_bottom1 **)

let size_from_validity = function
| VInvalid -> Bottom1
| VEmpty -> Value1 Zarith_shim.z_zero
| VKnown (_, hi) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero
       (Zarith_shim.z_add hi Zarith_shim.z_one)
  then Value1 (Zarith_shim.z_add hi Zarith_shim.z_one)
  else Bottom1
| VUnknown (_, _, max_hi) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero
       (Zarith_shim.z_add max_hi Zarith_shim.z_one)
  then Value1 (Zarith_shim.z_add max_hi Zarith_shim.z_one)
  else Bottom1
| VVariable (_, _, max_alloc) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero
       (Zarith_shim.z_add max_alloc Zarith_shim.z_one)
  then Value1 (Zarith_shim.z_add max_alloc Zarith_shim.z_one)
  else Bottom1

(** val validity_bounds :
    base_validity -> (Zarith_shim.z * Zarith_shim.z) option **)

let validity_bounds = function
| VKnown (lo, hi) -> if Zarith_shim.z_leb lo hi then Some (lo, hi) else None
| VUnknown (lo, _, max_hi) ->
  if Zarith_shim.z_leb lo max_hi then Some (lo, max_hi) else None
| VVariable (_, _, max_alloc) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero max_alloc
  then Some (Zarith_shim.z_zero, max_alloc)
  else None
| _ -> None

(** val trim_by_validity :
    ival_in -> Zarith_shim.z -> base_validity -> tr_offset **)

let trim_by_validity iv size0 val0 =
  if Zarith_shim.z_leb size0 Zarith_shim.z_zero
  then TrInvalid
  else (match validity_bounds val0 with
        | Some p ->
          let (vmin, vmax) = p in
          let omax0 =
            Zarith_shim.z_add (Zarith_shim.z_sub vmax size0) Zarith_shim.z_one
          in
          if Zarith_shim.z_ltb omax0 vmin
          then TrInvalid
          else (match iv with
                | IBot -> TrInvalid
                | IRange (lo_opt, hi_opt, rem0, modu0) ->
                  if Zarith_shim.z_leb modu0 Zarith_shim.z_zero
                  then TrInvalid
                  else let raw_lo =
                         match lo_opt with
                         | Some a -> Zarith_shim.z_max a vmin
                         | None -> vmin
                       in
                       let raw_hi =
                         match hi_opt with
                         | Some b -> Zarith_shim.z_min b omax0
                         | None -> omax0
                       in
                       let lo = round_up_mod raw_lo rem0 modu0 in
                       let hi = round_down_mod raw_hi rem0 modu0 in
                       if Zarith_shim.z_ltb hi lo
                       then TrInvalid
                       else if Zarith_shim.z_eqb lo hi
                            then TrSet (lo :: [])
                            else if Zarith_shim.z_leb size0 modu0
                                 then TrInterval (lo, hi, modu0)
                                 else TrOverlap (lo,
                                        (Zarith_shim.z_sub
                                          (Zarith_shim.z_add hi size0)
                                          Zarith_shim.z_one)))
        | None -> TrInvalid)

type crel =
| CLt
| CLe
| CGt
| CGe
| CEq
| CNe

(** val crel_to_ival : crel -> relation **)

let crel_to_ival = function
| CLt -> Lt
| CLe -> Le
| CGt -> Gt
| CGe -> Ge
| CEq -> Eq
| CNe -> Ne

(** val crel_to_fval : crel -> relation0 **)

let crel_to_fval = function
| CLt -> Lt0
| CLe -> Le0
| CGt -> Gt0
| CGe -> Ge0
| CEq -> Eq0
| CNe -> Ne0

type ctruth =
| CTTrue
| CTFalse
| CTUnknown

(** val ctruth_of_ival : truth -> ctruth **)

let ctruth_of_ival = function
| True -> CTTrue
| False -> CTFalse
| Unknown -> CTUnknown

(** val ctruth_of_fval : truth0 -> ctruth **)

let ctruth_of_fval = function
| True0 -> CTTrue
| False0 -> CTFalse
| Unknown0 -> CTUnknown

type 'a atruth =
| TTrue
| TFalse
| TUnknown of 'a

type int_set = Zarith_shim.z list

(** val default_small_cardinal : Zarith_shim.z **)

let default_small_cardinal =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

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

(** val map_lookup : base_id -> (base_id * ival) list -> ival option **)

let rec map_lookup b = function
| [] -> None
| p :: rest ->
  let (k, v) = p in
  if Zarith_shim.z_eqb k b
  then Some v
  else if Zarith_shim.z_ltb b k then None else map_lookup b rest

type binop =
| BPlusA
| BMinusA
| BMult
| BDiv
| BMod
| BShiftlt
| BShiftrt
| BBAnd
| BBOr
| BBXor
| BLt
| BGt
| BLe
| BGe
| BEq
| BNe
| BPlusPI of Zarith_shim.z
| BMinusPI of Zarith_shim.z
| BMinusPP of Zarith_shim.z

type ikind = { ik_size : Zarith_shim.z; ik_signed : bool }

(** val is_singleton : Zarith_shim.z -> int_set **)

let is_singleton z0 =
  z0 :: []

(** val is_insert : Zarith_shim.z -> int_set -> int_set **)

let rec is_insert z0 = function
| [] -> z0 :: []
| x :: xs ->
  if Zarith_shim.z_ltb z0 x
  then z0 :: (x :: xs)
  else if Zarith_shim.z_eqb z0 x then x :: xs else x :: (is_insert z0 xs)

(** val is_of_list : Zarith_shim.z list -> int_set **)

let rec is_of_list = function
| [] -> []
| x :: xs -> is_insert x (is_of_list xs)

(** val is_last : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec is_last d = function
| [] -> d
| x :: xs -> is_last x xs

(** val gcd_diffs :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec gcd_diffs base acc = function
| [] -> acc
| y :: ys ->
  gcd_diffs base (Zarith_shim.z_gcd acc (Zarith_shim.z_sub y base)) ys

(** val is_to_itv : int_set -> itv **)

let is_to_itv = function
| [] -> top
| x :: xs ->
  (match xs with
   | [] -> inject_singleton x
   | _ :: _ ->
     let mx = is_last x xs in
     let g = gcd_diffs x Zarith_shim.z_zero xs in
     let m =
       if Zarith_shim.z_leb g Zarith_shim.z_zero then Zarith_shim.z_one else g
     in
     let r = Zarith_shim.z_fmod x m in
     { min = (Some x); max = (Some mx); rem = r; modu = m })

(** val is_promote_or_set : Zarith_shim.z -> int_set -> ival **)

let is_promote_or_set sc s =
  if Zarith_shim.z_leb
       ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
         (length s))
       sc
  then ISet s
  else ITop (is_to_itv s)

(** val iv_inject_singleton : Zarith_shim.z -> Zarith_shim.z -> ival **)

let iv_inject_singleton sc z0 =
  is_promote_or_set sc (is_singleton z0)

(** val iv_inject_set : Zarith_shim.z -> Zarith_shim.z list -> ival **)

let iv_inject_set sc l =
  is_promote_or_set sc (is_of_list l)



(** val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec sorted_mem_b x = function
| [] -> false
| y :: ys ->
  if Zarith_shim.z_eqb x y
  then true
  else if Zarith_shim.z_ltb x y then false else sorted_mem_b x ys

(** val sorted_remove :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec sorted_remove x = function
| [] -> []
| y :: ys ->
  if Zarith_shim.z_ltb x y
  then y :: ys
  else if Zarith_shim.z_eqb x y then ys else y :: (sorted_remove x ys)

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

(** val sorted_inter :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec sorted_inter l1 l2 =
  match l1 with
  | [] -> []
  | x :: xs ->
    let rec aux = function
    | [] -> []
    | y :: ys ->
      if Zarith_shim.z_ltb x y
      then sorted_inter xs (y :: ys)
      else if Zarith_shim.z_eqb x y then x :: (sorted_inter xs ys) else aux ys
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

(** val bs_singleton : base_id -> base_set **)

let bs_singleton b =
  if Zarith_shim.z_ltb Zarith_shim.z_zero b then BSFin (b :: []) else BSFin []

(** val bs_mem_b : base_id -> base_set -> bool **)

let bs_mem_b b = function
| BSTop -> Zarith_shim.z_ltb Zarith_shim.z_zero b
| BSFin l -> sorted_mem_b b l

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

(** val bs_inter : base_set -> base_set -> base_set **)

let bs_inter bs1 bs2 =
  match bs1 with
  | BSTop -> bs2
  | BSFin l1 ->
    (match bs2 with
     | BSTop -> bs1
     | BSFin l2 -> BSFin (sorted_inter l1 l2))

(** val cv_map_insert :
    base_id -> ival -> (base_id * ival) list -> (base_id * ival) list **)

let rec cv_map_insert b iv = function
| [] -> (b, iv) :: []
| p :: rest ->
  let (k, v) = p in
  if Zarith_shim.z_ltb b k
  then (b, iv) :: ((k, v) :: rest)
  else if Zarith_shim.z_eqb b k
       then (b, iv) :: rest
       else (k, v) :: (cv_map_insert b iv rest)

(** val cv_map_remove :
    base_id -> (base_id * ival) list -> (base_id * ival) list **)

let rec cv_map_remove b = function
| [] -> []
| p :: rest ->
  let (k, v) = p in
  if Zarith_shim.z_ltb b k
  then (k, v) :: rest
  else if Zarith_shim.z_eqb b k
       then rest
       else (k, v) :: (cv_map_remove b rest)

(** val cv_map_filter :
    (base_id -> bool) -> (base_id * ival) list -> (base_id * ival) list **)

let cv_map_filter p m =
  filter (fun kv -> p (fst kv)) m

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

(** val ival_is_bottom_b : ival -> bool **)

let ival_is_bottom_b = function
| ISet s -> (match s with
             | [] -> true
             | _ :: _ -> false)
| _ -> false

(** val ival_is_int_only_b : ival -> bool **)

let ival_is_int_only_b = function
| ISet _ -> true
| ITop _ -> true
| _ -> false

(** val ival_contains_zero_b : ival -> bool **)

let ival_contains_zero_b = function
| ISet s -> sorted_mem_b Zarith_shim.z_zero s
| IFloat32 fv ->
  contains_a_zero (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv
| IFloat64 fv ->
  contains_a_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv
| ITop iv -> mem Zarith_shim.z_zero iv

(** val ival_contains_non_zero_b : ival -> bool **)

let ival_contains_non_zero_b = function
| ISet s ->
  existsb (fun z0 -> negb (Zarith_shim.z_eqb z0 Zarith_shim.z_zero)) s
| IFloat32 fv ->
  contains_non_zero (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv
| IFloat64 fv ->
  contains_non_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv
| ITop iv ->
  (match iv.min with
   | Some z0 ->
     (Zarith_shim.z_case
        (fun _ ->
        match iv.max with
        | Some z1 ->
          (Zarith_shim.z_case
             (fun _ -> false)
             (fun _ -> true)
             (fun _ -> true)
             z1)
        | None -> true)
        (fun _ -> true)
        (fun _ -> true)
        z0)
   | None -> true)

(** val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec list_last_Z d = function
| [] -> d
| x :: xs -> list_last_Z x xs

(** val int_set_to_itv : int_set -> itv **)

let int_set_to_itv = function
| [] -> top
| x :: xs -> inject_range (Some x) (Some (list_last_Z x xs))

(** val ival_to_itv_over : ival -> itv **)

let ival_to_itv_over = function
| ISet s -> int_set_to_itv s
| ITop iv -> iv
| _ -> top

(** val cv_bottom : cval **)

let cv_bottom =
  CVMap []

(** val cv_top : cval **)

let cv_top =
  CVTop (BSTop, Zarith_shim.z_zero)

(** val cv_singleton_zero : cval **)

let cv_singleton_zero =
  CVMap ((base_null, (ISet (Zarith_shim.z_zero :: []))) :: [])

(** val cv_inject_int : Zarith_shim.z -> cval **)

let cv_inject_int z0 =
  CVMap ((base_null, (ISet (z0 :: []))) :: [])

(** val cv_inject_ival : ival -> cval **)

let cv_inject_ival iv =
  if ival_is_bottom_b iv then cv_bottom else CVMap ((base_null, iv) :: [])

(** val cv_inject_float32 : fval -> cval **)

let cv_inject_float32 fv =
  CVMap ((base_null, (IFloat32 fv)) :: [])

(** val cv_inject_float64 : fval -> cval **)

let cv_inject_float64 fv =
  CVMap ((base_null, (IFloat64 fv)) :: [])

(** val cv_inject_ptr : base_id -> ival -> cval **)

let cv_inject_ptr b ofs =
  if Zarith_shim.z_ltb b Zarith_shim.z_zero
  then cv_bottom
  else if Zarith_shim.z_eqb b base_null
       then cv_inject_ival ofs
       else if ival_is_bottom_b ofs
            then cv_bottom
            else if ival_is_int_only_b ofs
                 then CVMap ((b, ofs) :: [])
                 else CVTop ((bs_singleton b), Zarith_shim.z_zero)

(** val cv_is_bottom : cval -> bool **)

let cv_is_bottom = function
| CVTop (_, _) -> false
| CVMap m -> (match m with
              | [] -> true
              | _ :: _ -> false)

(** val cv_contains_zero : cval -> bool **)

let cv_contains_zero = function
| CVTop (_, _) -> true
| CVMap m ->
  (match map_lookup base_null m with
   | Some iv -> ival_contains_zero_b iv
   | None -> false)

(** val cv_contains_non_zero : cval -> bool **)

let cv_contains_non_zero = function
| CVTop (_, _) -> true
| CVMap m ->
  (match m with
   | [] -> false
   | p :: l ->
     let (b, iv) = p in
     (match l with
      | [] ->
        if Zarith_shim.z_eqb b base_null
        then ival_contains_non_zero_b iv
        else true
      | _ :: _ -> true))

(** val cv_topify_with_origin : origin -> cval -> cval **)

let cv_topify_with_origin org = function
| CVTop (bs, _) -> CVTop (bs, org)
| CVMap m ->
  (match m with
   | [] -> cv_bottom
   | _ :: _ -> CVTop ((cv_map_bases m), org))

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

(** val cv_lat_iv_join : Zarith_shim.z -> ival -> ival -> ival option **)

let cv_lat_iv_join sc v1 v2 =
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

(** val iv_narrow : ival -> ival -> ival **)

let iv_narrow v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> ISet []
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> ISet []
           | _ :: _ -> ISet (sorted_inter s s2))
        | IFloat32 fv ->
          if (&&) (sorted_mem_b Zarith_shim.z_zero s)
               (contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv)
          then IFloat32
                 (singleton (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p Zarith_shim.z_one)))))))
                   (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p1
                     Zarith_shim.z_one)))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p
                     Zarith_shim.z_one)))))))))
          else ISet []
        | IFloat64 fv ->
          if (&&) (sorted_mem_b Zarith_shim.z_zero s)
               (contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                 Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p
                 Zarith_shim.z_one)))))))))) fv)
          then IFloat64
                 (singleton (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                   Zarith_shim.z_one))))))))))
                   (flt_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                     (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                     Zarith_shim.z_one))))) (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     Zarith_shim.z_one))))))))))))
          else ISet []
        | ITop iv2 -> ISet (filter (fun z0 -> mem z0 iv2) s)))
  | IFloat32 fv ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> ISet []
        | _ :: _ ->
          if (&&) (sorted_mem_b Zarith_shim.z_zero s)
               (contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv)
          then IFloat32
                 (singleton (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p Zarith_shim.z_one)))))))
                   (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p1
                     Zarith_shim.z_one)))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p
                     Zarith_shim.z_one)))))))))
          else ISet [])
     | IFloat32 fv2 ->
       (match narrow0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one))))))) fv fv2 with
        | Bottom0 -> ISet []
        | Value0 fv0 -> IFloat32 fv0)
     | IFloat64 _ -> ISet []
     | ITop iv ->
       if (&&) (mem Zarith_shim.z_zero iv)
            (contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv)
       then IFloat32
              (singleton (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one)))))))
                (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p Zarith_shim.z_one)))))))))
       else ISet [])
  | IFloat64 fv ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> ISet []
        | _ :: _ ->
          if (&&) (sorted_mem_b Zarith_shim.z_zero s)
               (contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                 Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p
                 Zarith_shim.z_one)))))))))) fv)
          then IFloat64
                 (singleton (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                   Zarith_shim.z_one))))))))))
                   (flt_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                     (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                     Zarith_shim.z_one))))) (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     Zarith_shim.z_one))))))))))))
          else ISet [])
     | IFloat32 _ -> ISet []
     | IFloat64 fv2 ->
       (match narrow0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv fv2 with
        | Bottom0 -> ISet []
        | Value0 fv0 -> IFloat64 fv0)
     | ITop iv ->
       if (&&) (mem Zarith_shim.z_zero iv)
            (contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
              Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
              fv)
       then IFloat64
              (singleton (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one))))))))))
                (flt_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                  Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                  Zarith_shim.z_one))))))))))))
       else ISet [])
  | ITop iv ->
    (match v2 with
     | ISet s2 ->
       (match s2 with
        | [] -> ISet []
        | _ :: _ -> ISet (filter (fun z0 -> mem z0 iv) s2))
     | IFloat32 fv ->
       if (&&) (mem Zarith_shim.z_zero iv)
            (contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv)
       then IFloat32
              (singleton (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one)))))))
                (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p Zarith_shim.z_one)))))))))
       else ISet []
     | IFloat64 fv ->
       if (&&) (mem Zarith_shim.z_zero iv)
            (contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
              Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
              fv)
       then IFloat64
              (singleton (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one))))))))))
                (flt_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                  Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                  Zarith_shim.z_one))))))))))))
       else ISet []
     | ITop iv2 ->
       (match narrow iv iv2 with
        | Bottom -> ISet []
        | Value iv0 -> ITop iv0))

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

(** val cv_map_narrow :
    (base_id * ival) list -> (base_id * ival) list -> (base_id * ival) list **)

let rec cv_map_narrow m1 m2 =
  match m1 with
  | [] -> []
  | p :: rest1 ->
    let (k1, v1) = p in
    let rec aux = function
    | [] -> []
    | p0 :: rest2 ->
      let (k2, v2) = p0 in
      if Zarith_shim.z_ltb k1 k2
      then cv_map_narrow rest1 ((k2, v2) :: rest2)
      else if Zarith_shim.z_eqb k1 k2
           then let v = iv_narrow v1 v2 in
                if ival_is_bottom_b v
                then cv_map_narrow rest1 rest2
                else (k1, v) :: (cv_map_narrow rest1 rest2)
           else aux rest2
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
             (match cv_map_merge_opt (cv_lat_iv_join sc) m1 m2 with
              | Some m -> CVMap m
              | None ->
                CVTop ((bs_union (cv_map_bases m1) (cv_map_bases m2)),
                  Zarith_shim.z_zero)))))

(** val cv_narrow : cval -> cval -> cval **)

let cv_narrow v1 v2 =
  match v1 with
  | CVTop (bs1, o1) ->
    (match v2 with
     | CVTop (bs2, _) -> CVTop ((bs_inter bs1 bs2), o1)
     | CVMap m2 ->
       (match m2 with
        | [] -> cv_bottom
        | _ :: _ ->
          CVMap
            (cv_map_filter (fun b ->
              (||) (Zarith_shim.z_eqb b base_null) (bs_mem_b b bs1)) m2)))
  | CVMap m1 ->
    (match m1 with
     | [] -> cv_bottom
     | _ :: _ ->
       (match v2 with
        | CVTop (bs2, _) ->
          CVMap
            (cv_map_filter (fun b ->
              (||) (Zarith_shim.z_eqb b base_null) (bs_mem_b b bs2)) m1)
        | CVMap m2 ->
          (match m2 with
           | [] -> cv_bottom
           | _ :: _ -> CVMap (cv_map_narrow m1 m2))))

(** val split_int_set : int_set -> (int_set * int_set) option **)

let split_int_set s =
  if Nat.leb (length s) (Stdlib.succ 0)
  then None
  else Some ((firstn (Nat.div (length s) (Stdlib.succ (Stdlib.succ 0))) s),
         (skipn (Nat.div (length s) (Stdlib.succ (Stdlib.succ 0))) s))

(** val split_itv : itv -> (itv * itv) option **)

let split_itv t0 =
  let r = t0.rem in
  let m = t0.modu in
  (match t0.min with
   | Some a ->
     (match t0.max with
      | Some b ->
        if Zarith_shim.z_ltb a b
        then let mid =
               Zarith_shim.z_fdiv (Zarith_shim.z_add a b) (Zarith_shim.z_2p
                 Zarith_shim.z_one)
             in
             let hi1 = round_down_to_r mid r m in
             Some ({ min = (Some a); max = (Some hi1); rem = r; modu = m },
             { min = (Some (Zarith_shim.z_add hi1 m)); max = (Some b); rem =
             r; modu = m })
        else None
      | None ->
        Some ({ min = (Some a); max = (Some a); rem = r; modu = m }, { min =
          (Some (Zarith_shim.z_add a m)); max = None; rem = r; modu = m }))
   | None ->
     (match t0.max with
      | Some b ->
        Some ({ min = None; max = (Some (Zarith_shim.z_sub b m)); rem = r;
          modu = m }, { min = (Some b); max = (Some b); rem = r; modu = m })
      | None ->
        Some ({ min = None; max = (Some (Zarith_shim.z_sub r m)); rem = r;
          modu = m }, { min = (Some r); max = None; rem = r; modu = m })))

(** val flt_midpoint : Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt **)

let flt_midpoint prec emax lo hi =
  let half =
    Float_shim.f_div prec emax Float_shim.NE
      (Float_shim.f_of_Z prec emax Float_shim.NE Zarith_shim.z_one)
      (Float_shim.f_of_Z prec emax Float_shim.NE (Zarith_shim.z_2p
        Zarith_shim.z_one))
  in
  Float_shim.f_add prec emax Float_shim.NE
    (Float_shim.f_mul prec emax Float_shim.NE lo half)
    (Float_shim.f_mul prec emax Float_shim.NE hi half)

(** val split_fval :
    Zarith_shim.z -> Zarith_shim.z -> fval -> (fval * fval) option **)

let split_fval prec emax = function
| FNaN -> None
| FItv (lo, hi, b) ->
  if b
  then Some (FNaN, (FItv (lo, hi, false)))
  else if negb (flt_ltb prec emax lo hi)
       then None
       else if flt_eqb prec emax lo (flt_neg_inf prec emax)
            then Some ((FItv (lo, lo, false)), (FItv
                   ((Float_shim.f_next prec emax lo), hi, false)))
            else if flt_eqb prec emax hi (flt_pos_inf prec emax)
                 then Some ((FItv (lo, (Float_shim.f_prev prec emax hi),
                        false)), (FItv (hi, hi, false)))
                 else if (&&) (flt_leb prec emax lo (flt_neg_zero prec emax))
                           (flt_leb prec emax (flt_pos_zero prec emax) hi)
                      then Some ((FItv (lo, (flt_neg_zero prec emax), false)),
                             (FItv ((flt_pos_zero prec emax), hi, false)))
                      else let m = flt_midpoint prec emax lo hi in
                           if (&&)
                                ((&&)
                                  (negb
                                    ((fun _ _ -> Float_shim.f_is_nan) prec
                                      emax m))
                                  (flt_leb prec emax lo m))
                                (flt_ltb prec emax m hi)
                           then Some ((FItv (lo, m, false)), (FItv
                                  ((Float_shim.f_next prec emax m), hi,
                                  false)))
                           else Some ((FItv (lo, lo, false)), (FItv
                                  ((Float_shim.f_next prec emax lo), hi,
                                  false)))

(** val split_ival : ival -> (ival * ival) option **)

let split_ival = function
| ISet s ->
  (match split_int_set s with
   | Some p -> let (s1, s2) = p in Some ((ISet s1), (ISet s2))
   | None -> None)
| IFloat32 fv ->
  (match split_fval (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) fv with
   | Some p -> let (fv1, fv2) = p in Some ((IFloat32 fv1), (IFloat32 fv2))
   | None -> None)
| IFloat64 fv ->
  (match split_fval (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv with
   | Some p -> let (fv1, fv2) = p in Some ((IFloat64 fv1), (IFloat64 fv2))
   | None -> None)
| ITop t0 ->
  (match split_itv t0 with
   | Some p -> let (t1, t2) = p in Some ((ITop t1), (ITop t2))
   | None -> None)

(** val split_cval : cval -> (cval * cval) option **)

let split_cval = function
| CVTop (_, _) -> None
| CVMap m ->
  (match m with
   | [] -> None
   | p :: l ->
     let (b, iv) = p in
     (match l with
      | [] ->
        (match split_ival iv with
         | Some p0 ->
           let (iv1, iv2) = p0 in
           Some ((CVMap ((b, iv1) :: [])), (CVMap ((b, iv2) :: [])))
         | None -> None)
      | _ :: _ ->
        let k = Nat.div (length m) (Stdlib.succ (Stdlib.succ 0)) in
        Some ((CVMap (firstn k m)), (CVMap (skipn k m)))))

(** val can_subdivide_cval : cval -> bool **)

let can_subdivide_cval v =
  match split_cval v with
  | Some _ -> true
  | None -> false

(** val split_env_list_raw : cval list -> cval list list **)

let rec split_env_list_raw = function
| [] -> [] :: []
| v :: rest ->
  let tails = split_env_list_raw rest in
  (match split_cval v with
   | Some p ->
     let (v1, v2) = p in
     app (map (fun x -> v1 :: x) tails) (map (fun x -> v2 :: x) tails)
   | None -> map (fun x -> v :: x) tails)

(** val split_env_list : cval list -> cval list list option **)

let split_env_list vs =
  let res1 = split_env_list_raw vs in
  if Nat.leb (length res1) (Stdlib.succ 0) then None else Some res1

(** val enum_itv_step :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    list **)

let rec enum_itv_step fuel cur b m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun fuel' ->
    if Zarith_shim.z_leb cur b
    then cur :: (enum_itv_step fuel' (Zarith_shim.z_add cur m) b m)
    else [])
    fuel

(** val enumerate_ival : int -> ival -> ival list **)

let enumerate_ival upto iv = match iv with
| ISet s ->
  if Nat.leb (length s) upto
  then map (fun z0 -> ISet (z0 :: [])) s
  else iv :: []
| ITop t0 ->
  (match t0.min with
   | Some a ->
     (match t0.max with
      | Some b ->
        let m = t0.modu in
        let count =
          Zarith_shim.z_add (Zarith_shim.z_fdiv (Zarith_shim.z_sub b a) m)
            Zarith_shim.z_one
        in
        if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero m)
             (Zarith_shim.z_leb count
               ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                 upto))
        then map (fun z0 -> ISet (z0 :: []))
               (enum_itv_step
                 ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   count)
                 a b m)
        else iv :: []
      | None -> iv :: [])
   | None -> iv :: [])
| _ -> iv :: []

(** val enumerate_cval : int -> cval -> cval list **)

let enumerate_cval upto v = match v with
| CVTop (_, _) -> v :: []
| CVMap m ->
  flat_map (fun kv ->
    map (fun iv' -> CVMap (((fst kv), iv') :: []))
      (enumerate_ival upto (snd kv)))
    m

type ascii =
| Ascii of bool * bool * bool * bool * bool * bool * bool * bool

type string =
| EmptyString
| String of ascii * string

(** val peq : Zarith_shim.z -> Zarith_shim.z -> bool **)

let peq =
  Coq_Pos.eq_dec

(** val zeq : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zeq =
  Coq_Z.eq_dec

(** val zlt : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zlt =
  z_lt_dec

(** val zle : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zle =
  z_le_gt_dec

(** val align : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let align n0 amount =
  Zarith_shim.z_mul
    (Zarith_shim.z_fdiv
      (Zarith_shim.z_sub (Zarith_shim.z_add n0 amount) Zarith_shim.z_one)
      amount)
    amount

(** val floor : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let floor n0 amount =
  Zarith_shim.z_mul (Zarith_shim.z_fdiv n0 amount) amount

(** val option_map1 : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map1 f = function
| Some y -> Some (f y)
| None -> None

(** val proj_sumbool : bool -> bool **)

let proj_sumbool = function
| true -> true
| false -> false

module PTree =
 struct
  type 'a tree' =
  | Node001 of 'a tree'
  | Node010 of 'a
  | Node011 of 'a * 'a tree'
  | Node100 of 'a tree'
  | Node101 of 'a tree' * 'a tree'
  | Node110 of 'a tree' * 'a
  | Node111 of 'a tree' * 'a * 'a tree'

  type 'a tree =
  | Empty
  | Nodes of 'a tree'

  type 'a t = 'a tree

  (** val empty : 'a1 t **)

  let empty =
    Empty

  (** val get' : Zarith_shim.z -> 'a1 tree' -> 'a1 option **)

  let rec get' p m =
    Zarith_shim.z_pos_case
      (fun q ->
      match m with
      | Node001 m' -> get' q m'
      | Node011 (_, m') -> get' q m'
      | Node101 (_, m') -> get' q m'
      | Node111 (_, _, m') -> get' q m'
      | _ -> None)
      (fun q ->
      match m with
      | Node100 m' -> get' q m'
      | Node101 (m', _) -> get' q m'
      | Node110 (m', _) -> get' q m'
      | Node111 (m', _, _) -> get' q m'
      | _ -> None)
      (fun _ ->
      match m with
      | Node010 x -> Some x
      | Node011 (x, _) -> Some x
      | Node110 (_, x) -> Some x
      | Node111 (_, x, _) -> Some x
      | _ -> None)
      p

  (** val get : Zarith_shim.z -> 'a1 tree -> 'a1 option **)

  let get p = function
  | Empty -> None
  | Nodes m' -> get' p m'
 end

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
    zshiftin (Coq_Z.odd x0)
      (rec0 ((fun a -> Zarith_shim.z_shiftr a Zarith_shim.z_one) x0)))
    (fun _ -> Zarith_shim.z_zero) x

(** val zsign_ext : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let zsign_ext n0 x =
  Coq_Z.iter (Zarith_shim.z_pred n0) (fun rec0 x0 ->
    zshiftin (Coq_Z.odd x0)
      (rec0 ((fun a -> Zarith_shim.z_shiftr a Zarith_shim.z_one) x0)))
    (fun x0 ->
    if (&&) (Coq_Z.odd x0) (proj_sumbool (zlt Zarith_shim.z_zero n0))
    then Zarith_shim.z_opp Zarith_shim.z_one
    else Zarith_shim.z_zero) x

(** val z_one_bits :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list **)

let rec z_one_bits n0 x i =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun m ->
    if Coq_Z.odd x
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

(** val ptr64 : bool **)

let ptr64 =
  true

(** val big_endian : bool **)

let big_endian =
  false

(** val align_int64 : Zarith_shim.z **)

let align_int64 =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val align_float64 : Zarith_shim.z **)

let align_float64 =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

type comparison0 =
| Ceq
| Cne
| Clt
| Cle
| Cgt
| Cge

(** val negate_comparison : comparison0 -> comparison0 **)

let negate_comparison = function
| Ceq -> Cne
| Cne -> Ceq
| Clt -> Cge
| Cle -> Cgt
| Cgt -> Cle
| Cge -> Clt

(** val swap_comparison : comparison0 -> comparison0 **)

let swap_comparison = function
| Clt -> Cgt
| Cle -> Cge
| Cgt -> Clt
| Cge -> Cle
| x -> x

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
    (let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
      wordsize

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
    Coq_Z.testbit (unsigned x) i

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

  (** val half_modulus : Zarith_shim.z **)

  let half_modulus =
    Zarith_shim.z_fdiv modulus (Zarith_shim.z_2p Zarith_shim.z_one)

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

  (** val mone : int **)

  let mone =
    repr (Zarith_shim.z_opp Zarith_shim.z_one)
 end

type errcode =
| MSG of string
| CTX of Zarith_shim.z
| POS of Zarith_shim.z

type errmsg = errcode list

(** val msg : string -> errmsg **)

let msg s =
  (MSG s) :: []

type 'a res =
| OK of 'a
| Error of errmsg

type float = binary64

type float32 = binary32

module Float =
 struct
  (** val of_bits : Int64.int -> float **)

  let of_bits b =
    b64_of_bits (Int64.unsigned b)
 end

module Float32 =
 struct
  (** val of_bits : Int.int -> float32 **)

  let of_bits b =
    b32_of_bits (Int.unsigned b)
 end

type ident = Zarith_shim.z

(** val ident_eq : Zarith_shim.z -> Zarith_shim.z -> bool **)

let ident_eq =
  peq

type calling_convention = { cc_vararg : Zarith_shim.z option;
                            cc_unproto : bool; cc_structret : bool }

type memory_chunk =
| Mbool
| Mint8signed
| Mint8unsigned
| Mint16signed
| Mint16unsigned
| Mint32
| Mint64
| Mfloat32
| Mfloat64
| Many32
| Many64

(** val mptr : memory_chunk **)

let mptr =
  if ptr64 then Mint64 else Mint32

(** val size_chunk : memory_chunk -> Zarith_shim.z **)

let size_chunk = function
| Mbool -> Zarith_shim.z_one
| Mint8signed -> Zarith_shim.z_one
| Mint8unsigned -> Zarith_shim.z_one
| Mint16signed -> (Zarith_shim.z_2p Zarith_shim.z_one)
| Mint16unsigned -> (Zarith_shim.z_2p Zarith_shim.z_one)
| Mint32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| Mfloat32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| Many32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

type signedness =
| Signed
| Unsigned

type intsize =
| I8
| I16
| I32
| IBool

type floatsize =
| F32
| F64

type attr = { attr_volatile : bool; attr_alignas : Zarith_shim.z option }

(** val noattr : attr **)

let noattr =
  { attr_volatile = false; attr_alignas = None }

type type0 =
| Tvoid
| Tint of intsize * signedness * attr
| Tlong of signedness * attr
| Tfloat of floatsize * attr
| Tpointer of type0 * attr
| Tarray of type0 * Zarith_shim.z * attr
| Tfunction of type0 list * type0 * calling_convention
| Tstruct of ident * attr
| Tunion of ident * attr

(** val intsize_eq : intsize -> intsize -> bool **)

let intsize_eq s1 s2 =
  match s1 with
  | I8 -> (match s2 with
           | I8 -> true
           | _ -> false)
  | I16 -> (match s2 with
            | I16 -> true
            | _ -> false)
  | I32 -> (match s2 with
            | I32 -> true
            | _ -> false)
  | IBool -> (match s2 with
              | IBool -> true
              | _ -> false)

(** val attr_of_type : type0 -> attr **)

let attr_of_type = function
| Tint (_, _, a) -> a
| Tlong (_, a) -> a
| Tfloat (_, a) -> a
| Tpointer (_, a) -> a
| Tarray (_, _, a) -> a
| Tstruct (_, a) -> a
| Tunion (_, a) -> a
| _ -> noattr

(** val change_attributes : (attr -> attr) -> type0 -> type0 **)

let change_attributes f ty = match ty with
| Tint (sz, si, a) -> Tint (sz, si, (f a))
| Tlong (si, a) -> Tlong (si, (f a))
| Tfloat (sz, a) -> Tfloat (sz, (f a))
| Tpointer (elt, a) -> Tpointer (elt, (f a))
| Tarray (elt, sz, a) -> Tarray (elt, sz, (f a))
| Tstruct (id, a) -> Tstruct (id, (f a))
| Tunion (id, a) -> Tunion (id, (f a))
| _ -> ty

(** val remove_attributes : type0 -> type0 **)

let remove_attributes ty =
  change_attributes (fun _ -> noattr) ty

(** val bitsize_intsize : intsize -> Zarith_shim.z **)

let bitsize_intsize = function
| I8 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| I16 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| I32 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| IBool -> Zarith_shim.z_one

type struct_or_union =
| Struct
| Union

type member =
| Member_plain of ident * type0
| Member_bitfield of ident * intsize * signedness * attr * Zarith_shim.z
   * bool

type members = member list

(** val name_member : member -> ident **)

let name_member = function
| Member_plain (id, _) -> id
| Member_bitfield (id, _, _, _, _, _) -> id

type composite = { co_su : struct_or_union; co_members : members;
                   co_attr : attr; co_sizeof : Zarith_shim.z;
                   co_alignof : Zarith_shim.z; co_rank : int }

type composite_env = composite PTree.t

type bitfield =
| Full
| Bits of intsize * signedness * Zarith_shim.z * Zarith_shim.z

(** val typeconv : type0 -> type0 **)

let typeconv ty = match ty with
| Tint (i, _, _) ->
  (match i with
   | I32 -> remove_attributes ty
   | _ -> Tint (I32, Signed, noattr))
| Tarray (t0, _, _) -> Tpointer (t0, noattr)
| Tfunction (_, _, _) -> Tpointer (ty, noattr)
| _ -> remove_attributes ty

(** val align_attr : attr -> Zarith_shim.z -> Zarith_shim.z **)

let align_attr a al =
  match a.attr_alignas with
  | Some l -> two_p ((fun x -> x) l)
  | None -> al

(** val alignof : composite_env -> type0 -> Zarith_shim.z **)

let rec alignof env t0 =
  align_attr (attr_of_type t0)
    (match t0 with
     | Tint (i, _, _) ->
       (match i with
        | I16 -> (Zarith_shim.z_2p Zarith_shim.z_one)
        | I32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
        | _ -> Zarith_shim.z_one)
     | Tlong (_, _) -> align_int64
     | Tfloat (f, _) ->
       (match f with
        | F32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
        | F64 -> align_float64)
     | Tpointer (_, _) ->
       if ptr64
       then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one)))
       else (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
     | Tarray (t', _, _) -> alignof env t'
     | Tstruct (id, _) ->
       (match PTree.get id env with
        | Some co -> co.co_alignof
        | None -> Zarith_shim.z_one)
     | Tunion (id, _) ->
       (match PTree.get id env with
        | Some co -> co.co_alignof
        | None -> Zarith_shim.z_one)
     | _ -> Zarith_shim.z_one)

(** val sizeof : composite_env -> type0 -> Zarith_shim.z **)

let rec sizeof env = function
| Tint (i, _, _) ->
  (match i with
   | I16 -> (Zarith_shim.z_2p Zarith_shim.z_one)
   | I32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
   | _ -> Zarith_shim.z_one)
| Tlong (_, _) ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| Tfloat (f, _) ->
  (match f with
   | F32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
   | F64 ->
     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one))))
| Tpointer (_, _) ->
  if ptr64
  then (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))
  else (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| Tarray (t', n0, _) ->
  Zarith_shim.z_mul (sizeof env t') (Zarith_shim.z_max Zarith_shim.z_zero n0)
| Tstruct (id, _) ->
  (match PTree.get id env with
   | Some co -> co.co_sizeof
   | None -> Zarith_shim.z_zero)
| Tunion (id, _) ->
  (match PTree.get id env with
   | Some co -> co.co_sizeof
   | None -> Zarith_shim.z_zero)
| _ -> Zarith_shim.z_one

(** val bitalignof : composite_env -> type0 -> Zarith_shim.z **)

let bitalignof env t0 =
  Zarith_shim.z_mul (alignof env t0) (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val bitsizeof : composite_env -> type0 -> Zarith_shim.z **)

let bitsizeof env t0 =
  Zarith_shim.z_mul (sizeof env t0) (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val bitalignof_intsize : intsize -> Zarith_shim.z **)

let bitalignof_intsize = function
| I16 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))
| I32 ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
| _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val next_field :
    composite_env -> Zarith_shim.z -> member -> Zarith_shim.z **)

let next_field env pos = function
| Member_plain (_, t0) ->
  Zarith_shim.z_add (align pos (bitalignof env t0)) (bitsizeof env t0)
| Member_bitfield (_, sz, _, _, w, _) ->
  let s = bitalignof_intsize sz in
  if zle w Zarith_shim.z_zero
  then align pos s
  else let curr = floor pos s in
       let next = Zarith_shim.z_add curr s in
       if zle (Zarith_shim.z_add pos w) next
       then Zarith_shim.z_add pos w
       else Zarith_shim.z_add next w

(** val layout_field :
    composite_env -> Zarith_shim.z -> member -> (Zarith_shim.z * bitfield) res **)

let layout_field env pos = function
| Member_plain (_, t0) ->
  OK
    ((Zarith_shim.z_fdiv (align pos (bitalignof env t0)) (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))),
    Full)
| Member_bitfield (_, sz, sg, _, w, _) ->
  if zle w Zarith_shim.z_zero
  then Error
         (msg (String ((Ascii (true, false, false, false, false, true, true,
           false)), (String ((Ascii (true, true, false, false, false, true,
           true, false)), (String ((Ascii (true, true, false, false, false,
           true, true, false)), (String ((Ascii (true, false, true, false,
           false, true, true, false)), (String ((Ascii (true, true, false,
           false, true, true, true, false)), (String ((Ascii (true, true,
           false, false, true, true, true, false)), (String ((Ascii (true,
           false, false, true, false, true, true, false)), (String ((Ascii
           (false, true, true, true, false, true, true, false)), (String
           ((Ascii (true, true, true, false, false, true, true, false)),
           (String ((Ascii (false, false, false, false, false, true, false,
           false)), (String ((Ascii (false, true, false, true, true, true,
           true, false)), (String ((Ascii (true, false, true, false, false,
           true, true, false)), (String ((Ascii (false, true, false, false,
           true, true, true, false)), (String ((Ascii (true, true, true, true,
           false, true, true, false)), (String ((Ascii (true, false, true,
           true, false, true, false, false)), (String ((Ascii (true, true,
           true, false, true, true, true, false)), (String ((Ascii (true,
           false, false, true, false, true, true, false)), (String ((Ascii
           (false, false, true, false, false, true, true, false)), (String
           ((Ascii (false, false, true, false, true, true, true, false)),
           (String ((Ascii (false, false, false, true, false, true, true,
           false)), (String ((Ascii (false, false, false, false, false, true,
           false, false)), (String ((Ascii (false, true, false, false, false,
           true, true, false)), (String ((Ascii (true, false, false, true,
           false, true, true, false)), (String ((Ascii (false, false, true,
           false, true, true, true, false)), (String ((Ascii (false, true,
           true, false, false, true, true, false)), (String ((Ascii (true,
           false, false, true, false, true, true, false)), (String ((Ascii
           (true, false, true, false, false, true, true, false)), (String
           ((Ascii (false, false, true, true, false, true, true, false)),
           (String ((Ascii (false, false, true, false, false, true, true,
           false)),
           EmptyString)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
  else if zlt (bitsize_intsize sz) w
       then Error
              (msg (String ((Ascii (false, true, false, false, false, true,
                true, false)), (String ((Ascii (true, false, false, true,
                false, true, true, false)), (String ((Ascii (false, false,
                true, false, true, true, true, false)), (String ((Ascii
                (false, true, true, false, false, true, true, false)), (String
                ((Ascii (true, false, false, true, false, true, true, false)),
                (String ((Ascii (true, false, true, false, false, true, true,
                false)), (String ((Ascii (false, false, true, true, false,
                true, true, false)), (String ((Ascii (false, false, true,
                false, false, true, true, false)), (String ((Ascii (false,
                false, false, false, false, true, false, false)), (String
                ((Ascii (false, false, true, false, true, true, true, false)),
                (String ((Ascii (true, true, true, true, false, true, true,
                false)), (String ((Ascii (true, true, true, true, false, true,
                true, false)), (String ((Ascii (false, false, false, false,
                false, true, false, false)), (String ((Ascii (true, true,
                true, false, true, true, true, false)), (String ((Ascii (true,
                false, false, true, false, true, true, false)), (String
                ((Ascii (false, false, true, false, false, true, true,
                false)), (String ((Ascii (true, false, true, false, false,
                true, true, false)),
                EmptyString)))))))))))))))))))))))))))))))))))
       else let s = bitalignof_intsize sz in
            let start = floor pos s in
            let next = Zarith_shim.z_add start s in
            if zle (Zarith_shim.z_add pos w) next
            then OK
                   ((Zarith_shim.z_fdiv start (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                      Zarith_shim.z_one)))),
                   (Bits (sz, sg, (Zarith_shim.z_sub pos start), w)))
            else OK
                   ((Zarith_shim.z_fdiv next (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p
                      Zarith_shim.z_one)))),
                   (Bits (sz, sg, Zarith_shim.z_zero, w)))

(** val field_offset_rec :
    composite_env -> ident -> members -> Zarith_shim.z ->
    (Zarith_shim.z * bitfield) res **)

let rec field_offset_rec env id ms pos =
  match ms with
  | [] ->
    Error ((MSG (String ((Ascii (true, false, true, false, true, false, true,
      false)), (String ((Ascii (false, true, true, true, false, true, true,
      false)), (String ((Ascii (true, true, false, true, false, true, true,
      false)), (String ((Ascii (false, true, true, true, false, true, true,
      false)), (String ((Ascii (true, true, true, true, false, true, true,
      false)), (String ((Ascii (true, true, true, false, true, true, true,
      false)), (String ((Ascii (false, true, true, true, false, true, true,
      false)), (String ((Ascii (false, false, false, false, false, true,
      false, false)), (String ((Ascii (false, true, true, false, false, true,
      true, false)), (String ((Ascii (true, false, false, true, false, true,
      true, false)), (String ((Ascii (true, false, true, false, false, true,
      true, false)), (String ((Ascii (false, false, true, true, false, true,
      true, false)), (String ((Ascii (false, false, true, false, false, true,
      true, false)), (String ((Ascii (false, false, false, false, false, true,
      false, false)), EmptyString))))))))))))))))))))))))))))) :: ((CTX
      id) :: []))
  | m :: ms0 ->
    if ident_eq id (name_member m)
    then layout_field env pos m
    else field_offset_rec env id ms0 (next_field env pos m)

(** val field_offset :
    composite_env -> ident -> members -> (Zarith_shim.z * bitfield) res **)

let field_offset env id ms =
  field_offset_rec env id ms Zarith_shim.z_zero

(** val union_field_offset :
    composite_env -> ident -> members -> (Zarith_shim.z * bitfield) res **)

let rec union_field_offset env id = function
| [] ->
  Error ((MSG (String ((Ascii (true, false, true, false, true, false, true,
    false)), (String ((Ascii (false, true, true, true, false, true, true,
    false)), (String ((Ascii (true, true, false, true, false, true, true,
    false)), (String ((Ascii (false, true, true, true, false, true, true,
    false)), (String ((Ascii (true, true, true, true, false, true, true,
    false)), (String ((Ascii (true, true, true, false, true, true, true,
    false)), (String ((Ascii (false, true, true, true, false, true, true,
    false)), (String ((Ascii (false, false, false, false, false, true, false,
    false)), (String ((Ascii (false, true, true, false, false, true, true,
    false)), (String ((Ascii (true, false, false, true, false, true, true,
    false)), (String ((Ascii (true, false, true, false, false, true, true,
    false)), (String ((Ascii (false, false, true, true, false, true, true,
    false)), (String ((Ascii (false, false, true, false, false, true, true,
    false)), (String ((Ascii (false, false, false, false, false, true, false,
    false)), EmptyString))))))))))))))))))))))))))))) :: ((CTX id) :: []))
| m :: ms0 ->
  if ident_eq id (name_member m)
  then layout_field env Zarith_shim.z_zero m
  else union_field_offset env id ms0

type mode0 =
| By_value of memory_chunk
| By_reference
| By_copy
| By_nothing

(** val access_mode : type0 -> mode0 **)

let access_mode = function
| Tvoid -> By_nothing
| Tint (i, s, _) ->
  (match i with
   | I8 ->
     (match s with
      | Signed -> By_value Mint8signed
      | Unsigned -> By_value Mint8unsigned)
   | I16 ->
     (match s with
      | Signed -> By_value Mint16signed
      | Unsigned -> By_value Mint16unsigned)
   | I32 -> By_value Mint32
   | IBool -> By_value Mbool)
| Tlong (_, _) -> By_value Mint64
| Tfloat (f, _) ->
  (match f with
   | F32 -> By_value Mfloat32
   | F64 -> By_value Mfloat64)
| Tpointer (_, _) -> By_value mptr
| Tarray (_, _, _) -> By_reference
| Tfunction (_, _, _) -> By_reference
| _ -> By_copy

type unary_operation =
| Onotbool
| Onotint
| Oneg
| Oabsfloat

type binary_operation =
| Oadd
| Osub
| Omul
| Odiv
| Omod
| Oand
| Oor
| Oxor
| Oshl
| Oshr
| Oeq
| One
| Olt
| Ogt
| Ole
| Oge

type classify_cast_cases =
| Cast_case_pointer
| Cast_case_i2i of intsize * signedness
| Cast_case_f2f
| Cast_case_s2s
| Cast_case_f2s
| Cast_case_s2f
| Cast_case_i2f of signedness
| Cast_case_i2s of signedness
| Cast_case_f2i of intsize * signedness
| Cast_case_s2i of intsize * signedness
| Cast_case_l2l
| Cast_case_i2l of signedness
| Cast_case_l2i of intsize * signedness
| Cast_case_l2f of signedness
| Cast_case_l2s of signedness
| Cast_case_f2l of signedness
| Cast_case_s2l of signedness
| Cast_case_i2bool
| Cast_case_l2bool
| Cast_case_f2bool
| Cast_case_s2bool
| Cast_case_struct of ident * ident
| Cast_case_union of ident * ident
| Cast_case_void
| Cast_case_default

(** val classify_cast : type0 -> type0 -> classify_cast_cases **)

let classify_cast tfrom = function
| Tvoid -> Cast_case_void
| Tint (sz2, si2, _) ->
  (match tfrom with
   | Tvoid -> Cast_case_default
   | Tint (_, _, _) ->
     (match sz2 with
      | I32 -> if ptr64 then Cast_case_i2i (sz2, si2) else Cast_case_pointer
      | IBool -> Cast_case_i2bool
      | _ -> Cast_case_i2i (sz2, si2))
   | Tlong (_, _) ->
     if intsize_eq sz2 IBool
     then Cast_case_l2bool
     else Cast_case_l2i (sz2, si2)
   | Tfloat (f, _) ->
     (match f with
      | F32 ->
        if intsize_eq sz2 IBool
        then Cast_case_s2bool
        else Cast_case_s2i (sz2, si2)
      | F64 ->
        if intsize_eq sz2 IBool
        then Cast_case_f2bool
        else Cast_case_f2i (sz2, si2))
   | Tstruct (_, _) -> Cast_case_default
   | Tunion (_, _) -> Cast_case_default
   | _ ->
     if ptr64
     then if intsize_eq sz2 IBool
          then Cast_case_l2bool
          else Cast_case_l2i (sz2, si2)
     else (match sz2 with
           | I32 -> Cast_case_pointer
           | IBool -> Cast_case_i2bool
           | _ -> Cast_case_i2i (sz2, si2)))
| Tlong (si2, _) ->
  (match tfrom with
   | Tvoid -> Cast_case_default
   | Tint (_, si1, _) -> Cast_case_i2l si1
   | Tlong (_, _) -> if ptr64 then Cast_case_pointer else Cast_case_l2l
   | Tfloat (f, _) ->
     (match f with
      | F32 -> Cast_case_s2l si2
      | F64 -> Cast_case_f2l si2)
   | Tstruct (_, _) -> Cast_case_default
   | Tunion (_, _) -> Cast_case_default
   | _ -> if ptr64 then Cast_case_pointer else Cast_case_i2l si2)
| Tfloat (f, _) ->
  (match f with
   | F32 ->
     (match tfrom with
      | Tint (_, si1, _) -> Cast_case_i2s si1
      | Tlong (si1, _) -> Cast_case_l2s si1
      | Tfloat (f0, _) ->
        (match f0 with
         | F32 -> Cast_case_s2s
         | F64 -> Cast_case_f2s)
      | _ -> Cast_case_default)
   | F64 ->
     (match tfrom with
      | Tint (_, si1, _) -> Cast_case_i2f si1
      | Tlong (si1, _) -> Cast_case_l2f si1
      | Tfloat (f0, _) ->
        (match f0 with
         | F32 -> Cast_case_s2f
         | F64 -> Cast_case_f2f)
      | _ -> Cast_case_default))
| Tpointer (_, _) ->
  (match tfrom with
   | Tint (_, si, _) -> if ptr64 then Cast_case_i2l si else Cast_case_pointer
   | Tlong (_, _) ->
     if ptr64 then Cast_case_pointer else Cast_case_l2i (I32, Unsigned)
   | Tpointer (_, _) -> Cast_case_pointer
   | Tarray (_, _, _) -> Cast_case_pointer
   | Tfunction (_, _, _) -> Cast_case_pointer
   | _ -> Cast_case_default)
| Tstruct (id2, _) ->
  (match tfrom with
   | Tstruct (id1, _) -> Cast_case_struct (id1, id2)
   | _ -> Cast_case_default)
| Tunion (id2, _) ->
  (match tfrom with
   | Tunion (id1, _) -> Cast_case_union (id1, id2)
   | _ -> Cast_case_default)
| _ -> Cast_case_default

type classify_bool_cases =
| Bool_case_i
| Bool_case_l
| Bool_case_f
| Bool_case_s
| Bool_default

(** val classify_bool : type0 -> classify_bool_cases **)

let classify_bool ty =
  match typeconv ty with
  | Tint (_, _, _) -> Bool_case_i
  | Tlong (_, _) -> Bool_case_l
  | Tfloat (f, _) -> (match f with
                      | F32 -> Bool_case_s
                      | F64 -> Bool_case_f)
  | Tpointer (_, _) -> if ptr64 then Bool_case_l else Bool_case_i
  | _ -> Bool_default

type classify_neg_cases =
| Neg_case_i of signedness
| Neg_case_f
| Neg_case_s
| Neg_case_l of signedness
| Neg_default

(** val classify_neg : type0 -> classify_neg_cases **)

let classify_neg = function
| Tint (i, s, _) ->
  (match i with
   | I32 -> Neg_case_i s
   | _ -> Neg_case_i Signed)
| Tlong (si, _) -> Neg_case_l si
| Tfloat (f, _) -> (match f with
                    | F32 -> Neg_case_s
                    | F64 -> Neg_case_f)
| _ -> Neg_default

type classify_notint_cases =
| Notint_case_i of signedness
| Notint_case_l of signedness
| Notint_default

(** val classify_notint : type0 -> classify_notint_cases **)

let classify_notint = function
| Tint (i, s, _) ->
  (match i with
   | I32 -> Notint_case_i s
   | _ -> Notint_case_i Signed)
| Tlong (si, _) -> Notint_case_l si
| _ -> Notint_default

type binarith_cases =
| Bin_case_i of signedness
| Bin_case_l of signedness
| Bin_case_f
| Bin_case_s
| Bin_default

(** val classify_binarith : type0 -> type0 -> binarith_cases **)

let classify_binarith ty1 ty2 =
  match ty1 with
  | Tint (i, s, _) ->
    (match i with
     | I32 ->
       (match s with
        | Signed ->
          (match ty2 with
           | Tint (i0, s0, _) ->
             (match i0 with
              | I32 -> Bin_case_i s0
              | _ -> Bin_case_i Signed)
           | Tlong (sg, _) -> Bin_case_l sg
           | Tfloat (f, _) ->
             (match f with
              | F32 -> Bin_case_s
              | F64 -> Bin_case_f)
           | _ -> Bin_default)
        | Unsigned ->
          (match ty2 with
           | Tint (_, _, _) -> Bin_case_i Unsigned
           | Tlong (sg, _) -> Bin_case_l sg
           | Tfloat (f, _) ->
             (match f with
              | F32 -> Bin_case_s
              | F64 -> Bin_case_f)
           | _ -> Bin_default))
     | _ ->
       (match ty2 with
        | Tint (i0, s0, _) ->
          (match i0 with
           | I32 -> Bin_case_i s0
           | _ -> Bin_case_i Signed)
        | Tlong (sg, _) -> Bin_case_l sg
        | Tfloat (f, _) ->
          (match f with
           | F32 -> Bin_case_s
           | F64 -> Bin_case_f)
        | _ -> Bin_default))
  | Tlong (sg, _) ->
    (match sg with
     | Signed ->
       (match ty2 with
        | Tint (_, _, _) -> Bin_case_l sg
        | Tlong (s, _) -> Bin_case_l s
        | Tfloat (f, _) ->
          (match f with
           | F32 -> Bin_case_s
           | F64 -> Bin_case_f)
        | _ -> Bin_default)
     | Unsigned ->
       (match ty2 with
        | Tint (_, _, _) -> Bin_case_l sg
        | Tlong (_, _) -> Bin_case_l Unsigned
        | Tfloat (f, _) ->
          (match f with
           | F32 -> Bin_case_s
           | F64 -> Bin_case_f)
        | _ -> Bin_default))
  | Tfloat (f, _) ->
    (match f with
     | F32 ->
       (match ty2 with
        | Tint (_, _, _) -> Bin_case_s
        | Tlong (_, _) -> Bin_case_s
        | Tfloat (f0, _) ->
          (match f0 with
           | F32 -> Bin_case_s
           | F64 -> Bin_case_f)
        | _ -> Bin_default)
     | F64 ->
       (match ty2 with
        | Tint (_, _, _) -> Bin_case_f
        | Tlong (_, _) -> Bin_case_f
        | Tfloat (_, _) -> Bin_case_f
        | _ -> Bin_default))
  | _ -> Bin_default

type classify_add_cases =
| Add_case_pi of type0 * signedness
| Add_case_pl of type0
| Add_case_ip of signedness * type0
| Add_case_lp of type0
| Add_default

(** val classify_add : type0 -> type0 -> classify_add_cases **)

let classify_add ty1 ty2 =
  match typeconv ty1 with
  | Tint (_, si, _) ->
    (match typeconv ty2 with
     | Tpointer (ty, _) -> Add_case_ip (si, ty)
     | _ -> Add_default)
  | Tlong (_, _) ->
    (match typeconv ty2 with
     | Tpointer (ty, _) -> Add_case_lp ty
     | _ -> Add_default)
  | Tpointer (ty, _) ->
    (match typeconv ty2 with
     | Tint (_, si, _) -> Add_case_pi (ty, si)
     | Tlong (_, _) -> Add_case_pl ty
     | _ -> Add_default)
  | _ -> Add_default

type classify_sub_cases =
| Sub_case_pi of type0 * signedness
| Sub_case_pp of type0
| Sub_case_pl of type0
| Sub_default

(** val classify_sub : type0 -> type0 -> classify_sub_cases **)

let classify_sub ty1 ty2 =
  match typeconv ty1 with
  | Tpointer (ty, _) ->
    (match typeconv ty2 with
     | Tint (_, si, _) -> Sub_case_pi (ty, si)
     | Tlong (_, _) -> Sub_case_pl ty
     | Tpointer (_, _) -> Sub_case_pp ty
     | _ -> Sub_default)
  | _ -> Sub_default

type classify_shift_cases =
| Shift_case_ii of signedness
| Shift_case_ll of signedness
| Shift_case_il of signedness
| Shift_case_li of signedness
| Shift_default

(** val classify_shift : type0 -> type0 -> classify_shift_cases **)

let classify_shift ty1 ty2 =
  match typeconv ty1 with
  | Tint (i, s, _) ->
    (match i with
     | I32 ->
       (match typeconv ty2 with
        | Tint (_, _, _) -> Shift_case_ii s
        | Tlong (_, _) -> Shift_case_il s
        | _ -> Shift_default)
     | _ ->
       (match typeconv ty2 with
        | Tint (_, _, _) -> Shift_case_ii Signed
        | Tlong (_, _) -> Shift_case_il Signed
        | _ -> Shift_default))
  | Tlong (s, _) ->
    (match typeconv ty2 with
     | Tint (_, _, _) -> Shift_case_li s
     | Tlong (_, _) -> Shift_case_ll s
     | _ -> Shift_default)
  | _ -> Shift_default

type classify_cmp_cases =
| Cmp_case_pp
| Cmp_case_pi of signedness
| Cmp_case_ip of signedness
| Cmp_case_pl
| Cmp_case_lp
| Cmp_default

(** val classify_cmp : type0 -> type0 -> classify_cmp_cases **)

let classify_cmp ty1 ty2 =
  match typeconv ty1 with
  | Tint (_, si, _) ->
    (match typeconv ty2 with
     | Tpointer (_, _) -> Cmp_case_ip si
     | _ -> Cmp_default)
  | Tlong (_, _) ->
    (match typeconv ty2 with
     | Tpointer (_, _) -> Cmp_case_lp
     | _ -> Cmp_default)
  | Tpointer (_, _) ->
    (match typeconv ty2 with
     | Tint (_, si, _) -> Cmp_case_pi si
     | Tlong (_, _) -> Cmp_case_pl
     | Tpointer (_, _) -> Cmp_case_pp
     | _ -> Cmp_default)
  | _ -> Cmp_default

type expr =
| Econst_int of Int.int * type0
| Econst_float of float * type0
| Econst_single of float32 * type0
| Econst_long of Int64.int * type0
| Evar of ident * type0
| Etempvar of ident * type0
| Ederef of expr * type0
| Eaddrof of expr * type0
| Eunop of unary_operation * expr * type0
| Ebinop of binary_operation * expr * expr * type0
| Ecast of expr * type0
| Efield of expr * ident * type0
| Esizeof of type0 * type0
| Ealignof of type0 * type0

(** val typeof : expr -> type0 **)

let typeof = function
| Econst_int (_, ty) -> ty
| Econst_float (_, ty) -> ty
| Econst_single (_, ty) -> ty
| Econst_long (_, ty) -> ty
| Evar (_, ty) -> ty
| Etempvar (_, ty) -> ty
| Ederef (_, ty) -> ty
| Eaddrof (_, ty) -> ty
| Eunop (_, _, ty) -> ty
| Ebinop (_, _, _, ty) -> ty
| Ecast (_, ty) -> ty
| Efield (_, _, ty) -> ty
| Esizeof (_, ty) -> ty
| Ealignof (_, ty) -> ty

type v_flags = { v_init : bool; v_esc : bool }

type v_scalar =
| VBot
| VZero
| VInt of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z
| VTop

type v_or_uninit = { vou_flags : v_flags; vou_val : v_scalar }

(** val mk_v_int :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> v_scalar **)

let mk_v_int lo hi rem0 modu0 =
  match lo with
  | Some a ->
    (match hi with
     | Some b ->
       if (&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
            (Zarith_shim.z_eqb b Zarith_shim.z_zero)
       then VZero
       else VInt ((Some a), (Some b), rem0, modu0)
     | None -> VInt (lo, hi, rem0, modu0))
  | None ->
    (match hi with
     | Some _ -> VInt (lo, hi, rem0, modu0)
     | None ->
       if Zarith_shim.z_eqb modu0 Zarith_shim.z_one
       then VTop
       else VInt (None, None, rem0, modu0))

(** val vou_bottom : v_or_uninit **)

let vou_bottom =
  { vou_flags = { v_init = true; v_esc = false }; vou_val = VBot }

(** val vou_uninitialized : v_or_uninit **)

let vou_uninitialized =
  { vou_flags = { v_init = false; v_esc = false }; vou_val = VBot }

(** val vou_zero : v_or_uninit **)

let vou_zero =
  { vou_flags = { v_init = true; v_esc = false }; vou_val = VZero }

(** val vou_top : v_or_uninit **)

let vou_top =
  { vou_flags = { v_init = false; v_esc = true }; vou_val = VTop }

(** val vou_merge_neutral_element : v_or_uninit **)

let vou_merge_neutral_element =
  vou_zero

(** val vou_is_bottom : v_or_uninit -> bool **)

let vou_is_bottom v =
  match v.vou_val with
  | VBot -> (&&) v.vou_flags.v_init (negb v.vou_flags.v_esc)
  | _ -> false

(** val vou_is_isotropic : v_or_uninit -> bool **)

let vou_is_isotropic v =
  match v.vou_val with
  | VInt (_, _, _, _) -> false
  | _ -> true

(** val vou_topify : v_or_uninit -> v_or_uninit **)

let vou_topify v =
  match v.vou_val with
  | VInt (_, _, _, _) -> { vou_flags = v.vou_flags; vou_val = VTop }
  | _ -> v

(** val vou_extract_bits :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> v_or_uninit ->
    v_or_uninit **)

let vou_extract_bits le start stop size0 v =
  match v.vou_val with
  | VInt (lo, hi, rem0, modu0) ->
    if (||)
         ((||) (Zarith_shim.z_ltb start Zarith_shim.z_zero)
           (Zarith_shim.z_ltb stop start))
         (Zarith_shim.z_leb size0 stop)
    then { vou_flags = v.vou_flags; vou_val = VTop }
    else let w =
           Zarith_shim.z_add (Zarith_shim.z_sub stop start) Zarith_shim.z_one
         in
         let sh = extract_shift le start stop size0 in
         let m2 = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) w in
         (match lo with
          | Some a ->
            (match hi with
             | Some b ->
               if (&&)
                    ((&&) (Zarith_shim.z_eqb sh Zarith_shim.z_zero)
                      (Zarith_shim.z_leb Zarith_shim.z_zero a))
                    (Zarith_shim.z_ltb b m2)
               then { vou_flags = v.vou_flags; vou_val =
                      (mk_v_int (Some a) (Some b) rem0 modu0) }
               else let qlo = Zarith_shim.z_shiftr a sh in
                    let qhi = Zarith_shim.z_shiftr b sh in
                    if Zarith_shim.z_eqb (Zarith_shim.z_fdiv qlo m2)
                         (Zarith_shim.z_fdiv qhi m2)
                    then { vou_flags = v.vou_flags; vou_val =
                           (mk_v_int (Some (Zarith_shim.z_fmod qlo m2)) (Some
                             (Zarith_shim.z_fmod qhi m2)) Zarith_shim.z_zero
                             Zarith_shim.z_one) }
                    else { vou_flags = v.vou_flags; vou_val =
                           (mk_v_int (Some Zarith_shim.z_zero) (Some
                             (Zarith_shim.z_sub m2 Zarith_shim.z_one))
                             Zarith_shim.z_zero Zarith_shim.z_one) }
             | None ->
               { vou_flags = v.vou_flags; vou_val =
                 (mk_v_int (Some Zarith_shim.z_zero) (Some
                   (Zarith_shim.z_sub m2 Zarith_shim.z_one))
                   Zarith_shim.z_zero Zarith_shim.z_one) })
          | None ->
            { vou_flags = v.vou_flags; vou_val =
              (mk_v_int (Some Zarith_shim.z_zero) (Some
                (Zarith_shim.z_sub m2 Zarith_shim.z_one)) Zarith_shim.z_zero
                Zarith_shim.z_one) })
  | _ -> v

(** val opt_mul :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_mul p = function
| Some a -> Some (Zarith_shim.z_mul a p)
| None -> None

(** val vou_shift_bits : Zarith_shim.z -> v_or_uninit -> v_or_uninit **)

let vou_shift_bits sh v =
  if Zarith_shim.z_ltb sh Zarith_shim.z_zero
  then vou_topify v
  else if Zarith_shim.z_eqb sh Zarith_shim.z_zero
       then v
       else (match v.vou_val with
             | VInt (lo, hi, rem0, modu0) ->
               let p =
                 Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) sh
               in
               { vou_flags = v.vou_flags; vou_val =
               (mk_v_int (opt_mul p lo) (opt_mul p hi)
                 (Zarith_shim.z_mul rem0 p) (Zarith_shim.z_mul modu0 p)) }
             | _ -> v)

(** val opt_add :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_add o1 o2 =
  match o1 with
  | Some a ->
    (match o2 with
     | Some b -> Some (Zarith_shim.z_add a b)
     | None -> None)
  | None -> None

(** val vou_merge_distinct_bits :
    bool -> v_or_uninit -> v_or_uninit -> v_or_uninit **)

let vou_merge_distinct_bits conflate_bottom v1 v2 =
  if (||) (vou_is_bottom v1) (vou_is_bottom v2)
  then vou_bottom
  else let f = { v_init = ((&&) v1.vou_flags.v_init v2.vou_flags.v_init);
         v_esc = ((||) v1.vou_flags.v_esc v2.vou_flags.v_esc) }
       in
       (match v1.vou_val with
        | VBot ->
          { vou_flags = f; vou_val =
            (if conflate_bottom then VBot else v2.vou_val) }
        | VZero ->
          (match v2.vou_val with
           | VBot ->
             { vou_flags = f; vou_val =
               (if conflate_bottom then VBot else VZero) }
           | x -> { vou_flags = f; vou_val = x })
        | VInt (lo1, hi1, r1, m1) ->
          let s1 = VInt (lo1, hi1, r1, m1) in
          (match v2.vou_val with
           | VBot ->
             { vou_flags = f; vou_val =
               (if conflate_bottom then VBot else s1) }
           | VZero -> { vou_flags = f; vou_val = s1 }
           | VInt (lo2, hi2, r2, m2) ->
             (match lo1 with
              | Some a1 ->
                (match lo2 with
                 | Some a2 ->
                   if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero a1)
                        (Zarith_shim.z_leb Zarith_shim.z_zero a2)
                   then let m = Zarith_shim.z_gcd m1 m2 in
                        let r = Zarith_shim.z_fmod (Zarith_shim.z_add r1 r2) m
                        in
                        { vou_flags = f; vou_val =
                        (mk_v_int (Some (Zarith_shim.z_add a1 a2))
                          (opt_add hi1 hi2) r m) }
                   else { vou_flags = f; vou_val = VTop }
                 | None -> { vou_flags = f; vou_val = VTop })
              | None -> { vou_flags = f; vou_val = VTop })
           | VTop -> { vou_flags = f; vou_val = VTop })
        | VTop ->
          let s1 = VTop in
          (match v2.vou_val with
           | VBot ->
             { vou_flags = f; vou_val =
               (if conflate_bottom then VBot else s1) }
           | VZero -> { vou_flags = f; vou_val = s1 }
           | _ -> { vou_flags = f; vou_val = VTop }))

(** val opt_min :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_min o1 o2 =
  match o1 with
  | Some a ->
    (match o2 with
     | Some b -> Some (Zarith_shim.z_min a b)
     | None -> None)
  | None -> None

(** val opt_max :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_max o1 o2 =
  match o1 with
  | Some a ->
    (match o2 with
     | Some b -> Some (Zarith_shim.z_max a b)
     | None -> None)
  | None -> None

(** val v_int_join :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option ->
    Zarith_shim.z -> Zarith_shim.z -> v_scalar **)

let v_int_join lo1 hi1 r1 m1 lo2 hi2 r2 m2 =
  let g =
    Zarith_shim.z_gcd (Zarith_shim.z_gcd m1 m2)
      (Zarith_shim.z_abs (Zarith_shim.z_sub r1 r2))
  in
  let r = Zarith_shim.z_fmod r1 g in
  mk_v_int (opt_min lo1 lo2) (opt_max hi1 hi2) r g

(** val v_scalar_join : v_scalar -> v_scalar -> v_scalar **)

let v_scalar_join s1 s2 =
  match s1 with
  | VBot -> s2
  | VZero ->
    (match s2 with
     | VBot -> s1
     | VInt (lo, hi, r, m) ->
       v_int_join (Some Zarith_shim.z_zero) (Some Zarith_shim.z_zero)
         Zarith_shim.z_zero Zarith_shim.z_one lo hi r m
     | x -> x)
  | VInt (lo1, hi1, r1, m1) ->
    (match s2 with
     | VBot -> s1
     | VZero ->
       v_int_join (Some Zarith_shim.z_zero) (Some Zarith_shim.z_zero)
         Zarith_shim.z_zero Zarith_shim.z_one lo1 hi1 r1 m1
     | VInt (lo2, hi2, r2, m2) -> v_int_join lo1 hi1 r1 m1 lo2 hi2 r2 m2
     | VTop -> VTop)
  | VTop -> (match s2 with
             | VBot -> s1
             | _ -> VTop)

(** val vou_join : v_or_uninit -> v_or_uninit -> v_or_uninit **)

let vou_join v1 v2 =
  if vou_is_bottom v1
  then v2
  else if vou_is_bottom v2
       then v1
       else { vou_flags = { v_init =
              ((&&) v1.vou_flags.v_init v2.vou_flags.v_init); v_esc =
              ((||) v1.vou_flags.v_esc v2.vou_flags.v_esc) }; vou_val =
              (v_scalar_join v1.vou_val v2.vou_val) }

type int_intervals =
| IItvBot
| IItvTop
| IItvList of (Zarith_shim.z * Zarith_shim.z) list

(** val itv_inject_bounds :
    Zarith_shim.z -> Zarith_shim.z -> int_intervals **)

let itv_inject_bounds lo hi =
  if Zarith_shim.z_leb lo hi then IItvList ((lo, hi) :: []) else IItvBot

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

type slice = { sl_lo : Zarith_shim.z; sl_hi : Zarith_shim.z;
               sl_rem : Zarith_shim.z; sl_modu : Zarith_shim.z;
               sl_val : v_or_uninit }

type offsetmap = slice list

(** val abs_rem : slice -> Zarith_shim.z **)

let abs_rem s =
  Zarith_shim.z_fmod (Zarith_shim.z_add s.sl_lo s.sl_rem) s.sl_modu

(** val om_last_hi : offsetmap -> Zarith_shim.z **)

let rec om_last_hi = function
| [] -> Zarith_shim.z_opp Zarith_shim.z_one
| s :: tl -> (match tl with
              | [] -> s.sl_hi
              | _ :: _ -> om_last_hi tl)

(** val om_size : offsetmap -> Zarith_shim.z **)

let om_size m =
  Zarith_shim.z_add (om_last_hi m) Zarith_shim.z_one

(** val om_create_isotropic : Zarith_shim.z -> v_or_uninit -> offsetmap **)

let om_create_isotropic size0 v =
  if Zarith_shim.z_leb size0 Zarith_shim.z_zero
  then []
  else { sl_lo = Zarith_shim.z_zero; sl_hi =
         (Zarith_shim.z_sub size0 Zarith_shim.z_one); sl_rem =
         Zarith_shim.z_zero; sl_modu = Zarith_shim.z_one; sl_val =
         (if vou_is_isotropic v then v else vou_topify v) } :: []

(** val om_find_imprecise_everywhere : offsetmap -> v_or_uninit **)

let rec om_find_imprecise_everywhere = function
| [] -> vou_bottom
| s :: tl -> vou_join (vou_topify s.sl_val) (om_find_imprecise_everywhere tl)

(** val om_find_imprecise_aux : int_intervals -> offsetmap -> v_or_uninit **)

let rec om_find_imprecise_aux iv = function
| [] -> vou_bottom
| s :: tl ->
  if itv_intersects iv (itv_inject_bounds s.sl_lo s.sl_hi)
  then vou_join (vou_topify s.sl_val) (om_find_imprecise_aux iv tl)
  else om_find_imprecise_aux iv tl

(** val om_find_imprecise : int_intervals -> offsetmap -> v_or_uninit **)

let om_find_imprecise iv m =
  match iv with
  | IItvBot -> vou_bottom
  | IItvTop -> om_find_imprecise_everywhere m
  | IItvList _ -> om_find_imprecise_aux iv m

(** val read_slice_windows :
    int -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> slice ->
    Zarith_shim.z -> Zarith_shim.z -> v_or_uninit -> v_or_uninit **)

let rec read_slice_windows fuel le conflate_bottom offset size0 s cur stop acc =
  if Zarith_shim.z_ltb stop cur
  then acc
  else if vou_is_isotropic s.sl_val
       then vou_merge_distinct_bits conflate_bottom acc s.sl_val
       else ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
               (fun _ ->
               vou_merge_distinct_bits conflate_bottom acc
                 (vou_topify s.sl_val))
               (fun fuel' ->
               let m_s = s.sl_modu in
               let w0 = round_down_mod cur (abs_rem s) m_s in
               let chunk_hi =
                 Zarith_shim.z_min stop
                   (Zarith_shim.z_sub (Zarith_shim.z_add w0 m_s)
                     Zarith_shim.z_one)
               in
               let e =
                 vou_extract_bits le (Zarith_shim.z_sub cur w0)
                   (Zarith_shim.z_sub chunk_hi w0) m_s s.sl_val
               in
               let sh =
                 place_shift le (Zarith_shim.z_sub cur offset)
                   (Zarith_shim.z_sub chunk_hi offset) size0
               in
               let placed = vou_shift_bits sh e in
               let acc' = vou_merge_distinct_bits conflate_bottom acc placed
               in
               if Zarith_shim.z_leb stop chunk_hi
               then acc'
               else read_slice_windows fuel' le conflate_bottom offset size0 s
                      (Zarith_shim.z_add chunk_hi Zarith_shim.z_one) stop acc')
               fuel)

(** val read_slices_stitch :
    int -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap ->
    v_or_uninit -> v_or_uninit **)

let rec read_slices_stitch fuel le conflate_bottom offset size0 m acc =
  match m with
  | [] -> acc
  | s :: tl ->
    let stop =
      Zarith_shim.z_sub (Zarith_shim.z_add offset size0) Zarith_shim.z_one
    in
    if Zarith_shim.z_ltb s.sl_hi offset
    then read_slices_stitch fuel le conflate_bottom offset size0 tl acc
    else if Zarith_shim.z_ltb stop s.sl_lo
         then acc
         else let a = Zarith_shim.z_max offset s.sl_lo in
              let b = Zarith_shim.z_min stop s.sl_hi in
              let acc' =
                read_slice_windows fuel le conflate_bottom offset size0 s a b
                  acc
              in
              if Zarith_shim.z_leb stop s.sl_hi
              then acc'
              else read_slices_stitch fuel le conflate_bottom offset size0 tl
                     acc'

(** val find_single_fast :
    bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> v_or_uninit option **)

let rec find_single_fast le offset size0 = function
| [] -> None
| s :: tl ->
  let stop =
    Zarith_shim.z_sub (Zarith_shim.z_add offset size0) Zarith_shim.z_one
  in
  if Zarith_shim.z_ltb s.sl_hi offset
  then find_single_fast le offset size0 tl
  else if (&&) (Zarith_shim.z_leb s.sl_lo offset)
            (Zarith_shim.z_leb stop s.sl_hi)
       then if vou_is_isotropic s.sl_val
            then Some s.sl_val
            else let m_s = s.sl_modu in
                 let w0 = round_down_mod offset (abs_rem s) m_s in
                 if Zarith_shim.z_ltb stop (Zarith_shim.z_add w0 m_s)
                 then if (&&) (Zarith_shim.z_eqb offset w0)
                           (Zarith_shim.z_eqb size0 m_s)
                      then Some s.sl_val
                      else Some
                             (vou_extract_bits le
                               (Zarith_shim.z_sub offset w0)
                               (Zarith_shim.z_sub stop w0) m_s s.sl_val)
                 else None
       else None

(** val om_find_single :
    bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> offsetmap -> v_or_uninit **)

let om_find_single le conflate_bottom offset size0 m =
  if (||)
       ((||) (Zarith_shim.z_leb size0 Zarith_shim.z_zero)
         (Zarith_shim.z_ltb offset Zarith_shim.z_zero))
       (Zarith_shim.z_ltb (om_size m) (Zarith_shim.z_add offset size0))
  then vou_bottom
  else (match find_single_fast le offset size0 m with
        | Some v -> v
        | None ->
          read_slices_stitch (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            (Stdlib.succ (Stdlib.succ (Stdlib.succ
            0))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
            le conflate_bottom offset size0 m vou_merge_neutral_element)

(** val om_find_set :
    bool -> bool -> Zarith_shim.z -> offsetmap -> Zarith_shim.z list ->
    v_or_uninit **)

let rec om_find_set le cb size0 m = function
| [] -> vou_bottom
| o :: tl ->
  vou_join (om_find_single le cb o size0 m) (om_find_set le cb size0 m tl)

(** val om_find_interval_loop :
    int -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    offsetmap -> v_or_uninit -> v_or_uninit **)

let rec om_find_interval_loop fuel le cb cur modu0 size0 m acc =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> acc)
    (fun fuel' ->
    let acc' = vou_join acc (om_find_single le cb cur size0 m) in
    om_find_interval_loop fuel' le cb (Zarith_shim.z_add cur modu0) modu0
      size0 m acc')
    fuel

(** val om_find :
    bool -> bool -> base_validity -> ival_in -> Zarith_shim.z -> offsetmap ->
    v_or_uninit **)

let om_find le conflate_bottom validity offsets size0 m =
  match trim_by_validity offsets size0 validity with
  | TrInvalid -> vou_bottom
  | TrSet l -> om_find_set le conflate_bottom size0 m l
  | TrInterval (lo, hi, modu0) ->
    let n_steps =
      Zarith_shim.z_add (Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo) modu0)
        Zarith_shim.z_one
    in
    if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero n_steps)
         (Zarith_shim.z_leb n_steps (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one)))))))))
    then om_find_interval_loop
           ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
             n_steps)
           le conflate_bottom lo modu0 size0 m vou_bottom
    else om_find_imprecise
           (itv_inject_bounds lo
             (Zarith_shim.z_sub (Zarith_shim.z_add hi size0)
               Zarith_shim.z_one))
           m
  | TrOverlap (lo, hi) -> om_find_imprecise (itv_inject_bounds lo hi) m

(** val cc_le : bool **)

let cc_le =
  negb big_endian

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

(** val inv_truth0 : truth0 -> truth0 **)

let inv_truth0 = function
| True0 -> False0
| False0 -> True0
| Unknown0 -> Unknown0

(** val opposite_rel : relation0 -> relation0 **)

let opposite_rel = function
| Lt0 -> Ge0
| Le0 -> Gt0
| Gt0 -> Le0
| Ge0 -> Lt0
| Eq0 -> Ne0
| Ne0 -> Eq0

(** val ob_join :
    Zarith_shim.z -> Zarith_shim.z -> fval or_bottom0 -> fval or_bottom0 ->
    fval or_bottom0 **)

let ob_join prec emax o1 o2 =
  match o1 with
  | Bottom0 -> o2
  | Value0 v1 ->
    (match o2 with
     | Bottom0 -> o1
     | Value0 v2 -> Value0 (join0 prec emax v1 v2))

(** val forward_eq0 :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth0 **)

let forward_eq0 prec emax b1 e1 b2 e2 =
  if (||) (flt_ieee_ltb prec emax e2 b1) (flt_ieee_ltb prec emax e1 b2)
  then False0
  else if (&&) (flt_ieee_eqb prec emax b1 e1) (flt_ieee_eqb prec emax b2 e2)
       then True0
       else Unknown0

(** val forward_le0 :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth0 **)

let forward_le0 prec emax b1 e1 b2 e2 =
  if flt_ieee_leb prec emax e1 b2
  then True0
  else if flt_ieee_ltb prec emax e2 b1 then False0 else Unknown0

(** val forward_lt0 :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> flt -> truth0 **)

let forward_lt0 prec emax b1 e1 b2 e2 =
  if flt_ieee_ltb prec emax e1 b2
  then True0
  else if flt_ieee_leb prec emax e2 b1 then False0 else Unknown0

(** val forward_comp0 :
    Zarith_shim.z -> Zarith_shim.z -> relation0 -> fval -> fval -> truth0 **)

let forward_comp0 prec emax op v1 v2 =
  match v1 with
  | FNaN -> (match op with
             | Ne0 -> True0
             | _ -> False0)
  | FItv (b1, e1, n1) ->
    (match v2 with
     | FNaN -> (match op with
                | Ne0 -> True0
                | _ -> False0)
     | FItv (b2, e2, n2) ->
       let r =
         match op with
         | Lt0 -> forward_lt0 prec emax b1 e1 b2 e2
         | Le0 -> forward_le0 prec emax b1 e1 b2 e2
         | Gt0 -> forward_lt0 prec emax b2 e2 b1 e1
         | Ge0 -> forward_le0 prec emax b2 e2 b1 e1
         | Eq0 -> forward_eq0 prec emax b1 e1 b2 e2
         | Ne0 -> inv_truth0 (forward_eq0 prec emax b1 e1 b2 e2)
       in
       if (||) n1 n2
       then (match op with
             | Ne0 -> (match r with
                       | True0 -> True0
                       | _ -> Unknown0)
             | _ -> (match r with
                     | True0 -> Unknown0
                     | x -> x))
       else r)

(** val backward_le_aux :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0 **)

let backward_le_aux prec emax b1 e1 e2 =
  if negb (flt_leb prec emax b1 e2)
  then Bottom0
  else if flt_leb prec emax e1 e2
       then Value0 (FItv (b1, e1, false))
       else Value0 (FItv (b1, e2, false))

(** val backward_le :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0 **)

let backward_le prec emax b1 e1 e2 =
  let e2' = if flt_is_a_zero prec emax e2 then flt_pos_zero prec emax else e2
  in
  backward_le_aux prec emax b1 e1 e2'

(** val backward_lt :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0 **)

let backward_lt prec emax b1 e1 e2 =
  if flt_ieee_leb prec emax e2 b1
  then Bottom0
  else backward_le prec emax b1 e1 (flt_prev_ieee prec emax e2)

(** val backward_ge_aux :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0 **)

let backward_ge_aux prec emax b1 e1 b2 =
  if negb (flt_leb prec emax b2 e1)
  then Bottom0
  else if flt_leb prec emax b2 b1
       then Value0 (FItv (b1, e1, false))
       else Value0 (FItv (b2, e1, false))

(** val backward_ge :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0 **)

let backward_ge prec emax b1 e1 b2 =
  let b2' = if flt_is_a_zero prec emax b2 then flt_neg_zero prec emax else b2
  in
  backward_ge_aux prec emax b1 e1 b2'

(** val backward_gt :
    Zarith_shim.z -> Zarith_shim.z -> flt -> flt -> flt -> fval or_bottom0 **)

let backward_gt prec emax b1 e1 b2 =
  if flt_ieee_leb prec emax e1 b2
  then Bottom0
  else backward_ge prec emax b1 e1 (flt_next_ieee prec emax b2)

(** val backward_comp_left_true_finite :
    Zarith_shim.z -> Zarith_shim.z -> relation0 -> flt -> flt -> flt -> flt ->
    fval or_bottom0 **)

let backward_comp_left_true_finite prec emax op b1 e1 b2 e2 =
  match op with
  | Lt0 -> backward_lt prec emax b1 e1 e2
  | Le0 -> backward_le prec emax b1 e1 e2
  | Gt0 -> backward_gt prec emax b1 e1 b2
  | Ge0 -> backward_ge prec emax b1 e1 b2
  | Eq0 ->
    let v2 = FItv (b2, e2, false) in
    let v2' =
      if contains_a_zero prec emax v2
      then join0 prec emax v2 (FItv ((flt_neg_zero prec emax),
             (flt_pos_zero prec emax), false))
      else v2
    in
    narrow0 prec emax (FItv (b1, e1, false)) v2'
  | Ne0 ->
    if flt_ieee_eqb prec emax b2 e2
    then ob_join prec emax (backward_lt prec emax b1 e1 b2)
           (backward_gt prec emax b1 e1 e2)
    else Value0 (FItv (b1, e1, false))

(** val backward_comp_no_nan :
    Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval
    or_bottom0) -> fval -> fval -> fval or_bottom0 **)

let backward_comp_no_nan _ _ bf v1 v2 =
  match v1 with
  | FNaN -> Bottom0
  | FItv (b1, e1, _) ->
    (match v2 with
     | FNaN -> Bottom0
     | FItv (b2, e2, _) -> bf b1 e1 b2 e2)

(** val backward_comp_with_nan :
    Zarith_shim.z -> Zarith_shim.z -> (flt -> flt -> flt -> flt -> fval
    or_bottom0) -> fval -> fval -> fval or_bottom0 **)

let backward_comp_with_nan prec emax bf v1 v2 =
  if contains_nan prec emax v2
  then Value0 v1
  else (match v1 with
        | FNaN -> Value0 FNaN
        | FItv (b1, e1, n1) ->
          (match v2 with
           | FNaN -> Value0 v1
           | FItv (b2, e2, _) ->
             let r_nan = if n1 then Value0 FNaN else Bottom0 in
             ob_join prec emax (bf b1 e1 b2 e2) r_nan))

(** val backward_comp_left_true :
    Zarith_shim.z -> Zarith_shim.z -> relation0 -> fval -> fval -> fval
    or_bottom0 **)

let backward_comp_left_true prec emax op v1 v2 =
  let bf = backward_comp_left_true_finite prec emax op in
  (match op with
   | Ne0 -> backward_comp_with_nan prec emax bf v1 v2
   | _ -> backward_comp_no_nan prec emax bf v1 v2)

(** val backward_comp_left_false :
    Zarith_shim.z -> Zarith_shim.z -> relation0 -> fval -> fval -> fval
    or_bottom0 **)

let backward_comp_left_false prec emax op v1 v2 =
  let bf = backward_comp_left_true_finite prec emax (opposite_rel op) in
  (match op with
   | Ne0 -> backward_comp_no_nan prec emax bf v1 v2
   | _ -> backward_comp_with_nan prec emax bf v1 v2)

(** val cv_topify_pair : cval -> cval -> cval **)

let cv_topify_pair v1 v2 =
  cv_join default_small_cardinal (cv_topify_with_origin Zarith_shim.z_zero v1)
    (cv_topify_with_origin Zarith_shim.z_zero v2)

(** val cv_map_all_int_only : (base_id * ival) list -> bool **)

let cv_map_all_int_only m =
  forallb (fun kv -> ival_is_int_only_b (snd kv)) m

(** val cv_map_values :
    (base_id -> ival -> ival) -> (base_id * ival) list -> (base_id * ival)
    list **)

let cv_map_values f m =
  map (fun kv -> ((fst kv), (f (fst kv) (snd kv)))) m

(** val cv_lift_binop_itv : (itv -> itv -> itv) -> cval -> cval -> cval **)

let cv_lift_binop_itv f v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match v1 with
        | CVTop (_, _) -> cv_topify_pair v1 v2
        | CVMap m ->
          (match m with
           | [] -> cv_topify_pair v1 v2
           | p :: l ->
             let (b1, iv1) = p in
             (match l with
              | [] ->
                (match v2 with
                 | CVTop (_, _) -> cv_topify_pair v1 v2
                 | CVMap m0 ->
                   (match m0 with
                    | [] -> cv_topify_pair v1 v2
                    | p0 :: l0 ->
                      let (b2, iv2) = p0 in
                      (match l0 with
                       | [] ->
                         if (&&)
                              ((&&)
                                ((&&) (Zarith_shim.z_eqb b1 base_null)
                                  (Zarith_shim.z_eqb b2 base_null))
                                (ival_is_int_only_b iv1))
                              (ival_is_int_only_b iv2)
                         then CVMap ((base_null, (ITop
                                (f (ival_to_itv_over iv1)
                                  (ival_to_itv_over iv2)))) :: [])
                         else cv_topify_pair v1 v2
                       | _ :: _ -> cv_topify_pair v1 v2)))
              | _ :: _ -> cv_topify_pair v1 v2)))

(** val cv_lift_binop_itv_opt :
    (itv -> itv -> itv or_bottom) -> cval -> cval -> cval **)

let cv_lift_binop_itv_opt f v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match v1 with
        | CVTop (_, _) -> cv_topify_pair v1 v2
        | CVMap m ->
          (match m with
           | [] -> cv_topify_pair v1 v2
           | p :: l ->
             let (b1, iv1) = p in
             (match l with
              | [] ->
                (match v2 with
                 | CVTop (_, _) -> cv_topify_pair v1 v2
                 | CVMap m0 ->
                   (match m0 with
                    | [] -> cv_topify_pair v1 v2
                    | p0 :: l0 ->
                      let (b2, iv2) = p0 in
                      (match l0 with
                       | [] ->
                         if (&&)
                              ((&&)
                                ((&&) (Zarith_shim.z_eqb b1 base_null)
                                  (Zarith_shim.z_eqb b2 base_null))
                                (ival_is_int_only_b iv1))
                              (ival_is_int_only_b iv2)
                         then (match f (ival_to_itv_over iv1)
                                       (ival_to_itv_over iv2) with
                               | Bottom -> cv_bottom
                               | Value res1 ->
                                 CVMap ((base_null, (ITop res1)) :: []))
                         else cv_topify_pair v1 v2
                       | _ :: _ -> cv_topify_pair v1 v2)))
              | _ :: _ -> cv_topify_pair v1 v2)))

(** val cv_add_untyped : Zarith_shim.z -> cval -> cval -> cval **)

let cv_add_untyped factor v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match v1 with
        | CVTop (_, _) -> cv_topify_pair v1 v2
        | CVMap m1 ->
          (match v2 with
           | CVTop (_, _) -> cv_topify_pair v1 v2
           | CVMap m2 ->
             (match m2 with
              | [] ->
                (match m1 with
                 | [] -> cv_topify_pair v1 v2
                 | p :: l ->
                   let (b1, iv1) = p in
                   (match l with
                    | [] ->
                      if (&&)
                           ((&&)
                             ((&&) (Zarith_shim.z_eqb b1 base_null)
                               (Zarith_shim.z_eqb factor Zarith_shim.z_one))
                             (ival_is_int_only_b iv1))
                           (cv_map_all_int_only m2)
                      then let t1 = ival_to_itv_over iv1 in
                           CVMap
                           (cv_map_values (fun _ iv2 -> ITop
                             (add0 t1 (ival_to_itv_over iv2))) m2)
                      else cv_topify_pair v1 v2
                    | _ :: _ -> cv_topify_pair v1 v2))
              | p :: l ->
                let (b2, iv2) = p in
                (match l with
                 | [] ->
                   if (&&)
                        ((&&) (Zarith_shim.z_eqb b2 base_null)
                          (ival_is_int_only_b iv2))
                        (cv_map_all_int_only m1)
                   then let delta = scale factor (ival_to_itv_over iv2) in
                        CVMap
                        (cv_map_values (fun _ iv1 -> ITop
                          (add0 (ival_to_itv_over iv1) delta)) m1)
                   else (match m1 with
                         | [] -> cv_topify_pair v1 v2
                         | p0 :: l0 ->
                           let (b1, iv1) = p0 in
                           (match l0 with
                            | [] ->
                              if (&&)
                                   ((&&)
                                     ((&&) (Zarith_shim.z_eqb b1 base_null)
                                       (Zarith_shim.z_eqb factor
                                         Zarith_shim.z_one))
                                     (ival_is_int_only_b iv1))
                                   (ival_is_int_only_b iv2)
                              then CVMap ((b2, (ITop
                                     (add0 (ival_to_itv_over iv1)
                                       (ival_to_itv_over iv2)))) :: [])
                              else cv_topify_pair v1 v2
                            | _ :: _ -> cv_topify_pair v1 v2))
                 | _ :: _ ->
                   (match m1 with
                    | [] -> cv_topify_pair v1 v2
                    | p0 :: l0 ->
                      let (b1, iv1) = p0 in
                      (match l0 with
                       | [] ->
                         if (&&)
                              ((&&)
                                ((&&) (Zarith_shim.z_eqb b1 base_null)
                                  (Zarith_shim.z_eqb factor Zarith_shim.z_one))
                                (ival_is_int_only_b iv1))
                              (cv_map_all_int_only m2)
                         then let t1 = ival_to_itv_over iv1 in
                              CVMap
                              (cv_map_values (fun _ iv3 -> ITop
                                (add0 t1 (ival_to_itv_over iv3))) m2)
                         else cv_topify_pair v1 v2
                       | _ :: _ -> cv_topify_pair v1 v2))))))

(** val cv_sub_untyped_pointwise : Zarith_shim.z -> cval -> cval -> cval **)

let cv_sub_untyped_pointwise factor v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else if Zarith_shim.z_eqb factor Zarith_shim.z_zero
       then cv_topify_pair v1 v2
       else (match v1 with
             | CVTop (_, _) -> cv_topify_pair v1 v2
             | CVMap m ->
               (match m with
                | [] -> cv_topify_pair v1 v2
                | p :: l ->
                  let (b1, iv1) = p in
                  (match l with
                   | [] ->
                     (match v2 with
                      | CVTop (_, _) -> cv_topify_pair v1 v2
                      | CVMap m0 ->
                        (match m0 with
                         | [] -> cv_topify_pair v1 v2
                         | p0 :: l0 ->
                           let (b2, iv2) = p0 in
                           (match l0 with
                            | [] ->
                              if (&&) (ival_is_int_only_b iv1)
                                   (ival_is_int_only_b iv2)
                              then if Zarith_shim.z_eqb b1 b2
                                   then let diff =
                                          sub0 (ival_to_itv_over iv1)
                                            (ival_to_itv_over iv2)
                                        in
                                        if Zarith_shim.z_eqb factor
                                             Zarith_shim.z_one
                                        then CVMap ((base_null, (ITop
                                               diff)) :: [])
                                        else (match div0 diff
                                                      (inject_singleton
                                                        factor) with
                                              | Bottom -> cv_bottom
                                              | Value res1 ->
                                                CVMap ((base_null, (ITop
                                                  res1)) :: []))
                                   else if Zarith_shim.z_eqb b2 base_null
                                        then let delta =
                                               scale factor
                                                 (ival_to_itv_over iv2)
                                             in
                                             CVMap ((b1, (ITop
                                             (sub0 (ival_to_itv_over iv1)
                                               delta))) :: [])
                                        else cv_topify_pair v1 v2
                              else cv_topify_pair v1 v2
                            | _ :: _ -> cv_topify_pair v1 v2)))
                   | _ :: _ -> cv_topify_pair v1 v2)))

(** val cv_cast_int_to_int : Zarith_shim.z -> bool -> cval -> cval **)

let cv_cast_int_to_int size0 signed0 v =
  if Zarith_shim.z_leb size0 Zarith_shim.z_zero
  then cv_topify_with_origin Zarith_shim.z_zero v
  else (match v with
        | CVTop (bs, org) -> CVTop (bs, org)
        | CVMap m ->
          CVMap
            (cv_map_values (fun k iv ->
              if Zarith_shim.z_eqb k base_null
              then ITop (cast size0 signed0 (ival_to_itv_over iv))
              else iv) m))

(** val cv_mul : cval -> cval -> cval **)

let cv_mul =
  cv_lift_binop_itv mul0

(** val cv_div : cval -> cval -> cval **)

let cv_div =
  cv_lift_binop_itv_opt div0

(** val cv_c_rem : cval -> cval -> cval **)

let cv_c_rem =
  cv_lift_binop_itv_opt c_rem

(** val cv_shift_left : cval -> cval -> cval **)

let cv_shift_left =
  cv_lift_binop_itv_opt shift_left

(** val cv_shift_right : cval -> cval -> cval **)

let cv_shift_right =
  cv_lift_binop_itv_opt shift_right

(** val cv_bitwise_and : cval -> cval -> cval **)

let cv_bitwise_and =
  cv_lift_binop_itv bitwise_and

(** val cv_bitwise_or : cval -> cval -> cval **)

let cv_bitwise_or =
  cv_lift_binop_itv bitwise_or

(** val cv_bitwise_xor : cval -> cval -> cval **)

let cv_bitwise_xor =
  cv_lift_binop_itv bitwise_xor

(** val cv_forward_comp_int : crel -> cval -> cval -> ctruth **)

let cv_forward_comp_int op v1 v2 =
  match v1 with
  | CVTop (_, _) -> CTUnknown
  | CVMap m ->
    (match m with
     | [] -> CTUnknown
     | p :: l ->
       let (b1, iv1) = p in
       (match l with
        | [] ->
          (match v2 with
           | CVTop (_, _) -> CTUnknown
           | CVMap m0 ->
             (match m0 with
              | [] -> CTUnknown
              | p0 :: l0 ->
                let (b2, iv2) = p0 in
                (match l0 with
                 | [] ->
                   if (&&)
                        ((&&)
                          ((&&) (Zarith_shim.z_eqb b1 base_null)
                            (Zarith_shim.z_eqb b2 base_null))
                          (ival_is_int_only_b iv1))
                        (ival_is_int_only_b iv2)
                   then ctruth_of_ival
                          (forward_comp (crel_to_ival op)
                            (ival_to_itv_over iv1) (ival_to_itv_over iv2))
                   else CTUnknown
                 | _ :: _ -> CTUnknown)))
        | _ :: _ -> CTUnknown))

(** val cv_backward_comp_float32_left_true : crel -> cval -> cval -> cval **)

let cv_backward_comp_float32_left_true op v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match v1 with
        | CVTop (_, _) -> v1
        | CVMap m ->
          (match m with
           | [] -> v1
           | p :: l ->
             let (b1, i) = p in
             (match i with
              | IFloat32 fv1 ->
                (match l with
                 | [] ->
                   (match v2 with
                    | CVTop (_, _) -> v1
                    | CVMap m0 ->
                      (match m0 with
                       | [] -> v1
                       | p0 :: l0 ->
                         let (b2, i0) = p0 in
                         (match i0 with
                          | IFloat32 fv2 ->
                            (match l0 with
                             | [] ->
                               if (&&) (Zarith_shim.z_eqb b1 base_null)
                                    (Zarith_shim.z_eqb b2 base_null)
                               then (match backward_comp_left_true
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p1
                                             Zarith_shim.z_one))))
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             Zarith_shim.z_one)))))))
                                             (crel_to_fval op) fv1 fv2 with
                                     | Bottom0 -> cv_bottom
                                     | Value0 fv ->
                                       CVMap ((base_null, (IFloat32
                                         fv)) :: []))
                               else v1
                             | _ :: _ -> v1)
                          | _ -> v1)))
                 | _ :: _ -> v1)
              | _ -> v1)))

(** val cv_backward_comp_float32_left_false : crel -> cval -> cval -> cval **)

let cv_backward_comp_float32_left_false op v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match v1 with
        | CVTop (_, _) -> v1
        | CVMap m ->
          (match m with
           | [] -> v1
           | p :: l ->
             let (b1, i) = p in
             (match i with
              | IFloat32 fv1 ->
                (match l with
                 | [] ->
                   (match v2 with
                    | CVTop (_, _) -> v1
                    | CVMap m0 ->
                      (match m0 with
                       | [] -> v1
                       | p0 :: l0 ->
                         let (b2, i0) = p0 in
                         (match i0 with
                          | IFloat32 fv2 ->
                            (match l0 with
                             | [] ->
                               if (&&) (Zarith_shim.z_eqb b1 base_null)
                                    (Zarith_shim.z_eqb b2 base_null)
                               then (match backward_comp_left_false
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p1
                                             Zarith_shim.z_one))))
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             Zarith_shim.z_one)))))))
                                             (crel_to_fval op) fv1 fv2 with
                                     | Bottom0 -> cv_bottom
                                     | Value0 fv ->
                                       CVMap ((base_null, (IFloat32
                                         fv)) :: []))
                               else v1
                             | _ :: _ -> v1)
                          | _ -> v1)))
                 | _ :: _ -> v1)
              | _ -> v1)))

(** val cv_backward_comp_float64_left_true : crel -> cval -> cval -> cval **)

let cv_backward_comp_float64_left_true op v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match v1 with
        | CVTop (_, _) -> v1
        | CVMap m ->
          (match m with
           | [] -> v1
           | p :: l ->
             let (b1, i) = p in
             (match i with
              | IFloat64 fv1 ->
                (match l with
                 | [] ->
                   (match v2 with
                    | CVTop (_, _) -> v1
                    | CVMap m0 ->
                      (match m0 with
                       | [] -> v1
                       | p0 :: l0 ->
                         let (b2, i0) = p0 in
                         (match i0 with
                          | IFloat64 fv2 ->
                            (match l0 with
                             | [] ->
                               if (&&) (Zarith_shim.z_eqb b1 base_null)
                                    (Zarith_shim.z_eqb b2 base_null)
                               then (match backward_comp_left_true
                                             (Zarith_shim.z_2p1
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p1
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p1
                                             Zarith_shim.z_one)))))
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             Zarith_shim.z_one))))))))))
                                             (crel_to_fval op) fv1 fv2 with
                                     | Bottom0 -> cv_bottom
                                     | Value0 fv ->
                                       CVMap ((base_null, (IFloat64
                                         fv)) :: []))
                               else v1
                             | _ :: _ -> v1)
                          | _ -> v1)))
                 | _ :: _ -> v1)
              | _ -> v1)))

(** val cv_backward_comp_float64_left_false : crel -> cval -> cval -> cval **)

let cv_backward_comp_float64_left_false op v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match v1 with
        | CVTop (_, _) -> v1
        | CVMap m ->
          (match m with
           | [] -> v1
           | p :: l ->
             let (b1, i) = p in
             (match i with
              | IFloat64 fv1 ->
                (match l with
                 | [] ->
                   (match v2 with
                    | CVTop (_, _) -> v1
                    | CVMap m0 ->
                      (match m0 with
                       | [] -> v1
                       | p0 :: l0 ->
                         let (b2, i0) = p0 in
                         (match i0 with
                          | IFloat64 fv2 ->
                            (match l0 with
                             | [] ->
                               if (&&) (Zarith_shim.z_eqb b1 base_null)
                                    (Zarith_shim.z_eqb b2 base_null)
                               then (match backward_comp_left_false
                                             (Zarith_shim.z_2p1
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p1
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p1
                                             Zarith_shim.z_one)))))
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             (Zarith_shim.z_2p
                                             Zarith_shim.z_one))))))))))
                                             (crel_to_fval op) fv1 fv2 with
                                     | Bottom0 -> cv_bottom
                                     | Value0 fv ->
                                       CVMap ((base_null, (IFloat64
                                         fv)) :: []))
                               else v1
                             | _ :: _ -> v1)
                          | _ -> v1)))
                 | _ :: _ -> v1)
              | _ -> v1)))

(** val join_opt :
    Zarith_shim.z -> Zarith_shim.z -> fval option -> fval option -> fval
    option **)

let join_opt prec emax o1 o2 =
  match o1 with
  | Some v1 ->
    (match o2 with
     | Some v2 -> Some (join0 prec emax v1 v2)
     | None -> o1)
  | None -> o2

(** val neg0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let neg0 prec emax = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  FItv (((fun _ _ -> Float_shim.f_neg) prec emax hi),
    ((fun _ _ -> Float_shim.f_neg) prec emax lo), hn)

(** val abs : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let abs prec emax = function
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

(** val add1 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let add1 prec emax v1 v2 =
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
              else Float_shim.f_add prec emax Float_shim.NE b1 b2
            in
            let hi =
              if (||) ((&&) e1_ni e2_pi) ((&&) e1_pi e2_ni)
              then flt_neg_inf prec emax
              else Float_shim.f_add prec emax Float_shim.NE e1 e2
            in
            FItv (lo, hi, hn))

(** val sub1 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let sub1 prec emax v1 v2 =
  add1 prec emax v1 (neg0 prec emax v2)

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
       let (neg2, pos1) = split_sign_bounds prec emax lo1 hi1 in
       let (neg3, pos2) = split_sign_bounds prec emax lo2 hi2 in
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
         match neg2 with
         | Some p ->
           let (a, b) = p in
           (match neg3 with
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
         match neg2 with
         | Some p ->
           let (a, b) = p in
           (match pos2 with
            | Some p0 ->
              let (c, d) = p0 in
              Some
              (neg0 prec emax
                (op_pp ((fun _ _ -> Float_shim.f_neg) prec emax b)
                  ((fun _ _ -> Float_shim.f_neg) prec emax a) c d))
            | None -> None)
         | None -> None
       in
       let q_pn =
         match pos1 with
         | Some p ->
           let (a, b) = p in
           (match neg3 with
            | Some p0 ->
              let (c, d) = p0 in
              Some
              (neg0 prec emax
                (op_pp a b ((fun _ _ -> Float_shim.f_neg) prec emax d)
                  ((fun _ _ -> Float_shim.f_neg) prec emax c)))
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

(** val mul1 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let mul1 prec emax v1 v2 =
  combine_quadrants prec emax (mul_pp prec emax) v1 v2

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

(** val div1 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let div1 prec emax v1 v2 =
  combine_quadrants prec emax (div_pp prec emax) v1 v2

(** val cv_of_ctruth : Zarith_shim.z -> ctruth -> cval **)

let cv_of_ctruth sc = function
| CTTrue -> cv_inject_ival (iv_inject_singleton sc Zarith_shim.z_one)
| CTFalse -> cv_inject_ival (iv_inject_singleton sc Zarith_shim.z_zero)
| CTUnknown ->
  cv_inject_ival
    (iv_inject_set sc (Zarith_shim.z_zero :: (Zarith_shim.z_one :: [])))

(** val ival_remove_zero : ival -> ival **)

let ival_remove_zero iv = match iv with
| ISet s -> ISet (sorted_remove Zarith_shim.z_zero s)
| ITop t0 ->
  (match backward_comp_left Ne t0 (inject_singleton Zarith_shim.z_zero) with
   | Bottom -> ISet []
   | Value t' -> ITop t')
| _ -> iv

(** val assume_non_zero : Zarith_shim.z -> cval -> cval atruth **)

let assume_non_zero _ v =
  if cv_is_bottom v
  then TTrue
  else if negb (cv_contains_zero v)
       then TTrue
       else if negb (cv_contains_non_zero v)
            then TFalse
            else (match v with
                  | CVTop (bs, org) -> TUnknown (CVTop (bs, org))
                  | CVMap m ->
                    (match map_lookup base_null m with
                     | Some iv ->
                       let iv' = ival_remove_zero iv in
                       if ival_is_bottom_b iv'
                       then TUnknown (CVMap (cv_map_remove base_null m))
                       else TUnknown (CVMap (cv_map_insert base_null iv' m))
                     | None -> TTrue))

(** val rewrap_integer : Zarith_shim.z -> ikind -> cval -> cval **)

let rewrap_integer _ ik v =
  cv_cast_int_to_int ik.ik_size ik.ik_signed v

(** val forward_binop_int :
    Zarith_shim.z -> binop -> ikind -> cval -> cval -> cval **)

let forward_binop_int sc op ik v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match op with
        | BPlusA ->
          rewrap_integer sc ik (cv_add_untyped Zarith_shim.z_one v1 v2)
        | BMinusA ->
          rewrap_integer sc ik
            (cv_sub_untyped_pointwise Zarith_shim.z_one v1 v2)
        | BMult -> rewrap_integer sc ik (cv_mul v1 v2)
        | BDiv -> rewrap_integer sc ik (cv_div v1 v2)
        | BMod -> rewrap_integer sc ik (cv_c_rem v1 v2)
        | BShiftlt -> rewrap_integer sc ik (cv_shift_left v1 v2)
        | BShiftrt -> rewrap_integer sc ik (cv_shift_right v1 v2)
        | BBAnd -> rewrap_integer sc ik (cv_bitwise_and v1 v2)
        | BBOr -> rewrap_integer sc ik (cv_bitwise_or v1 v2)
        | BBXor -> rewrap_integer sc ik (cv_bitwise_xor v1 v2)
        | BLt -> cv_of_ctruth sc (cv_forward_comp_int CLt v1 v2)
        | BGt -> cv_of_ctruth sc (cv_forward_comp_int CGt v1 v2)
        | BLe -> cv_of_ctruth sc (cv_forward_comp_int CLe v1 v2)
        | BGe -> cv_of_ctruth sc (cv_forward_comp_int CGe v1 v2)
        | BEq -> cv_of_ctruth sc (cv_forward_comp_int CEq v1 v2)
        | BNe -> cv_of_ctruth sc (cv_forward_comp_int CNe v1 v2)
        | BPlusPI factor -> cv_add_untyped factor v1 v2
        | BMinusPI factor -> cv_add_untyped (Zarith_shim.z_opp factor) v1 v2
        | BMinusPP factor ->
          rewrap_integer sc ik (cv_sub_untyped_pointwise factor v1 v2))

(** val sc_default : Zarith_shim.z **)

let sc_default =
  default_small_cardinal

(** val default_prec : Zarith_shim.z **)

let default_prec =
  prec_of Double

(** val default_emax : Zarith_shim.z **)

let default_emax =
  emax_of Double

(** val neg1 : fval -> fval **)

let neg1 v =
  neg0 default_prec default_emax v

(** val abs0 : fprec -> fval -> fval **)

let abs0 p v =
  abs (prec_of p) (emax_of p) v

(** val add2 : fprec -> fval -> fval -> fval **)

let add2 p v1 v2 =
  add1 (prec_of p) (emax_of p) v1 v2

(** val sub2 : fprec -> fval -> fval -> fval **)

let sub2 p v1 v2 =
  sub1 (prec_of p) (emax_of p) v1 v2

(** val mul2 : fprec -> fval -> fval -> fval **)

let mul2 p v1 v2 =
  mul1 (prec_of p) (emax_of p) v1 v2

(** val div2 : fprec -> fval -> fval -> fval **)

let div2 p v1 v2 =
  div1 (prec_of p) (emax_of p) v1 v2

(** val forward_comp1 : relation0 -> fval -> fval -> truth0 **)

let forward_comp1 op v1 v2 =
  forward_comp0 default_prec default_emax op v1 v2

(** val forward_cast : fprec -> fprec -> fval -> fval **)

let forward_cast src dst v =
  match src with
  | Single ->
    (match dst with
     | Single -> forward_cast_id (prec_of Single) (emax_of Single) v
     | Double -> forward_cast_s2d v)
  | Double ->
    (match dst with
     | Single -> forward_cast_d2s v
     | Double -> forward_cast_id (prec_of Double) (emax_of Double) v)

(** val cast_int_to_float0 :
    fprec -> Zarith_shim.z option -> Zarith_shim.z option -> fval **)

let cast_int_to_float0 p lo_opt hi_opt =
  cast_int_to_float (prec_of p) (emax_of p) lo_opt hi_opt

(** val cast_float_to_int0 :
    fprec -> bool -> Zarith_shim.z -> fval -> (Zarith_shim.z * Zarith_shim.z)
    or_bottom0 **)

let cast_float_to_int0 p signed0 size0 v =
  cast_float_to_int (prec_of p) (emax_of p) signed0 size0 v

(** val cc_to_crel : comparison0 -> crel **)

let cc_to_crel = function
| Ceq -> CEq
| Cne -> CNe
| Clt -> CLt
| Cle -> CLe
| Cgt -> CGt
| Cge -> CGe

(** val cv_extract_f64 : cval -> fval option **)

let cv_extract_f64 = function
| CVTop (_, _) -> None
| CVMap m ->
  (match m with
   | [] -> None
   | p :: l ->
     let (b, i) = p in
     (match i with
      | IFloat64 fv ->
        (match l with
         | [] -> if Zarith_shim.z_eqb b base_null then Some fv else None
         | _ :: _ -> None)
      | _ -> None))

(** val cv_extract_f32 : cval -> fval option **)

let cv_extract_f32 = function
| CVTop (_, _) -> None
| CVMap m ->
  (match m with
   | [] -> None
   | p :: l ->
     let (b, i) = p in
     (match i with
      | IFloat32 fv ->
        (match l with
         | [] -> if Zarith_shim.z_eqb b base_null then Some fv else None
         | _ :: _ -> None)
      | _ -> None))

(** val cv_lift_binop_f64 : (fval -> fval -> fval) -> cval -> cval -> cval **)

let cv_lift_binop_f64 f v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match cv_extract_f64 v1 with
        | Some fv1 ->
          (match cv_extract_f64 v2 with
           | Some fv2 -> CVMap ((base_null, (IFloat64 (f fv1 fv2))) :: [])
           | None -> cv_top)
        | None -> cv_top)

(** val cv_lift_binop_f32 : (fval -> fval -> fval) -> cval -> cval -> cval **)

let cv_lift_binop_f32 f v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match cv_extract_f32 v1 with
        | Some fv1 ->
          (match cv_extract_f32 v2 with
           | Some fv2 -> CVMap ((base_null, (IFloat32 (f fv1 fv2))) :: [])
           | None -> cv_top)
        | None -> cv_top)

(** val cv_add_f64 : cval -> cval -> cval **)

let cv_add_f64 =
  cv_lift_binop_f64 (add2 Double)

(** val cv_sub_f64 : cval -> cval -> cval **)

let cv_sub_f64 =
  cv_lift_binop_f64 (sub2 Double)

(** val cv_mul_f64 : cval -> cval -> cval **)

let cv_mul_f64 =
  cv_lift_binop_f64 (mul2 Double)

(** val cv_div_f64 : cval -> cval -> cval **)

let cv_div_f64 =
  cv_lift_binop_f64 (div2 Double)

(** val cv_add_f32 : cval -> cval -> cval **)

let cv_add_f32 =
  cv_lift_binop_f32 (add2 Single)

(** val cv_sub_f32 : cval -> cval -> cval **)

let cv_sub_f32 =
  cv_lift_binop_f32 (sub2 Single)

(** val cv_mul_f32 : cval -> cval -> cval **)

let cv_mul_f32 =
  cv_lift_binop_f32 (mul2 Single)

(** val cv_div_f32 : cval -> cval -> cval **)

let cv_div_f32 =
  cv_lift_binop_f32 (div2 Single)

(** val cv_forward_comp_f64 : crel -> cval -> cval -> ctruth **)

let cv_forward_comp_f64 op v1 v2 =
  match cv_extract_f64 v1 with
  | Some fv1 ->
    (match cv_extract_f64 v2 with
     | Some fv2 -> ctruth_of_fval (forward_comp1 (crel_to_fval op) fv1 fv2)
     | None -> CTUnknown)
  | None -> CTUnknown

(** val cv_forward_comp_f32 : crel -> cval -> cval -> ctruth **)

let cv_forward_comp_f32 op v1 v2 =
  match cv_extract_f32 v1 with
  | Some fv1 ->
    (match cv_extract_f32 v2 with
     | Some fv2 ->
       ctruth_of_fval
         (forward_comp0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) (crel_to_fval op) fv1 fv2)
     | None -> CTUnknown)
  | None -> CTUnknown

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

(** val am_add :
    Zarith_shim.z -> 'a1 -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * 'a1) list **)

let rec am_add k v m = match m with
| [] -> (k, v) :: []
| p :: r ->
  let (k', v') = p in
  if Zarith_shim.z_ltb k k'
  then (k, v) :: m
  else if Zarith_shim.z_eqb k k'
       then (k, v) :: r
       else (k', v') :: (am_add k v r)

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

type base_kind =
| BKNull
| BKGlobal
| BKLocal
| BKFormal
| BKLogic
| BKAllocated
| BKAbsolute

type base_info = { bi_kind : base_kind; bi_validity : base_validity;
                   bi_read_only : bool }

type model_env = base_id0 -> base_info

(** val env_validity : model_env -> base_id0 -> base_validity **)

let env_validity env b =
  (env b).bi_validity

(** val bi_is_null : base_info -> bool **)

let bi_is_null bi =
  match bi.bi_kind with
  | BKNull -> true
  | _ -> false

(** val default_value : base_kind -> v_or_uninit **)

let default_value = function
| BKNull -> vou_bottom
| BKAllocated -> vou_bottom
| BKAbsolute -> vou_bottom
| _ -> vou_uninitialized

(** val default_offsetmap : base_info -> offsetmap or_bottom1 **)

let default_offsetmap bi =
  match size_from_validity bi.bi_validity with
  | Bottom1 -> Bottom1
  | Value1 size0 ->
    Value1 (om_create_isotropic size0 (default_value bi.bi_kind))

type model =
| MBottom
| MTop
| MMap of (base_id0 * offsetmap) list

(** val find_or_default :
    model_env -> base_id0 -> (base_id0 * offsetmap) list -> offsetmap
    or_bottom1 **)

let find_or_default env b m =
  match am_find b m with
  | Some om -> Value1 om
  | None -> default_offsetmap (env b)

type addr_bits =
| ABTop of base_set0 * origin0
| ABMap of (base_id0 * ival_in) list

type addr_bytes = addr_bits

type size_or_top =
| SValue of Zarith_shim.z
| STop

type location = { loc_addr : addr_bits; loc_size : size_or_top }

type access_kind =
| AKRead
| AKWrite
| AKObjectPointer
| AKAnyPointer

(** val tag : Zarith_shim.z list -> (Zarith_shim.z * unit) list **)

let tag l =
  map (fun b -> (b, ())) l

(** val ls_add : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list **)

let ls_add b l =
  map fst (am_add b () (tag l))

(** val ii_nonbot : ival_in -> ival_in option **)

let ii_nonbot iv = match iv with
| IBot -> None
| IRange (_, _, _, _) -> Some iv

(** val lo_join :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let lo_join l1 l2 =
  match l1 with
  | Some a ->
    (match l2 with
     | Some b -> Some (Zarith_shim.z_min a b)
     | None -> None)
  | None -> None

(** val hi_join :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let hi_join h1 h2 =
  match h1 with
  | Some a ->
    (match h2 with
     | Some b -> Some (Zarith_shim.z_max a b)
     | None -> None)
  | None -> None

(** val ii_hull : ival_in -> ival_in -> ival_in **)

let ii_hull a b =
  match a with
  | IBot -> b
  | IRange (l1, h1, r1, m1) ->
    (match b with
     | IBot -> a
     | IRange (l2, h2, r2, m2) ->
       if (&&) (Zarith_shim.z_eqb m1 m2) (Zarith_shim.z_eqb r1 r2)
       then IRange ((lo_join l1 l2), (hi_join h1 h2), r1, m1)
       else IRange ((lo_join l1 l2), (hi_join h1 h2), Zarith_shim.z_zero,
              Zarith_shim.z_one))

(** val ii_scale8 : ival_in -> ival_in **)

let ii_scale8 = function
| IBot -> IBot
| IRange (lo, hi, r, m) ->
  IRange
    ((option_map
       (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))
       lo),
    (option_map
      (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))))
      hi),
    (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))) r),
    (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))) m))

(** val afm :
    (Zarith_shim.z -> 'a1 -> ival_in) -> (Zarith_shim.z * 'a1) list ->
    (Zarith_shim.z * ival_in) list **)

let afm g m =
  am_filter_map (fun k v -> ii_nonbot (g k v)) m

(** val ab_bottom : addr_bits **)

let ab_bottom =
  ABMap []

(** val ab_top : addr_bits **)

let ab_top =
  ABTop (BSTop, Zarith_shim.z_zero)

(** val ab_add : base_id0 -> ival_in -> addr_bits -> addr_bits **)

let ab_add b iv a =
  match iv with
  | IBot -> a
  | IRange (_, _, _, _) ->
    (match a with
     | ABTop (bs, o) ->
       (match bs with
        | BSTop -> a
        | BSFin l -> ABTop ((BSFin (ls_add b l)), o))
     | ABMap m ->
       ABMap
         (am_add b
           (match am_find b m with
            | Some old -> ii_hull old iv
            | None -> iv)
           m))

(** val ab_map_ival : (ival_in -> ival_in) -> addr_bits -> addr_bits **)

let ab_map_ival f a = match a with
| ABTop (_, _) -> a
| ABMap m -> ABMap (afm (fun _ -> f) m)

(** val ab_of_bytes : addr_bytes -> addr_bits **)

let ab_of_bytes a =
  ab_map_ival ii_scale8 a

(** val is_write : access_kind -> bool **)

let is_write = function
| AKWrite -> true
| _ -> false

(** val is_anyptr : access_kind -> bool **)

let is_anyptr = function
| AKAnyPointer -> true
| _ -> false

(** val is_empty_access : access_kind -> Zarith_shim.z -> bool **)

let is_empty_access ak n0 =
  match ak with
  | AKRead -> Zarith_shim.z_eqb n0 Zarith_shim.z_zero
  | AKWrite -> Zarith_shim.z_eqb n0 Zarith_shim.z_zero
  | _ -> true

(** val last_valid_offset_under :
    access_kind -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let last_valid_offset_under ak n0 mx =
  match ak with
  | AKRead ->
    if Zarith_shim.z_eqb n0 Zarith_shim.z_zero
    then mx
    else Zarith_shim.z_sub mx (Zarith_shim.z_sub n0 Zarith_shim.z_one)
  | AKWrite ->
    if Zarith_shim.z_eqb n0 Zarith_shim.z_zero
    then mx
    else Zarith_shim.z_sub mx (Zarith_shim.z_sub n0 Zarith_shim.z_one)
  | _ -> Zarith_shim.z_add mx Zarith_shim.z_one

(** val loc_top : location **)

let loc_top =
  { loc_addr = ab_top; loc_size = STop }

(** val ii_is_zero : ival_in -> bool **)

let ii_is_zero = function
| IBot -> false
| IRange (lo, hi, _, _) ->
  (match lo with
   | Some a ->
     (match hi with
      | Some c ->
        (&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
          (Zarith_shim.z_eqb c Zarith_shim.z_zero)
      | None -> false)
   | None -> false)

(** val bounds_ok :
    access_kind -> Zarith_shim.z -> ival_in -> Zarith_shim.z -> Zarith_shim.z
    -> bool **)

let bounds_ok ak n0 iv mn mx =
  match iv with
  | IBot -> false
  | IRange (lo, hi, _, _) ->
    (match lo with
     | Some a ->
       (match hi with
        | Some c ->
          (&&) (Zarith_shim.z_leb mn a)
            (Zarith_shim.z_leb c (last_valid_offset_under ak n0 mx))
        | None -> false)
     | None -> false)

(** val offset_is_in_validity :
    access_kind -> Zarith_shim.z -> base_validity -> ival_in -> bool **)

let offset_is_in_validity ak n0 val0 iv =
  match val0 with
  | VInvalid -> (&&) (is_anyptr ak) (ii_is_zero iv)
  | VEmpty -> (&&) (is_empty_access ak n0) (ii_is_zero iv)
  | VKnown (lo, hi) -> bounds_ok ak n0 iv lo hi
  | VUnknown (lo, kh, _) ->
    (&&) (Zarith_shim.z_leb lo kh) (bounds_ok ak n0 iv lo kh)
  | VVariable (_, mn, _) -> bounds_ok ak n0 iv Zarith_shim.z_zero mn

(** val is_valid_offset :
    model_env -> access_kind -> Zarith_shim.z -> base_id0 -> ival_in -> bool **)

let is_valid_offset env ak n0 b iv =
  (||) (ival_in_is_bottom iv)
    ((&&) (negb ((&&) (is_write ak) (env b).bi_read_only))
      ((||) (offset_is_in_validity ak n0 (env b).bi_validity iv)
        ((&&) ((&&) (is_anyptr ak) (bi_is_null (env b))) (ii_is_zero iv))))

(** val loc_is_valid : model_env -> access_kind -> location -> bool **)

let loc_is_valid env ak l =
  match l.loc_size with
  | SValue n0 ->
    (match l.loc_addr with
     | ABTop (_, _) -> false
     | ABMap m ->
       forallb (fun kv -> is_valid_offset env ak n0 (fst kv) (snd kv)) m)
  | STop -> false

(** val ival_top : ival_in **)

let ival_top =
  IRange (None, None, Zarith_shim.z_zero, Zarith_shim.z_one)

(** val vou_join_list : v_or_uninit list -> v_or_uninit **)

let vou_join_list l =
  fold_right vou_join vou_bottom l

(** val addr_top_all : addr_bits -> bool **)

let addr_top_all = function
| ABTop (bs, _) -> (match bs with
                    | BSTop -> true
                    | BSFin _ -> false)
| ABMap _ -> false

(** val addr_is_map : addr_bits -> bool **)

let addr_is_map = function
| ABTop (_, _) -> false
| ABMap _ -> true

(** val loc_keys : addr_bits -> (base_id0 * ival_in) list **)

let loc_keys = function
| ABTop (bs, _) ->
  (match bs with
   | BSTop -> []
   | BSFin l -> map (fun b -> (b, ival_top)) l)
| ABMap m -> m

(** val find_imprecise_base :
    model_env -> (base_id0 * offsetmap) list -> base_id0 -> v_or_uninit **)

let find_imprecise_base env m b =
  match find_or_default env b m with
  | Bottom1 -> vou_bottom
  | Value1 om -> om_find_imprecise_everywhere om

(** val find_value_base :
    model_env -> bool -> bool -> Zarith_shim.z -> (base_id0 * offsetmap) list
    -> base_id0 -> ival_in -> v_or_uninit **)

let find_value_base env le cb n0 m b iv =
  match find_or_default env b m with
  | Bottom1 -> vou_bottom
  | Value1 om -> om_find le cb (env_validity env b) iv n0 om

(** val m_find_indeterminate :
    model_env -> bool -> bool -> model -> location -> v_or_uninit **)

let m_find_indeterminate env le cb st loc =
  match st with
  | MBottom -> vou_bottom
  | MTop -> vou_top
  | MMap m ->
    if addr_top_all loc.loc_addr
    then vou_top
    else let keys = loc_keys loc.loc_addr in
         (match loc.loc_size with
          | SValue n0 ->
            if addr_is_map loc.loc_addr
            then vou_join_list
                   (map (fun kv ->
                     find_value_base env le cb n0 m (fst kv) (snd kv)) keys)
            else vou_join_list
                   (map (fun kv -> find_imprecise_base env m (fst kv)) keys)
          | STop ->
            vou_join_list
              (map (fun kv -> find_imprecise_base env m (fst kv)) keys))

type alarm_kind =
| AKDivisionByZero
| AKSignedOverflow
| AKShift
| AKIndexOutOfBound
| AKMemoryAccess
| AKInitialization
| AKDangling
| AKFloatToInt
| AKIsNanOrInfinite
| AKPointerComparison

(** val alarm_kind_index : alarm_kind -> Zarith_shim.z **)

let alarm_kind_index = function
| AKDivisionByZero -> Zarith_shim.z_zero
| AKSignedOverflow -> Zarith_shim.z_one
| AKShift -> (Zarith_shim.z_2p Zarith_shim.z_one)
| AKIndexOutOfBound -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| AKMemoryAccess -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| AKInitialization -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| AKDangling -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
| AKFloatToInt -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
| AKIsNanOrInfinite ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| AKPointerComparison ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val alarm_key : alarm_kind -> Zarith_shim.z -> Zarith_shim.z **)

let alarm_key k site =
  Zarith_shim.z_add
    (Zarith_shim.z_mul site (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
    (alarm_kind_index k)

type alarm_status =
| STTrue
| STFalse
| STUnknown

type alarmset =
| ASJust of (Zarith_shim.z * alarm_status) list
| ASAllBut of (Zarith_shim.z * alarm_status) list

(** val as_get : alarmset -> (Zarith_shim.z * alarm_status) list **)

let as_get = function
| ASJust m -> m
| ASAllBut m -> m

(** val as_default : alarmset -> alarm_status **)

let as_default = function
| ASJust _ -> STTrue
| ASAllBut _ -> STUnknown

type tval = { tv_signed : bool; tv_val : cval }

type temp_map = (Zarith_shim.z * tval) list

type abs_state =
| ASBottom
| ASState of temp_map * model * alarmset

type actx = { ax_menv : model_env; ax_vars : (Zarith_shim.z * base_id0) list;
              ax_cenv : composite_env }

(** val engine_sc : Zarith_shim.z **)

let engine_sc =
  sc_default

(** val sg_of_type : type0 -> bool **)

let sg_of_type = function
| Tint (_, s, _) -> (match s with
                     | Signed -> true
                     | Unsigned -> false)
| Tlong (s, _) -> (match s with
                   | Signed -> true
                   | Unsigned -> false)
| _ -> false

type eval_ops = { ev_expr : (actx -> Zarith_shim.z -> expr -> abs_state ->
                            cval * alarmset);
                  ev_lvalue : (actx -> Zarith_shim.z -> expr -> abs_state ->
                              location * alarmset);
                  ev_cast : (actx -> Zarith_shim.z -> type0 -> type0 -> cval
                            -> cval * alarmset);
                  ev_reduce : (actx -> bool -> expr -> abs_state -> abs_state) }

(** val status_eqb : alarm_status -> alarm_status -> bool **)

let status_eqb s t0 =
  match s with
  | STTrue -> (match t0 with
               | STTrue -> true
               | _ -> false)
  | STFalse -> (match t0 with
                | STFalse -> true
                | _ -> false)
  | STUnknown -> (match t0 with
                  | STUnknown -> true
                  | _ -> false)

(** val as_status_join : alarm_status -> alarm_status -> alarm_status **)

let as_status_join s t0 =
  match s with
  | STTrue -> (match t0 with
               | STTrue -> STTrue
               | _ -> STUnknown)
  | STFalse -> (match t0 with
                | STTrue -> STUnknown
                | x -> x)
  | STUnknown -> STUnknown

(** val as_status_narrow :
    alarm_status -> alarm_status -> alarm_status option **)

let as_status_narrow s t0 =
  match s with
  | STTrue ->
    (match t0 with
     | STTrue -> Some STTrue
     | STFalse -> None
     | STUnknown -> Some s)
  | STFalse ->
    (match t0 with
     | STTrue -> None
     | STFalse -> Some STFalse
     | STUnknown -> Some s)
  | STUnknown -> Some t0

(** val as_status_narrow_total :
    alarm_status -> alarm_status -> alarm_status **)

let as_status_narrow_total s t0 =
  match as_status_narrow s t0 with
  | Some r -> r
  | None -> STUnknown

(** val as_none : alarmset **)

let as_none =
  ASJust []

(** val as_all : alarmset **)

let as_all =
  ASAllBut []

(** val as_singleton : alarm_status -> Zarith_shim.z -> alarmset **)

let as_singleton s key =
  match s with
  | STTrue -> ASJust []
  | _ -> ASJust ((key, s) :: [])

(** val as_of_default :
    alarm_status -> (Zarith_shim.z * alarm_status) list -> alarmset **)

let as_of_default d m =
  match d with
  | STTrue -> ASJust m
  | _ -> ASAllBut m

(** val as_norm : alarm_status -> alarm_status -> alarm_status option **)

let as_norm d s =
  if status_eqb s d then None else Some s

(** val as_merge :
    bool -> (alarm_status -> alarm_status -> alarm_status) -> alarmset ->
    alarmset -> alarmset **)

let as_merge combine f a b =
  let d1 = as_default a in
  let d2 = as_default b in
  let d = f d1 d2 in
  as_of_default d
    (am_merge (fun _ p q -> as_norm d (f p q)) (fun _ p ->
      as_norm d (if combine then p else f p d2)) (fun _ q ->
      as_norm d (if combine then q else f d1 q)) (as_get a) (as_get b))

(** val as_union : alarmset -> alarmset -> alarmset **)

let as_union a b =
  as_merge false as_status_join a b

(** val as_combine : alarmset -> alarmset -> alarmset **)

let as_combine a b =
  as_merge true as_status_narrow_total a b

type lval_occ = { lo_id : Zarith_shim.z; lo_volatile : bool;
                  lo_singleton_loc : bool }

(** val count_occ : Zarith_shim.z -> lval_occ list -> int **)

let rec count_occ id = function
| [] -> 0
| o :: rest ->
  if Zarith_shim.z_eqb o.lo_id id
  then Stdlib.succ (count_occ id rest)
  else count_occ id rest

(** val all_safe_occ : Zarith_shim.z -> lval_occ list -> bool **)

let rec all_safe_occ id = function
| [] -> true
| o :: rest ->
  if Zarith_shim.z_eqb o.lo_id id
  then (&&) ((&&) (negb o.lo_volatile) o.lo_singleton_loc)
         (all_safe_occ id rest)
  else all_safe_occ id rest

(** val mem_Z : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec mem_Z x = function
| [] -> false
| y :: ys -> if Zarith_shim.z_eqb x y then true else mem_Z x ys

(** val dedup_Z : Zarith_shim.z list -> Zarith_shim.z list **)

let rec dedup_Z = function
| [] -> []
| x :: xs -> if mem_Z x xs then dedup_Z xs else x :: (dedup_Z xs)

(** val select_nonlinear_vars :
    lval_occ list -> (Zarith_shim.z -> cval option) -> Zarith_shim.z list **)

let select_nonlinear_vars occs lookup =
  let ids = dedup_Z (map (fun l -> l.lo_id) occs) in
  filter (fun id ->
    (&&)
      ((&&) (Nat.leb (Stdlib.succ (Stdlib.succ 0)) (count_occ id occs))
        (all_safe_occ id occs))
      (match lookup id with
       | Some v -> can_subdivide_cval v
       | None -> false))
    ids

(** val is_enumerable_cval : cval -> bool **)

let is_enumerable_cval v = match v with
| CVTop (_, _) -> false
| CVMap m ->
  (&&)
    ((&&) (Nat.ltb 0 (length m))
      (Nat.ltb (length m) (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
        (Stdlib.succ 0)))))))
    (can_subdivide_cval v)

(** val select_influential_vars :
    lval_occ list -> (Zarith_shim.z -> cval option) -> Zarith_shim.z list **)

let select_influential_vars occs lookup =
  let ids = dedup_Z (map (fun l -> l.lo_id) occs) in
  filter (fun id ->
    (&&) (all_safe_occ id occs)
      (match lookup id with
       | Some v -> is_enumerable_cval v
       | None -> false))
    ids

type subdiv_disjunct = { sd_hyps : cval list; sd_val : cval;
                         sd_alarms : alarmset }

(** val scale_budget : int -> int -> int **)

let scale_budget subdivnb nb =
  if (&&) (Nat.ltb (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))) nb)
       (Nat.ltb nb (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
         0))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
  then Nat.div (mul subdivnb nb)
         (Nat.pow (Stdlib.succ (Stdlib.succ 0)) (sub nb (Stdlib.succ 0)))
  else subdivnb

(** val cv_int_min : cval -> Zarith_shim.z option **)

let cv_int_min = function
| CVTop (_, _) -> None
| CVMap m ->
  (match map_lookup base_null m with
   | Some i ->
     (match i with
      | ISet s -> (match s with
                   | [] -> None
                   | x :: _ -> Some x)
      | ITop t0 -> t0.min
      | _ -> None)
   | None -> None)

(** val cv_int_max : cval -> Zarith_shim.z option **)

let cv_int_max = function
| CVTop (_, _) -> None
| CVMap m ->
  (match map_lookup base_null m with
   | Some i ->
     (match i with
      | ISet s ->
        (match s with
         | [] -> None
         | x :: xs -> Some (fold_right Zarith_shim.z_max x xs))
      | ITop t0 -> t0.max
      | _ -> None)
   | None -> None)

(** val worse_min_disjunct : subdiv_disjunct -> subdiv_disjunct -> bool **)

let worse_min_disjunct d1 d2 =
  if cv_is_bottom d1.sd_val
  then false
  else if cv_is_bottom d2.sd_val
       then true
       else (match cv_int_min d1.sd_val with
             | Some a ->
               (match cv_int_min d2.sd_val with
                | Some b -> Zarith_shim.z_ltb a b
                | None -> false)
             | None ->
               (match cv_int_min d2.sd_val with
                | Some _ -> true
                | None -> false))

(** val worse_max_disjunct : subdiv_disjunct -> subdiv_disjunct -> bool **)

let worse_max_disjunct d1 d2 =
  if cv_is_bottom d1.sd_val
  then false
  else if cv_is_bottom d2.sd_val
       then true
       else (match cv_int_max d1.sd_val with
             | Some a ->
               (match cv_int_max d2.sd_val with
                | Some b -> Zarith_shim.z_ltb b a
                | None -> false)
             | None ->
               (match cv_int_max d2.sd_val with
                | Some _ -> true
                | None -> false))

(** val pick_worst_aux :
    (subdiv_disjunct -> subdiv_disjunct -> bool) -> subdiv_disjunct ->
    subdiv_disjunct list -> subdiv_disjunct list ->
    subdiv_disjunct * subdiv_disjunct list **)

let rec pick_worst_aux worse cur acc = function
| [] -> (cur, acc)
| x :: xs ->
  if worse x cur
  then pick_worst_aux worse x (cur :: acc) xs
  else pick_worst_aux worse cur (x :: acc) xs

(** val pick_worst_disjunct :
    (subdiv_disjunct -> subdiv_disjunct -> bool) -> subdiv_disjunct list ->
    (subdiv_disjunct * subdiv_disjunct list) option **)

let pick_worst_disjunct worse = function
| [] -> None
| d :: rest -> Some (pick_worst_aux worse d [] rest)

(** val subdiv_loop :
    int -> (subdiv_disjunct -> subdiv_disjunct -> bool) -> (cval list ->
    subdiv_disjunct) -> subdiv_disjunct list -> subdiv_disjunct list **)

let rec subdiv_loop budget worse compute worklist =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> worklist)
    (fun budget' ->
    match pick_worst_disjunct worse worklist with
    | Some p ->
      let (d, rest) = p in
      (match split_env_list d.sd_hyps with
       | Some sub_hyps_list ->
         let new_ds = map compute sub_hyps_list in
         subdiv_loop budget' worse compute (app new_ds rest)
       | None -> worklist)
    | None -> worklist)
    budget

(** val subdiv_two_pass :
    int -> (cval list -> subdiv_disjunct) -> cval list -> subdiv_disjunct list **)

let subdiv_two_pass budget compute init_hyps =
  let d0 = compute init_hyps in
  let w1 = subdiv_loop budget worse_min_disjunct compute (d0 :: []) in
  subdiv_loop budget worse_max_disjunct compute w1

(** val join_hyps : Zarith_shim.z -> cval list -> cval list -> cval list **)

let rec join_hyps sc h1 h2 =
  match h1 with
  | [] -> []
  | v1 :: r1 ->
    (match h2 with
     | [] -> []
     | v2 :: r2 -> (cv_join sc v1 v2) :: (join_hyps sc r1 r2))

(** val bottom_hyps : int -> cval list **)

let bottom_hyps n0 =
  repeat cv_bottom n0

(** val flatten_step :
    Zarith_shim.z -> subdiv_disjunct -> subdiv_disjunct -> subdiv_disjunct **)

let flatten_step sc acc d =
  let hyps =
    if cv_is_bottom d.sd_val
    then acc.sd_hyps
    else join_hyps sc acc.sd_hyps d.sd_hyps
  in
  { sd_hyps = hyps; sd_val = (cv_join sc acc.sd_val d.sd_val); sd_alarms =
  (as_union acc.sd_alarms d.sd_alarms) }

(** val flatten_disjuncts :
    Zarith_shim.z -> int -> subdiv_disjunct list -> subdiv_disjunct **)

let flatten_disjuncts sc n0 ds =
  fold_left (flatten_step sc) ds { sd_hyps = (bottom_hyps n0); sd_val =
    cv_bottom; sd_alarms = as_none }

(** val subdiv_evaluate :
    Zarith_shim.z -> int -> (cval list -> subdiv_disjunct) -> cval list ->
    subdiv_disjunct **)

let subdiv_evaluate sc subdivnb compute init_hyps =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> compute init_hyps)
    (fun _ ->
    match init_hyps with
    | [] -> compute init_hyps
    | _ :: _ ->
      let budget = scale_budget subdivnb (length init_hyps) in
      let ds = subdiv_two_pass budget compute init_hyps in
      flatten_disjuncts sc (length init_hyps) ds)
    subdivnb

(** val iv_contains_zero : ival -> bool **)

let iv_contains_zero = function
| ISet s -> sorted_mem_b Zarith_shim.z_zero s
| IFloat32 fv ->
  contains_a_zero (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv
| IFloat64 fv ->
  contains_a_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv
| ITop t0 -> mem Zarith_shim.z_zero t0

(** val iv_contains_non_zero : ival -> bool **)

let iv_contains_non_zero = function
| ISet s ->
  existsb (fun z0 -> negb (Zarith_shim.z_eqb z0 Zarith_shim.z_zero)) s
| IFloat32 fv ->
  contains_non_zero (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv
| IFloat64 fv ->
  contains_non_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv
| ITop t0 ->
  (match t0.min with
   | Some z0 ->
     (Zarith_shim.z_case
        (fun _ ->
        match t0.max with
        | Some z1 ->
          (Zarith_shim.z_case
             (fun _ -> false)
             (fun _ -> true)
             (fun _ -> true)
             z1)
        | None -> true)
        (fun _ -> true)
        (fun _ -> true)
        z0)
   | None -> true)

(** val cv_contains_zero0 : cval -> bool **)

let cv_contains_zero0 = function
| CVTop (_, _) -> true
| CVMap m ->
  (match map_lookup base_null m with
   | Some iv -> iv_contains_zero iv
   | None -> false)

(** val cv_contains_non_zero0 : cval -> bool **)

let cv_contains_non_zero0 = function
| CVTop (_, _) -> true
| CVMap m ->
  existsb (fun kv ->
    if Zarith_shim.z_eqb (fst kv) base_null
    then iv_contains_non_zero (snd kv)
    else true) m

(** val cond_may_hold_cval : bool -> cval -> bool **)

let cond_may_hold_cval positive0 v =
  if positive0 then cv_contains_non_zero0 v else cv_contains_zero0 v

(** val reduce_by_enumeration :
    Zarith_shim.z -> int -> (cval -> bool) -> cval -> cval **)

let reduce_by_enumeration sc upto cond_may_hold v =
  let parts = enumerate_cval upto v in
  let kept = filter cond_may_hold parts in
  let joined = fold_left (cv_join sc) kept cv_bottom in cv_narrow v joined

(** val cval_of_v_scalar : v_scalar -> cval **)

let cval_of_v_scalar = function
| VBot -> cv_bottom
| VZero -> cv_singleton_zero
| VInt (lo, hi, rem0, modu0) ->
  CVMap ((base_null, (ITop { min = lo; max = hi; rem = rem0; modu =
    modu0 })) :: [])
| VTop -> cv_top

(** val cval_of_vou : v_or_uninit -> cval **)

let cval_of_vou v =
  cval_of_v_scalar v.vou_val

(** val rd32 : bool -> Int.int -> Zarith_shim.z **)

let rd32 sg i =
  if sg then Int.signed i else Int.unsigned i

(** val rd64 : bool -> Int64.int -> Zarith_shim.z **)

let rd64 sg i =
  if sg then Int64.signed i else Int64.unsigned i

(** val rr : Zarith_shim.z -> bool -> bool -> cval -> cval **)

let rr w from to0 cv =
  if eqb from to0 then cv else cv_cast_int_to_int w to0 cv

(** val bool01 : cval **)

let bool01 =
  cv_of_ctruth engine_sc CTUnknown

(** val sgb : signedness -> bool **)

let sgb = function
| Signed -> true
| Unsigned -> false

(** val rng_cval : Zarith_shim.z option -> Zarith_shim.z option -> cval **)

let rng_cval mn mx =
  CVMap ((Zarith_shim.z_zero, (ITop (inject_range mn mx))) :: [])

(** val cv_bounds :
    cval -> (Zarith_shim.z option * Zarith_shim.z option) option **)

let cv_bounds = function
| CVTop (_, _) -> None
| CVMap m ->
  (match map_lookup Zarith_shim.z_zero m with
   | Some i ->
     (match i with
      | ISet s ->
        (match s with
         | [] -> None
         | x :: xs ->
           Some ((Some (fold_right Zarith_shim.z_min x xs)), (Some
             (fold_right Zarith_shim.z_max x xs))))
      | ITop t0 -> Some (t0.min, t0.max)
      | _ -> None)
   | None -> None)

(** val in_rng :
    Zarith_shim.z option -> Zarith_shim.z option -> cval -> bool **)

let in_rng mn mx c =
  cv_is_included c (rng_cval mn mx)

(** val small_pos : cval -> bool **)

let small_pos c =
  in_rng (Some Zarith_shim.z_zero) (Some (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))))))))))))))))))))))) c

(** val cmp_of : binary_operation -> comparison0 option **)

let cmp_of = function
| Oeq -> Some Ceq
| One -> Some Cne
| Olt -> Some Clt
| Ogt -> Some Cgt
| Ole -> Some Cle
| Oge -> Some Cge
| _ -> None

(** val b64_to_flt : float -> flt **)

let b64_to_flt f =
  (fun b -> let rec go i cur acc = if i = 64 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Stdlib.Int64.shift_left 1L i else 0L in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Stdlib.Int64.logor acc bit) in Stdlib.Int64.float_of_bits (go 0 b 0L))
    (bits_of_b64 f)

(** val b32_to_flt : float32 -> flt **)

let b32_to_flt f =
  (fun b -> let rec go i cur acc = if i = 32 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Stdlib.Int32.shift_left 1l i else 0l in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Stdlib.Int32.logor acc bit) in Stdlib.Int32.float_of_bits (go 0 b 0l))
    (bits_of_b32 f)

(** val fconst64 : float -> cval **)

let fconst64 f =
  cv_inject_float64
    (singleton (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      (b64_to_flt f))

(** val fconst32 : float32 -> cval **)

let fconst32 f =
  cv_inject_float32
    (singleton (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
      (b32_to_flt f))

(** val of64 : (fval -> cval) -> cval -> cval **)

let of64 k c =
  match cv_extract_f64 c with
  | Some a -> k a
  | None -> cv_top

(** val of32 : (fval -> cval) -> cval -> cval **)

let of32 k c =
  match cv_extract_f32 c with
  | Some a -> k a
  | None -> cv_top

(** val ob_ok : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let ob_ok lo hi =
  match lo with
  | Some a -> (match hi with
               | Some b -> Zarith_shim.z_leb a b
               | None -> true)
  | None -> true

(** val i2f64 : cval -> cval **)

let i2f64 c =
  match cv_bounds c with
  | Some p ->
    let (lo, hi) = p in
    if ob_ok lo hi
    then cv_inject_float64 (cast_int_to_float0 Double lo hi)
    else cv_top
  | None -> cv_top

(** val i2f32 : cval -> cval **)

let i2f32 c =
  match cv_bounds c with
  | Some p ->
    let (lo, hi) = p in
    if ob_ok lo hi
    then cv_inject_float32 (cast_int_to_float0 Single lo hi)
    else cv_top
  | None -> cv_top

(** val zrange : (Zarith_shim.z * Zarith_shim.z) or_bottom0 -> cval **)

let zrange = function
| Bottom0 -> cv_top
| Value0 p ->
  let (lo, hi) = p in
  if Zarith_shim.z_leb lo hi then rng_cval (Some lo) (Some hi) else cv_top

(** val f2z64 : bool -> Zarith_shim.z -> fval -> cval **)

let f2z64 signed0 size0 a =
  zrange (cast_float_to_int0 Double signed0 size0 a)

(** val f2z32 : bool -> Zarith_shim.z -> fval -> cval **)

let f2z32 signed0 size0 a =
  zrange (cast_float_to_int0 Single signed0 size0 a)

(** val cast_int_abs :
    intsize -> signedness -> bool -> bool -> cval -> cval **)

let cast_int_abs sz si s sgo cv =
  match sz with
  | I8 ->
    rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one))))) (sgb si) sgo
      (cv_cast_int_to_int (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p Zarith_shim.z_one))) (sgb si) cv)
  | I16 ->
    rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one))))) (sgb si) sgo
      (cv_cast_int_to_int (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))) (sgb si) cv)
  | I32 ->
    rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one))))) s sgo cv
  | IBool -> bool01

(** val abs_cast : type0 -> type0 -> cval -> cval **)

let abs_cast t1 t2 cv =
  let s1 = sg_of_type t1 in
  let s2 = sg_of_type t2 in
  (match classify_cast t1 t2 with
   | Cast_case_pointer ->
     rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))) s1 s2 cv
   | Cast_case_i2i (sz2, si2) -> cast_int_abs sz2 si2 s1 s2 cv
   | Cast_case_f2f -> cv
   | Cast_case_s2s -> cv
   | Cast_case_f2s ->
     of64 (fun a -> cv_inject_float32 (forward_cast Double Single a)) cv
   | Cast_case_s2f ->
     of32 (fun a -> cv_inject_float64 (forward_cast Single Double a)) cv
   | Cast_case_i2f si1 ->
     i2f64
       (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) s1
         (sgb si1) cv)
   | Cast_case_i2s si1 ->
     i2f32
       (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) s1
         (sgb si1) cv)
   | Cast_case_f2i (sz2, si2) ->
     cast_int_abs sz2 si2 (sgb si2) s2
       (of64
         (f2z64 (sgb si2) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))
         cv)
   | Cast_case_s2i (sz2, si2) ->
     cast_int_abs sz2 si2 (sgb si2) s2
       (of32
         (f2z32 (sgb si2) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))
         cv)
   | Cast_case_l2l ->
     rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))) s1 s2 cv
   | Cast_case_i2l si1 ->
     cv_cast_int_to_int (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))) s2
       (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) s1
         (sgb si1) cv)
   | Cast_case_l2i (sz2, si2) ->
     cast_int_abs sz2 si2 false s2
       (cv_cast_int_to_int (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))) false
         (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one)))))) s1 false cv))
   | Cast_case_l2f si1 ->
     i2f64
       (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))))) s1 (sgb si1) cv)
   | Cast_case_l2s si1 ->
     i2f32
       (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))))) s1 (sgb si1) cv)
   | Cast_case_f2l si2 ->
     rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))) (sgb si2) s2
       (of64
         (f2z64 (sgb si2) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))
         cv)
   | Cast_case_s2l si2 ->
     rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))) (sgb si2) s2
       (of32
         (f2z32 (sgb si2) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))
         cv)
   | Cast_case_struct (_, _) -> cv
   | Cast_case_union (_, _) -> cv
   | Cast_case_void -> cv_top
   | Cast_case_default -> cv_top
   | _ -> bool01)

(** val cmp_bop : comparison0 -> binop **)

let cmp_bop = function
| Ceq -> BEq
| Cne -> BNe
| Clt -> BLt
| Cle -> BLe
| Cgt -> BGt
| Cge -> BGe

(** val abs_arith :
    Zarith_shim.z -> bool -> bool -> binary_operation -> cval -> cval -> cval **)

let abs_arith w s sgo op c1 c2 =
  match op with
  | Oadd ->
    forward_binop_int engine_sc BPlusA { ik_size = w; ik_signed = sgo } c1 c2
  | Osub ->
    forward_binop_int engine_sc BMinusA { ik_size = w; ik_signed = sgo } c1 c2
  | Omul ->
    forward_binop_int engine_sc BMult { ik_size = w; ik_signed = sgo } c1 c2
  | Odiv ->
    forward_binop_int engine_sc BDiv { ik_size = w; ik_signed = sgo } c1 c2
  | Omod ->
    forward_binop_int engine_sc BMod { ik_size = w; ik_signed = sgo } c1 c2
  | Oand ->
    forward_binop_int engine_sc BBAnd { ik_size = w; ik_signed = sgo }
      (rr w s false c1) (rr w s false c2)
  | Oor ->
    forward_binop_int engine_sc BBOr { ik_size = w; ik_signed = sgo }
      (rr w s false c1) (rr w s false c2)
  | Oxor ->
    forward_binop_int engine_sc BBXor { ik_size = w; ik_signed = sgo }
      (rr w s false c1) (rr w s false c2)
  | Oeq ->
    forward_binop_int engine_sc (cmp_bop Ceq) { ik_size = w; ik_signed = sgo }
      c1 c2
  | One ->
    forward_binop_int engine_sc (cmp_bop Cne) { ik_size = w; ik_signed = sgo }
      c1 c2
  | Olt ->
    forward_binop_int engine_sc (cmp_bop Clt) { ik_size = w; ik_signed = sgo }
      c1 c2
  | Ogt ->
    forward_binop_int engine_sc (cmp_bop Cgt) { ik_size = w; ik_signed = sgo }
      c1 c2
  | Ole ->
    forward_binop_int engine_sc (cmp_bop Cle) { ik_size = w; ik_signed = sgo }
      c1 c2
  | Oge ->
    forward_binop_int engine_sc (cmp_bop Cge) { ik_size = w; ik_signed = sgo }
      c1 c2
  | _ -> cv_top

(** val arith_ok : binary_operation -> type0 -> type0 -> bool **)

let arith_ok op t1 t2 =
  match op with
  | Oadd -> (match classify_add t1 t2 with
             | Add_default -> true
             | _ -> false)
  | Osub -> (match classify_sub t1 t2 with
             | Sub_default -> true
             | _ -> false)
  | Omul -> true
  | Odiv -> true
  | Omod -> true
  | Oand -> true
  | Oor -> true
  | Oxor -> true
  | Oshl -> false
  | Oshr -> false
  | _ -> (match classify_cmp t1 t2 with
          | Cmp_default -> true
          | _ -> false)

(** val is_cmp : binary_operation -> bool **)

let is_cmp = function
| Oeq -> true
| One -> true
| Olt -> true
| Ogt -> true
| Ole -> true
| Oge -> true
| _ -> false

(** val fbin64 : binary_operation -> cval -> cval -> cval option **)

let fbin64 op c1 c2 =
  match op with
  | Oadd -> Some (cv_add_f64 c1 c2)
  | Osub -> Some (cv_sub_f64 c1 c2)
  | Omul -> Some (cv_mul_f64 c1 c2)
  | Odiv -> Some (cv_div_f64 c1 c2)
  | _ ->
    (match cmp_of op with
     | Some c ->
       Some
         (cv_of_ctruth engine_sc (cv_forward_comp_f64 (cc_to_crel c) c1 c2))
     | None -> None)

(** val fbin32 : binary_operation -> cval -> cval -> cval option **)

let fbin32 op c1 c2 =
  match op with
  | Oadd -> Some (cv_add_f32 c1 c2)
  | Osub -> Some (cv_sub_f32 c1 c2)
  | Omul -> Some (cv_mul_f32 c1 c2)
  | Odiv -> Some (cv_div_f32 c1 c2)
  | _ ->
    (match cmp_of op with
     | Some c ->
       Some
         (cv_of_ctruth engine_sc (cv_forward_comp_f32 (cc_to_crel c) c1 c2))
     | None -> None)

(** val shift_core :
    Zarith_shim.z -> Zarith_shim.z -> binary_operation -> bool -> bool -> bool
    -> bool -> cval -> cval -> cval **)

let shift_core w1 w2 op s s1 s2 sgo c1 c2 =
  match op with
  | Oshl ->
    forward_binop_int engine_sc BShiftlt { ik_size = w1; ik_signed = sgo }
      (rr w1 s1 false c1) (rr w2 s2 false c2)
  | _ ->
    forward_binop_int engine_sc BShiftrt { ik_size = w1; ik_signed = sgo }
      (rr w1 s1 s c1) (rr w2 s2 false c2)

(** val abs_shift :
    binary_operation -> type0 -> type0 -> bool -> cval -> cval -> cval option **)

let abs_shift op t1 t2 sgo c1 c2 =
  match classify_shift t1 t2 with
  | Shift_case_ii sg ->
    Some
      (shift_core (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) op 
        (sgb sg) (sg_of_type t1) (sg_of_type t2) sgo c1 c2)
  | Shift_case_ll sg ->
    Some
      (shift_core (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one)))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p Zarith_shim.z_one)))))) op (sgb sg) (sg_of_type t1)
        (sg_of_type t2) sgo c1 c2)
  | Shift_case_il sg ->
    Some
      (shift_core (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one)))))) op (sgb sg) (sg_of_type t1) (sg_of_type t2)
        sgo c1 c2)
  | Shift_case_li sg ->
    Some
      (shift_core (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one)))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))))) op (sgb sg) (sg_of_type t1) (sg_of_type t2) sgo
        c1 c2)
  | Shift_default -> None

(** val ptr_max : Zarith_shim.z **)

let ptr_max =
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
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val iv_in : Zarith_shim.z -> Zarith_shim.z -> ival -> bool **)

let iv_in lo hi iv =
  match (ival_to_itv_over iv).min with
  | Some a ->
    (match (ival_to_itv_over iv).max with
     | Some b -> (&&) (Zarith_shim.z_leb lo a) (Zarith_shim.z_leb b hi)
     | None -> false)
  | None -> false

(** val offs_ok : cval -> bool **)

let offs_ok = function
| CVTop (_, _) -> false
| CVMap m -> forallb (fun kv -> iv_in Zarith_shim.z_zero ptr_max (snd kv)) m

(** val sharp_iv : Zarith_shim.z -> ival -> ival **)

let sharp_iv m iv =
  match (ival_to_itv_over iv).min with
  | Some a ->
    (match (ival_to_itv_over iv).max with
     | Some b ->
       if (&&) (Zarith_shim.z_eqb a b)
            (Zarith_shim.z_ltb Zarith_shim.z_zero m)
       then ITop { min = (Some a); max = (Some a); rem =
              (Zarith_shim.z_fmod a m); modu = m }
       else iv
     | None -> iv)
  | None -> iv

(** val sharpen : Zarith_shim.z -> cval -> cval **)

let sharpen m p = match p with
| CVTop (_, _) -> p
| CVMap mp -> CVMap (cv_map_values (fun _ iv -> sharp_iv m iv) mp)

(** val ptr_add : Zarith_shim.z -> cval -> cval -> cval **)

let ptr_add f p idx =
  cv_add_untyped f (sharpen (Zarith_shim.z_abs f) p) idx

(** val ptr_arith : Zarith_shim.z -> bool -> cval -> cval -> cval **)

let ptr_arith f sgo p idx =
  if offs_ok (ptr_add f p idx)
  then rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))))) false sgo (ptr_add f p idx)
  else cv_top

(** val abs_padd :
    composite_env -> type0 -> type0 -> bool -> cval -> cval -> cval option **)

let abs_padd ce t1 t2 sgo c1 c2 =
  match classify_add t1 t2 with
  | Add_case_pi (ty, si) ->
    Some
      (ptr_arith (sizeof ce ty) sgo
        (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one)))))) (sg_of_type t1) false c1)
        (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
          (sg_of_type t2) (sgb si) c2))
  | Add_case_pl ty ->
    Some
      (ptr_arith (sizeof ce ty) sgo
        (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one)))))) (sg_of_type t1) false c1)
        c2)
  | Add_case_ip (si, ty) ->
    Some
      (ptr_arith (sizeof ce ty) sgo
        (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one)))))) (sg_of_type t2) false c2)
        (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
          (sg_of_type t1) (sgb si) c1))
  | Add_case_lp ty ->
    Some
      (ptr_arith (sizeof ce ty) sgo
        (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one)))))) (sg_of_type t2) false c2)
        c1)
  | Add_default -> None

(** val abs_psub :
    composite_env -> type0 -> type0 -> bool -> cval -> cval -> cval option **)

let abs_psub ce t1 t2 sgo c1 c2 =
  match classify_sub t1 t2 with
  | Sub_case_pi (ty, si) ->
    Some
      (ptr_arith (Zarith_shim.z_opp (sizeof ce ty)) sgo
        (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one)))))) (sg_of_type t1) false c1)
        (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
          (sg_of_type t2) (sgb si) c2))
  | Sub_case_pl ty ->
    Some
      (ptr_arith (Zarith_shim.z_opp (sizeof ce ty)) sgo
        (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one)))))) (sg_of_type t1) false c1)
        c2)
  | _ -> None

(** val abs_binop :
    composite_env -> binary_operation -> type0 -> type0 -> bool -> cval ->
    cval -> cval option **)

let abs_binop ce op t1 t2 sgo c1 c2 =
  if arith_ok op t1 t2
  then (match classify_binarith t1 t2 with
        | Bin_case_i sg ->
          Some
            (abs_arith (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
              (sgb sg) sgo op (abs_cast t1 (Tint (I32, sg, noattr)) c1)
              (abs_cast t2 (Tint (I32, sg, noattr)) c2))
        | Bin_case_l sg ->
          Some
            (abs_arith (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one)))))) (sgb sg) sgo op
              (abs_cast t1 (Tlong (sg, noattr)) c1)
              (abs_cast t2 (Tlong (sg, noattr)) c2))
        | Bin_case_f ->
          fbin64 op (abs_cast t1 (Tfloat (F64, noattr)) c1)
            (abs_cast t2 (Tfloat (F64, noattr)) c2)
        | Bin_case_s ->
          fbin32 op (abs_cast t1 (Tfloat (F32, noattr)) c1)
            (abs_cast t2 (Tfloat (F32, noattr)) c2)
        | Bin_default -> if is_cmp op then Some bool01 else None)
  else (match op with
        | Oadd -> abs_padd ce t1 t2 sgo c1 c2
        | Osub -> abs_psub ce t1 t2 sgo c1 c2
        | Oshl -> abs_shift op t1 t2 sgo c1 c2
        | Oshr -> abs_shift op t1 t2 sgo c1 c2
        | _ -> if is_cmp op then Some bool01 else None)

(** val notb : cval -> cval **)

let notb c =
  if in_rng (Some Zarith_shim.z_zero) (Some Zarith_shim.z_zero) c
  then cv_inject_int Zarith_shim.z_one
  else if (||) (in_rng (Some Zarith_shim.z_one) None c)
            (in_rng None (Some (Zarith_shim.z_opp Zarith_shim.z_one)) c)
       then cv_inject_int Zarith_shim.z_zero
       else bool01

(** val abs_unop : unary_operation -> type0 -> bool -> cval -> cval **)

let abs_unop op t1 sgo c =
  let s1 = sg_of_type t1 in
  (match op with
   | Onotbool ->
     (match classify_bool t1 with
      | Bool_case_i -> notb c
      | Bool_case_l -> notb c
      | _ -> bool01)
   | Onotint ->
     (match classify_notint t1 with
      | Notint_case_i _ ->
        forward_binop_int engine_sc BBXor { ik_size = (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p Zarith_shim.z_one))))); ik_signed = sgo }
          (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) s1
            false c)
          (cv_inject_int (Int.unsigned Int.mone))
      | Notint_case_l _ ->
        forward_binop_int engine_sc BBXor { ik_size = (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))));
          ik_signed = sgo }
          (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one)))))) s1 false c)
          (cv_inject_int (Int64.unsigned Int64.mone))
      | Notint_default -> cv_top)
   | Oneg ->
     (match classify_neg t1 with
      | Neg_case_i _ ->
        forward_binop_int engine_sc BMinusA { ik_size = (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p Zarith_shim.z_one))))); ik_signed = sgo }
          (cv_inject_int Zarith_shim.z_zero) c
      | Neg_case_f -> of64 (fun a -> cv_inject_float64 (neg1 a)) c
      | Neg_case_s ->
        of32 (fun a ->
          cv_inject_float32
            (neg0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one))))))) a))
          c
      | Neg_case_l _ ->
        forward_binop_int engine_sc BMinusA { ik_size = (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))));
          ik_signed = sgo } (cv_inject_int Zarith_shim.z_zero) c
      | Neg_default -> cv_top)
   | Oabsfloat ->
     (match classify_neg t1 with
      | Neg_case_f -> of64 (fun a -> cv_inject_float64 (abs0 Double a)) c
      | _ -> cv_top))

(** val al1 : alarm_kind -> Zarith_shim.z -> alarm_status -> alarmset **)

let al1 k site s =
  as_singleton s (alarm_key k site)

(** val al_merge : alarmset -> alarmset -> alarmset **)

let al_merge a b =
  match a with
  | ASJust _ ->
    (match b with
     | ASJust _ -> as_combine a b
     | ASAllBut _ -> as_all)
  | ASAllBut _ -> as_all

(** val st_of_atruth : cval atruth -> alarm_status **)

let st_of_atruth = function
| TTrue -> STTrue
| TFalse -> STFalse
| TUnknown _ -> STUnknown

(** val min_s : Zarith_shim.z -> Zarith_shim.z **)

let min_s w =
  Zarith_shim.z_opp
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub w Zarith_shim.z_one))

(** val max_s : Zarith_shim.z -> Zarith_shim.z **)

let max_s w =
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub w Zarith_shim.z_one))
    Zarith_shim.z_one

(** val ovf_math : binary_operation -> cval -> cval -> cval **)

let ovf_math op c1 c2 =
  match op with
  | Oadd -> cv_add_untyped Zarith_shim.z_one c1 c2
  | Osub -> cv_add_untyped (Zarith_shim.z_opp Zarith_shim.z_one) c1 c2
  | _ -> cv_mul c1 c2

(** val bounded_status :
    Zarith_shim.z -> Zarith_shim.z -> cval -> alarm_status **)

let bounded_status lo hi c =
  if Zarith_shim.z_ltb hi lo
  then STUnknown
  else if in_rng (Some lo) (Some hi) c
       then STTrue
       else if (||)
                 (in_rng (Some (Zarith_shim.z_add hi Zarith_shim.z_one)) None
                   c)
                 (in_rng None (Some (Zarith_shim.z_sub lo Zarith_shim.z_one))
                   c)
            then STFalse
            else STUnknown

(** val div_ovf_status : Zarith_shim.z -> cval -> cval -> alarm_status **)

let div_ovf_status w c1 c2 =
  if (||)
       ((||)
         (in_rng (Some (Zarith_shim.z_add (min_s w) Zarith_shim.z_one)) None
           c1)
         (in_rng (Some Zarith_shim.z_zero) None c2))
       (in_rng None (Some (Zarith_shim.z_opp (Zarith_shim.z_2p
         Zarith_shim.z_one))) c2)
  then STTrue
  else STUnknown

(** val ovf_status :
    Zarith_shim.z -> binary_operation -> cval -> cval -> alarm_status **)

let ovf_status w op c1 c2 =
  bounded_status (min_s w) (max_s w) (ovf_math op c1 c2)

(** val nz_status : cval -> alarm_status **)

let nz_status c2 =
  st_of_atruth (assume_non_zero engine_sc c2)

(** val arith_alarms :
    Zarith_shim.z -> signedness -> Zarith_shim.z -> binary_operation -> cval
    -> cval -> alarmset **)

let arith_alarms w sg site op c1 c2 =
  match op with
  | Oadd ->
    (match sg with
     | Signed -> al1 AKSignedOverflow site (ovf_status w op c1 c2)
     | Unsigned -> as_none)
  | Osub ->
    (match sg with
     | Signed -> al1 AKSignedOverflow site (ovf_status w op c1 c2)
     | Unsigned -> as_none)
  | Omul ->
    (match sg with
     | Signed -> al1 AKSignedOverflow site (ovf_status w op c1 c2)
     | Unsigned -> as_none)
  | Odiv ->
    al_merge (al1 AKDivisionByZero site (nz_status c2))
      (match sg with
       | Signed -> al1 AKSignedOverflow site (div_ovf_status w c1 c2)
       | Unsigned -> as_none)
  | Omod ->
    al_merge (al1 AKDivisionByZero site (nz_status c2))
      (match sg with
       | Signed -> al1 AKSignedOverflow site (div_ovf_status w c1 c2)
       | Unsigned -> as_none)
  | _ -> as_none

(** val unop_alarms :
    Zarith_shim.z -> unary_operation -> type0 -> cval -> alarmset **)

let unop_alarms site op t1 c =
  match op with
  | Oneg ->
    (match classify_neg t1 with
     | Neg_case_i s ->
       (match s with
        | Signed ->
          al1 AKSignedOverflow site
            (ovf_status (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) Osub
              (cv_inject_int Zarith_shim.z_zero) c)
        | Unsigned -> as_none)
     | Neg_case_l s ->
       (match s with
        | Signed ->
          al1 AKSignedOverflow site
            (ovf_status (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one)))))) Osub (cv_inject_int Zarith_shim.z_zero)
              c)
        | Unsigned -> as_none)
     | _ -> as_none)
  | _ -> as_none

(** val shift_status : Zarith_shim.z -> cval -> alarm_status **)

let shift_status hi c2 =
  bounded_status Zarith_shim.z_zero hi c2

(** val shift_alarms : Zarith_shim.z -> type0 -> type0 -> cval -> alarmset **)

let shift_alarms site t1 t2 c2 =
  let s2 = sg_of_type t2 in
  (match classify_shift t1 t2 with
   | Shift_case_ii _ ->
     al1 AKShift site
       (shift_status (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 Zarith_shim.z_one))))
         (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) s2 false
           c2))
   | Shift_case_ll _ ->
     al1 AKShift site
       (shift_status (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one)))))) s2 false c2))
   | Shift_case_il _ ->
     al1 AKShift site
       (shift_status (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 Zarith_shim.z_one))))
         (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one)))))) s2 false c2))
   | Shift_case_li _ ->
     al1 AKShift site
       (shift_status (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) s2 false
           c2))
   | Shift_default -> as_none)

(** val nonneg_status : cval -> alarm_status **)

let nonneg_status c =
  if in_rng (Some Zarith_shim.z_zero) None c
  then STTrue
  else if in_rng None (Some (Zarith_shim.z_opp Zarith_shim.z_one)) c
       then STFalse
       else STUnknown

(** val shl_neg_alarms :
    Zarith_shim.z -> type0 -> type0 -> cval -> alarmset **)

let shl_neg_alarms site t1 t2 c1 =
  let s1 = sg_of_type t1 in
  (match classify_shift t1 t2 with
   | Shift_case_ii s ->
     (match s with
      | Signed ->
        al1 AKShift site
          (nonneg_status
            (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) s1
              true c1))
      | Unsigned -> as_none)
   | Shift_case_ll s ->
     (match s with
      | Signed ->
        al1 AKShift site
          (nonneg_status
            (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one)))))) s1 true c1))
      | Unsigned -> as_none)
   | Shift_case_il s ->
     (match s with
      | Signed ->
        al1 AKShift site
          (nonneg_status
            (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) s1
              true c1))
      | Unsigned -> as_none)
   | Shift_case_li s ->
     (match s with
      | Signed ->
        al1 AKShift site
          (nonneg_status
            (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one)))))) s1 true c1))
      | Unsigned -> as_none)
   | Shift_default -> as_none)

(** val fin64 : fval -> bool **)

let fin64 a =
  negb
    ((||)
      ((||)
        (contains_nan (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) a)
        (contains_pos_infinity (Zarith_shim.z_2p1 (Zarith_shim.z_2p
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
          Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) a))
      (contains_neg_infinity (Zarith_shim.z_2p1 (Zarith_shim.z_2p
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
        Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) a))

(** val fin32 : fval -> bool **)

let fin32 a =
  negb
    ((||)
      ((||)
        (contains_nan (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one))))))) a)
        (contains_pos_infinity (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p Zarith_shim.z_one))))))) a))
      (contains_neg_infinity (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p Zarith_shim.z_one))))))) a))

(** val fin_status : cval option -> alarm_status **)

let fin_status = function
| Some c ->
  (match cv_extract_f64 c with
   | Some a -> if fin64 a then STTrue else STUnknown
   | None ->
     (match cv_extract_f32 c with
      | Some a -> if fin32 a then STTrue else STUnknown
      | None -> STUnknown))
| None -> STUnknown

(** val binop_alarms :
    Zarith_shim.z -> binary_operation -> type0 -> type0 -> cval -> cval ->
    alarmset **)

let binop_alarms site op t1 t2 c1 c2 =
  if arith_ok op t1 t2
  then (match classify_binarith t1 t2 with
        | Bin_case_i sg ->
          arith_alarms (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) sg site
            op (abs_cast t1 (Tint (I32, sg, noattr)) c1)
            (abs_cast t2 (Tint (I32, sg, noattr)) c2)
        | Bin_case_l sg ->
          arith_alarms (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one)))))) sg site op
            (abs_cast t1 (Tlong (sg, noattr)) c1)
            (abs_cast t2 (Tlong (sg, noattr)) c2)
        | Bin_case_f ->
          if is_cmp op
          then as_none
          else al1 AKIsNanOrInfinite site
                 (fin_status
                   (fbin64 op (abs_cast t1 (Tfloat (F64, noattr)) c1)
                     (abs_cast t2 (Tfloat (F64, noattr)) c2)))
        | Bin_case_s ->
          if is_cmp op
          then as_none
          else al1 AKIsNanOrInfinite site
                 (fin_status
                   (fbin32 op (abs_cast t1 (Tfloat (F32, noattr)) c1)
                     (abs_cast t2 (Tfloat (F32, noattr)) c2)))
        | Bin_default -> as_none)
  else (match op with
        | Oadd -> as_none
        | Osub -> as_none
        | Oshl ->
          al_merge (shift_alarms site t1 t2 c2) (shl_neg_alarms site t1 t2 c1)
        | Oshr -> shift_alarms site t1 t2 c2
        | _ -> al1 AKPointerComparison site STUnknown)

(** val cast_alarms : Zarith_shim.z -> type0 -> type0 -> alarmset **)

let cast_alarms site t1 t2 =
  match classify_cast t1 t2 with
  | Cast_case_f2i (_, _) -> al1 AKFloatToInt site STUnknown
  | Cast_case_s2i (_, _) -> al1 AKFloatToInt site STUnknown
  | Cast_case_f2l _ -> al1 AKFloatToInt site STUnknown
  | Cast_case_s2l _ -> al1 AKFloatToInt site STUnknown
  | _ -> as_none

type res0 = (cval * bool) * alarmset

(** val find_temp : temp_map -> ident -> bool -> cval * bool **)

let find_temp tm id sgo =
  match am_find id tm with
  | Some tv ->
    ((if (||) (eqb tv.tv_signed sgo) (small_pos tv.tv_val)
      then tv.tv_val
      else cv_top), true)
  | None -> (cv_top, false)

(** val lv_var : actx -> ident -> cval **)

let lv_var ax id =
  match am_find id ax.ax_vars with
  | Some b ->
    if Zarith_shim.z_ltb Zarith_shim.z_zero b
    then cv_inject_ptr b (ISet (Zarith_shim.z_zero :: []))
    else cv_top
  | None -> cv_top

(** val addr_fold : (Zarith_shim.z * ival) list -> addr_bits **)

let addr_fold mp =
  fold_right (fun kv acc ->
    let t0 = ival_to_itv_over (snd kv) in
    ab_add (fst kv) (IRange (t0.min, t0.max, t0.rem, t0.modu)) acc) ab_bottom
    mp

(** val addr_of_cval : cval -> addr_bits **)

let addr_of_cval = function
| CVTop (_, _) -> ab_top
| CVMap mp -> addr_fold mp

(** val loc_of_ptr : cval -> Zarith_shim.z -> location **)

let loc_of_ptr p bits =
  { loc_addr = (ab_of_bytes (addr_of_cval p)); loc_size = (SValue bits) }

(** val chunk_info :
    memory_chunk -> ((Zarith_shim.z * intsize) * signedness) option **)

let chunk_info = function
| Mint8signed ->
  Some (((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), I8), Signed)
| Mint8unsigned ->
  Some (((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))), I8), Unsigned)
| Mint16signed ->
  Some (((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))), I16), Signed)
| Mint16unsigned ->
  Some (((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))), I16), Unsigned)
| Mint32 ->
  Some (((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))), I32), Signed)
| _ -> None

(** val read_vou : actx -> model -> cval -> Zarith_shim.z -> v_or_uninit **)

let read_vou ax mem0 p bits =
  m_find_indeterminate ax.ax_menv cc_le false mem0 (loc_of_ptr p bits)

(** val read_int :
    actx -> model -> bool -> cval -> Zarith_shim.z -> intsize -> signedness ->
    cval **)

let read_int ax mem0 sgo p bits sz si =
  match mem0 with
  | MTop -> cv_top
  | _ ->
    cast_int_abs sz si true sgo
      (cv_cast_int_to_int (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))))) true (cval_of_vou (read_vou ax mem0 p bits)))

(** val read_def : actx -> model -> cval -> Zarith_shim.z -> bool **)

let read_def ax mem0 p bits =
  match mem0 with
  | MTop -> false
  | _ ->
    (&&) (read_vou ax mem0 p bits).vou_flags.v_init
      (negb (read_vou ax mem0 p bits).vou_flags.v_esc)

(** val read_status : actx -> cval -> Zarith_shim.z -> alarm_status **)

let read_status ax p bits =
  if loc_is_valid ax.ax_menv AKRead (loc_of_ptr p bits)
  then STTrue
  else STUnknown

(** val read_long : actx -> model -> bool -> cval -> cval **)

let read_long ax mem0 sgo p =
  if read_def ax mem0 p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one))))))
  then cv_cast_int_to_int (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))) sgo
         (cval_of_vou
           (read_vou ax mem0 p (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one))))))))
  else cv_top

(** val read_other :
    actx -> model -> bool -> cval -> memory_chunk -> cval * bool **)

let read_other ax mem0 sgo p = function
| Mbool ->
  ((read_int ax mem0 sgo p (Zarith_shim.z_2p (Zarith_shim.z_2p
     (Zarith_shim.z_2p Zarith_shim.z_one))) I8 Unsigned),
    false)
| Mint64 ->
  ((read_long ax mem0 sgo p),
    (read_def ax mem0 p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))))))
| _ -> (cv_top, false)

(** val ev_read :
    actx -> Zarith_shim.z -> model -> type0 -> cval -> alarmset -> res0 **)

let ev_read ax site mem0 ty p al =
  match access_mode ty with
  | By_value chunk ->
    (match chunk_info chunk with
     | Some p0 ->
       let (p1, si) = p0 in
       let (bits, sz) = p1 in
       (((read_int ax mem0 (sg_of_type ty) p bits sz si),
       (read_def ax mem0 p bits)),
       (al_merge al (al1 AKMemoryAccess site (read_status ax p bits))))
     | None ->
       (((fst (read_other ax mem0 (sg_of_type ty) p chunk)),
         (snd (read_other ax mem0 (sg_of_type ty) p chunk))),
         (al_merge al
           (al1 AKMemoryAccess site
             (read_status ax p
               (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p Zarith_shim.z_one))) (size_chunk chunk)))))))
  | By_nothing -> ((cv_top, false), al)
  | _ -> ((p, true), al)

(** val fld_ofs : composite_env -> type0 -> ident -> Zarith_shim.z option **)

let fld_ofs ce t1 i =
  match t1 with
  | Tstruct (id, _) ->
    (match PTree.get id ce with
     | Some co ->
       (match field_offset ce i co.co_members with
        | OK p ->
          let (delta, b) = p in
          (match b with
           | Full -> Some delta
           | Bits (_, _, _, _) -> None)
        | Error _ -> None)
     | None -> None)
  | Tunion (id, _) ->
    (match PTree.get id ce with
     | Some co ->
       (match union_field_offset ce i co.co_members with
        | OK p ->
          let (delta, b) = p in
          (match b with
           | Full -> Some delta
           | Bits (_, _, _, _) -> None)
        | Error _ -> None)
     | None -> None)
  | _ -> None

(** val fld_ptr : composite_env -> type0 -> ident -> cval -> cval option **)

let fld_ptr ce t1 i c1 =
  match fld_ofs ce t1 i with
  | Some delta ->
    Some
      (ptr_arith Zarith_shim.z_one false
        (rr (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one)))))) (sg_of_type t1) false c1)
        (cv_inject_int delta))
  | None -> None

(** val lv_ptr : actx -> (expr -> res0) -> expr -> cval * alarmset **)

let lv_ptr ax ev = function
| Evar (id, _) -> ((lv_var ax id), as_none)
| Ederef (a1, _) -> ((fst (fst (ev a1))), (snd (ev a1)))
| Efield (a1, i, _) ->
  ((match fld_ptr ax.ax_cenv (typeof a1) i (fst (fst (ev a1))) with
    | Some p -> p
    | None -> cv_top), (snd (ev a1)))
| _ -> (cv_top, as_none)

(** val binop_val :
    composite_env -> binary_operation -> type0 -> type0 -> bool -> cval ->
    cval -> cval **)

let binop_val ce op t1 t2 sgo c1 c2 =
  match abs_binop ce op t1 t2 sgo c1 c2 with
  | Some c -> c
  | None -> cv_top

(** val ev_i : actx -> Zarith_shim.z -> temp_map -> model -> expr -> res0 **)

let rec ev_i ax site tm mem0 = function
| Econst_int (i, ty) ->
  (((cv_inject_int (rd32 (sg_of_type ty) i)), true), as_none)
| Econst_float (f, _) -> (((fconst64 f), true), as_none)
| Econst_single (f, _) -> (((fconst32 f), true), as_none)
| Econst_long (i, ty) ->
  (((cv_inject_int (rd64 (sg_of_type ty) i)), true), as_none)
| Evar (id, ty) -> ev_read ax site mem0 ty (lv_var ax id) as_none
| Etempvar (id, ty) ->
  (((fst (find_temp tm id (sg_of_type ty))),
    (snd (find_temp tm id (sg_of_type ty)))), as_none)
| Ederef (a1, ty) ->
  ev_read ax site mem0 ty (fst (fst (ev_i ax site tm mem0 a1)))
    (snd (ev_i ax site tm mem0 a1))
| Eaddrof (a1, _) ->
  (((fst (lv_ptr ax (ev_i ax site tm mem0) a1)), true),
    (snd (lv_ptr ax (ev_i ax site tm mem0) a1)))
| Eunop (op, a1, ty) ->
  (((abs_unop op (typeof a1) (sg_of_type ty)
      (fst (fst (ev_i ax site tm mem0 a1)))),
    true),
    (al_merge (snd (ev_i ax site tm mem0 a1))
      (unop_alarms site op (typeof a1) (fst (fst (ev_i ax site tm mem0 a1))))))
| Ebinop (op, a1, a2, ty) ->
  (((binop_val ax.ax_cenv op (typeof a1) (typeof a2) (sg_of_type ty)
      (fst (fst (ev_i ax site tm mem0 a1)))
      (fst (fst (ev_i ax site tm mem0 a2)))),
    true),
    (al_merge
      (al_merge (snd (ev_i ax site tm mem0 a1))
        (snd (ev_i ax site tm mem0 a2)))
      (binop_alarms site op (typeof a1) (typeof a2)
        (fst (fst (ev_i ax site tm mem0 a1)))
        (fst (fst (ev_i ax site tm mem0 a2))))))
| Ecast (a1, ty) ->
  (((abs_cast (typeof a1) ty (fst (fst (ev_i ax site tm mem0 a1)))),
    (snd (fst (ev_i ax site tm mem0 a1)))),
    (al_merge (snd (ev_i ax site tm mem0 a1))
      (cast_alarms site (typeof a1) ty)))
| Efield (a1, i, ty) ->
  (match fld_ptr ax.ax_cenv (typeof a1) i
           (fst (fst (ev_i ax site tm mem0 a1))) with
   | Some p -> ev_read ax site mem0 ty p (snd (ev_i ax site tm mem0 a1))
   | None ->
     ((cv_top, false),
       (al_merge (snd (ev_i ax site tm mem0 a1))
         (al1 AKMemoryAccess site STUnknown))))
| _ -> ((cv_top, true), as_none)

(** val omax :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let omax a b =
  match a with
  | Some x ->
    (match b with
     | Some y -> Some (Zarith_shim.z_max x y)
     | None -> Some x)
  | None -> b

(** val omin :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let omin a b =
  match a with
  | Some x ->
    (match b with
     | Some y -> Some (Zarith_shim.z_min x y)
     | None -> Some x)
  | None -> b

(** val rng_empty : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let rng_empty a b =
  match a with
  | Some x -> (match b with
               | Some y -> Zarith_shim.z_ltb y x
               | None -> false)
  | None -> false

(** val inr :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z -> bool **)

let inr mn mx z0 =
  (&&) (match mn with
        | Some a -> Zarith_shim.z_leb a z0
        | None -> true)
    (match mx with
     | Some b -> Zarith_shim.z_leb z0 b
     | None -> true)

(** val clip :
    Zarith_shim.z option -> Zarith_shim.z option -> cval -> cval **)

let clip mn mx c =
  if in_rng mn mx c
  then c
  else (match c with
        | CVTop (_, _) -> c
        | CVMap m ->
          (match m with
           | [] -> c
           | p :: l ->
             let (k, i) = p in
             (match i with
              | ISet s ->
                (match l with
                 | [] ->
                   if Zarith_shim.z_eqb k Zarith_shim.z_zero
                   then (match filter (inr mn mx) s with
                         | [] -> CVMap []
                         | x :: xs ->
                           rng_cval (Some (fold_right Zarith_shim.z_min x xs))
                             (Some (fold_right Zarith_shim.z_max x xs)))
                   else c
                 | _ :: _ -> c)
              | ITop t0 ->
                (match l with
                 | [] ->
                   if Zarith_shim.z_eqb k Zarith_shim.z_zero
                   then if rng_empty (omax mn t0.min) (omin mx t0.max)
                        then CVMap []
                        else rng_cval (omax mn t0.min) (omin mx t0.max)
                   else c
                 | _ :: _ -> c)
              | _ -> c)))

(** val ne_clip : Zarith_shim.z -> cval -> cval **)

let ne_clip v c1 =
  match cv_bounds c1 with
  | Some p ->
    let (lo, hi) = p in
    if match lo with
       | Some l -> Zarith_shim.z_eqb l v
       | None -> false
    then clip (Some (Zarith_shim.z_add v Zarith_shim.z_one)) None c1
    else if match hi with
            | Some h -> Zarith_shim.z_eqb h v
            | None -> false
         then clip None (Some (Zarith_shim.z_sub v Zarith_shim.z_one)) c1
         else c1
  | None -> c1

(** val bw : crel -> cval -> cval -> cval **)

let bw r c1 c2 =
  match cv_bounds c2 with
  | Some p ->
    let (lo2, hi2) = p in
    (match r with
     | CLt -> clip None (option_map1 Zarith_shim.z_pred hi2) c1
     | CLe -> clip None hi2 c1
     | CGt -> clip (option_map1 Zarith_shim.z_succ lo2) None c1
     | CGe -> clip lo2 None c1
     | CEq -> clip lo2 hi2 c1
     | CNe ->
       (match lo2 with
        | Some v ->
          (match hi2 with
           | Some v' -> if Zarith_shim.z_eqb v v' then ne_clip v c1 else c1
           | None -> c1)
        | None -> c1))
  | None -> c1

(** val upd_temp :
    temp_map -> ident -> bool -> cval -> model -> alarmset -> abs_state **)

let upd_temp tm id sg cv mem0 al =
  if cv_is_bottom cv
  then ASBottom
  else ASState ((am_add id { tv_signed = sg; tv_val = cv } tm), mem0, al)

(** val red_temp :
    temp_map -> model -> alarmset -> ident -> (bool -> cval -> cval) ->
    abs_state **)

let red_temp tm mem0 al id f =
  match am_find id tm with
  | Some tv -> upd_temp tm id tv.tv_signed (f tv.tv_signed tv.tv_val) mem0 al
  | None -> ASState (tm, mem0, al)

(** val is_int32 : type0 -> bool **)

let is_int32 = function
| Tint (i, _, _) -> (match i with
                     | I32 -> true
                     | _ -> false)
| _ -> false

(** val is_long : type0 -> bool **)

let is_long = function
| Tlong (_, _) -> true
| _ -> false

(** val as_temp : expr -> (ident * type0) option **)

let as_temp = function
| Etempvar (id, t0) -> Some (id, t0)
| _ -> None

(** val red_sides :
    actx -> temp_map -> model -> alarmset -> (type0 -> bool) -> type0 -> bool
    -> comparison0 -> expr -> expr -> abs_state **)

let red_sides ax tm mem0 al isty tc sg c' a1 a2 =
  match as_temp a1 with
  | Some p ->
    let (id, t1) = p in
    if isty t1
    then red_temp tm mem0 al id (fun s cv ->
           if eqb s sg
           then bw (cc_to_crel c') cv
                  (abs_cast (typeof a2) tc
                    (fst (fst (ev_i ax Zarith_shim.z_zero tm mem0 a2))))
           else cv)
    else ASState (tm, mem0, al)
  | None ->
    (match as_temp a2 with
     | Some p ->
       let (id, t2) = p in
       if isty t2
       then red_temp tm mem0 al id (fun s cv ->
              if eqb s sg
              then bw (cc_to_crel (swap_comparison c')) cv
                     (abs_cast (typeof a1) tc
                       (fst (fst (ev_i ax Zarith_shim.z_zero tm mem0 a1))))
              else cv)
       else ASState (tm, mem0, al)
     | None -> ASState (tm, mem0, al))

(** val bwf64 : bool -> comparison0 -> cval -> cval -> cval **)

let bwf64 b c cv other =
  if b
  then cv_backward_comp_float64_left_true (cc_to_crel c) cv other
  else cv_backward_comp_float64_left_false (cc_to_crel c) cv other

(** val bwf32 : bool -> comparison0 -> cval -> cval -> cval **)

let bwf32 b c cv other =
  if b
  then cv_backward_comp_float32_left_true (cc_to_crel c) cv other
  else cv_backward_comp_float32_left_false (cc_to_crel c) cv other

(** val is_f64 : type0 -> bool **)

let is_f64 = function
| Tfloat (f, _) -> (match f with
                    | F32 -> false
                    | F64 -> true)
| _ -> false

(** val is_f32 : type0 -> bool **)

let is_f32 = function
| Tfloat (f, _) -> (match f with
                    | F32 -> true
                    | F64 -> false)
| _ -> false

(** val red_sides_g :
    actx -> temp_map -> model -> alarmset -> (type0 -> bool) -> type0 -> (cval
    -> cval -> cval) -> (cval -> cval -> cval) -> expr -> expr -> abs_state **)

let red_sides_g ax tm mem0 al isty tc fl fr a1 a2 =
  match as_temp a1 with
  | Some p ->
    let (id, t1) = p in
    if isty t1
    then red_temp tm mem0 al id (fun _ cv ->
           fl cv
             (abs_cast (typeof a2) tc
               (fst (fst (ev_i ax Zarith_shim.z_zero tm mem0 a2)))))
    else ASState (tm, mem0, al)
  | None ->
    (match as_temp a2 with
     | Some p ->
       let (id, t2) = p in
       if isty t2
       then red_temp tm mem0 al id (fun _ cv ->
              fr cv
                (abs_cast (typeof a1) tc
                  (fst (fst (ev_i ax Zarith_shim.z_zero tm mem0 a1)))))
       else ASState (tm, mem0, al)
     | None -> ASState (tm, mem0, al))

(** val red_cmp :
    actx -> bool -> binary_operation -> expr -> expr -> temp_map -> model ->
    alarmset -> abs_state **)

let red_cmp ax b op a1 a2 tm mem0 al =
  match cmp_of op with
  | Some c ->
    if arith_ok op (typeof a1) (typeof a2)
    then (match classify_binarith (typeof a1) (typeof a2) with
          | Bin_case_i s ->
            red_sides ax tm mem0 al is_int32 (Tint (I32, s, noattr)) 
              (sgb s) (if b then c else negate_comparison c) a1 a2
          | Bin_case_l s ->
            red_sides ax tm mem0 al is_long (Tlong (s, noattr)) (sgb s)
              (if b then c else negate_comparison c) a1 a2
          | Bin_case_f ->
            red_sides_g ax tm mem0 al is_f64 (Tfloat (F64, noattr))
              (bwf64 b c) (bwf64 b (swap_comparison c)) a1 a2
          | Bin_case_s ->
            red_sides_g ax tm mem0 al is_f32 (Tfloat (F32, noattr))
              (bwf32 b c) (bwf32 b (swap_comparison c)) a1 a2
          | Bin_default -> ASState (tm, mem0, al))
    else ASState (tm, mem0, al)
  | None -> ASState (tm, mem0, al)

(** val ev_red :
    actx -> bool -> expr -> temp_map -> model -> alarmset -> abs_state **)

let rec ev_red ax b a tm mem0 al =
  match a with
  | Etempvar (id, ty) ->
    (match classify_bool ty with
     | Bool_case_i ->
       red_temp tm mem0 al id (fun _ cv ->
         bw (if b then CNe else CEq) cv (cv_inject_int Zarith_shim.z_zero))
     | Bool_case_l ->
       red_temp tm mem0 al id (fun _ cv ->
         if b
         then if in_rng None None cv
              then bw CNe cv (cv_inject_int Zarith_shim.z_zero)
              else cv
         else bw CEq cv (cv_inject_int Zarith_shim.z_zero))
     | _ -> ASState (tm, mem0, al))
  | Eunop (op, a1, _) ->
    (match op with
     | Onotbool -> ev_red ax (negb b) a1 tm mem0 al
     | _ -> ASState (tm, mem0, al))
  | Ebinop (op, a1, a2, _) -> red_cmp ax b op a1 a2 tm mem0 al
  | _ -> ASState (tm, mem0, al)

(** val engine_ev_expr :
    actx -> Zarith_shim.z -> expr -> abs_state -> cval * alarmset **)

let engine_ev_expr ax site a = function
| ASBottom -> (cv_top, as_none)
| ASState (tm, mem0, _) ->
  ((fst (fst (ev_i ax site tm mem0 a))),
    (al_merge
      (al1 AKInitialization site
        (if snd (fst (ev_i ax site tm mem0 a)) then STTrue else STUnknown))
      (snd (ev_i ax site tm mem0 a))))

(** val engine_ev_lvalue :
    actx -> Zarith_shim.z -> expr -> abs_state -> location * alarmset **)

let engine_ev_lvalue ax site a = function
| ASBottom -> (loc_top, as_none)
| ASState (tm, mem0, _) ->
  ({ loc_addr =
    (ab_of_bytes (addr_of_cval (fst (lv_ptr ax (ev_i ax site tm mem0) a))));
    loc_size = (SValue
    (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))) (sizeof ax.ax_cenv (typeof a)))) },
    (snd (lv_ptr ax (ev_i ax site tm mem0) a)))

(** val engine_ev_cast :
    actx -> Zarith_shim.z -> type0 -> type0 -> cval -> cval * alarmset **)

let engine_ev_cast _ site t1 t2 cv =
  ((abs_cast t1 t2 cv), (cast_alarms site t1 t2))

(** val engine_ev_reduce : actx -> bool -> expr -> abs_state -> abs_state **)

let engine_ev_reduce ax b a = function
| ASBottom -> ASBottom
| ASState (tm, mem0, al) -> ev_red ax b a tm mem0 al

(** val engine_eval_ops : eval_ops **)

let engine_eval_ops =
  { ev_expr = engine_ev_expr; ev_lvalue = engine_ev_lvalue; ev_cast =
    engine_ev_cast; ev_reduce = engine_ev_reduce }

type mini_type =
| MI8
| MU8
| MI16
| MU16
| MI32
| MU32
| MI64
| MU64
| MF32
| MF64
| MPtr of mini_type
| MArray of mini_type * Zarith_shim.z
| MStruct of Zarith_shim.z

(** val mini_type_to_clight : mini_type -> type0 **)

let rec mini_type_to_clight = function
| MI8 -> Tint (I8, Signed, noattr)
| MU8 -> Tint (I8, Unsigned, noattr)
| MI16 -> Tint (I16, Signed, noattr)
| MU16 -> Tint (I16, Unsigned, noattr)
| MI32 -> Tint (I32, Signed, noattr)
| MU32 -> Tint (I32, Unsigned, noattr)
| MI64 -> Tlong (Signed, noattr)
| MU64 -> Tlong (Unsigned, noattr)
| MF32 -> Tfloat (F32, noattr)
| MF64 -> Tfloat (F64, noattr)
| MPtr elt -> Tpointer ((mini_type_to_clight elt), noattr)
| MArray (elt, n0) -> Tarray ((mini_type_to_clight elt), n0, noattr)
| MStruct id ->
  Tstruct
    (((fun x -> if Zarith_shim.z_leb x Zarith_shim.z_zero then Zarith_shim.z_one else x)
       id),
    noattr)

type mini_unop =
| MUnotbool
| MUnotint
| MUneg
| MUabsfloat

(** val mini_unop_to_clight : mini_unop -> unary_operation **)

let mini_unop_to_clight = function
| MUnotbool -> Onotbool
| MUnotint -> Onotint
| MUneg -> Oneg
| MUabsfloat -> Oabsfloat

type mini_binop =
| MBadd
| MBsub
| MBmul
| MBdiv
| MBmod
| MBand
| MBor
| MBxor
| MBshl
| MBshr
| MBeq
| MBne
| MBlt
| MBgt
| MBle
| MBge

(** val mini_binop_to_clight : mini_binop -> binary_operation **)

let mini_binop_to_clight = function
| MBadd -> Oadd
| MBsub -> Osub
| MBmul -> Omul
| MBdiv -> Odiv
| MBmod -> Omod
| MBand -> Oand
| MBor -> Oor
| MBxor -> Oxor
| MBshl -> Oshl
| MBshr -> Oshr
| MBeq -> Oeq
| MBne -> One
| MBlt -> Olt
| MBgt -> Ogt
| MBle -> Ole
| MBge -> Oge

type mini_expr =
| MEint of Zarith_shim.z * mini_type
| MEfloat of Zarith_shim.z * mini_type
| MEtemp of Zarith_shim.z * mini_type
| MEvar of Zarith_shim.z * mini_type
| MEderef of mini_expr * mini_type
| MEaddrof of mini_expr * mini_type
| MEfield of mini_expr * Zarith_shim.z * mini_type
| MEunop of mini_unop * mini_expr * mini_type
| MEbinop of mini_binop * mini_expr * mini_expr * mini_type
| MEcast of mini_expr * mini_type
| MEindex of mini_expr * mini_expr * mini_type

(** val mini_const_int : Zarith_shim.z -> mini_type -> expr **)

let mini_const_int n0 ty = match ty with
| MI64 -> Econst_long ((Int64.repr n0), (mini_type_to_clight ty))
| MU64 -> Econst_long ((Int64.repr n0), (mini_type_to_clight ty))
| MF32 -> Econst_int ((Int.repr n0), (Tint (I32, Signed, noattr)))
| MF64 -> Econst_int ((Int.repr n0), (Tint (I32, Signed, noattr)))
| MPtr _ -> Econst_int ((Int.repr n0), (Tint (I32, Signed, noattr)))
| MArray (_, _) -> Econst_int ((Int.repr n0), (Tint (I32, Signed, noattr)))
| MStruct _ -> Econst_int ((Int.repr n0), (Tint (I32, Signed, noattr)))
| _ -> Econst_int ((Int.repr n0), (mini_type_to_clight ty))

(** val mini_const_float : Zarith_shim.z -> mini_type -> expr **)

let mini_const_float bits = function
| MF32 ->
  Econst_single ((Float32.of_bits (Int.repr bits)), (Tfloat (F32, noattr)))
| _ ->
  Econst_float ((Float.of_bits (Int64.repr bits)), (Tfloat (F64, noattr)))

(** val mini_expr_to_clight : mini_expr -> expr **)

let rec mini_expr_to_clight = function
| MEint (n0, ty) -> mini_const_int n0 ty
| MEfloat (bits, ty) -> mini_const_float bits ty
| MEtemp (id, ty) ->
  Etempvar
    (((fun x -> if Zarith_shim.z_leb x Zarith_shim.z_zero then Zarith_shim.z_one else x)
       id),
    (mini_type_to_clight ty))
| MEvar (id, ty) ->
  Evar
    (((fun x -> if Zarith_shim.z_leb x Zarith_shim.z_zero then Zarith_shim.z_one else x)
       id),
    (mini_type_to_clight ty))
| MEderef (a1, ty) ->
  Ederef ((mini_expr_to_clight a1), (mini_type_to_clight ty))
| MEaddrof (a1, ty) ->
  Eaddrof ((mini_expr_to_clight a1), (mini_type_to_clight ty))
| MEfield (a1, f, ty) ->
  Efield ((mini_expr_to_clight a1),
    ((fun x -> if Zarith_shim.z_leb x Zarith_shim.z_zero then Zarith_shim.z_one else x)
      f),
    (mini_type_to_clight ty))
| MEunop (op, a1, ty) ->
  Eunop ((mini_unop_to_clight op), (mini_expr_to_clight a1),
    (mini_type_to_clight ty))
| MEbinop (op, a1, a2, ty) ->
  Ebinop ((mini_binop_to_clight op), (mini_expr_to_clight a1),
    (mini_expr_to_clight a2), (mini_type_to_clight ty))
| MEcast (a1, ty) ->
  Ecast ((mini_expr_to_clight a1), (mini_type_to_clight ty))
| MEindex (a1, i, ty) ->
  Ederef ((Ebinop (Oadd, (mini_expr_to_clight a1), (mini_expr_to_clight i),
    (Tpointer ((mini_type_to_clight ty), noattr)))), (mini_type_to_clight ty))

(** val subdiv_sc : Zarith_shim.z **)

let subdiv_sc =
  sc_default

(** val api_split_int_set : int_set -> (int_set * int_set) option **)

let api_split_int_set =
  split_int_set

(** val api_split_itv : itv -> (itv * itv) option **)

let api_split_itv =
  split_itv

(** val api_split_fval32 : fval -> (fval * fval) option **)

let api_split_fval32 v =
  split_fval (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) v

(** val api_split_fval64 : fval -> (fval * fval) option **)

let api_split_fval64 v =
  split_fval (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) v

(** val api_split_ival : ival -> (ival * ival) option **)

let api_split_ival =
  split_ival

(** val api_split_cval : cval -> (cval * cval) option **)

let api_split_cval =
  split_cval

(** val api_can_subdivide_cval : cval -> bool **)

let api_can_subdivide_cval =
  can_subdivide_cval

(** val api_split_env_list : cval list -> cval list list option **)

let api_split_env_list =
  split_env_list

(** val api_enumerate_ival : int -> ival -> ival list **)

let api_enumerate_ival =
  enumerate_ival

(** val api_enumerate_cval : int -> cval -> cval list **)

let api_enumerate_cval =
  enumerate_cval

(** val api_select_nonlinear_vars :
    lval_occ list -> (Zarith_shim.z -> cval option) -> Zarith_shim.z list **)

let api_select_nonlinear_vars =
  select_nonlinear_vars

(** val api_select_influential_vars :
    lval_occ list -> (Zarith_shim.z -> cval option) -> Zarith_shim.z list **)

let api_select_influential_vars =
  select_influential_vars

(** val api_is_enumerable_cval : cval -> bool **)

let api_is_enumerable_cval =
  is_enumerable_cval

(** val api_scale_budget : int -> int -> int **)

let api_scale_budget =
  scale_budget

(** val api_subdiv_evaluate :
    int -> (cval list -> subdiv_disjunct) -> cval list -> subdiv_disjunct **)

let api_subdiv_evaluate subdivnb compute init_hyps =
  subdiv_evaluate subdiv_sc subdivnb compute init_hyps

(** val api_flatten_disjuncts :
    int -> subdiv_disjunct list -> subdiv_disjunct **)

let api_flatten_disjuncts n0 ds =
  flatten_disjuncts subdiv_sc n0 ds

(** val api_cv_contains_zero : cval -> bool **)

let api_cv_contains_zero =
  cv_contains_zero0

(** val api_cv_contains_non_zero : cval -> bool **)

let api_cv_contains_non_zero =
  cv_contains_non_zero0

(** val api_cond_may_hold_cval : bool -> cval -> bool **)

let api_cond_may_hold_cval =
  cond_may_hold_cval

(** val api_reduce_by_enumeration : int -> (cval -> bool) -> cval -> cval **)

let api_reduce_by_enumeration upto cond_may_hold v =
  reduce_by_enumeration subdiv_sc upto cond_may_hold v

(** val mini_temp_occs : mini_expr -> lval_occ list **)

let rec mini_temp_occs = function
| MEtemp (id, _) ->
  { lo_id = id; lo_volatile = false; lo_singleton_loc = true } :: []
| MEderef (a, _) -> mini_temp_occs a
| MEaddrof (a, _) -> mini_temp_occs a
| MEfield (a, _, _) -> mini_temp_occs a
| MEunop (_, a, _) -> mini_temp_occs a
| MEbinop (_, a1, a2, _) -> app (mini_temp_occs a1) (mini_temp_occs a2)
| MEcast (a, _) -> mini_temp_occs a
| MEindex (a, i, _) -> app (mini_temp_occs a) (mini_temp_occs i)
| _ -> []

(** val api_mini_temp_occs : mini_expr -> lval_occ list **)

let api_mini_temp_occs =
  mini_temp_occs

(** val read_temp_cval : abs_state -> Zarith_shim.z -> cval option **)

let read_temp_cval st id =
  match st with
  | ASBottom -> None
  | ASState (tm, _, _) ->
    (match am_find id tm with
     | Some tv -> Some tv.tv_val
     | None -> None)

(** val write_temp_cval : abs_state -> Zarith_shim.z -> cval -> abs_state **)

let write_temp_cval st id cv =
  match st with
  | ASBottom -> ASBottom
  | ASState (tm, mem0, al) ->
    (match am_find id tm with
     | Some tv ->
       if cv_is_bottom cv
       then ASBottom
       else ASState ((am_add id { tv_signed = tv.tv_signed; tv_val = cv } tm),
              mem0, al)
     | None -> st)

(** val write_temp_list :
    abs_state -> Zarith_shim.z list -> cval list -> abs_state **)

let rec write_temp_list st ids hyps =
  match ids with
  | [] -> st
  | id :: ids' ->
    (match hyps with
     | [] -> st
     | cv :: hyps' -> write_temp_list (write_temp_cval st id cv) ids' hyps')

(** val read_temp_list : abs_state -> Zarith_shim.z list -> cval list **)

let rec read_temp_list st = function
| [] -> []
| id :: ids' ->
  (match read_temp_cval st id with
   | Some cv -> cv :: (read_temp_list st ids')
   | None -> cv_top :: (read_temp_list st ids'))

(** val api_subdiv_eval_mini :
    actx -> Zarith_shim.z -> int -> mini_expr -> abs_state -> cval * alarmset **)

let api_subdiv_eval_mini ax site subdivnb e st =
  let ce = mini_expr_to_clight e in
  (match st with
   | ASBottom -> (cv_bottom, as_none)
   | ASState (_, _, _) ->
     let vars = select_nonlinear_vars (mini_temp_occs e) (read_temp_cval st)
     in
     (match vars with
      | [] -> engine_eval_ops.ev_expr ax site ce st
      | _ :: _ ->
        let init_hyps = read_temp_list st vars in
        let compute = fun hyps ->
          let st' = write_temp_list st vars hyps in
          let res1 = engine_eval_ops.ev_expr ax site ce st' in
          { sd_hyps = hyps; sd_val = (fst res1); sd_alarms = (snd res1) }
        in
        let d = subdiv_evaluate subdiv_sc subdivnb compute init_hyps in
        (d.sd_val, d.sd_alarms)))

(** val api_reduce_enum_mini :
    actx -> Zarith_shim.z -> int -> bool -> mini_expr -> abs_state ->
    abs_state **)

let api_reduce_enum_mini ax site upto positive0 e st =
  let ce = mini_expr_to_clight e in
  (match st with
   | ASBottom -> ASBottom
   | ASState (_, _, _) ->
     let vars = select_influential_vars (mini_temp_occs e) (read_temp_cval st)
     in
     (match vars with
      | [] -> st
      | id :: _ ->
        (match read_temp_cval st id with
         | Some v ->
           let cond_may_hold = fun sv ->
             let st' = write_temp_cval st id sv in
             let res1 = engine_eval_ops.ev_expr ax site ce st' in
             cond_may_hold_cval positive0 (fst res1)
           in
           let v' = reduce_by_enumeration subdiv_sc upto cond_may_hold v in
           write_temp_cval st id v'
         | None -> st)))

(** val api_cv_range : Zarith_shim.z -> Zarith_shim.z -> cval **)

let api_cv_range lo hi =
  if Zarith_shim.z_leb lo hi
  then CVMap ((base_null, (ITop (inject_range (Some lo) (Some hi)))) :: [])
  else cv_bottom

(** val api_cv_f64_range : flt -> flt -> bool -> cval **)

let api_cv_f64_range lo hi has_nan =
  match inject (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) has_nan lo hi with
  | Bottom0 -> cv_bottom
  | Value0 fv -> cv_inject_float64 fv

(** val api_cv_f32_range : flt -> flt -> bool -> cval **)

let api_cv_f32_range lo hi has_nan =
  match inject (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one))))))) has_nan lo hi with
  | Bottom0 -> cv_bottom
  | Value0 fv -> cv_inject_float32 fv

(** val api_cv_is_bottom : cval -> bool **)

let api_cv_is_bottom =
  cv_is_bottom

(** val api_cv_int_min : cval -> Zarith_shim.z option **)

let api_cv_int_min =
  cv_int_min

(** val api_cv_int_max : cval -> Zarith_shim.z option **)

let api_cv_int_max =
  cv_int_max

(** val api_disjunct_val : subdiv_disjunct -> cval **)

let api_disjunct_val d =
  d.sd_val

(** val api_disjunct_alarms : subdiv_disjunct -> alarmset **)

let api_disjunct_alarms d =
  d.sd_alarms

(** val api_disjunct_hyps : subdiv_disjunct -> cval list **)

let api_disjunct_hyps d =
  d.sd_hyps

(** val api_make_state : (Zarith_shim.z * (bool * cval)) list -> abs_state **)

let api_make_state temps =
  let tm =
    fold_left (fun acc kv ->
      let id = fst kv in
      let sg = fst (snd kv) in
      let cv = snd (snd kv) in
      if Zarith_shim.z_ltb Zarith_shim.z_zero id
      then am_add id { tv_signed = sg; tv_val = cv } acc
      else acc) temps []
  in
  ASState (tm, MTop, as_none)

(** val api_empty_actx : actx **)

let api_empty_actx =
  { ax_menv = (fun b ->
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then { bi_kind = BKNull; bi_validity = VInvalid; bi_read_only = false }
    else { bi_kind = BKLocal; bi_validity = VInvalid; bi_read_only = false });
    ax_vars = []; ax_cenv = PTree.empty }

(** val api_exported_ops : Zarith_shim.z **)

let api_exported_ops =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
