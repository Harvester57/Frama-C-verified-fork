
(** val implb : bool -> bool -> bool **)

let implb b1 b2 =
  if b1 then b2 else true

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



(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Nat =
 struct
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

  (** val eqb : int -> int -> bool **)

  let rec eqb n0 m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> true)
        (fun _ -> false)
        m)
      (fun n' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> false)
        (fun m' -> eqb n' m')
        m)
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

  (** val max : int -> int -> int **)

  let rec max n0 m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> m)
      (fun n' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> n0)
        (fun m' -> Stdlib.succ (max n' m'))
        m)
      n0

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

  (** val modulo : int -> int -> int **)

  let modulo x y =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> x)
      (fun y' -> sub y' (snd (divmod x y' 0 y')))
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

type itv = { min : Zarith_shim.z option; max0 : Zarith_shim.z option;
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
    ((&&) ((&&) (bound_eqb t1.min t2.min) (bound_eqb t1.max0 t2.max0))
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
  { min = None; max0 = None; rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val inject_singleton : Zarith_shim.z -> itv **)

let inject_singleton e =
  { min = (Some e); max0 = (Some e); rem = Zarith_shim.z_zero; modu =
    Zarith_shim.z_one }

(** val inject_range : Zarith_shim.z option -> Zarith_shim.z option -> itv **)

let inject_range mn mx =
  { min = mn; max0 = mx; rem = Zarith_shim.z_zero; modu = Zarith_shim.z_one }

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
       else Value { min = mn; max0 = mx; rem = r; modu = m }
     | None -> Value { min = mn; max0 = mx; rem = r; modu = m })
  | None -> Value { min = mn; max0 = mx; rem = r; modu = m }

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
    (max_ge_elt t0.max0 x)

(** val rem_is_included :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rem_is_included r1 m1 r2 m2 =
  (&&) (Zarith_shim.z_eqb (Zarith_shim.z_fmod m1 m2) Zarith_shim.z_zero)
    (Zarith_shim.z_eqb (Zarith_shim.z_fmod r1 m2) r2)

(** val is_included : itv -> itv -> bool **)

let is_included t1 t2 =
  (&&) ((&&) (min_is_lower t2.min t1.min) (max_is_greater t2.max0 t1.max0))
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

(** val top0 : Zarith_shim.z -> Zarith_shim.z -> fval **)

let top0 prec emax =
  FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)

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
  let mx = max_max t1.max0 t2.max0 in
  { min = mn; max0 = mx; rem = r; modu = m }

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
       let mx = compute_last_common t1.max0 t2.max0 r m in
       make_or_bottom mn mx r m
  else Bottom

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
       let mx_base = max_max t1.max0 t2.max0 in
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
         if bound_eqb t1.max0 mx_base
         then mx_base
         else (match mx_base with
               | Some b ->
                 (match nearest_ge b hints with
                  | Some v -> Some (round_down_to_r v r m)
                  | None -> None)
               | None -> None)
       in
       { min = mn; max0 = mx; rem = r; modu = m }

(** val neg : itv -> itv **)

let neg t0 =
  { min = (option_map0 Zarith_shim.z_opp t0.max0); max0 =
    (option_map0 Zarith_shim.z_opp t0.min); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_opp t0.rem) t0.modu); modu = t0.modu }

(** val add_singleton_int : Zarith_shim.z -> itv -> itv **)

let add_singleton_int i t0 =
  { min = (option_map0 (Zarith_shim.z_add i) t0.min); max0 =
    (option_map0 (Zarith_shim.z_add i) t0.max0); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_add i t0.rem) t0.modu); modu =
    t0.modu }

(** val add : itv -> itv -> itv **)

let add t1 t2 =
  let m = Zarith_shim.z_gcd t1.modu t2.modu in
  let r = Zarith_shim.z_fmod (Zarith_shim.z_add t1.rem t2.rem) m in
  let mn = opt_map2 Zarith_shim.z_add t1.min t2.min in
  let mx = opt_map2 Zarith_shim.z_add t1.max0 t2.max0 in
  { min = mn; max0 = mx; rem = r; modu = m }

(** val sub0 : itv -> itv -> itv **)

let sub0 t1 t2 =
  add t1 (neg t2)

(** val scale : Zarith_shim.z -> itv -> itv **)

let scale f t0 =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then inject_singleton Zarith_shim.z_zero
  else if Zarith_shim.z_gtb f Zarith_shim.z_zero
       then let m = Zarith_shim.z_mul f t0.modu in
            { min = (option_map0 (Zarith_shim.z_mul f) t0.min); max0 =
            (option_map0 (Zarith_shim.z_mul f) t0.max0); rem =
            (Zarith_shim.z_fmod (Zarith_shim.z_mul f t0.rem) m); modu = m }
       else let m = Zarith_shim.z_opp (Zarith_shim.z_mul f t0.modu) in
            { min = (option_map0 (Zarith_shim.z_mul f) t0.max0); max0 =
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

(** val mul : itv -> itv -> itv **)

let mul t1 t2 =
  let min1 = inject_min t1.min in
  let max1 = inject_max t1.max0 in
  let min2 = inject_min t2.min in
  let max2 = inject_max t2.max0 in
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
  { min = (ext_proj mn); max0 = (ext_proj mx); rem = r; modu = m }

(** val div_range :
    (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> itv -> Zarith_shim.z
    -> Zarith_shim.z -> itv **)

let div_range op x ymin ymax =
  match x.min with
  | Some xmin ->
    (match x.max0 with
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
    (match y.max0 with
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

(** val div : itv -> itv -> itv or_bottom **)

let div x y =
  div_generic Zarith_shim.z_quot x y

(** val c_rem : itv -> itv -> itv or_bottom **)

let c_rem t1 t2 =
  match t2.min with
  | Some min2 ->
    (match t2.max0 with
     | Some max2 ->
       if (&&) (Zarith_shim.z_eqb min2 Zarith_shim.z_zero)
            (Zarith_shim.z_eqb max2 Zarith_shim.z_zero)
       then Bottom
       else let is_neg =
              min_le_elt t1.min (Zarith_shim.z_opp Zarith_shim.z_one)
            in
            let is_pos = max_ge_elt t1.max0 Zarith_shim.z_one in
            let max_x =
              match t1.min with
              | Some mn ->
                (match t1.max0 with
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
         { min = (Some (round_up_to_r lo r m)); max0 = (Some
         (round_down_to_r hi r m)); rem = r; modu = m }
       in
       (match t0.min with
        | Some mn ->
          (match t0.max0 with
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
                       { min = (Some mn'); max0 = (Some mx'); rem = r'; modu =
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
    (match t0.max0 with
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
              (opt_min_upper t1.max0 t2.max0)
       else (match t1.max0 with
             | Some b1 ->
               (match t2.max0 with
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
               (match t2.max0 with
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
       then inject_range (Some Zarith_shim.z_zero) t1.max0
       else (match t1.max0 with
             | Some b1 ->
               (match t2.max0 with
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
       then inject_range (Some Zarith_shim.z_zero) t2.max0
       else (match t1.max0 with
             | Some b1 ->
               (match t2.max0 with
                | Some b2 ->
                  if (&&) (Zarith_shim.z_ltb b1 Zarith_shim.z_zero)
                       (Zarith_shim.z_ltb b2 Zarith_shim.z_zero)
                  then inject_range None (Some (Zarith_shim.z_min b1 b2))
                  else top
                | None -> top)
             | None -> top)
     | None ->
       (match t1.max0 with
        | Some b1 ->
          (match t2.max0 with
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
    (match t1.max0 with
     | Some b1 ->
       (match t2.min with
        | Some a2 ->
          (match t2.max0 with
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
               match t1.max0 with
               | Some b -> Zarith_shim.z_ltb b Zarith_shim.z_zero
               | None -> false
             in
             let p2 =
               match t2.min with
               | Some a -> Zarith_shim.z_geb a Zarith_shim.z_zero
               | None -> false
             in
             let n2 =
               match t2.max0 with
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
            match t1.max0 with
            | Some b -> Zarith_shim.z_ltb b Zarith_shim.z_zero
            | None -> false
          in
          let p2 =
            match t2.min with
            | Some a -> Zarith_shim.z_geb a Zarith_shim.z_zero
            | None -> false
          in
          let n2 =
            match t2.max0 with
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
         match t1.max0 with
         | Some b -> Zarith_shim.z_ltb b Zarith_shim.z_zero
         | None -> false
       in
       let p2 =
         match t2.min with
         | Some a -> Zarith_shim.z_geb a Zarith_shim.z_zero
         | None -> false
       in
       let n2 =
         match t2.max0 with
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
      match t1.max0 with
      | Some b -> Zarith_shim.z_ltb b Zarith_shim.z_zero
      | None -> false
    in
    let p2 =
      match t2.min with
      | Some a -> Zarith_shim.z_geb a Zarith_shim.z_zero
      | None -> false
    in
    let n2 =
      match t2.max0 with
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
                    else (match lhs.max0 with
                          | Some b ->
                            if Zarith_shim.z_leb b Zarith_shim.z_zero
                            then Value
                                   (inject_range None (Some
                                     Zarith_shim.z_zero))
                            else Value top
                          | None -> Value top)
                  | None ->
                    (match lhs.max0 with
                     | Some b ->
                       if Zarith_shim.z_leb b Zarith_shim.z_zero
                       then Value
                              (inject_range None (Some Zarith_shim.z_zero))
                       else Value top
                     | None -> Value top))
            else let fmin =
                   Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ymin
                 in
                 (match y'.max0 with
                  | Some ymax ->
                    if Zarith_shim.z_eqb ymin ymax
                    then Value (scale fmin lhs)
                    else if Zarith_shim.z_leb ymax shift_cap
                         then let fmax =
                                Zarith_shim.z_pow (Zarith_shim.z_2p
                                  Zarith_shim.z_one) ymax
                              in
                              Value
                              (mul lhs { min = (Some fmin); max0 = (Some
                                fmax); rem = Zarith_shim.z_zero; modu =
                                fmin })
                         else Value
                                (mul lhs { min = (Some fmin); max0 = None;
                                  rem = Zarith_shim.z_zero; modu = fmin })
                  | None ->
                    Value
                      (mul lhs { min = (Some fmin); max0 = None; rem =
                        Zarith_shim.z_zero; modu = fmin }))
          | None -> Value top)

(** val shift_right_exact : itv -> Zarith_shim.z -> itv **)

let shift_right_exact lhs s =
  let mn = option_map0 (fun a -> Zarith_shim.z_shiftr a s) lhs.min in
  let mx = option_map0 (fun b -> Zarith_shim.z_shiftr b s) lhs.max0 in
  let f = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) s in
  if Zarith_shim.z_eqb (Zarith_shim.z_fmod lhs.modu f) Zarith_shim.z_zero
  then let m' = Zarith_shim.z_fdiv lhs.modu f in
       let r' = Zarith_shim.z_fmod (Zarith_shim.z_shiftr lhs.rem s) m' in
       { min = mn; max0 = mx; rem = r'; modu = m' }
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
                else Zarith_shim.z_shiftr b shift_cap) lhs.max0
            in
            Value (inject_range mn mx)
       else (match y'.max0 with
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
                             else Zarith_shim.z_shiftr b ymin) lhs.max0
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
                             else Zarith_shim.z_shiftr b ymin) lhs.max0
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
                   else Zarith_shim.z_shiftr b ymin) lhs.max0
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
  match t1.max0 with
  | Some mx1 ->
    (match t2.min with
     | Some mn2 ->
       if Zarith_shim.z_leb mx1 mn2
       then True
       else (match t1.min with
             | Some mn1 ->
               (match t2.max0 with
                | Some mx2 ->
                  if Zarith_shim.z_gtb mn1 mx2 then False else Unknown
                | None -> Unknown)
             | None -> Unknown)
     | None ->
       (match t1.min with
        | Some mn1 ->
          (match t2.max0 with
           | Some mx2 -> if Zarith_shim.z_gtb mn1 mx2 then False else Unknown
           | None -> Unknown)
        | None -> Unknown))
  | None ->
    (match t1.min with
     | Some mn1 ->
       (match t2.max0 with
        | Some mx2 -> if Zarith_shim.z_gtb mn1 mx2 then False else Unknown
        | None -> Unknown)
     | None -> Unknown)

(** val forward_lt : itv -> itv -> truth **)

let forward_lt t1 t2 =
  match t1.max0 with
  | Some mx1 ->
    (match t2.min with
     | Some mn2 ->
       if Zarith_shim.z_ltb mx1 mn2
       then True
       else (match t1.min with
             | Some mn1 ->
               (match t2.max0 with
                | Some mx2 ->
                  if Zarith_shim.z_geb mn1 mx2 then False else Unknown
                | None -> Unknown)
             | None -> Unknown)
     | None ->
       (match t1.min with
        | Some mn1 ->
          (match t2.max0 with
           | Some mx2 -> if Zarith_shim.z_geb mn1 mx2 then False else Unknown
           | None -> Unknown)
        | None -> Unknown))
  | None ->
    (match t1.min with
     | Some mn1 ->
       (match t2.max0 with
        | Some mx2 -> if Zarith_shim.z_geb mn1 mx2 then False else Unknown
        | None -> Unknown)
     | None -> Unknown)

(** val forward_eq : itv -> itv -> truth **)

let forward_eq t1 t2 =
  match t1.min with
  | Some a1 ->
    (match t1.max0 with
     | Some b1 ->
       (match t2.min with
        | Some a2 ->
          (match t2.max0 with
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
    (match r.max0 with
     | Some b ->
       if Zarith_shim.z_eqb a b
       then (match l.min with
             | Some mn ->
               if Zarith_shim.z_eqb mn a
               then make_or_bottom (Some (Zarith_shim.z_add mn l.modu)) l.max0
                      l.rem l.modu
               else (match l.max0 with
                     | Some mx ->
                       if Zarith_shim.z_eqb mx a
                       then make_or_bottom l.min (Some
                              (Zarith_shim.z_sub mx l.modu)) l.rem l.modu
                       else Value l
                     | None -> Value l)
             | None ->
               (match l.max0 with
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
  | Lt -> narrow l (inject_range None (option_map0 Zarith_shim.z_pred r.max0))
  | Le -> narrow l (inject_range None r.max0)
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

(** val ival_in_singleton : Zarith_shim.z -> ival_in **)

let ival_in_singleton z0 =
  IRange ((Some z0), (Some z0), Zarith_shim.z_zero, Zarith_shim.z_one)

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

(** val is_weak_validity : base_validity -> bool **)

let is_weak_validity = function
| VVariable (weak, _, _) -> weak
| _ -> false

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

type ctype =
| CTInt of ikind
| CTFloat of fprec
| CTPtr of Zarith_shim.z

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

(** val is_mem : Zarith_shim.z -> int_set -> bool **)

let rec is_mem z0 = function
| [] -> false
| x :: xs ->
  if Zarith_shim.z_ltb z0 x
  then false
  else if Zarith_shim.z_eqb z0 x then true else is_mem z0 xs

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
     { min = (Some x); max0 = (Some mx); rem = r; modu = m })

(** val gen_arith : int -> Zarith_shim.z -> Zarith_shim.z -> int_set **)

let rec gen_arith n0 cur step =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> cur :: (gen_arith k (Zarith_shim.z_add cur step) step))
    n0

(** val is_of_itv_opt : Zarith_shim.z -> itv -> int_set option **)

let is_of_itv_opt sc t0 =
  match t0.min with
  | Some a ->
    (match t0.max0 with
     | Some b ->
       let m = t0.modu in
       if (||) (Zarith_shim.z_leb m Zarith_shim.z_zero)
            (Zarith_shim.z_ltb b a)
       then None
       else let card =
              Zarith_shim.z_add (Zarith_shim.z_fdiv (Zarith_shim.z_sub b a) m)
                Zarith_shim.z_one
            in
            if Zarith_shim.z_leb card sc
            then Some
                   (gen_arith
                     ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                       card)
                     a m)
            else None
     | None -> None)
  | None -> None

(** val is_promote_or_set : Zarith_shim.z -> int_set -> ival **)

let is_promote_or_set sc s =
  if Zarith_shim.z_leb
       ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
         (length s))
       sc
  then ISet s
  else ITop (is_to_itv s)

(** val iv_to_itv_opt : ival -> itv option **)

let iv_to_itv_opt = function
| ISet s -> (match s with
             | [] -> None
             | _ :: _ -> Some (is_to_itv s))
| ITop t0 -> Some t0
| _ -> None

(** val iv_of_itv : Zarith_shim.z -> itv -> ival **)

let iv_of_itv sc t0 =
  match is_of_itv_opt sc t0 with
  | Some s -> ISet s
  | None -> ITop t0

(** val iv_bottom : ival **)

let iv_bottom =
  ISet []

(** val iv_inject_singleton : Zarith_shim.z -> Zarith_shim.z -> ival **)

let iv_inject_singleton sc z0 =
  is_promote_or_set sc (is_singleton z0)

(** val iv_inject_set : Zarith_shim.z -> Zarith_shim.z list -> ival **)

let iv_inject_set sc l =
  is_promote_or_set sc (is_of_list l)

(** val iv_inject_range :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option -> ival **)

let iv_inject_range sc mn mx =
  match mn with
  | Some a ->
    (match mx with
     | Some b ->
       if Zarith_shim.z_ltb b a
       then iv_bottom
       else iv_of_itv sc (inject_range mn mx)
     | None -> iv_of_itv sc (inject_range mn mx))
  | None -> iv_of_itv sc (inject_range mn mx)

(** val iv_contains_zero : ival -> bool **)

let iv_contains_zero = function
| ISet s -> is_mem Zarith_shim.z_zero s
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

(** val iv_cast_float_to_int :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival **)

let iv_cast_float_to_int sc signed0 size0 iv = match iv with
| IFloat32 fv ->
  (match cast_float_to_int (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))))) signed0 size0 fv with
   | Bottom0 -> iv_bottom
   | Value0 p -> let (lo, hi) = p in iv_inject_range sc (Some lo) (Some hi))
| IFloat64 fv ->
  (match cast_float_to_int (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
           signed0 size0 fv with
   | Bottom0 -> iv_bottom
   | Value0 p -> let (lo, hi) = p in iv_inject_range sc (Some lo) (Some hi))
| _ ->
  if (&&) (iv_contains_zero iv) (Zarith_shim.z_ltb Zarith_shim.z_zero size0)
  then iv_inject_singleton sc Zarith_shim.z_zero
  else iv_bottom

(** val iv_cast_int_to_float : fprec -> ival -> ival **)

let iv_cast_int_to_float p iv =
  match iv_to_itv_opt iv with
  | Some t0 ->
    (match p with
     | Single ->
       IFloat32
         (cast_int_to_float (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))))) t0.min t0.max0)
     | Double ->
       IFloat64
         (cast_int_to_float (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
           t0.min t0.max0))
  | None -> iv_bottom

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

type ident = Zarith_shim.z

(** val ident_eq : Zarith_shim.z -> Zarith_shim.z -> bool **)

let ident_eq =
  peq

type typ =
| Tint
| Tfloat
| Tlong
| Tsingle
| Tany32
| Tany64

type xtype =
| Xbool
| Xint8signed
| Xint8unsigned
| Xint16signed
| Xint16unsigned
| Xint
| Xfloat
| Xlong
| Xsingle
| Xptr
| Xany32
| Xany64
| Xvoid

type calling_convention = { cc_vararg : Zarith_shim.z option;
                            cc_unproto : bool; cc_structret : bool }

type signature = { sig_args : xtype list; sig_res : xtype;
                   sig_cc : calling_convention }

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

type external_function =
| EF_external of string * signature
| EF_builtin of string * signature
| EF_runtime of string * signature
| EF_vload of memory_chunk
| EF_vstore of memory_chunk
| EF_malloc
| EF_free
| EF_memcpy of Zarith_shim.z * Zarith_shim.z
| EF_annot of Zarith_shim.z * string * typ list
| EF_annot_val of Zarith_shim.z * string * typ
| EF_inline_asm of string * signature * string list
| EF_debug of Zarith_shim.z * ident * typ list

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
| Tint0 of intsize * signedness * attr
| Tlong0 of signedness * attr
| Tfloat0 of floatsize * attr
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
| Tint0 (_, _, a) -> a
| Tlong0 (_, a) -> a
| Tfloat0 (_, a) -> a
| Tpointer (_, a) -> a
| Tarray (_, _, a) -> a
| Tstruct (_, a) -> a
| Tunion (_, a) -> a
| _ -> noattr

(** val change_attributes : (attr -> attr) -> type0 -> type0 **)

let change_attributes f ty = match ty with
| Tint0 (sz, si, a) -> Tint0 (sz, si, (f a))
| Tlong0 (si, a) -> Tlong0 (si, (f a))
| Tfloat0 (sz, a) -> Tfloat0 (sz, (f a))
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
| Tint0 (i, _, _) ->
  (match i with
   | I32 -> remove_attributes ty
   | _ -> Tint0 (I32, Signed, noattr))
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
     | Tint0 (i, _, _) ->
       (match i with
        | I16 -> (Zarith_shim.z_2p Zarith_shim.z_one)
        | I32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
        | _ -> Zarith_shim.z_one)
     | Tlong0 (_, _) -> align_int64
     | Tfloat0 (f, _) ->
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
| Tint0 (i, _, _) ->
  (match i with
   | I16 -> (Zarith_shim.z_2p Zarith_shim.z_one)
   | I32 -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
   | _ -> Zarith_shim.z_one)
| Tlong0 (_, _) ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| Tfloat0 (f, _) ->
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
| Tint0 (i, s, _) ->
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
| Tlong0 (_, _) -> By_value Mint64
| Tfloat0 (f, _) ->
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
| Tint0 (sz2, si2, _) ->
  (match tfrom with
   | Tvoid -> Cast_case_default
   | Tint0 (_, _, _) ->
     (match sz2 with
      | I32 -> if ptr64 then Cast_case_i2i (sz2, si2) else Cast_case_pointer
      | IBool -> Cast_case_i2bool
      | _ -> Cast_case_i2i (sz2, si2))
   | Tlong0 (_, _) ->
     if intsize_eq sz2 IBool
     then Cast_case_l2bool
     else Cast_case_l2i (sz2, si2)
   | Tfloat0 (f, _) ->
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
| Tlong0 (si2, _) ->
  (match tfrom with
   | Tvoid -> Cast_case_default
   | Tint0 (_, si1, _) -> Cast_case_i2l si1
   | Tlong0 (_, _) -> if ptr64 then Cast_case_pointer else Cast_case_l2l
   | Tfloat0 (f, _) ->
     (match f with
      | F32 -> Cast_case_s2l si2
      | F64 -> Cast_case_f2l si2)
   | Tstruct (_, _) -> Cast_case_default
   | Tunion (_, _) -> Cast_case_default
   | _ -> if ptr64 then Cast_case_pointer else Cast_case_i2l si2)
| Tfloat0 (f, _) ->
  (match f with
   | F32 ->
     (match tfrom with
      | Tint0 (_, si1, _) -> Cast_case_i2s si1
      | Tlong0 (si1, _) -> Cast_case_l2s si1
      | Tfloat0 (f0, _) ->
        (match f0 with
         | F32 -> Cast_case_s2s
         | F64 -> Cast_case_f2s)
      | _ -> Cast_case_default)
   | F64 ->
     (match tfrom with
      | Tint0 (_, si1, _) -> Cast_case_i2f si1
      | Tlong0 (si1, _) -> Cast_case_l2f si1
      | Tfloat0 (f0, _) ->
        (match f0 with
         | F32 -> Cast_case_s2f
         | F64 -> Cast_case_f2f)
      | _ -> Cast_case_default))
| Tpointer (_, _) ->
  (match tfrom with
   | Tint0 (_, si, _) -> if ptr64 then Cast_case_i2l si else Cast_case_pointer
   | Tlong0 (_, _) ->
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
  | Tint0 (_, _, _) -> Bool_case_i
  | Tlong0 (_, _) -> Bool_case_l
  | Tfloat0 (f, _) -> (match f with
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
| Tint0 (i, s, _) ->
  (match i with
   | I32 -> Neg_case_i s
   | _ -> Neg_case_i Signed)
| Tlong0 (si, _) -> Neg_case_l si
| Tfloat0 (f, _) -> (match f with
                     | F32 -> Neg_case_s
                     | F64 -> Neg_case_f)
| _ -> Neg_default

type classify_notint_cases =
| Notint_case_i of signedness
| Notint_case_l of signedness
| Notint_default

(** val classify_notint : type0 -> classify_notint_cases **)

let classify_notint = function
| Tint0 (i, s, _) ->
  (match i with
   | I32 -> Notint_case_i s
   | _ -> Notint_case_i Signed)
| Tlong0 (si, _) -> Notint_case_l si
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
  | Tint0 (i, s, _) ->
    (match i with
     | I32 ->
       (match s with
        | Signed ->
          (match ty2 with
           | Tint0 (i0, s0, _) ->
             (match i0 with
              | I32 -> Bin_case_i s0
              | _ -> Bin_case_i Signed)
           | Tlong0 (sg, _) -> Bin_case_l sg
           | Tfloat0 (f, _) ->
             (match f with
              | F32 -> Bin_case_s
              | F64 -> Bin_case_f)
           | _ -> Bin_default)
        | Unsigned ->
          (match ty2 with
           | Tint0 (_, _, _) -> Bin_case_i Unsigned
           | Tlong0 (sg, _) -> Bin_case_l sg
           | Tfloat0 (f, _) ->
             (match f with
              | F32 -> Bin_case_s
              | F64 -> Bin_case_f)
           | _ -> Bin_default))
     | _ ->
       (match ty2 with
        | Tint0 (i0, s0, _) ->
          (match i0 with
           | I32 -> Bin_case_i s0
           | _ -> Bin_case_i Signed)
        | Tlong0 (sg, _) -> Bin_case_l sg
        | Tfloat0 (f, _) ->
          (match f with
           | F32 -> Bin_case_s
           | F64 -> Bin_case_f)
        | _ -> Bin_default))
  | Tlong0 (sg, _) ->
    (match sg with
     | Signed ->
       (match ty2 with
        | Tint0 (_, _, _) -> Bin_case_l sg
        | Tlong0 (s, _) -> Bin_case_l s
        | Tfloat0 (f, _) ->
          (match f with
           | F32 -> Bin_case_s
           | F64 -> Bin_case_f)
        | _ -> Bin_default)
     | Unsigned ->
       (match ty2 with
        | Tint0 (_, _, _) -> Bin_case_l sg
        | Tlong0 (_, _) -> Bin_case_l Unsigned
        | Tfloat0 (f, _) ->
          (match f with
           | F32 -> Bin_case_s
           | F64 -> Bin_case_f)
        | _ -> Bin_default))
  | Tfloat0 (f, _) ->
    (match f with
     | F32 ->
       (match ty2 with
        | Tint0 (_, _, _) -> Bin_case_s
        | Tlong0 (_, _) -> Bin_case_s
        | Tfloat0 (f0, _) ->
          (match f0 with
           | F32 -> Bin_case_s
           | F64 -> Bin_case_f)
        | _ -> Bin_default)
     | F64 ->
       (match ty2 with
        | Tint0 (_, _, _) -> Bin_case_f
        | Tlong0 (_, _) -> Bin_case_f
        | Tfloat0 (_, _) -> Bin_case_f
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
  | Tint0 (_, si, _) ->
    (match typeconv ty2 with
     | Tpointer (ty, _) -> Add_case_ip (si, ty)
     | _ -> Add_default)
  | Tlong0 (_, _) ->
    (match typeconv ty2 with
     | Tpointer (ty, _) -> Add_case_lp ty
     | _ -> Add_default)
  | Tpointer (ty, _) ->
    (match typeconv ty2 with
     | Tint0 (_, si, _) -> Add_case_pi (ty, si)
     | Tlong0 (_, _) -> Add_case_pl ty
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
     | Tint0 (_, si, _) -> Sub_case_pi (ty, si)
     | Tlong0 (_, _) -> Sub_case_pl ty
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
  | Tint0 (i, s, _) ->
    (match i with
     | I32 ->
       (match typeconv ty2 with
        | Tint0 (_, _, _) -> Shift_case_ii s
        | Tlong0 (_, _) -> Shift_case_il s
        | _ -> Shift_default)
     | _ ->
       (match typeconv ty2 with
        | Tint0 (_, _, _) -> Shift_case_ii Signed
        | Tlong0 (_, _) -> Shift_case_il Signed
        | _ -> Shift_default))
  | Tlong0 (s, _) ->
    (match typeconv ty2 with
     | Tint0 (_, _, _) -> Shift_case_li s
     | Tlong0 (_, _) -> Shift_case_ll s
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
  | Tint0 (_, si, _) ->
    (match typeconv ty2 with
     | Tpointer (_, _) -> Cmp_case_ip si
     | _ -> Cmp_default)
  | Tlong0 (_, _) ->
    (match typeconv ty2 with
     | Tpointer (_, _) -> Cmp_case_lp
     | _ -> Cmp_default)
  | Tpointer (_, _) ->
    (match typeconv ty2 with
     | Tint0 (_, si, _) -> Cmp_case_pi si
     | Tlong0 (_, _) -> Cmp_case_pl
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

type label = ident

type statement =
| Sskip
| Sassign of expr * expr
| Sset of ident * expr
| Scall of ident option * expr * expr list
| Sbuiltin of ident option * external_function * type0 list * expr list
| Ssequence of statement * statement
| Sifthenelse of expr * statement * statement
| Sloop of statement * statement
| Sbreak
| Scontinue
| Sreturn of expr option
| Sswitch of expr * labeled_statements
| Slabel of label * statement
| Sgoto of label
and labeled_statements =
| LSnil
| LScons of Zarith_shim.z option * statement * labeled_statements

(** val swhile : expr -> statement -> statement **)

let swhile e s =
  Sloop ((Ssequence ((Sifthenelse (e, Sskip, Sbreak)), s)), Sskip)

(** val sdowhile : statement -> expr -> statement **)

let sdowhile s e =
  Sloop (s, (Sifthenelse (e, Sskip, Sbreak)))

(** val sfor : statement -> expr -> statement -> statement -> statement **)

let sfor s1 e2 s3 s4 =
  Ssequence (s1, (Sloop ((Ssequence ((Sifthenelse (e2, Sskip, Sbreak)), s3)),
    s4)))

type v_flags = { v_init : bool; v_esc : bool }

type v_scalar =
| VBot
| VZero
| VInt of Zarith_shim.z option * Zarith_shim.z option * Zarith_shim.z
   * Zarith_shim.z
| VTop

type v_or_uninit = { vou_flags : v_flags; vou_val : v_scalar }

(** val opt_Z_eqb : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let opt_Z_eqb x y =
  match x with
  | Some a -> (match y with
               | Some b -> Zarith_shim.z_eqb a b
               | None -> false)
  | None -> (match y with
             | Some _ -> false
             | None -> true)

(** val v_flags_eqb : v_flags -> v_flags -> bool **)

let v_flags_eqb f1 f2 =
  (&&) (eqb f1.v_init f2.v_init) (eqb f1.v_esc f2.v_esc)

(** val v_scalar_eqb : v_scalar -> v_scalar -> bool **)

let v_scalar_eqb s1 s2 =
  match s1 with
  | VBot -> (match s2 with
             | VBot -> true
             | _ -> false)
  | VZero -> (match s2 with
              | VZero -> true
              | _ -> false)
  | VInt (lo1, hi1, r1, m1) ->
    (match s2 with
     | VInt (lo2, hi2, r2, m2) ->
       (&&)
         ((&&) ((&&) (opt_Z_eqb lo1 lo2) (opt_Z_eqb hi1 hi2))
           (Zarith_shim.z_eqb r1 r2))
         (Zarith_shim.z_eqb m1 m2)
     | _ -> false)
  | VTop -> (match s2 with
             | VTop -> true
             | _ -> false)

(** val vou_eqb : v_or_uninit -> v_or_uninit -> bool **)

let vou_eqb v1 v2 =
  (&&) (v_flags_eqb v1.vou_flags v2.vou_flags)
    (v_scalar_eqb v1.vou_val v2.vou_val)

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

(** val bound_le_b : Zarith_shim.z option -> Zarith_shim.z -> bool **)

let bound_le_b lo z0 =
  match lo with
  | Some a -> Zarith_shim.z_leb a z0
  | None -> true

(** val bound_ge_b : Zarith_shim.z option -> Zarith_shim.z -> bool **)

let bound_ge_b hi z0 =
  match hi with
  | Some b -> Zarith_shim.z_leb z0 b
  | None -> true

(** val opt_lo_ge : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let opt_lo_ge lo1 lo2 =
  match lo1 with
  | Some a1 ->
    (match lo2 with
     | Some a2 -> Zarith_shim.z_leb a2 a1
     | None -> true)
  | None -> (match lo2 with
             | Some _ -> false
             | None -> true)

(** val opt_hi_le : Zarith_shim.z option -> Zarith_shim.z option -> bool **)

let opt_hi_le hi1 hi2 =
  match hi1 with
  | Some b1 ->
    (match hi2 with
     | Some b2 -> Zarith_shim.z_leb b1 b2
     | None -> true)
  | None -> (match hi2 with
             | Some _ -> false
             | None -> true)

(** val v_scalar_is_included : v_scalar -> v_scalar -> bool **)

let v_scalar_is_included s1 s2 =
  match s1 with
  | VBot -> true
  | VZero ->
    (match s2 with
     | VBot -> false
     | VInt (lo, hi, rem0, _) ->
       (&&)
         ((&&) (bound_le_b lo Zarith_shim.z_zero)
           (bound_ge_b hi Zarith_shim.z_zero))
         (Zarith_shim.z_eqb rem0 Zarith_shim.z_zero)
     | _ -> true)
  | VInt (lo1, hi1, r1, m1) ->
    (match s2 with
     | VBot -> false
     | VZero ->
       (match lo1 with
        | Some a ->
          (match hi1 with
           | Some b ->
             (&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
               (Zarith_shim.z_eqb b Zarith_shim.z_zero)
           | None -> false)
        | None -> false)
     | VInt (lo2, hi2, r2, m2) ->
       (&&)
         ((&&) ((&&) (opt_lo_ge lo1 lo2) (opt_hi_le hi1 hi2))
           (Zarith_shim.z_eqb (Zarith_shim.z_fmod m1 m2) Zarith_shim.z_zero))
         (Zarith_shim.z_eqb (Zarith_shim.z_fmod r1 m2) r2)
     | VTop -> true)
  | VTop -> (match s2 with
             | VTop -> true
             | _ -> false)

(** val vou_is_included : v_or_uninit -> v_or_uninit -> bool **)

let vou_is_included v1 v2 =
  if vou_is_bottom v1
  then true
  else (&&)
         ((&&) (implb v2.vou_flags.v_init v1.vou_flags.v_init)
           (implb v1.vou_flags.v_esc v2.vou_flags.v_esc))
         (v_scalar_is_included v1.vou_val v2.vou_val)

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

(** val opt_max_lo :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_max_lo lo1 lo2 =
  match lo1 with
  | Some a ->
    (match lo2 with
     | Some a2 -> Some (Zarith_shim.z_max a a2)
     | None -> Some a)
  | None -> lo2

(** val opt_min_hi :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let opt_min_hi hi1 hi2 =
  match hi1 with
  | Some b ->
    (match hi2 with
     | Some b2 -> Some (Zarith_shim.z_min b b2)
     | None -> Some b)
  | None -> hi2

(** val v_int_narrow :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option ->
    Zarith_shim.z -> Zarith_shim.z -> v_scalar **)

let v_int_narrow lo1 hi1 r1 m1 lo2 hi2 r2 m2 =
  let g = Zarith_shim.z_gcd m1 m2 in
  if negb
       (Zarith_shim.z_eqb (Zarith_shim.z_fmod (Zarith_shim.z_sub r1 r2) g)
         Zarith_shim.z_zero)
  then VBot
  else if Zarith_shim.z_leb m2 m1
       then let lo =
              match opt_max_lo lo1 lo2 with
              | Some a -> Some (round_up_mod a r1 m1)
              | None -> None
            in
            let hi =
              match opt_min_hi hi1 hi2 with
              | Some b -> Some (round_down_mod b r1 m1)
              | None -> None
            in
            (match lo with
             | Some a ->
               (match hi with
                | Some b ->
                  if Zarith_shim.z_ltb b a
                  then VBot
                  else mk_v_int (Some a) (Some b) r1 m1
                | None -> mk_v_int lo hi r1 m1)
             | None -> mk_v_int lo hi r1 m1)
       else let lo =
              match opt_max_lo lo1 lo2 with
              | Some a -> Some (round_up_mod a r2 m2)
              | None -> None
            in
            let hi =
              match opt_min_hi hi1 hi2 with
              | Some b -> Some (round_down_mod b r2 m2)
              | None -> None
            in
            (match lo with
             | Some a ->
               (match hi with
                | Some b ->
                  if Zarith_shim.z_ltb b a
                  then VBot
                  else mk_v_int (Some a) (Some b) r2 m2
                | None -> mk_v_int lo hi r2 m2)
             | None -> mk_v_int lo hi r2 m2)

(** val v_scalar_narrow : v_scalar -> v_scalar -> v_scalar **)

let v_scalar_narrow s1 s2 =
  match s1 with
  | VBot -> VBot
  | VZero ->
    (match s2 with
     | VInt (lo, hi, r, _) ->
       if (&&)
            ((&&) (bound_le_b lo Zarith_shim.z_zero)
              (bound_ge_b hi Zarith_shim.z_zero))
            (Zarith_shim.z_eqb r Zarith_shim.z_zero)
       then VZero
       else VBot
     | VTop -> s1
     | x -> x)
  | VInt (lo1, hi1, r1, m1) ->
    (match s2 with
     | VBot -> VBot
     | VZero ->
       if (&&)
            ((&&) (bound_le_b lo1 Zarith_shim.z_zero)
              (bound_ge_b hi1 Zarith_shim.z_zero))
            (Zarith_shim.z_eqb r1 Zarith_shim.z_zero)
       then VZero
       else VBot
     | VInt (lo2, hi2, r2, m2) -> v_int_narrow lo1 hi1 r1 m1 lo2 hi2 r2 m2
     | VTop -> s1)
  | VTop -> (match s2 with
             | VBot -> VBot
             | _ -> s2)

(** val vou_narrow : v_or_uninit -> v_or_uninit -> v_or_uninit **)

let vou_narrow v1 v2 =
  { vou_flags = { v_init = ((||) v1.vou_flags.v_init v2.vou_flags.v_init);
    v_esc = ((&&) v1.vou_flags.v_esc v2.vou_flags.v_esc) }; vou_val =
    (v_scalar_narrow v1.vou_val v2.vou_val) }

(** val vou_narrow_reinterpret :
    bool -> Zarith_shim.z -> v_or_uninit -> v_or_uninit -> v_or_uninit **)

let vou_narrow_reinterpret le w v1 v2 =
  let f = { v_init = ((||) v1.vou_flags.v_init v2.vou_flags.v_init); v_esc =
    ((&&) v1.vou_flags.v_esc v2.vou_flags.v_esc) }
  in
  if (&&) (vou_is_isotropic v1) (vou_is_isotropic v2)
  then vou_narrow v1 v2
  else if Zarith_shim.z_leb w Zarith_shim.z_zero
       then { vou_flags = f; vou_val = VTop }
       else if (&&) f.v_init (negb f.v_esc)
            then vou_narrow
                   (vou_extract_bits le Zarith_shim.z_zero
                     (Zarith_shim.z_sub w Zarith_shim.z_one) w v1)
                   (vou_extract_bits le Zarith_shim.z_zero
                     (Zarith_shim.z_sub w Zarith_shim.z_one) w v2)
            else (match v1.vou_val with
                  | VBot -> { vou_flags = f; vou_val = VBot }
                  | VZero ->
                    (match v2.vou_val with
                     | VBot -> { vou_flags = f; vou_val = VBot }
                     | _ -> { vou_flags = f; vou_val = VZero })
                  | VInt (_, _, _, _) ->
                    (match v2.vou_val with
                     | VInt (_, _, _, _) -> { vou_flags = f; vou_val = VTop }
                     | x -> { vou_flags = f; vou_val = x })
                  | VTop ->
                    (match v2.vou_val with
                     | VInt (_, _, _, _) -> { vou_flags = f; vou_val = VTop }
                     | x -> { vou_flags = f; vou_val = x }))

(** val v_int_widen :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option ->
    Zarith_shim.z -> Zarith_shim.z -> v_scalar **)

let v_int_widen lo1 hi1 r1 m1 lo2 hi2 r2 m2 =
  let g =
    Zarith_shim.z_gcd (Zarith_shim.z_gcd m1 m2)
      (Zarith_shim.z_abs (Zarith_shim.z_sub r1 r2))
  in
  let r = Zarith_shim.z_fmod r1 g in
  let lo =
    match lo1 with
    | Some a1 ->
      (match lo2 with
       | Some a2 -> if Zarith_shim.z_ltb a2 a1 then None else Some a1
       | None -> None)
    | None -> None
  in
  let hi =
    match hi1 with
    | Some b1 ->
      (match hi2 with
       | Some b2 -> if Zarith_shim.z_ltb b1 b2 then None else Some b1
       | None -> None)
    | None -> None
  in
  mk_v_int lo hi r g

(** val v_scalar_widen : v_scalar -> v_scalar -> v_scalar **)

let v_scalar_widen s1 s2 =
  match s1 with
  | VBot -> s2
  | VZero ->
    (match s2 with
     | VBot -> s1
     | VInt (lo, hi, r, m) ->
       v_int_widen (Some Zarith_shim.z_zero) (Some Zarith_shim.z_zero)
         Zarith_shim.z_zero Zarith_shim.z_one lo hi r m
     | x -> x)
  | VInt (lo1, hi1, r1, m1) ->
    (match s2 with
     | VBot -> s1
     | VZero ->
       v_int_widen lo1 hi1 r1 m1 (Some Zarith_shim.z_zero) (Some
         Zarith_shim.z_zero) Zarith_shim.z_zero Zarith_shim.z_one
     | VInt (lo2, hi2, r2, m2) -> v_int_widen lo1 hi1 r1 m1 lo2 hi2 r2 m2
     | VTop -> VTop)
  | VTop -> (match s2 with
             | VBot -> s1
             | _ -> VTop)

(** val vou_widen : v_or_uninit -> v_or_uninit -> v_or_uninit **)

let vou_widen v1 v2 =
  if vou_is_bottom v1
  then v2
  else if vou_is_bottom v2
       then v1
       else { vou_flags = { v_init =
              ((&&) v1.vou_flags.v_init v2.vou_flags.v_init); v_esc =
              ((||) v1.vou_flags.v_esc v2.vou_flags.v_esc) }; vou_val =
              (v_scalar_widen v1.vou_val v2.vou_val) }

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

(** val mk_norm_slice :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    v_or_uninit -> slice **)

let mk_norm_slice lo hi rem0 modu0 v =
  if vou_is_isotropic v
  then { sl_lo = lo; sl_hi = hi; sl_rem = Zarith_shim.z_zero; sl_modu =
         Zarith_shim.z_one; sl_val = v }
  else if Zarith_shim.z_leb modu0 Zarith_shim.z_zero
       then { sl_lo = lo; sl_hi = hi; sl_rem = Zarith_shim.z_zero; sl_modu =
              Zarith_shim.z_one; sl_val = (vou_topify v) }
       else { sl_lo = lo; sl_hi = hi; sl_rem =
              (Zarith_shim.z_fmod rem0 modu0); sl_modu = modu0; sl_val = v }

(** val slice_restrict : slice -> Zarith_shim.z -> Zarith_shim.z -> slice **)

let slice_restrict s a b =
  if vou_is_isotropic s.sl_val
  then { sl_lo = a; sl_hi = b; sl_rem = Zarith_shim.z_zero; sl_modu =
         Zarith_shim.z_one; sl_val = s.sl_val }
  else { sl_lo = a; sl_hi = b; sl_rem =
         (Zarith_shim.z_fmod
           (Zarith_shim.z_sub (Zarith_shim.z_add s.sl_lo s.sl_rem) a)
           s.sl_modu);
         sl_modu = s.sl_modu; sl_val = s.sl_val }

(** val slices_can_coalesce : slice -> slice -> bool **)

let slices_can_coalesce s1 s2 =
  (&&)
    ((&&)
      ((&&) (vou_eqb s1.sl_val s2.sl_val)
        (Zarith_shim.z_eqb s1.sl_modu s2.sl_modu))
      (Zarith_shim.z_eqb (abs_rem s1) (abs_rem s2)))
    (Zarith_shim.z_eqb s2.sl_rem Zarith_shim.z_zero)

(** val cons_coalesce : slice -> offsetmap -> offsetmap **)

let cons_coalesce s tl = match tl with
| [] -> s :: []
| s2 :: tl' ->
  if (&&)
       (Zarith_shim.z_eqb (Zarith_shim.z_add s.sl_hi Zarith_shim.z_one)
         s2.sl_lo)
       (slices_can_coalesce s s2)
  then { sl_lo = s.sl_lo; sl_hi = s2.sl_hi; sl_rem = s.sl_rem; sl_modu =
         s.sl_modu; sl_val = s.sl_val } :: tl'
  else s :: tl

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

(** val sweep2_map :
    (slice -> slice -> slice) -> offsetmap -> offsetmap -> offsetmap **)

let rec sweep2_map f = function
| [] -> (fun _ -> [])
| s1 :: tl1 ->
  let rec go2 s1_cur = function
  | [] -> []
  | s2 :: tl2 ->
    if Zarith_shim.z_ltb s1_cur.sl_hi s2.sl_hi
    then let s2_head = slice_restrict s2 s2.sl_lo s1_cur.sl_hi in
         let s2_tail =
           slice_restrict s2
             (Zarith_shim.z_add s1_cur.sl_hi Zarith_shim.z_one) s2.sl_hi
         in
         cons_coalesce (f s1_cur s2_head) (sweep2_map f tl1 (s2_tail :: tl2))
    else if Zarith_shim.z_ltb s2.sl_hi s1_cur.sl_hi
         then let s1_head = slice_restrict s1_cur s1_cur.sl_lo s2.sl_hi in
              let s1_tail =
                slice_restrict s1_cur
                  (Zarith_shim.z_add s2.sl_hi Zarith_shim.z_one) s1_cur.sl_hi
              in
              cons_coalesce (f s1_head s2) (go2 s1_tail tl2)
         else cons_coalesce (f s1_cur s2) (sweep2_map f tl1 tl2)
  in go2 s1

(** val sweep2_ob :
    (slice -> slice -> slice or_bottom1) -> offsetmap -> offsetmap ->
    offsetmap or_bottom1 **)

let rec sweep2_ob f = function
| [] -> (fun m2 -> match m2 with
                   | [] -> Value1 []
                   | _ :: _ -> Bottom1)
| s1 :: tl1 ->
  let rec go2 s1_cur = function
  | [] -> Bottom1
  | s2 :: tl2 ->
    if Zarith_shim.z_ltb s1_cur.sl_hi s2.sl_hi
    then let s2_head = slice_restrict s2 s2.sl_lo s1_cur.sl_hi in
         let s2_tail =
           slice_restrict s2
             (Zarith_shim.z_add s1_cur.sl_hi Zarith_shim.z_one) s2.sl_hi
         in
         (match f s1_cur s2_head with
          | Bottom1 -> Bottom1
          | Value1 s' ->
            (match sweep2_ob f tl1 (s2_tail :: tl2) with
             | Bottom1 -> Bottom1
             | Value1 tl' -> Value1 (cons_coalesce s' tl')))
    else if Zarith_shim.z_ltb s2.sl_hi s1_cur.sl_hi
         then let s1_head = slice_restrict s1_cur s1_cur.sl_lo s2.sl_hi in
              let s1_tail =
                slice_restrict s1_cur
                  (Zarith_shim.z_add s2.sl_hi Zarith_shim.z_one) s1_cur.sl_hi
              in
              (match f s1_head s2 with
               | Bottom1 -> Bottom1
               | Value1 s' ->
                 (match go2 s1_tail tl2 with
                  | Bottom1 -> Bottom1
                  | Value1 tl' -> Value1 (cons_coalesce s' tl')))
         else (match f s1_cur s2 with
               | Bottom1 -> Bottom1
               | Value1 s' ->
                 (match sweep2_ob f tl1 tl2 with
                  | Bottom1 -> Bottom1
                  | Value1 tl' -> Value1 (cons_coalesce s' tl')))
  in go2 s1

(** val slice_is_included_aligned : slice -> slice -> bool **)

let slice_is_included_aligned s1 s2 =
  if vou_is_bottom s1.sl_val
  then true
  else if vou_is_isotropic s2.sl_val
       then vou_is_included s1.sl_val s2.sl_val
       else if vou_is_isotropic s1.sl_val
            then vou_is_included s1.sl_val s2.sl_val
            else if (&&) (Zarith_shim.z_eqb s1.sl_modu s2.sl_modu)
                      (Zarith_shim.z_eqb (abs_rem s1) (abs_rem s2))
                 then vou_is_included s1.sl_val s2.sl_val
                 else false

(** val boundary_aligned_for : slice -> Zarith_shim.z -> bool **)

let boundary_aligned_for s2 split_pt =
  (||) (vou_is_isotropic s2.sl_val)
    (Zarith_shim.z_eqb (Zarith_shim.z_fmod split_pt s2.sl_modu) (abs_rem s2))

(** val om_is_included : offsetmap -> offsetmap -> bool **)

let rec om_is_included = function
| [] -> (fun m2 -> match m2 with
                   | [] -> true
                   | _ :: _ -> false)
| s1 :: tl1 ->
  let rec go2 s1_cur = function
  | [] -> false
  | s2 :: tl2 ->
    if Zarith_shim.z_ltb s1_cur.sl_hi s2.sl_hi
    then let s2_head = slice_restrict s2 s2.sl_lo s1_cur.sl_hi in
         let s2_tail =
           slice_restrict s2
             (Zarith_shim.z_add s1_cur.sl_hi Zarith_shim.z_one) s2.sl_hi
         in
         (&&)
           ((&&)
             (boundary_aligned_for s2
               (Zarith_shim.z_add s1_cur.sl_hi Zarith_shim.z_one))
             (slice_is_included_aligned s1_cur s2_head))
           (om_is_included tl1 (s2_tail :: tl2))
    else if Zarith_shim.z_ltb s2.sl_hi s1_cur.sl_hi
         then let s1_head = slice_restrict s1_cur s1_cur.sl_lo s2.sl_hi in
              let s1_tail =
                slice_restrict s1_cur
                  (Zarith_shim.z_add s2.sl_hi Zarith_shim.z_one) s1_cur.sl_hi
              in
              (&&) (slice_is_included_aligned s1_head s2) (go2 s1_tail tl2)
         else (&&) (slice_is_included_aligned s1_cur s2)
                (om_is_included tl1 tl2)
  in go2 s1

(** val slice_join : slice -> slice -> slice **)

let slice_join s1 s2 =
  if vou_is_bottom s1.sl_val
  then s2
  else if vou_is_bottom s2.sl_val
       then s1
       else if (&&) (vou_is_isotropic s1.sl_val) (vou_is_isotropic s2.sl_val)
            then { sl_lo = s1.sl_lo; sl_hi = s1.sl_hi; sl_rem =
                   Zarith_shim.z_zero; sl_modu = Zarith_shim.z_one; sl_val =
                   (vou_join s1.sl_val s2.sl_val) }
            else if (&&) (Zarith_shim.z_eqb s1.sl_modu s2.sl_modu)
                      (Zarith_shim.z_eqb (abs_rem s1) (abs_rem s2))
                 then mk_norm_slice s1.sl_lo s1.sl_hi s1.sl_rem s1.sl_modu
                        (vou_join s1.sl_val s2.sl_val)
                 else if vou_is_isotropic s1.sl_val
                      then mk_norm_slice s1.sl_lo s1.sl_hi s2.sl_rem
                             s2.sl_modu (vou_join s1.sl_val s2.sl_val)
                      else if vou_is_isotropic s2.sl_val
                           then mk_norm_slice s1.sl_lo s1.sl_hi s1.sl_rem
                                  s1.sl_modu (vou_join s1.sl_val s2.sl_val)
                           else { sl_lo = s1.sl_lo; sl_hi = s1.sl_hi; sl_rem =
                                  Zarith_shim.z_zero; sl_modu =
                                  Zarith_shim.z_one; sl_val =
                                  (vou_join (vou_topify s1.sl_val)
                                    (vou_topify s2.sl_val)) }

(** val om_join : offsetmap -> offsetmap -> offsetmap **)

let om_join m1 m2 =
  sweep2_map slice_join m1 m2

(** val slice_widen : slice -> slice -> slice **)

let slice_widen s1 s2 =
  if vou_is_bottom s1.sl_val
  then s2
  else if vou_is_bottom s2.sl_val
       then s1
       else if (&&) (vou_is_isotropic s1.sl_val) (vou_is_isotropic s2.sl_val)
            then { sl_lo = s1.sl_lo; sl_hi = s1.sl_hi; sl_rem =
                   Zarith_shim.z_zero; sl_modu = Zarith_shim.z_one; sl_val =
                   (vou_widen s1.sl_val s2.sl_val) }
            else if (&&) (Zarith_shim.z_eqb s1.sl_modu s2.sl_modu)
                      (Zarith_shim.z_eqb (abs_rem s1) (abs_rem s2))
                 then mk_norm_slice s1.sl_lo s1.sl_hi s1.sl_rem s1.sl_modu
                        (vou_widen s1.sl_val s2.sl_val)
                 else if vou_is_isotropic s1.sl_val
                      then mk_norm_slice s1.sl_lo s1.sl_hi s2.sl_rem
                             s2.sl_modu (vou_widen s1.sl_val s2.sl_val)
                      else if vou_is_isotropic s2.sl_val
                           then mk_norm_slice s1.sl_lo s1.sl_hi s1.sl_rem
                                  s1.sl_modu (vou_widen s1.sl_val s2.sl_val)
                           else { sl_lo = s1.sl_lo; sl_hi = s1.sl_hi; sl_rem =
                                  Zarith_shim.z_zero; sl_modu =
                                  Zarith_shim.z_one; sl_val =
                                  (vou_widen (vou_topify s1.sl_val)
                                    (vou_topify s2.sl_val)) }

(** val om_widen : offsetmap -> offsetmap -> offsetmap **)

let om_widen m1 m2 =
  sweep2_map slice_widen m1 m2

(** val vou_narrow_flags : v_or_uninit -> v_or_uninit -> v_or_uninit **)

let vou_narrow_flags v1 v2 =
  { vou_flags = { v_init = ((||) v1.vou_flags.v_init v2.vou_flags.v_init);
    v_esc = ((&&) v1.vou_flags.v_esc v2.vou_flags.v_esc) }; vou_val =
    v1.vou_val }

(** val slice_full_windows : slice -> bool **)

let slice_full_windows s =
  (&&) (Zarith_shim.z_eqb s.sl_rem Zarith_shim.z_zero)
    (Zarith_shim.z_eqb
      (Zarith_shim.z_fmod
        (Zarith_shim.z_add (Zarith_shim.z_sub s.sl_hi s.sl_lo)
          Zarith_shim.z_one)
        s.sl_modu)
      Zarith_shim.z_zero)

(** val slice_narrow_reinterpret :
    bool -> slice -> slice -> slice or_bottom1 **)

let slice_narrow_reinterpret le s1 s2 =
  let v_iso = vou_narrow (vou_topify s1.sl_val) (vou_topify s2.sl_val) in
  if vou_is_bottom v_iso
  then Bottom1
  else if (&&) (vou_is_isotropic s1.sl_val) (vou_is_isotropic s2.sl_val)
       then let v = vou_narrow s1.sl_val s2.sl_val in
            if vou_is_bottom v
            then Bottom1
            else Value1 { sl_lo = s1.sl_lo; sl_hi = s1.sl_hi; sl_rem =
                   Zarith_shim.z_zero; sl_modu = Zarith_shim.z_one; sl_val =
                   v }
       else if (&&)
                 ((&&) (Zarith_shim.z_eqb s1.sl_modu s2.sl_modu)
                   (Zarith_shim.z_eqb (abs_rem s1) (abs_rem s2)))
                 (slice_full_windows s1)
            then let v =
                   vou_narrow_reinterpret le s1.sl_modu s1.sl_val s2.sl_val
                 in
                 if vou_is_bottom v
                 then Bottom1
                 else Value1
                        (mk_norm_slice s1.sl_lo s1.sl_hi s1.sl_rem s1.sl_modu
                          v)
            else if (&&) (vou_is_isotropic s1.sl_val) (slice_full_windows s2)
                 then let v =
                        vou_narrow_reinterpret le s2.sl_modu s1.sl_val
                          s2.sl_val
                      in
                      if vou_is_bottom v
                      then Bottom1
                      else Value1
                             (mk_norm_slice s1.sl_lo s1.sl_hi s2.sl_rem
                               s2.sl_modu v)
                 else if (&&) (vou_is_isotropic s2.sl_val)
                           (slice_full_windows s1)
                      then let v =
                             vou_narrow_reinterpret le s1.sl_modu s1.sl_val
                               s2.sl_val
                           in
                           if vou_is_bottom v
                           then Bottom1
                           else Value1
                                  (mk_norm_slice s1.sl_lo s1.sl_hi s1.sl_rem
                                    s1.sl_modu v)
                      else if vou_is_isotropic s1.sl_val
                           then let v1_n =
                                  vou_narrow s1.sl_val (vou_topify s2.sl_val)
                                in
                                if vou_is_bottom v1_n
                                then Bottom1
                                else (match v1_n.vou_val with
                                      | VBot ->
                                        Value1 { sl_lo = s1.sl_lo; sl_hi =
                                          s1.sl_hi; sl_rem =
                                          Zarith_shim.z_zero; sl_modu =
                                          Zarith_shim.z_one; sl_val = v1_n }
                                      | VZero ->
                                        Value1 { sl_lo = s1.sl_lo; sl_hi =
                                          s1.sl_hi; sl_rem =
                                          Zarith_shim.z_zero; sl_modu =
                                          Zarith_shim.z_one; sl_val = v1_n }
                                      | _ ->
                                        Value1
                                          (mk_norm_slice s1.sl_lo s1.sl_hi
                                            s2.sl_rem s2.sl_modu
                                            (vou_narrow_flags s2.sl_val
                                              s1.sl_val)))
                           else if vou_is_isotropic s2.sl_val
                                then let v2_n =
                                       vou_narrow (vou_topify s1.sl_val)
                                         s2.sl_val
                                     in
                                     if vou_is_bottom v2_n
                                     then Bottom1
                                     else (match v2_n.vou_val with
                                           | VBot ->
                                             Value1 { sl_lo = s1.sl_lo;
                                               sl_hi = s1.sl_hi; sl_rem =
                                               Zarith_shim.z_zero; sl_modu =
                                               Zarith_shim.z_one; sl_val =
                                               v2_n }
                                           | VZero ->
                                             Value1 { sl_lo = s1.sl_lo;
                                               sl_hi = s1.sl_hi; sl_rem =
                                               Zarith_shim.z_zero; sl_modu =
                                               Zarith_shim.z_one; sl_val =
                                               v2_n }
                                           | _ ->
                                             Value1
                                               (mk_norm_slice s1.sl_lo
                                                 s1.sl_hi s1.sl_rem s1.sl_modu
                                                 (vou_narrow_flags s1.sl_val
                                                   s2.sl_val)))
                                else let w1 =
                                       round_down_mod s1.sl_lo (abs_rem s1)
                                         s1.sl_modu
                                     in
                                     let w2 =
                                       round_down_mod s2.sl_lo (abs_rem s2)
                                         s2.sl_modu
                                     in
                                     if (&&)
                                          (Zarith_shim.z_ltb s1.sl_hi
                                            (Zarith_shim.z_add w1 s1.sl_modu))
                                          (Zarith_shim.z_ltb s2.sl_hi
                                            (Zarith_shim.z_add w2 s2.sl_modu))
                                     then let len =
                                            Zarith_shim.z_add
                                              (Zarith_shim.z_sub s1.sl_hi
                                                s1.sl_lo)
                                              Zarith_shim.z_one
                                          in
                                          let e1 =
                                            vou_extract_bits le
                                              (Zarith_shim.z_sub s1.sl_lo w1)
                                              (Zarith_shim.z_sub s1.sl_hi w1)
                                              s1.sl_modu s1.sl_val
                                          in
                                          let e2 =
                                            vou_extract_bits le
                                              (Zarith_shim.z_sub s2.sl_lo w2)
                                              (Zarith_shim.z_sub s2.sl_hi w2)
                                              s2.sl_modu s2.sl_val
                                          in
                                          let v =
                                            vou_narrow_reinterpret le len e1
                                              e2
                                          in
                                          if vou_is_bottom v
                                          then Bottom1
                                          else Value1
                                                 (mk_norm_slice s1.sl_lo
                                                   s1.sl_hi Zarith_shim.z_zero
                                                   len v)
                                     else Value1
                                            (mk_norm_slice s1.sl_lo s1.sl_hi
                                              s1.sl_rem s1.sl_modu
                                              (vou_narrow_flags s1.sl_val
                                                s2.sl_val))

(** val om_narrow_reinterpret :
    bool -> offsetmap -> offsetmap -> offsetmap or_bottom1 **)

let om_narrow_reinterpret le m1 m2 =
  sweep2_ob (slice_narrow_reinterpret le) m1 m2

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

(** val om_take_before : Zarith_shim.z -> offsetmap -> offsetmap **)

let rec om_take_before cut = function
| [] -> []
| s :: tl ->
  if Zarith_shim.z_leb cut s.sl_lo
  then []
  else if Zarith_shim.z_ltb s.sl_hi cut
       then s :: (om_take_before cut tl)
       else (slice_restrict s s.sl_lo
              (Zarith_shim.z_sub cut Zarith_shim.z_one)) :: []

(** val om_drop_through : Zarith_shim.z -> offsetmap -> offsetmap **)

let rec om_drop_through cut = function
| [] -> []
| s :: tl ->
  if Zarith_shim.z_leb s.sl_hi cut
  then om_drop_through cut tl
  else if Zarith_shim.z_ltb cut s.sl_lo
       then s :: tl
       else (slice_restrict s (Zarith_shim.z_add cut Zarith_shim.z_one)
              s.sl_hi) :: tl

(** val om_append_coalesce : offsetmap -> offsetmap -> offsetmap **)

let rec om_append_coalesce l1 l2 =
  match l1 with
  | [] -> l2
  | s :: tl -> cons_coalesce s (om_append_coalesce tl l2)

(** val slice_weak_update :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> v_or_uninit -> slice ->
    slice **)

let slice_weak_update lo rem0 modu0 v s =
  if (&&) (vou_is_isotropic s.sl_val) (vou_is_isotropic v)
  then { sl_lo = s.sl_lo; sl_hi = s.sl_hi; sl_rem = Zarith_shim.z_zero;
         sl_modu = Zarith_shim.z_one; sl_val = (vou_join s.sl_val v) }
  else if (&&)
            ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero modu0)
              (Zarith_shim.z_eqb s.sl_modu modu0))
            (Zarith_shim.z_eqb (abs_rem s)
              (Zarith_shim.z_fmod (Zarith_shim.z_add lo rem0) modu0))
       then mk_norm_slice s.sl_lo s.sl_hi s.sl_rem s.sl_modu
              (vou_join s.sl_val v)
       else { sl_lo = s.sl_lo; sl_hi = s.sl_hi; sl_rem = Zarith_shim.z_zero;
              sl_modu = Zarith_shim.z_one; sl_val =
              (vou_join (vou_topify s.sl_val) (vou_topify v)) }

(** val om_add_weak_aux :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    v_or_uninit -> offsetmap -> offsetmap **)

let rec om_add_weak_aux lo hi rem0 modu0 v = function
| [] -> []
| s :: tl ->
  let tl' = om_add_weak_aux lo hi rem0 modu0 v tl in
  if (||) (Zarith_shim.z_ltb s.sl_hi lo) (Zarith_shim.z_ltb hi s.sl_lo)
  then cons_coalesce s tl'
  else let a = Zarith_shim.z_max s.sl_lo lo in
       let b = Zarith_shim.z_min s.sl_hi hi in
       let mid = slice_weak_update lo rem0 modu0 v (slice_restrict s a b) in
       let after_mid =
         if Zarith_shim.z_ltb b s.sl_hi
         then cons_coalesce
                (slice_restrict s (Zarith_shim.z_add b Zarith_shim.z_one)
                  s.sl_hi)
                tl'
         else tl'
       in
       let with_mid = cons_coalesce mid after_mid in
       if Zarith_shim.z_ltb s.sl_lo a
       then cons_coalesce
              (slice_restrict s s.sl_lo
                (Zarith_shim.z_sub a Zarith_shim.z_one))
              with_mid
       else with_mid

(** val om_add :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> v_or_uninit -> offsetmap -> offsetmap **)

let om_add exact lo hi rem0 modu0 v m =
  let sz = om_size m in
  if (||) (Zarith_shim.z_ltb hi lo) (Zarith_shim.z_leb sz Zarith_shim.z_zero)
  then m
  else let lo_c = Zarith_shim.z_max Zarith_shim.z_zero lo in
       let hi_c =
         Zarith_shim.z_min (Zarith_shim.z_sub sz Zarith_shim.z_one) hi
       in
       if Zarith_shim.z_ltb hi_c lo_c
       then m
       else if exact
            then let rem_c =
                   if Zarith_shim.z_leb modu0 Zarith_shim.z_zero
                   then Zarith_shim.z_zero
                   else Zarith_shim.z_fmod
                          (Zarith_shim.z_sub (Zarith_shim.z_add lo rem0) lo_c)
                          modu0
                 in
                 let s_new = mk_norm_slice lo_c hi_c rem_c modu0 v in
                 om_append_coalesce (om_take_before lo_c m)
                   (cons_coalesce s_new (om_drop_through hi_c m))
            else om_add_weak_aux lo hi rem0 modu0 v m

(** val om_add_weak_set :
    Zarith_shim.z -> v_or_uninit -> Zarith_shim.z list -> offsetmap ->
    offsetmap **)

let rec om_add_weak_set size0 v l m =
  match l with
  | [] -> m
  | o :: tl ->
    om_add_weak_set size0 v tl
      (om_add false o
        (Zarith_shim.z_sub (Zarith_shim.z_add o size0) Zarith_shim.z_one)
        Zarith_shim.z_zero size0 v m)

(** val om_add_weak_interval_loop :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> v_or_uninit ->
    offsetmap -> offsetmap **)

let rec om_add_weak_interval_loop fuel cur modu0 size0 v m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> m)
    (fun fuel' ->
    om_add_weak_interval_loop fuel' (Zarith_shim.z_add cur modu0) modu0 size0
      v
      (om_add false cur
        (Zarith_shim.z_sub (Zarith_shim.z_add cur size0) Zarith_shim.z_one)
        Zarith_shim.z_zero size0 v m))
    fuel

(** val om_update :
    bool -> bool -> base_validity -> ival_in -> Zarith_shim.z -> v_or_uninit
    -> Zarith_shim.z -> offsetmap -> offsetmap or_bottom1 **)

let om_update _ exact validity offsets size0 v plevel m =
  let eff_exact = (&&) exact (negb (is_weak_validity validity)) in
  (match trim_by_validity offsets size0 validity with
   | TrInvalid -> Bottom1
   | TrSet l ->
     (match l with
      | [] -> Value1 (om_add_weak_set size0 v l m)
      | o :: l0 ->
        (match l0 with
         | [] ->
           Value1
             (om_add eff_exact o
               (Zarith_shim.z_sub (Zarith_shim.z_add o size0)
                 Zarith_shim.z_one)
               Zarith_shim.z_zero size0 v m)
         | _ :: _ -> Value1 (om_add_weak_set size0 v l m)))
   | TrInterval (lo, hi, modu0) ->
     let n_steps =
       Zarith_shim.z_add (Zarith_shim.z_fdiv (Zarith_shim.z_sub hi lo) modu0)
         Zarith_shim.z_one
     in
     let cap =
       Zarith_shim.z_min (Zarith_shim.z_max Zarith_shim.z_zero plevel)
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
         Zarith_shim.z_one)))))))))
     in
     if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero n_steps)
          (Zarith_shim.z_leb n_steps cap)
     then Value1
            (om_add_weak_interval_loop
              ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                n_steps)
              lo modu0 size0 v m)
     else if Zarith_shim.z_eqb (Zarith_shim.z_fmod modu0 size0)
               Zarith_shim.z_zero
          then Value1
                 (om_add false lo
                   (Zarith_shim.z_sub (Zarith_shim.z_add hi size0)
                     Zarith_shim.z_one)
                   Zarith_shim.z_zero size0 v m)
          else Value1
                 (om_add false lo
                   (Zarith_shim.z_sub (Zarith_shim.z_add hi size0)
                     Zarith_shim.z_one)
                   Zarith_shim.z_zero Zarith_shim.z_one (vou_topify v) m)
   | TrOverlap (lo, hi) ->
     Value1
       (om_add false lo hi Zarith_shim.z_zero Zarith_shim.z_one (vou_topify v)
         m))

(** val om_update_imprecise_everywhere :
    base_validity -> v_or_uninit -> offsetmap -> offsetmap or_bottom1 **)

let om_update_imprecise_everywhere validity v m =
  match validity with
  | VInvalid -> Bottom1
  | VEmpty -> Value1 m
  | _ ->
    (match validity_bounds validity with
     | Some p ->
       let (vmin, vmax) = p in
       Value1
       (om_add false vmin vmax Zarith_shim.z_zero Zarith_shim.z_one
         (vou_topify v) m)
     | None -> Bottom1)

(** val cc_le : bool **)

let cc_le =
  negb big_endian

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
        match iv.max0 with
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

(** val cv_top_int : cval **)

let cv_top_int =
  CVMap ((base_null, (ITop top)) :: [])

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

(** val cv_is_zero : cval -> bool **)

let cv_is_zero = function
| CVTop (_, _) -> false
| CVMap m ->
  (match m with
   | [] -> false
   | p :: l ->
     let (b, i) = p in
     (match i with
      | ISet s ->
        (match s with
         | [] -> false
         | z0 :: l0 ->
           (match l0 with
            | [] ->
              (match l with
               | [] ->
                 (&&) (Zarith_shim.z_eqb b base_null)
                   (Zarith_shim.z_eqb z0 Zarith_shim.z_zero)
               | _ :: _ -> false)
            | _ :: _ -> false))
      | _ -> false))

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
                             (add t1 (ival_to_itv_over iv2))) m2)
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
                          (add (ival_to_itv_over iv1) delta)) m1)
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
                                     (add (ival_to_itv_over iv1)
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
                                (add t1 (ival_to_itv_over iv3))) m2)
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
                                        else (match div diff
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
  cv_lift_binop_itv mul

(** val cv_div : cval -> cval -> cval **)

let cv_div =
  cv_lift_binop_itv_opt div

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

(** val add0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let add0 prec emax v1 v2 =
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
  add0 prec emax v1 (neg0 prec emax v2)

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

(** val mul0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let mul0 prec emax v1 v2 =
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

(** val div0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let div0 prec emax v1 v2 =
  combine_quadrants prec emax (div_pp prec emax) v1 v2

(** val cv_extract_f32 : cval -> fval option **)

let cv_extract_f32 = function
| CVTop (_, _) ->
  Some
    (top0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))
| CVMap m ->
  (match map_lookup base_null m with
   | Some i ->
     (match i with
      | ISet s ->
        if sorted_mem_b Zarith_shim.z_zero s
        then Some
               (singleton (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p Zarith_shim.z_one)))))))
                 (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p Zarith_shim.z_one)))))))))
        else None
      | IFloat32 fv -> Some fv
      | IFloat64 _ -> None
      | ITop iv ->
        if mem Zarith_shim.z_zero iv
        then Some
               (singleton (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p Zarith_shim.z_one)))))))
                 (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p Zarith_shim.z_one)))))))))
        else None)
   | None -> None)

(** val cv_extract_f64 : cval -> fval option **)

let cv_extract_f64 = function
| CVTop (_, _) ->
  Some
    (top0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))
| CVMap m ->
  (match map_lookup base_null m with
   | Some i ->
     (match i with
      | ISet s ->
        if sorted_mem_b Zarith_shim.z_zero s
        then Some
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
        else None
      | IFloat32 _ -> None
      | IFloat64 fv -> Some fv
      | ITop iv ->
        if mem Zarith_shim.z_zero iv
        then Some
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
        else None)
   | None -> None)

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

(** val forward_cast : Zarith_shim.z -> ctype -> ctype -> cval -> cval **)

let forward_cast sc src dst v =
  if cv_is_bottom v
  then cv_bottom
  else (match src with
        | CTInt _ ->
          (match dst with
           | CTInt ik2 -> rewrap_integer sc ik2 v
           | CTFloat p2 ->
             (match v with
              | CVTop (_, _) ->
                (match p2 with
                 | Single ->
                   cv_inject_float32
                     (top0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))))
                 | Double ->
                   cv_inject_float64
                     (top0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))))))))
              | CVMap m ->
                (match map_lookup base_null m with
                 | Some iv -> cv_inject_ival (iv_cast_int_to_float p2 iv)
                 | None -> cv_bottom))
           | CTPtr _ -> v)
        | CTFloat p ->
          (match p with
           | Single ->
             (match dst with
              | CTInt ik2 ->
                (match v with
                 | CVTop (_, _) -> cv_top_int
                 | CVMap m ->
                   (match map_lookup base_null m with
                    | Some iv ->
                      cv_inject_ival
                        (iv_cast_float_to_int sc ik2.ik_signed ik2.ik_size iv)
                    | None -> cv_bottom))
              | CTFloat p0 ->
                (match p0 with
                 | Single ->
                   (match cv_extract_f32 v with
                    | Some fv -> cv_inject_float32 fv
                    | None -> cv_bottom)
                 | Double ->
                   (match cv_extract_f32 v with
                    | Some fv -> cv_inject_float64 (forward_cast_s2d fv)
                    | None -> cv_bottom))
              | CTPtr _ -> cv_top)
           | Double ->
             (match dst with
              | CTInt ik2 ->
                (match v with
                 | CVTop (_, _) -> cv_top_int
                 | CVMap m ->
                   (match map_lookup base_null m with
                    | Some iv ->
                      cv_inject_ival
                        (iv_cast_float_to_int sc ik2.ik_signed ik2.ik_size iv)
                    | None -> cv_bottom))
              | CTFloat p0 ->
                (match p0 with
                 | Single ->
                   (match cv_extract_f64 v with
                    | Some fv -> cv_inject_float32 (forward_cast_d2s fv)
                    | None -> cv_bottom)
                 | Double ->
                   (match cv_extract_f64 v with
                    | Some fv -> cv_inject_float64 fv
                    | None -> cv_bottom))
              | CTPtr _ -> cv_top))
        | CTPtr _ ->
          (match dst with
           | CTInt ik2 -> rewrap_integer sc ik2 v
           | CTFloat p2 ->
             (match v with
              | CVTop (_, _) ->
                (match p2 with
                 | Single ->
                   cv_inject_float32
                     (top0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))))
                 | Double ->
                   cv_inject_float64
                     (top0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))))))))
              | CVMap m ->
                (match map_lookup base_null m with
                 | Some iv -> cv_inject_ival (iv_cast_int_to_float p2 iv)
                 | None -> cv_bottom))
           | CTPtr _ -> v))

(** val sc_default : Zarith_shim.z **)

let sc_default =
  default_small_cardinal

(** val api_iv_inject_range :
    Zarith_shim.z option -> Zarith_shim.z option -> ival **)

let api_iv_inject_range mn mx =
  iv_inject_range sc_default mn mx

(** val api_cv_inject_ival : ival -> cval **)

let api_cv_inject_ival =
  cv_inject_ival

(** val v_scalar_of_cval : cval -> v_scalar **)

let v_scalar_of_cval cv =
  if cv_is_bottom cv
  then VBot
  else if cv_is_zero cv
       then VZero
       else (match cv with
             | CVTop (_, _) -> VTop
             | CVMap m ->
               (match m with
                | [] -> VTop
                | p :: l ->
                  let (b, iv) = p in
                  (match l with
                   | [] ->
                     if (&&) (Zarith_shim.z_eqb b base_null)
                          (ival_is_int_only_b iv)
                     then let t0 = ival_to_itv_over iv in
                          mk_v_int t0.min t0.max0 t0.rem t0.modu
                     else VTop
                   | _ :: _ -> VTop)))

(** val vou_of_cval : cval -> v_or_uninit **)

let vou_of_cval cv =
  { vou_flags = { v_init = true; v_esc = false }; vou_val =
    (v_scalar_of_cval cv) }

(** val cval_of_v_scalar : v_scalar -> cval **)

let cval_of_v_scalar = function
| VBot -> cv_bottom
| VZero -> cv_singleton_zero
| VInt (lo, hi, rem0, modu0) ->
  CVMap ((base_null, (ITop { min = lo; max0 = hi; rem = rem0; modu =
    modu0 })) :: [])
| VTop -> cv_top

(** val cval_of_vou : v_or_uninit -> cval **)

let cval_of_vou v =
  cval_of_v_scalar v.vou_val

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

(** val am_remove :
    Zarith_shim.z -> (Zarith_shim.z * 'a1) list -> (Zarith_shim.z * 'a1) list **)

let rec am_remove k = function
| [] -> []
| p :: r ->
  let (k', v) = p in
  if Zarith_shim.z_eqb k k' then r else (k', v) :: (am_remove k r)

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

(** val bi_is_static : base_info -> bool **)

let bi_is_static bi =
  match bi.bi_kind with
  | BKAllocated -> false
  | _ -> (match bi.bi_validity with
          | VInvalid -> false
          | _ -> true)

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

(** val model_plevel : Zarith_shim.z **)

let model_plevel =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))

(** val vou_make_initialized : v_or_uninit -> v_or_uninit **)

let vou_make_initialized v =
  { vou_flags = { v_init = true; v_esc = false }; vou_val = v.vou_val }

(** val ival_top : ival_in **)

let ival_top =
  IRange (None, None, Zarith_shim.z_zero, Zarith_shim.z_one)

(** val vou_join_list : v_or_uninit list -> v_or_uninit **)

let vou_join_list l =
  fold_right vou_join vou_bottom l

(** val mm_combine :
    model_env -> (offsetmap -> offsetmap -> offsetmap) ->
    (base_id0 * offsetmap) list -> (base_id0 * offsetmap) list ->
    (base_id0 * offsetmap) list **)

let mm_combine env f m1 m2 =
  am_merge (fun _ o1 o2 -> Some (f o1 o2)) (fun b o1 ->
    match default_offsetmap (env b) with
    | Bottom1 -> Some o1
    | Value1 d -> Some (f o1 d)) (fun b o2 ->
    match default_offsetmap (env b) with
    | Bottom1 -> Some o2
    | Value1 d -> Some (f d o2)) m1 m2

(** val m_join : model_env -> model -> model -> model **)

let m_join env st1 st2 =
  match st1 with
  | MBottom -> st2
  | MTop -> (match st2 with
             | MBottom -> st1
             | _ -> MTop)
  | MMap m1 ->
    (match st2 with
     | MBottom -> st1
     | MTop -> MTop
     | MMap m2 -> MMap (mm_combine env om_join m1 m2))

(** val m_widen : model_env -> model -> model -> model **)

let m_widen env st1 st2 =
  match st1 with
  | MBottom -> st2
  | MTop -> (match st2 with
             | MBottom -> st1
             | _ -> MTop)
  | MMap m1 ->
    (match st2 with
     | MBottom -> st1
     | MTop -> MTop
     | MMap m2 -> MMap (mm_combine env om_widen m1 m2))

(** val incl_left : model_env -> base_id0 -> offsetmap -> bool **)

let incl_left env b o1 =
  match default_offsetmap (env b) with
  | Bottom1 -> false
  | Value1 d -> om_is_included o1 d

(** val incl_right : model_env -> base_id0 -> offsetmap -> bool **)

let incl_right env b o2 =
  match default_offsetmap (env b) with
  | Bottom1 -> false
  | Value1 d -> om_is_included d o2

(** val m_is_included : model_env -> model -> model -> bool **)

let m_is_included env st1 st2 =
  match st1 with
  | MBottom -> true
  | MTop -> (match st2 with
             | MTop -> true
             | _ -> false)
  | MMap m1 ->
    (match st2 with
     | MBottom -> false
     | MTop -> true
     | MMap m2 ->
       am_forall2 (fun _ -> om_is_included) (incl_left env) (incl_right env)
         m1 m2)

(** val narrow_pass :
    model_env -> bool -> (base_id0 * offsetmap) list -> (base_id0 * offsetmap)
    list -> (base_id0 * offsetmap or_bottom1) list **)

let narrow_pass env le m1 m2 =
  am_merge (fun _ o1 o2 -> Some (om_narrow_reinterpret le o1 o2)) (fun b o1 ->
    Some
    (match default_offsetmap (env b) with
     | Bottom1 -> Value1 o1
     | Value1 d -> om_narrow_reinterpret le o1 d))
    (fun b o2 -> Some
    (match default_offsetmap (env b) with
     | Bottom1 -> Value1 o2
     | Value1 d -> om_narrow_reinterpret le d o2))
    m1 m2

(** val narrow_collapses :
    model_env -> (base_id0 * offsetmap or_bottom1) list -> bool **)

let narrow_collapses env r =
  existsb (fun kv ->
    match snd kv with
    | Bottom1 -> bi_is_static (env (fst kv))
    | Value1 _ -> false) r

(** val narrow_values :
    (base_id0 * offsetmap or_bottom1) list -> (base_id0 * offsetmap) list **)

let narrow_values r =
  am_filter_map (fun _ x ->
    match x with
    | Bottom1 -> None
    | Value1 om -> Some om) r

(** val m_narrow : model_env -> bool -> model -> model -> model **)

let m_narrow env le st1 st2 =
  match st1 with
  | MBottom -> MBottom
  | MTop -> (match st2 with
             | MBottom -> MBottom
             | _ -> st2)
  | MMap m1 ->
    (match st2 with
     | MBottom -> MBottom
     | MTop -> st1
     | MMap m2 ->
       let r = narrow_pass env le m1 m2 in
       if narrow_collapses env r then MBottom else MMap (narrow_values r))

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

(** val single_key : (Zarith_shim.z * 'a1) list -> bool **)

let single_key = function
| [] -> false
| _ :: l0 -> (match l0 with
              | [] -> true
              | _ :: _ -> false)

(** val mm_update_keys :
    model_env -> (base_id0 * offsetmap) list -> (base_id0 * 'a1) list ->
    (base_id0 -> 'a1 -> offsetmap -> offsetmap or_bottom1) ->
    (base_id0 * offsetmap) list **)

let mm_update_keys env m keys upd =
  am_merge (fun b om a -> Some
    (match upd b a om with
     | Bottom1 -> om
     | Value1 om' -> om'))
    (fun _ om -> Some om) (fun b a ->
    match default_offsetmap (env b) with
    | Bottom1 -> None
    | Value1 d ->
      (match upd b a d with
       | Bottom1 -> None
       | Value1 om' -> Some om'))
    m keys

(** val write_nb :
    model_env -> (base_id0 * offsetmap) list -> (base_id0 * 'a1) list ->
    (base_id0 -> 'a1 -> offsetmap -> offsetmap or_bottom1) -> bool **)

let write_nb env m keys upd =
  existsb (fun kv ->
    match find_or_default env (fst kv) m with
    | Bottom1 -> false
    | Value1 om ->
      (match upd (fst kv) (snd kv) om with
       | Bottom1 -> false
       | Value1 _ -> true))
    keys

(** val mm_write :
    model_env -> (base_id0 * offsetmap) list -> (base_id0 * 'a1) list ->
    (base_id0 -> 'a1 -> offsetmap -> offsetmap or_bottom1) -> model **)

let mm_write env m keys upd =
  if write_nb env m keys upd
  then MMap (mm_update_keys env m keys upd)
  else MBottom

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

(** val upd_value :
    model_env -> bool -> bool -> v_or_uninit -> Zarith_shim.z -> base_id0 ->
    ival_in -> offsetmap -> offsetmap or_bottom1 **)

let upd_value env le exact v n0 b iv om =
  om_update le exact (env_validity env b) iv n0 v model_plevel om

(** val upd_imprecise :
    model_env -> v_or_uninit -> base_id0 -> ival_in -> offsetmap -> offsetmap
    or_bottom1 **)

let upd_imprecise env v b _ om =
  om_update_imprecise_everywhere (env_validity env b) v om

(** val m_add_indeterminate_binding :
    model_env -> bool -> bool -> model -> location -> v_or_uninit -> model **)

let m_add_indeterminate_binding env le exact st loc v =
  if vou_is_bottom v
  then MBottom
  else (match st with
        | MMap m ->
          if addr_top_all loc.loc_addr
          then MTop
          else let keys = loc_keys loc.loc_addr in
               (match loc.loc_size with
                | SValue n0 ->
                  if Zarith_shim.z_leb n0 Zarith_shim.z_zero
                  then st
                  else mm_write env m keys
                         (upd_value env le ((&&) exact (single_key keys)) v
                           n0)
                | STop -> mm_write env m keys (upd_imprecise env v))
        | x -> x)

(** val m_add_binding :
    model_env -> bool -> bool -> model -> location -> v_or_uninit -> model **)

let m_add_binding env le exact st loc v =
  m_add_indeterminate_binding env le exact st loc (vou_make_initialized v)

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

(** val add1 : fprec -> fval -> fval -> fval **)

let add1 p v1 v2 =
  add0 (prec_of p) (emax_of p) v1 v2

(** val sub2 : fprec -> fval -> fval -> fval **)

let sub2 p v1 v2 =
  sub1 (prec_of p) (emax_of p) v1 v2

(** val mul1 : fprec -> fval -> fval -> fval **)

let mul1 p v1 v2 =
  mul0 (prec_of p) (emax_of p) v1 v2

(** val div1 : fprec -> fval -> fval -> fval **)

let div1 p v1 v2 =
  div0 (prec_of p) (emax_of p) v1 v2

(** val forward_comp1 : relation0 -> fval -> fval -> truth0 **)

let forward_comp1 op v1 v2 =
  forward_comp0 default_prec default_emax op v1 v2

(** val forward_cast0 : fprec -> fprec -> fval -> fval **)

let forward_cast0 src dst v =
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

(** val cv_extract_f0 : cval -> fval option **)

let cv_extract_f0 = function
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

(** val cv_extract_f1 : cval -> fval option **)

let cv_extract_f1 = function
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
  else (match cv_extract_f0 v1 with
        | Some fv1 ->
          (match cv_extract_f0 v2 with
           | Some fv2 -> CVMap ((base_null, (IFloat64 (f fv1 fv2))) :: [])
           | None -> cv_top)
        | None -> cv_top)

(** val cv_lift_binop_f32 : (fval -> fval -> fval) -> cval -> cval -> cval **)

let cv_lift_binop_f32 f v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match cv_extract_f1 v1 with
        | Some fv1 ->
          (match cv_extract_f1 v2 with
           | Some fv2 -> CVMap ((base_null, (IFloat32 (f fv1 fv2))) :: [])
           | None -> cv_top)
        | None -> cv_top)

(** val cv_add_f64 : cval -> cval -> cval **)

let cv_add_f64 =
  cv_lift_binop_f64 (add1 Double)

(** val cv_sub_f64 : cval -> cval -> cval **)

let cv_sub_f64 =
  cv_lift_binop_f64 (sub2 Double)

(** val cv_mul_f64 : cval -> cval -> cval **)

let cv_mul_f64 =
  cv_lift_binop_f64 (mul1 Double)

(** val cv_div_f64 : cval -> cval -> cval **)

let cv_div_f64 =
  cv_lift_binop_f64 (div1 Double)

(** val cv_add_f32 : cval -> cval -> cval **)

let cv_add_f32 =
  cv_lift_binop_f32 (add1 Single)

(** val cv_sub_f32 : cval -> cval -> cval **)

let cv_sub_f32 =
  cv_lift_binop_f32 (sub2 Single)

(** val cv_mul_f32 : cval -> cval -> cval **)

let cv_mul_f32 =
  cv_lift_binop_f32 (mul1 Single)

(** val cv_div_f32 : cval -> cval -> cval **)

let cv_div_f32 =
  cv_lift_binop_f32 (div1 Single)

(** val cv_forward_comp_f64 : crel -> cval -> cval -> ctruth **)

let cv_forward_comp_f64 op v1 v2 =
  match cv_extract_f0 v1 with
  | Some fv1 ->
    (match cv_extract_f0 v2 with
     | Some fv2 -> ctruth_of_fval (forward_comp1 (crel_to_fval op) fv1 fv2)
     | None -> CTUnknown)
  | None -> CTUnknown

(** val cv_forward_comp_f32 : crel -> cval -> cval -> ctruth **)

let cv_forward_comp_f32 op v1 v2 =
  match cv_extract_f1 v1 with
  | Some fv1 ->
    (match cv_extract_f1 v2 with
     | Some fv2 ->
       ctruth_of_fval
         (forward_comp0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) (crel_to_fval op) fv1 fv2)
     | None -> CTUnknown)
  | None -> CTUnknown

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

(** val as_find : Zarith_shim.z -> alarmset -> alarm_status **)

let as_find key a =
  match am_find key (as_get a) with
  | Some s -> s
  | None -> as_default a

type tval = { tv_signed : bool; tv_val : cval }

type temp_map = (Zarith_shim.z * tval) list

type abs_state =
| ASBottom
| ASState of temp_map * model * alarmset

(** val as_alarms : abs_state -> alarmset **)

let as_alarms = function
| ASBottom -> ASJust []
| ASState (_, _, al) -> al

(** val abs_top : abs_state **)

let abs_top =
  ASState ([], MTop, (ASAllBut []))

type abs_out = { ao_normal : abs_state; ao_break : abs_state;
                 ao_continue : abs_state; ao_return : abs_state;
                 ao_alarms : alarmset }

type actx = { ax_menv : model_env; ax_vars : (Zarith_shim.z * base_id0) list;
              ax_cenv : composite_env }

(** val engine_sc : Zarith_shim.z **)

let engine_sc =
  sc_default

(** val sg_of_type : type0 -> bool **)

let sg_of_type = function
| Tint0 (_, s, _) -> (match s with
                      | Signed -> true
                      | Unsigned -> false)
| Tlong0 (s, _) -> (match s with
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

(** val ts_status_eqb : alarm_status -> alarm_status -> bool **)

let ts_status_eqb a b =
  match a with
  | STTrue -> (match b with
               | STTrue -> true
               | _ -> false)
  | STFalse -> (match b with
                | STFalse -> true
                | _ -> false)
  | STUnknown -> (match b with
                  | STUnknown -> true
                  | _ -> false)

(** val ts_status_join : alarm_status -> alarm_status -> alarm_status **)

let ts_status_join a b =
  if ts_status_eqb a b then a else STUnknown

(** val ts_status_incl : alarm_status -> alarm_status -> bool **)

let ts_status_incl a b = match b with
| STUnknown -> true
| _ -> ts_status_eqb a b

(** val ts_as_mk :
    alarm_status -> (Zarith_shim.z * alarm_status) list -> alarmset **)

let ts_as_mk d m =
  match d with
  | STTrue -> ASJust m
  | _ -> ASAllBut m

(** val ts_norm : alarm_status -> alarm_status -> alarm_status option **)

let ts_norm d s =
  if ts_status_eqb s d then None else Some s

(** val ts_as_join : alarmset -> alarmset -> alarmset **)

let ts_as_join a1 a2 =
  let d1 = as_default a1 in
  let d2 = as_default a2 in
  let d = ts_status_join d1 d2 in
  ts_as_mk d
    (am_merge (fun _ s1 s2 -> ts_norm d (ts_status_join s1 s2)) (fun _ s1 ->
      ts_norm d (ts_status_join s1 d2)) (fun _ s2 ->
      ts_norm d (ts_status_join d1 s2)) (as_get a1) (as_get a2))

(** val ts_as_is_included : alarmset -> alarmset -> bool **)

let ts_as_is_included a1 a2 =
  (&&) (ts_status_incl (as_default a1) (as_default a2))
    (am_forall2 (fun _ -> ts_status_incl) (fun _ s1 ->
      ts_status_incl s1 (as_default a2)) (fun _ s2 ->
      ts_status_incl (as_default a1) s2) (as_get a1) (as_get a2))

(** val ts_sorted_b : Zarith_shim.z list -> bool **)

let rec ts_sorted_b = function
| [] -> true
| x :: r ->
  (match r with
   | [] -> true
   | y :: _ -> (&&) (Zarith_shim.z_ltb x y) (ts_sorted_b r))

(** val ts_wf_alarmset_b : alarmset -> bool **)

let ts_wf_alarmset_b a =
  (&&) (ts_sorted_b (map fst (as_get a)))
    (forallb (fun kv -> negb (ts_status_eqb (snd kv) (as_default a)))
      (as_get a))

(** val tv_combine :
    (cval -> cval -> cval) -> Zarith_shim.z -> tval -> tval -> tval option **)

let tv_combine f _ t1 t2 =
  if eqb t1.tv_signed t2.tv_signed
  then Some { tv_signed = t1.tv_signed; tv_val = (f t1.tv_val t2.tv_val) }
  else None

(** val tm_combine :
    (cval -> cval -> cval) -> temp_map -> temp_map -> temp_map **)

let tm_combine f tm1 tm2 =
  am_merge (tv_combine f) (fun _ _ -> None) (fun _ _ -> None) tm1 tm2

(** val tv_narrow : Zarith_shim.z -> tval -> tval -> tval option **)

let tv_narrow _ t1 t2 =
  if eqb t1.tv_signed t2.tv_signed
  then Some { tv_signed = t1.tv_signed; tv_val =
         (cv_narrow t1.tv_val t2.tv_val) }
  else Some t1

(** val tm_narrow : temp_map -> temp_map -> temp_map **)

let tm_narrow tm1 tm2 =
  am_merge tv_narrow (fun _ t0 -> Some t0) (fun _ t0 -> Some t0) tm1 tm2

(** val tm_is_included : temp_map -> temp_map -> bool **)

let tm_is_included tm1 tm2 =
  am_forall2 (fun _ t1 t2 ->
    (&&) (eqb t1.tv_signed t2.tv_signed) (cv_is_included t1.tv_val t2.tv_val))
    (fun _ _ -> true) (fun _ _ -> false) tm1 tm2

(** val ts_m_narrow : model_env -> model -> model -> model **)

let ts_m_narrow env m1 m2 =
  match (env Zarith_shim.z_zero).bi_validity with
  | VInvalid -> m_narrow env cc_le m1 m2
  | _ -> m1

(** val st_add_alarms : alarmset -> abs_state -> abs_state **)

let st_add_alarms al = function
| ASBottom -> ASBottom
| ASState (tm, mem0, a) -> ASState (tm, mem0, (ts_as_join a al))

(** val st_join : actx -> abs_state -> abs_state -> abs_state **)

let st_join ax a b =
  match a with
  | ASBottom -> b
  | ASState (t1, m1, a1) ->
    (match b with
     | ASBottom -> a
     | ASState (t2, m2, a2) ->
       ASState ((tm_combine (cv_join engine_sc) t1 t2),
         (m_join ax.ax_menv m1 m2), (ts_as_join a1 a2)))

(** val st_widen :
    actx -> Zarith_shim.z list -> abs_state -> abs_state -> abs_state **)

let st_widen ax hints a b =
  match a with
  | ASBottom -> b
  | ASState (t1, m1, a1) ->
    (match b with
     | ASBottom -> a
     | ASState (t2, m2, a2) ->
       ASState ((tm_combine (cv_widen engine_sc hints) t1 t2),
         (m_widen ax.ax_menv m1 m2), (ts_as_join a1 a2)))

(** val st_narrow : actx -> abs_state -> abs_state -> abs_state **)

let st_narrow ax a b =
  match a with
  | ASBottom -> ASBottom
  | ASState (t1, m1, a1) ->
    (match b with
     | ASBottom -> ASBottom
     | ASState (t2, m2, _) ->
       ASState ((tm_narrow t1 t2), (ts_m_narrow ax.ax_menv m1 m2), a1))

(** val st_is_included : actx -> abs_state -> abs_state -> bool **)

let st_is_included ax a b =
  match a with
  | ASBottom -> true
  | ASState (t1, m1, a1) ->
    (match b with
     | ASBottom -> false
     | ASState (t2, m2, a2) ->
       (&&) ((&&) (tm_is_included t1 t2) (m_is_included ax.ax_menv m1 m2))
         (ts_as_is_included a1 a2))

(** val out_bottom : abs_out **)

let out_bottom =
  { ao_normal = ASBottom; ao_break = ASBottom; ao_continue = ASBottom;
    ao_return = ASBottom; ao_alarms = (ASJust []) }

(** val out_normal : abs_state -> alarmset -> abs_out **)

let out_normal st al =
  { ao_normal = st; ao_break = ASBottom; ao_continue = ASBottom; ao_return =
    ASBottom; ao_alarms = al }

(** val ts_surely_init : Zarith_shim.z -> alarmset -> bool **)

let ts_surely_init site al =
  ts_status_eqb (as_find (alarm_key AKInitialization site) al) STTrue

(** val ts_bind_temp : bool -> ident -> tval -> temp_map -> temp_map **)

let ts_bind_temp defined id tv tm =
  if defined then am_add id tv tm else am_remove id tm

(** val ts_set :
    eval_ops -> actx -> Zarith_shim.z -> ident -> expr -> abs_state -> abs_out **)

let ts_set ops ax site id a st = match st with
| ASBottom -> out_bottom
| ASState (tm, mem0, al) ->
  let r = ops.ev_expr ax site a st in
  out_normal (ASState
    ((ts_bind_temp (ts_surely_init site (snd r)) id { tv_signed =
       (sg_of_type (typeof a)); tv_val = (fst r) } tm),
    mem0, (ts_as_join al (snd r)))) (snd r)

(** val ts_field_full : composite_env -> expr -> ident -> bool **)

let ts_field_full ce a f =
  match typeof a with
  | Tstruct (id, _) ->
    (match PTree.get id ce with
     | Some co ->
       (match field_offset ce f co.co_members with
        | OK p ->
          let (_, b) = p in
          (match b with
           | Full -> true
           | Bits (_, _, _, _) -> false)
        | Error _ -> false)
     | None -> false)
  | Tunion (id, _) ->
    (match PTree.get id ce with
     | Some co ->
       (match union_field_offset ce f co.co_members with
        | OK p ->
          let (_, b) = p in
          (match b with
           | Full -> true
           | Bits (_, _, _, _) -> false)
        | Error _ -> false)
     | None -> false)
  | _ -> false

(** val ts_lvalue_full : composite_env -> expr -> bool **)

let ts_lvalue_full ce = function
| Evar (_, _) -> true
| Ederef (_, _) -> true
| Efield (a', f, _) -> ts_field_full ce a' f
| _ -> false

(** val ts_unsigned_view : Zarith_shim.z -> bool -> cval -> cval **)

let ts_unsigned_view bits sg cv =
  if sg
  then forward_cast engine_sc (CTInt { ik_size = bits; ik_signed = true })
         (CTInt { ik_size = bits; ik_signed = false }) cv
  else cv

(** val ts_int_only : cval -> bool **)

let ts_int_only = function
| CVTop (_, _) -> false
| CVMap m ->
  (match m with
   | [] -> false
   | p :: l ->
     let (k, _) = p in
     (match l with
      | [] -> Zarith_shim.z_eqb k Zarith_shim.z_zero
      | _ :: _ -> false))

(** val ts_chunk_bits : type0 -> Zarith_shim.z option **)

let ts_chunk_bits = function
| Tint0 (i, _, _) ->
  (match i with
   | I16 ->
     Some (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p Zarith_shim.z_one))))
   | I32 ->
     Some (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))
   | _ ->
     Some (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one))))
| Tlong0 (_, _) ->
  Some (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))
| _ -> None

(** val ts_loc_size_is : location -> Zarith_shim.z -> bool **)

let ts_loc_size_is loc n0 =
  match loc.loc_size with
  | SValue k -> Zarith_shim.z_eqb k n0
  | STop -> false

(** val ts_store_val : type0 -> cval -> v_or_uninit option **)

let ts_store_val ty cv =
  match ty with
  | Tint0 (_, _, _) ->
    Some
      (vou_of_cval
        (ts_unsigned_view (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          Zarith_shim.z_one))))) (sg_of_type ty) cv))
  | Tlong0 (_, _) ->
    if ts_int_only cv
    then Some
           (vou_of_cval
             (ts_unsigned_view (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p Zarith_shim.z_one)))))) (sg_of_type ty) cv))
    else None
  | _ -> None

(** val ts_store : actx -> expr -> location -> cval -> model -> model **)

let ts_store ax a1 loc cv mem0 = match mem0 with
| MMap _ ->
  if ts_lvalue_full ax.ax_cenv a1
  then (match ts_chunk_bits (typeof a1) with
        | Some n0 ->
          (match ts_store_val (typeof a1) cv with
           | Some v ->
             if ts_loc_size_is loc n0
             then m_add_binding ax.ax_menv cc_le true mem0 loc v
             else MTop
           | None -> MTop)
        | None -> MTop)
  else MTop
| x -> x

(** val ts_write_status :
    actx -> expr -> location -> model -> alarm_status **)

let ts_write_status ax a1 loc = function
| MTop -> STUnknown
| _ ->
  if ts_lvalue_full ax.ax_cenv a1
  then (match access_mode (typeof a1) with
        | By_value chunk ->
          if (&&)
               (ts_loc_size_is loc
                 (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p Zarith_shim.z_one))) (size_chunk chunk)))
               (loc_is_valid ax.ax_menv AKWrite loc)
          then STTrue
          else STUnknown
        | _ -> STUnknown)
  else STUnknown

(** val ts_alarm1 : Zarith_shim.z -> alarm_status -> alarmset **)

let ts_alarm1 key s = match s with
| STTrue -> ASJust []
| _ -> ASJust ((key, s) :: [])

(** val ts_assign :
    eval_ops -> actx -> Zarith_shim.z -> expr -> expr -> abs_state -> abs_out **)

let ts_assign ops ax site a1 a2 st = match st with
| ASBottom -> out_bottom
| ASState (tm, mem0, al) ->
  let rl = ops.ev_lvalue ax site a1 st in
  let rv = ops.ev_expr ax site a2 st in
  let rc = ops.ev_cast ax site (typeof a2) (typeof a1) (fst rv) in
  let alw =
    ts_alarm1 (alarm_key AKMemoryAccess site)
      (ts_write_status ax a1 (fst rl) mem0)
  in
  let als =
    ts_as_join (snd rl) (ts_as_join (snd rv) (ts_as_join (snd rc) alw))
  in
  out_normal (ASState (tm, (ts_store ax a1 (fst rl) (fst rc) mem0),
    (ts_as_join al als))) als

(** val ts_return :
    eval_ops -> actx -> Zarith_shim.z -> expr -> abs_state -> abs_out **)

let ts_return ops ax site a st = match st with
| ASBottom -> out_bottom
| ASState (_, _, _) ->
  let al = snd (ops.ev_expr ax site a st) in
  { ao_normal = ASBottom; ao_break = ASBottom; ao_continue = ASBottom;
  ao_return = (st_add_alarms al st); ao_alarms = al }

(** val ts_wf_ival_in_b : ival_in -> bool **)

let ts_wf_ival_in_b = function
| IBot -> true
| IRange (lo, hi, rem0, modu0) ->
  (&&)
    ((&&)
      ((&&)
        ((&&)
          ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero modu0)
            (Zarith_shim.z_leb Zarith_shim.z_zero rem0))
          (Zarith_shim.z_ltb rem0 modu0))
        (match lo with
         | Some a -> Zarith_shim.z_eqb (Zarith_shim.z_fmod a modu0) rem0
         | None -> true))
      (match hi with
       | Some b -> Zarith_shim.z_eqb (Zarith_shim.z_fmod b modu0) rem0
       | None -> true))
    (match lo with
     | Some a ->
       (match hi with
        | Some b -> Zarith_shim.z_leb a b
        | None -> true)
     | None -> true)

(** val ts_wf_fval_b : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let ts_wf_fval_b prec emax = function
| FNaN -> true
| FItv (lo, hi, _) ->
  (&&)
    ((&&) (negb ((fun _ _ -> Float_shim.f_is_nan) prec emax lo))
      (negb ((fun _ _ -> Float_shim.f_is_nan) prec emax hi)))
    (flt_leb prec emax lo hi)

(** val ts_wf_ival_b : ival -> bool **)

let ts_wf_ival_b = function
| ISet s ->
  (&&) (ts_sorted_b s)
    (Zarith_shim.z_leb
      ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
        (length s))
      engine_sc)
| IFloat32 fv ->
  ts_wf_fval_b (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv
| IFloat64 fv ->
  ts_wf_fval_b (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv
| ITop t0 -> ts_wf_ival_in_b (IRange (t0.min, t0.max0, t0.rem, t0.modu))

(** val ts_ival_non_bottom_b : ival -> bool **)

let ts_ival_non_bottom_b = function
| ISet s -> (match s with
             | [] -> false
             | _ :: _ -> true)
| _ -> true

(** val ts_ival_int_only_b : ival -> bool **)

let ts_ival_int_only_b = function
| ISet _ -> true
| ITop _ -> true
| _ -> false

(** val ts_wf_entry_b : (Zarith_shim.z * ival) -> bool **)

let ts_wf_entry_b kv =
  (&&)
    ((&&)
      ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero (fst kv))
        (ts_wf_ival_b (snd kv)))
      (ts_ival_non_bottom_b (snd kv)))
    (if Zarith_shim.z_ltb Zarith_shim.z_zero (fst kv)
     then ts_ival_int_only_b (snd kv)
     else true)

(** val ts_wf_cval_b : cval -> bool **)

let ts_wf_cval_b = function
| CVTop (bs, _) ->
  (match bs with
   | BSTop -> true
   | BSFin l ->
     (&&) (ts_sorted_b l) (forallb (Zarith_shim.z_ltb Zarith_shim.z_zero) l))
| CVMap m -> (&&) (ts_sorted_b (map fst m)) (forallb ts_wf_entry_b m)

(** val ts_wf_addr_b : addr_bits -> bool **)

let ts_wf_addr_b = function
| ABTop (bs, _) ->
  (match bs with
   | BSTop -> true
   | BSFin l ->
     (&&) (ts_sorted_b l) (forallb (Zarith_shim.z_leb Zarith_shim.z_zero) l))
| ABMap m ->
  (&&) (ts_sorted_b (map fst m))
    (forallb (fun kv ->
      (&&)
        ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero (fst kv))
          (ts_wf_ival_in_b (snd kv)))
        (match snd kv with
         | IBot -> false
         | IRange (_, _, _, _) -> true))
      m)

(** val ts_wf_loc_b : location -> bool **)

let ts_wf_loc_b l =
  (&&) (ts_wf_addr_b l.loc_addr)
    (match l.loc_size with
     | SValue n0 -> Zarith_shim.z_leb Zarith_shim.z_zero n0
     | STop -> true)

(** val ts_wf_temps_b : temp_map -> bool **)

let ts_wf_temps_b tm =
  (&&) (ts_sorted_b (map fst tm))
    (forallb (fun kv ->
      (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero (fst kv))
        (ts_wf_cval_b (snd kv).tv_val))
      tm)

(** val ts_wf_slice_b : slice -> bool **)

let ts_wf_slice_b s =
  (&&)
    ((&&)
      ((&&)
        ((&&)
          ((&&) (Zarith_shim.z_leb s.sl_lo s.sl_hi)
            (Zarith_shim.z_ltb Zarith_shim.z_zero s.sl_modu))
          (Zarith_shim.z_leb Zarith_shim.z_zero s.sl_rem))
        (Zarith_shim.z_ltb s.sl_rem s.sl_modu))
      (match s.sl_val.vou_val with
       | VInt (lo, hi, rem0, modu0) ->
         ts_wf_ival_in_b (IRange (lo, hi, rem0, modu0))
       | _ -> true))
    (if vou_is_isotropic s.sl_val
     then (&&) (Zarith_shim.z_eqb s.sl_rem Zarith_shim.z_zero)
            (Zarith_shim.z_eqb s.sl_modu Zarith_shim.z_one)
     else true)

(** val ts_wf_slices_b : Zarith_shim.z -> offsetmap -> bool **)

let rec ts_wf_slices_b start = function
| [] -> true
| s :: tl ->
  (&&)
    ((&&) ((&&) (ts_wf_slice_b s) (Zarith_shim.z_eqb s.sl_lo start))
      (match tl with
       | [] -> true
       | s2 :: _ -> negb (slices_can_coalesce s s2)))
    (ts_wf_slices_b (Zarith_shim.z_add s.sl_hi Zarith_shim.z_one) tl)

(** val ts_wf_binding_b : model_env -> (base_id0 * offsetmap) -> bool **)

let ts_wf_binding_b env kv =
  (&&)
    ((&&) (Zarith_shim.z_leb Zarith_shim.z_zero (fst kv))
      (ts_wf_slices_b Zarith_shim.z_zero (snd kv)))
    (match size_from_validity (env (fst kv)).bi_validity with
     | Bottom1 -> false
     | Value1 k -> Zarith_shim.z_eqb k (om_size (snd kv)))

(** val ts_wf_model_b : model_env -> model -> bool **)

let ts_wf_model_b env = function
| MMap m -> (&&) (ts_sorted_b (map fst m)) (forallb (ts_wf_binding_b env) m)
| _ -> true

(** val ts_wf_state_b : actx -> abs_state -> bool **)

let ts_wf_state_b ax = function
| ASBottom -> true
| ASState (tm, mem0, al) ->
  (&&) ((&&) (ts_wf_temps_b tm) (ts_wf_model_b ax.ax_menv mem0))
    (ts_wf_alarmset_b al)

(** val ts_loc_top : location **)

let ts_loc_top =
  { loc_addr = (ABTop (BSTop, Zarith_shim.z_zero)); loc_size = STop }

(** val ts_guard_cval : cval -> cval **)

let ts_guard_cval cv =
  if ts_wf_cval_b cv then cv else cv_top

(** val ts_guard_alarms : alarmset -> alarmset **)

let ts_guard_alarms al =
  if ts_wf_alarmset_b al then al else ASAllBut []

(** val ts_guard_loc : location -> location **)

let ts_guard_loc l =
  if ts_wf_loc_b l then l else ts_loc_top

(** val ts_guard_ops : eval_ops -> eval_ops **)

let ts_guard_ops ops =
  { ev_expr = (fun ax site a st ->
    let r = ops.ev_expr ax site a st in
    ((ts_guard_cval (fst r)), (ts_guard_alarms (snd r)))); ev_lvalue =
    (fun ax site a st ->
    let r = ops.ev_lvalue ax site a st in
    ((ts_guard_loc (fst r)), (ts_guard_alarms (snd r)))); ev_cast =
    (fun ax site t1 t2 cv ->
    let r = ops.ev_cast ax site t1 t2 cv in
    ((ts_guard_cval (fst r)), (ts_guard_alarms (snd r)))); ev_reduce =
    (fun ax b a st ->
    let r = ops.ev_reduce ax b a st in if ts_wf_state_b ax r then r else st) }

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

(** val as_is_empty : alarmset -> bool **)

let as_is_empty = function
| ASJust m -> (match m with
               | [] -> true
               | _ :: _ -> false)
| ASAllBut _ -> false

(** val as_only_true : alarmset -> bool **)

let as_only_true = function
| ASJust m -> (match m with
               | [] -> true
               | _ :: _ -> false)
| ASAllBut _ -> false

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

(** val as_combine : alarmset -> alarmset -> alarmset **)

let as_combine a b =
  as_merge true as_status_narrow_total a b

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
      | ITop t0 -> Some (t0.min, t0.max0)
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
  match cv_extract_f0 c with
  | Some a -> k a
  | None -> cv_top

(** val of32 : (fval -> cval) -> cval -> cval **)

let of32 k c =
  match cv_extract_f1 c with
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
     of64 (fun a -> cv_inject_float32 (forward_cast0 Double Single a)) cv
   | Cast_case_s2f ->
     of32 (fun a -> cv_inject_float64 (forward_cast0 Single Double a)) cv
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
    (match (ival_to_itv_over iv).max0 with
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
    (match (ival_to_itv_over iv).max0 with
     | Some b ->
       if (&&) (Zarith_shim.z_eqb a b)
            (Zarith_shim.z_ltb Zarith_shim.z_zero m)
       then ITop { min = (Some a); max0 = (Some a); rem =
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
              (sgb sg) sgo op (abs_cast t1 (Tint0 (I32, sg, noattr)) c1)
              (abs_cast t2 (Tint0 (I32, sg, noattr)) c2))
        | Bin_case_l sg ->
          Some
            (abs_arith (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one)))))) (sgb sg) sgo op
              (abs_cast t1 (Tlong0 (sg, noattr)) c1)
              (abs_cast t2 (Tlong0 (sg, noattr)) c2))
        | Bin_case_f ->
          fbin64 op (abs_cast t1 (Tfloat0 (F64, noattr)) c1)
            (abs_cast t2 (Tfloat0 (F64, noattr)) c2)
        | Bin_case_s ->
          fbin32 op (abs_cast t1 (Tfloat0 (F32, noattr)) c1)
            (abs_cast t2 (Tfloat0 (F32, noattr)) c2)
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
  (match cv_extract_f0 c with
   | Some a -> if fin64 a then STTrue else STUnknown
   | None ->
     (match cv_extract_f1 c with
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
            op (abs_cast t1 (Tint0 (I32, sg, noattr)) c1)
            (abs_cast t2 (Tint0 (I32, sg, noattr)) c2)
        | Bin_case_l sg ->
          arith_alarms (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one)))))) sg site op
            (abs_cast t1 (Tlong0 (sg, noattr)) c1)
            (abs_cast t2 (Tlong0 (sg, noattr)) c2)
        | Bin_case_f ->
          if is_cmp op
          then as_none
          else al1 AKIsNanOrInfinite site
                 (fin_status
                   (fbin64 op (abs_cast t1 (Tfloat0 (F64, noattr)) c1)
                     (abs_cast t2 (Tfloat0 (F64, noattr)) c2)))
        | Bin_case_s ->
          if is_cmp op
          then as_none
          else al1 AKIsNanOrInfinite site
                 (fin_status
                   (fbin32 op (abs_cast t1 (Tfloat0 (F32, noattr)) c1)
                     (abs_cast t2 (Tfloat0 (F32, noattr)) c2)))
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
    ab_add (fst kv) (IRange (t0.min, t0.max0, t0.rem, t0.modu)) acc) ab_bottom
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
                   then if rng_empty (omax mn t0.min) (omin mx t0.max0)
                        then CVMap []
                        else rng_cval (omax mn t0.min) (omin mx t0.max0)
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
| Tint0 (i, _, _) -> (match i with
                      | I32 -> true
                      | _ -> false)
| _ -> false

(** val is_long : type0 -> bool **)

let is_long = function
| Tlong0 (_, _) -> true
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
| Tfloat0 (f, _) -> (match f with
                     | F32 -> false
                     | F64 -> true)
| _ -> false

(** val is_f32 : type0 -> bool **)

let is_f32 = function
| Tfloat0 (f, _) -> (match f with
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
            red_sides ax tm mem0 al is_int32 (Tint0 (I32, s, noattr)) 
              (sgb s) (if b then c else negate_comparison c) a1 a2
          | Bin_case_l s ->
            red_sides ax tm mem0 al is_long (Tlong0 (s, noattr)) (sgb s)
              (if b then c else negate_comparison c) a1 a2
          | Bin_case_f ->
            red_sides_g ax tm mem0 al is_f64 (Tfloat0 (F64, noattr))
              (bwf64 b c) (bwf64 b (swap_comparison c)) a1 a2
          | Bin_case_s ->
            red_sides_g ax tm mem0 al is_f32 (Tfloat0 (F32, noattr))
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

(** val eng_ops : eval_ops **)

let eng_ops =
  engine_eval_ops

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
| MI8 -> Tint0 (I8, Signed, noattr)
| MU8 -> Tint0 (I8, Unsigned, noattr)
| MI16 -> Tint0 (I16, Signed, noattr)
| MU16 -> Tint0 (I16, Unsigned, noattr)
| MI32 -> Tint0 (I32, Signed, noattr)
| MU32 -> Tint0 (I32, Unsigned, noattr)
| MI64 -> Tlong0 (Signed, noattr)
| MU64 -> Tlong0 (Unsigned, noattr)
| MF32 -> Tfloat0 (F32, noattr)
| MF64 -> Tfloat0 (F64, noattr)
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
| MF32 -> Econst_int ((Int.repr n0), (Tint0 (I32, Signed, noattr)))
| MF64 -> Econst_int ((Int.repr n0), (Tint0 (I32, Signed, noattr)))
| MPtr _ -> Econst_int ((Int.repr n0), (Tint0 (I32, Signed, noattr)))
| MArray (_, _) -> Econst_int ((Int.repr n0), (Tint0 (I32, Signed, noattr)))
| MStruct _ -> Econst_int ((Int.repr n0), (Tint0 (I32, Signed, noattr)))
| _ -> Econst_int ((Int.repr n0), (mini_type_to_clight ty))

(** val mini_const_float : Zarith_shim.z -> mini_type -> expr **)

let mini_const_float bits = function
| MF32 ->
  Econst_single ((Float32.of_bits (Int.repr bits)), (Tfloat0 (F32, noattr)))
| _ ->
  Econst_float ((Float.of_bits (Int64.repr bits)), (Tfloat0 (F64, noattr)))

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

type mini_stmt =
| MSskip
| MSassign of mini_expr * mini_expr
| MSset of Zarith_shim.z * mini_expr
| MSseq of mini_stmt * mini_stmt
| MSif of mini_expr * mini_stmt * mini_stmt
| MSloop of mini_stmt * mini_stmt
| MSwhile of mini_expr * mini_stmt
| MSdowhile of mini_expr * mini_stmt
| MSfor of mini_stmt * mini_expr * mini_stmt * mini_stmt
| MSbreak
| MScontinue
| MSreturn of mini_expr option

(** val mini_stmt_to_clight : mini_stmt -> statement **)

let rec mini_stmt_to_clight = function
| MSskip -> Sskip
| MSassign (a1, a2) ->
  Sassign ((mini_expr_to_clight a1), (mini_expr_to_clight a2))
| MSset (id, a) ->
  Sset
    (((fun x -> if Zarith_shim.z_leb x Zarith_shim.z_zero then Zarith_shim.z_one else x)
       id),
    (mini_expr_to_clight a))
| MSseq (s1, s2) ->
  Ssequence ((mini_stmt_to_clight s1), (mini_stmt_to_clight s2))
| MSif (a, s1, s2) ->
  Sifthenelse ((mini_expr_to_clight a), (mini_stmt_to_clight s1),
    (mini_stmt_to_clight s2))
| MSloop (s1, s2) ->
  Sloop ((mini_stmt_to_clight s1), (mini_stmt_to_clight s2))
| MSwhile (a, s1) -> swhile (mini_expr_to_clight a) (mini_stmt_to_clight s1)
| MSdowhile (a, s1) ->
  sdowhile (mini_stmt_to_clight s1) (mini_expr_to_clight a)
| MSfor (init, a, body, incr) ->
  sfor (mini_stmt_to_clight init) (mini_expr_to_clight a)
    (mini_stmt_to_clight body) (mini_stmt_to_clight incr)
| MSbreak -> Sbreak
| MScontinue -> Scontinue
| MSreturn a0 ->
  (match a0 with
   | Some a -> Sreturn (Some (mini_expr_to_clight a))
   | None -> Sreturn None)

type api_var = { av_id : Zarith_shim.z; av_base : Zarith_shim.z;
                 av_size : Zarith_shim.z; av_global : bool;
                 av_read_only : bool }

type api_config = { ac_hints : Zarith_shim.z list; ac_wfuel : Zarith_shim.z;
                    ac_nfuel : Zarith_shim.z; ac_vars : api_var list }

type api_temp = { tp_id : Zarith_shim.z; tp_signed : bool;
                  tp_lo : Zarith_shim.z; tp_hi : Zarith_shim.z }

type api_cell = { ce_base : Zarith_shim.z; ce_offset : Zarith_shim.z;
                  ce_size : Zarith_shim.z; ce_lo : Zarith_shim.z;
                  ce_hi : Zarith_shim.z }

(** val eng_base_table : api_var list -> (Zarith_shim.z * api_var) list **)

let rec eng_base_table = function
| [] -> []
| v :: r -> am_add v.av_base v (eng_base_table r)

(** val eng_var_map : api_var list -> (Zarith_shim.z * base_id0) list **)

let rec eng_var_map = function
| [] -> []
| v :: r ->
  if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero v.av_id)
       (Zarith_shim.z_ltb Zarith_shim.z_zero v.av_base)
  then am_add v.av_id v.av_base (eng_var_map r)
  else eng_var_map r

(** val api_menv : api_var list -> model_env **)

let api_menv vars b =
  if Zarith_shim.z_eqb b Zarith_shim.z_zero
  then { bi_kind = BKNull; bi_validity = VInvalid; bi_read_only = false }
  else (match am_find b (eng_base_table vars) with
        | Some v ->
          { bi_kind = (if v.av_global then BKGlobal else BKLocal);
            bi_validity =
            (if Zarith_shim.z_leb Zarith_shim.z_one v.av_size
             then VKnown (Zarith_shim.z_zero,
                    (Zarith_shim.z_sub v.av_size Zarith_shim.z_one))
             else VInvalid);
            bi_read_only = v.av_read_only }
        | None ->
          { bi_kind = BKLocal; bi_validity = VInvalid; bi_read_only = false })

(** val api_actx : api_config -> actx **)

let api_actx cfg =
  { ax_menv = (api_menv cfg.ac_vars); ax_vars = (eng_var_map cfg.ac_vars);
    ax_cenv = PTree.empty }

(** val eng_san : actx -> abs_state -> abs_state **)

let eng_san ax st =
  if ts_wf_state_b ax st then st else abs_top

(** val api_sanitize : api_config -> abs_state -> abs_state **)

let api_sanitize cfg st =
  eng_san (api_actx cfg) st

(** val api_cv_range : Zarith_shim.z -> Zarith_shim.z -> cval **)

let api_cv_range lo hi =
  ts_guard_cval (api_cv_inject_ival (api_iv_inject_range (Some lo) (Some hi)))

(** val eng_init_temps : api_temp list -> temp_map **)

let rec eng_init_temps = function
| [] -> []
| t0 :: r ->
  if Zarith_shim.z_ltb Zarith_shim.z_zero t0.tp_id
  then am_add t0.tp_id { tv_signed = t0.tp_signed; tv_val =
         (api_cv_range t0.tp_lo t0.tp_hi) } (eng_init_temps r)
  else eng_init_temps r

(** val api_init_temps : api_temp list -> temp_map **)

let api_init_temps =
  eng_init_temps

(** val eng_init_mem : model_env -> api_cell list -> model **)

let rec eng_init_mem env = function
| [] -> MMap []
| c :: r ->
  m_add_binding env cc_le true (eng_init_mem env r)
    (ts_guard_loc { loc_addr = (ABMap ((c.ce_base,
      (ival_in_singleton c.ce_offset)) :: [])); loc_size = (SValue
      c.ce_size) })
    (vou_of_cval (api_cv_range c.ce_lo c.ce_hi))

(** val api_init_mem : api_config -> api_cell list -> model **)

let api_init_mem cfg cells =
  eng_init_mem (api_menv cfg.ac_vars) cells

(** val api_init_state :
    api_config -> api_temp list -> api_cell list -> abs_state **)

let api_init_state cfg temps cells =
  api_sanitize cfg (ASState ((api_init_temps temps), (api_init_mem cfg cells),
    (ASJust [])))

(** val api_as_is_empty : alarmset -> bool **)

let api_as_is_empty =
  as_is_empty

(** val api_as_only_true : alarmset -> bool **)

let api_as_only_true =
  as_only_true

(** val api_as_find : Zarith_shim.z -> alarmset -> alarm_status **)

let api_as_find =
  as_find

(** val api_alarm_key : alarm_kind -> Zarith_shim.z -> Zarith_shim.z **)

let api_alarm_key =
  alarm_key

type api_vkind =
| VKBottom
| VKInt
| VKFloat
| VKPointer
| VKTop

type api_obs = { ob_kind : api_vkind; ob_lo : Zarith_shim.z option;
                 ob_hi : Zarith_shim.z option; ob_signed : bool;
                 ob_init : bool }

(** val eng_ival_bounds :
    ival -> (Zarith_shim.z option * Zarith_shim.z option) option **)

let eng_ival_bounds = function
| ISet s ->
  (match s with
   | [] -> None
   | x :: xs ->
     Some ((Some (fold_right Zarith_shim.z_min x xs)), (Some
       (fold_right Zarith_shim.z_max x xs))))
| ITop t0 -> Some (t0.min, t0.max0)
| _ -> None

(** val eng_summary :
    cval -> api_vkind * (Zarith_shim.z option * Zarith_shim.z option) **)

let eng_summary = function
| CVTop (_, _) -> (VKTop, (None, None))
| CVMap m ->
  (match m with
   | [] -> (VKBottom, (None, None))
   | p :: l ->
     let (b, iv) = p in
     (match l with
      | [] ->
        if Zarith_shim.z_eqb b Zarith_shim.z_zero
        then (match iv with
              | ISet s ->
                (match s with
                 | [] -> (VKBottom, (None, None))
                 | _ :: _ ->
                   (match eng_ival_bounds iv with
                    | Some bnds -> (VKInt, bnds)
                    | None -> (VKTop, (None, None))))
              | ITop _ ->
                (match eng_ival_bounds iv with
                 | Some bnds -> (VKInt, bnds)
                 | None -> (VKTop, (None, None)))
              | _ -> (VKFloat, (None, None)))
        else (VKPointer, (None, None))
      | _ :: _ -> (VKPointer, (None, None))))

(** val api_obs_cval : bool -> cval -> api_obs **)

let api_obs_cval sg cv =
  let s = eng_summary cv in
  { ob_kind = (fst s); ob_lo = (fst (snd s)); ob_hi = (snd (snd s));
  ob_signed = sg; ob_init = true }

(** val api_obs_temp : abs_state -> Zarith_shim.z -> api_obs **)

let api_obs_temp st id =
  match st with
  | ASBottom ->
    { ob_kind = VKBottom; ob_lo = None; ob_hi = None; ob_signed = false;
      ob_init = false }
  | ASState (tm, _, _) ->
    (match am_find id tm with
     | Some tv -> api_obs_cval tv.tv_signed tv.tv_val
     | None ->
       { ob_kind = VKTop; ob_lo = None; ob_hi = None; ob_signed = false;
         ob_init = false })

(** val api_obs_cell :
    api_config -> abs_state -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> bool -> api_obs **)

let api_obs_cell cfg st b ofs size0 sg =
  match st with
  | ASBottom ->
    { ob_kind = VKBottom; ob_lo = None; ob_hi = None; ob_signed = sg;
      ob_init = false }
  | ASState (_, mem0, _) ->
    (match mem0 with
     | MTop ->
       { ob_kind = VKTop; ob_lo = None; ob_hi = None; ob_signed = sg;
         ob_init = false }
     | _ ->
       let v =
         m_find_indeterminate (api_menv cfg.ac_vars) cc_le false mem0
           { loc_addr = (ABMap ((b, (ival_in_singleton ofs)) :: []));
           loc_size = (SValue size0) }
       in
       let s = eng_summary (cv_cast_int_to_int size0 sg (cval_of_vou v)) in
       { ob_kind = (fst s); ob_lo = (fst (snd s)); ob_hi = (snd (snd s));
       ob_signed = sg; ob_init =
       ((&&) v.vou_flags.v_init (negb v.vou_flags.v_esc)) })

(** val api_alarm_list : alarmset -> (Zarith_shim.z * alarm_status) list **)

let api_alarm_list =
  as_get

type loop_marker = { lm_loop : Zarith_shim.z; lm_current : Zarith_shim.z;
                     lm_limit : Zarith_shim.z }

type part_key = { pk_ration_stamp : (Zarith_shim.z * Zarith_shim.z) option;
                  pk_branches : Zarith_shim.z list;
                  pk_loops : loop_marker list;
                  pk_splits : (Zarith_shim.z * Zarith_shim.z) list;
                  pk_return : Zarith_shim.z option }

(** val part_key_empty : part_key **)

let part_key_empty =
  { pk_ration_stamp = None; pk_branches = []; pk_loops = []; pk_splits = [];
    pk_return = None }

(** val take_n : int -> 'a1 list -> 'a1 list **)

let rec take_n n0 xs =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> match xs with
              | [] -> []
              | x :: r -> x :: (take_n k r))
    n0

(** val key_add_branch : int -> Zarith_shim.z -> part_key -> part_key **)

let key_add_branch history_size b k =
  let bs =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> [])
      (fun n0 -> b :: (take_n n0 k.pk_branches))
      history_size
  in
  { pk_ration_stamp = k.pk_ration_stamp; pk_branches = bs; pk_loops =
  k.pk_loops; pk_splits = k.pk_splits; pk_return = k.pk_return }

(** val key_set_ration :
    (Zarith_shim.z * Zarith_shim.z) option -> part_key -> part_key **)

let key_set_ration st k =
  { pk_ration_stamp = st; pk_branches = k.pk_branches; pk_loops = k.pk_loops;
    pk_splits = k.pk_splits; pk_return = k.pk_return }

(** val key_set_return : Zarith_shim.z option -> part_key -> part_key **)

let key_set_return r k =
  { pk_ration_stamp = k.pk_ration_stamp; pk_branches = k.pk_branches;
    pk_loops = k.pk_loops; pk_splits = k.pk_splits; pk_return = r }

(** val key_set_split :
    Zarith_shim.z -> Zarith_shim.z -> part_key -> part_key **)

let key_set_split split_id val0 k =
  { pk_ration_stamp = k.pk_ration_stamp; pk_branches = k.pk_branches;
    pk_loops = k.pk_loops; pk_splits = (am_add split_id val0 k.pk_splits);
    pk_return = k.pk_return }

(** val split_map_remove :
    Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) list ->
    (Zarith_shim.z * Zarith_shim.z) list **)

let rec split_map_remove id = function
| [] -> []
| p :: r ->
  let (k, v) = p in
  if Zarith_shim.z_eqb k id
  then r
  else if Zarith_shim.z_ltb id k
       then (k, v) :: r
       else (k, v) :: (split_map_remove id r)

(** val key_remove_split : Zarith_shim.z -> part_key -> part_key **)

let key_remove_split split_id k =
  { pk_ration_stamp = k.pk_ration_stamp; pk_branches = k.pk_branches;
    pk_loops = k.pk_loops; pk_splits =
    (split_map_remove split_id k.pk_splits); pk_return = k.pk_return }

(** val key_enter_loop :
    Zarith_shim.z -> Zarith_shim.z -> part_key -> part_key **)

let key_enter_loop loop_id limit k =
  { pk_ration_stamp = k.pk_ration_stamp; pk_branches = k.pk_branches;
    pk_loops = ({ lm_loop = loop_id; lm_current = Zarith_shim.z_zero;
    lm_limit = limit } :: k.pk_loops); pk_splits = k.pk_splits; pk_return =
    k.pk_return }

(** val key_incr_loop : Zarith_shim.z -> part_key -> part_key **)

let key_incr_loop loop_id k =
  let ls =
    match k.pk_loops with
    | [] -> []
    | l :: rest ->
      let { lm_loop = lid; lm_current = cur; lm_limit = lim } = l in
      if Zarith_shim.z_eqb lid loop_id
      then let next =
             if Zarith_shim.z_ltb cur lim
             then Zarith_shim.z_add cur Zarith_shim.z_one
             else lim
           in
           { lm_loop = lid; lm_current = next; lm_limit = lim } :: rest
      else { lm_loop = lid; lm_current = cur; lm_limit = lim } :: rest
  in
  { pk_ration_stamp = k.pk_ration_stamp; pk_branches = k.pk_branches;
  pk_loops = ls; pk_splits = k.pk_splits; pk_return = k.pk_return }

(** val loop_markers_remove :
    Zarith_shim.z -> loop_marker list -> loop_marker list **)

let rec loop_markers_remove loop_id = function
| [] -> []
| m :: r ->
  if Zarith_shim.z_eqb m.lm_loop loop_id
  then loop_markers_remove loop_id r
  else m :: (loop_markers_remove loop_id r)

(** val key_leave_loop : Zarith_shim.z -> part_key -> part_key **)

let key_leave_loop loop_id k =
  { pk_ration_stamp = k.pk_ration_stamp; pk_branches = k.pk_branches;
    pk_loops = (loop_markers_remove loop_id k.pk_loops); pk_splits =
    k.pk_splits; pk_return = k.pk_return }

(** val cmp_lex : int -> int -> int **)

let cmp_lex c1 c2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> c2)
    (fun _ -> c1)
    (fun _ -> c1)
    c1

(** val cmp_option :
    ('a1 -> 'a1 -> int) -> 'a1 option -> 'a1 option -> int **)

let cmp_option cmp0 o1 o2 =
  match o1 with
  | Some a -> (match o2 with
               | Some b -> cmp0 a b
               | None -> 1)
  | None -> (match o2 with
             | Some _ -> (-1)
             | None -> 0)

(** val cmp_pair :
    ('a1 -> 'a1 -> int) -> ('a2 -> 'a2 -> int) -> ('a1 * 'a2) -> ('a1 * 'a2)
    -> int **)

let cmp_pair ca cb p1 p2 =
  cmp_lex (ca (fst p1) (fst p2)) (cb (snd p1) (snd p2))

(** val cmp_list : ('a1 -> 'a1 -> int) -> 'a1 list -> 'a1 list -> int **)

let rec cmp_list cmp0 l1 l2 =
  match l1 with
  | [] -> (match l2 with
           | [] -> 0
           | _ :: _ -> (-1))
  | x :: r1 ->
    (match l2 with
     | [] -> 1
     | y :: r2 -> cmp_lex (cmp0 x y) (cmp_list cmp0 r1 r2))

(** val loop_marker_compare : loop_marker -> loop_marker -> int **)

let loop_marker_compare m1 m2 =
  cmp_lex (Zarith_shim.z_compare m1.lm_loop m2.lm_loop)
    (cmp_lex (Zarith_shim.z_compare m1.lm_current m2.lm_current)
      (Zarith_shim.z_compare m1.lm_limit m2.lm_limit))

(** val part_key_compare : part_key -> part_key -> int **)

let part_key_compare k1 k2 =
  cmp_lex (cmp_list loop_marker_compare k1.pk_loops k2.pk_loops)
    (cmp_lex
      (cmp_list (cmp_pair Zarith_shim.z_compare Zarith_shim.z_compare)
        k1.pk_splits k2.pk_splits)
      (cmp_lex (cmp_list Zarith_shim.z_compare k1.pk_branches k2.pk_branches)
        (cmp_lex
          (cmp_option (cmp_pair Zarith_shim.z_compare Zarith_shim.z_compare)
            k1.pk_ration_stamp k2.pk_ration_stamp)
          (cmp_option Zarith_shim.z_compare k1.pk_return k2.pk_return))))

(** val part_key_ltb : part_key -> part_key -> bool **)

let part_key_ltb k1 k2 =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> false)
    (fun _ -> true)
    (fun _ -> false)
    (part_key_compare k1 k2)

type split_return_mode =
| SRNone
| SRAuto
| SRFull
| SRValues of Zarith_shim.z list

type widen_config = { wc_delay : int; wc_period : int;
                      wc_hints : Zarith_shim.z list; wc_wfuel : int;
                      wc_nfuel : int }

type part_policy = { pp_slevel : int; pp_merge_after_loop : bool;
                     pp_history_size : int; pp_auto_unroll_limit : int;
                     pp_split_return : split_return_mode;
                     pp_widen : widen_config }

type bucket_list = (part_key * abs_state) list

type pstore = { ps_buckets : bucket_list; ps_alarms : alarmset }

type pflow = { pf_buckets : bucket_list; pf_alarms : alarmset }

type pout = { po_normal : pflow; po_break : pflow; po_continue : pflow;
              po_return : pflow; po_alarms : alarmset }

type cmp_dir =
| CmpLt
| CmpLe
| CmpGt
| CmpGe
| CmpNe

type counter_kind =
| CKTemp of Zarith_shim.z
| CKVar of Zarith_shim.z

type loop_bound_spec = { lbs_counter : counter_kind; lbs_init : Zarith_shim.z;
                         lbs_bound : Zarith_shim.z; lbs_step : Zarith_shim.z;
                         lbs_cmp : cmp_dir; lbs_bits : Zarith_shim.z;
                         lbs_signed : bool; lbs_is_volatile : bool;
                         lbs_may_alias : bool; lbs_inner_modified : bool }

type unroll_decision =
| UDNoUnroll
| UDUnroll of int

type 'n wto_elem =
| WTOVertex of 'n
| WTOComponent of 'n * 'n wto_elem list

type 'n wto = 'n wto_elem list

(** val pm_find : part_key -> (part_key * 'a1) list -> 'a1 option **)

let rec pm_find k = function
| [] -> None
| p :: r ->
  let (k', v) = p in
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> Some v)
     (fun _ -> None)
     (fun _ -> pm_find k r)
     (part_key_compare k k'))

(** val is_bottom_b : abs_state -> bool **)

let is_bottom_b = function
| ASBottom -> true
| ASState (_, _, _) -> false

(** val pm_add_join_aux :
    actx -> part_key -> abs_state -> bucket_list -> bucket_list **)

let rec pm_add_join_aux ax k st = function
| [] -> (k, st) :: []
| p :: r ->
  let (k', st') = p in
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> (k', (st_join ax st' st)) :: r)
     (fun _ -> (k, st) :: ((k', st') :: r))
     (fun _ -> (k',
     st') :: (pm_add_join_aux ax k st r))
     (part_key_compare k k'))

(** val pm_add_join :
    actx -> part_key -> abs_state -> bucket_list -> bucket_list **)

let pm_add_join ax k st m =
  match st with
  | ASBottom -> m
  | ASState (_, _, _) -> pm_add_join_aux ax k st m

(** val pm_join : actx -> bucket_list -> bucket_list -> bucket_list **)

let rec pm_join ax m1 m2 =
  match m1 with
  | [] -> m2
  | p :: r -> let (k, st) = p in pm_add_join ax k st (pm_join ax r m2)

(** val pm_add_widen_aux :
    actx -> Zarith_shim.z list -> part_key -> abs_state -> bucket_list ->
    bucket_list **)

let rec pm_add_widen_aux ax hints k st = function
| [] -> (k, st) :: []
| p :: r ->
  let (k', st') = p in
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> (k', (st_widen ax hints st' st)) :: r)
     (fun _ -> (k, st) :: ((k', st') :: r))
     (fun _ -> (k',
     st') :: (pm_add_widen_aux ax hints k st r))
     (part_key_compare k k'))

(** val pm_add_widen :
    actx -> Zarith_shim.z list -> part_key -> abs_state -> bucket_list ->
    bucket_list **)

let pm_add_widen ax hints k st m =
  match st with
  | ASBottom -> m
  | ASState (_, _, _) -> pm_add_widen_aux ax hints k st m

(** val pm_widen :
    actx -> Zarith_shim.z list -> bucket_list -> bucket_list -> bucket_list **)

let rec pm_widen ax hints m1 = function
| [] -> m1
| p :: r ->
  let (k, st) = p in pm_add_widen ax hints k st (pm_widen ax hints m1 r)

(** val pm_narrow : actx -> bucket_list -> bucket_list -> bucket_list **)

let rec pm_narrow ax m1 m2 =
  match m1 with
  | [] -> []
  | p :: r ->
    let (k, s1) = p in
    let rest = pm_narrow ax r m2 in
    (match pm_find k m2 with
     | Some s2 -> pm_add_join ax k (st_narrow ax s1 s2) rest
     | None -> rest)

(** val pm_bucket_included :
    actx -> part_key -> abs_state -> bucket_list -> bool **)

let pm_bucket_included ax k st m2 =
  match pm_find k m2 with
  | Some st2 ->
    if st_is_included ax st st2
    then true
    else existsb (fun kv -> st_is_included ax st (snd kv)) m2
  | None -> existsb (fun kv -> st_is_included ax st (snd kv)) m2

(** val pm_is_included : actx -> bucket_list -> bucket_list -> bool **)

let pm_is_included ax m1 m2 =
  forallb (fun kv -> pm_bucket_included ax (fst kv) (snd kv) m2) m1

(** val pm_collapse : actx -> bucket_list -> abs_state **)

let rec pm_collapse ax = function
| [] -> ASBottom
| p :: r -> let (_, st) = p in st_join ax st (pm_collapse ax r)

(** val pm_remap :
    actx -> (part_key -> part_key) -> bucket_list -> bucket_list **)

let rec pm_remap ax f = function
| [] -> []
| p :: r -> let (k, st) = p in pm_add_join ax (f k) st (pm_remap ax f r)

(** val pm_insert_all : actx -> bucket_list -> bucket_list -> bucket_list **)

let rec pm_insert_all ax xs acc =
  match xs with
  | [] -> acc
  | p :: r -> let (k, st) = p in pm_add_join ax k st (pm_insert_all ax r acc)

(** val pm_flat_map :
    actx -> (part_key -> abs_state -> bucket_list) -> bucket_list ->
    bucket_list **)

let rec pm_flat_map ax f = function
| [] -> []
| p :: r -> let (k, st) = p in pm_insert_all ax (f k st) (pm_flat_map ax f r)

(** val split_at : int -> 'a1 list -> 'a1 list * 'a1 list **)

let rec split_at n0 xs =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> ([], xs))
    (fun k ->
    match xs with
    | [] -> ([], [])
    | x :: r -> let p = split_at k r in ((x :: (fst p)), (snd p)))
    n0

(** val pm_enforce_slevel : actx -> int -> bucket_list -> bucket_list **)

let pm_enforce_slevel ax budget m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> pm_add_join ax part_key_empty (pm_collapse ax m) [])
    (fun b ->
    if Nat.leb (length m) (Stdlib.succ b)
    then m
    else let p = split_at b m in
         pm_add_join ax part_key_empty (pm_collapse ax (snd p)) (fst p))
    budget

(** val pstore_empty : pstore **)

let pstore_empty =
  { ps_buckets = []; ps_alarms = (ASJust []) }

(** val pstore_singleton : part_key -> abs_state -> pstore **)

let pstore_singleton k st = match st with
| ASBottom -> pstore_empty
| ASState (_, _, al) -> { ps_buckets = ((k, st) :: []); ps_alarms = al }

(** val pstore_top : pstore **)

let pstore_top =
  { ps_buckets = ((part_key_empty, abs_top) :: []); ps_alarms = (ASAllBut
    []) }

(** val pstore_add : actx -> part_key -> abs_state -> pstore -> pstore **)

let pstore_add ax k st ps =
  { ps_buckets = (pm_add_join ax k st ps.ps_buckets); ps_alarms =
    (ts_as_join ps.ps_alarms (as_alarms st)) }

(** val pstore_join : actx -> pstore -> pstore -> pstore **)

let pstore_join ax p1 p2 =
  { ps_buckets = (pm_join ax p1.ps_buckets p2.ps_buckets); ps_alarms =
    (ts_as_join p1.ps_alarms p2.ps_alarms) }

(** val pstore_widen :
    actx -> Zarith_shim.z list -> pstore -> pstore -> pstore **)

let pstore_widen ax hints p1 p2 =
  { ps_buckets = (pm_widen ax hints p1.ps_buckets p2.ps_buckets); ps_alarms =
    (ts_as_join p1.ps_alarms p2.ps_alarms) }

(** val pstore_narrow : actx -> pstore -> pstore -> pstore **)

let pstore_narrow ax p1 p2 =
  { ps_buckets = (pm_narrow ax p1.ps_buckets p2.ps_buckets); ps_alarms =
    p1.ps_alarms }

(** val pstore_is_included : actx -> pstore -> pstore -> bool **)

let pstore_is_included ax p1 p2 =
  (&&) (pm_is_included ax p1.ps_buckets p2.ps_buckets)
    (ts_as_is_included p1.ps_alarms p2.ps_alarms)

(** val pstore_collapse : actx -> pstore -> abs_state **)

let pstore_collapse ax ps =
  st_add_alarms ps.ps_alarms (pm_collapse ax ps.ps_buckets)

(** val pstore_enforce_slevel : actx -> int -> pstore -> pstore **)

let pstore_enforce_slevel ax budget ps =
  { ps_buckets = (pm_enforce_slevel ax budget ps.ps_buckets); ps_alarms =
    ps.ps_alarms }

(** val pstore_is_empty : pstore -> bool **)

let pstore_is_empty ps =
  match ps.ps_buckets with
  | [] -> true
  | _ :: _ -> false

(** val pstore_card : pstore -> int **)

let pstore_card ps =
  length ps.ps_buckets

(** val pflow_empty : pflow **)

let pflow_empty =
  { pf_buckets = []; pf_alarms = (ASJust []) }

(** val pflow_singleton : part_key -> abs_state -> pflow **)

let pflow_singleton k st = match st with
| ASBottom -> pflow_empty
| ASState (_, _, al) -> { pf_buckets = ((k, st) :: []); pf_alarms = al }

(** val pflow_top : pflow **)

let pflow_top =
  { pf_buckets = ((part_key_empty, abs_top) :: []); pf_alarms = (ASAllBut
    []) }

(** val pflow_add : actx -> part_key -> abs_state -> pflow -> pflow **)

let pflow_add ax k st pf =
  { pf_buckets = (pm_add_join ax k st pf.pf_buckets); pf_alarms =
    (ts_as_join pf.pf_alarms (as_alarms st)) }

(** val pflow_union : actx -> pflow -> pflow -> pflow **)

let pflow_union ax f1 f2 =
  { pf_buckets = (pm_join ax f1.pf_buckets f2.pf_buckets); pf_alarms =
    (ts_as_join f1.pf_alarms f2.pf_alarms) }

(** val pflow_widen :
    actx -> Zarith_shim.z list -> pflow -> pflow -> pflow **)

let pflow_widen ax hints f1 f2 =
  { pf_buckets = (pm_widen ax hints f1.pf_buckets f2.pf_buckets); pf_alarms =
    (ts_as_join f1.pf_alarms f2.pf_alarms) }

(** val pflow_narrow : actx -> pflow -> pflow -> pflow **)

let pflow_narrow ax f1 f2 =
  { pf_buckets = (pm_narrow ax f1.pf_buckets f2.pf_buckets); pf_alarms =
    f1.pf_alarms }

(** val pflow_is_included : actx -> pflow -> pflow -> bool **)

let pflow_is_included ax f1 f2 =
  (&&) (pm_is_included ax f1.pf_buckets f2.pf_buckets)
    (ts_as_is_included f1.pf_alarms f2.pf_alarms)

(** val pflow_collapse : actx -> pflow -> abs_state **)

let pflow_collapse ax pf =
  st_add_alarms pf.pf_alarms (pm_collapse ax pf.pf_buckets)

(** val pflow_enforce_slevel : actx -> int -> pflow -> pflow **)

let pflow_enforce_slevel ax budget pf =
  { pf_buckets = (pm_enforce_slevel ax budget pf.pf_buckets); pf_alarms =
    pf.pf_alarms }

(** val pflow_remap : actx -> (part_key -> part_key) -> pflow -> pflow **)

let pflow_remap ax f pf =
  { pf_buckets = (pm_remap ax f pf.pf_buckets); pf_alarms = pf.pf_alarms }

(** val pflow_split_branch :
    actx -> int -> Zarith_shim.z -> pflow -> pflow **)

let pflow_split_branch ax history_size b pf =
  pflow_remap ax (key_add_branch history_size b) pf

(** val pflow_merge_split : actx -> Zarith_shim.z -> pflow -> pflow **)

let pflow_merge_split ax split_id pf =
  pflow_remap ax (key_remove_split split_id) pf

(** val pflow_merge_all : actx -> pflow -> pflow **)

let pflow_merge_all ax pf =
  pflow_remap ax (fun _ -> part_key_empty) pf

(** val pflow_enter_loop :
    actx -> Zarith_shim.z -> Zarith_shim.z -> pflow -> pflow **)

let pflow_enter_loop ax loop_id limit pf =
  pflow_remap ax (key_enter_loop loop_id limit) pf

(** val pflow_incr_loop : actx -> Zarith_shim.z -> pflow -> pflow **)

let pflow_incr_loop ax loop_id pf =
  pflow_remap ax (key_incr_loop loop_id) pf

(** val pflow_merge_after_loop : actx -> Zarith_shim.z -> pflow -> pflow **)

let pflow_merge_after_loop ax loop_id pf =
  pflow_remap ax (key_leave_loop loop_id) pf

(** val pm_assign_stamps :
    actx -> Zarith_shim.z -> bucket_list -> bucket_list **)

let rec pm_assign_stamps ax idx = function
| [] -> []
| p :: r ->
  let (k, st) = p in
  pm_add_join ax (key_set_ration (Some (idx, Zarith_shim.z_zero)) k) st
    (pm_assign_stamps ax (Zarith_shim.z_add idx Zarith_shim.z_one) r)

(** val pflow_ration : actx -> int -> pflow -> pflow **)

let pflow_ration ax budget pf =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> pflow_enforce_slevel ax 0 pf)
    (fun _ ->
    if Nat.leb (length pf.pf_buckets) budget
    then { pf_buckets = (pm_assign_stamps ax Zarith_shim.z_one pf.pf_buckets);
           pf_alarms = pf.pf_alarms }
    else pflow_enforce_slevel ax budget
           (pflow_remap ax (key_set_ration None) pf))
    budget

(** val pflow_split_values :
    actx -> Zarith_shim.z -> (abs_state -> (Zarith_shim.z * abs_state) list)
    -> pflow -> pflow **)

let pflow_split_values ax split_id split_fn pf =
  { pf_buckets =
    (pm_flat_map ax (fun k st ->
      map (fun vp -> ((key_set_split split_id (fst vp) k), (snd vp)))
        (split_fn st))
      pf.pf_buckets);
    pf_alarms = pf.pf_alarms }

(** val pflow_tag_return :
    actx -> split_return_mode -> (abs_state -> Zarith_shim.z option) -> pflow
    -> pflow **)

let pflow_tag_return ax mode1 ret_key_fn pf =
  match mode1 with
  | SRNone -> pflow_merge_all ax pf
  | SRValues vs ->
    { pf_buckets =
      (pm_flat_map ax (fun k st ->
        let rk =
          match ret_key_fn st with
          | Some v ->
            if existsb (Zarith_shim.z_eqb v) vs then Some v else None
          | None -> None
        in
        ((key_set_return rk k), st) :: []) pf.pf_buckets);
      pf_alarms = pf.pf_alarms }
  | _ ->
    { pf_buckets =
      (pm_flat_map ax (fun k st -> ((key_set_return (ret_key_fn st) k),
        st) :: []) pf.pf_buckets);
      pf_alarms = pf.pf_alarms }

(** val flow_to_store : actx -> int -> pflow -> pstore -> pstore **)

let flow_to_store ax budget pf ps =
  pstore_enforce_slevel ax budget
    (pstore_join ax ps { ps_buckets = pf.pf_buckets; ps_alarms =
      pf.pf_alarms })

(** val store_to_flow : pstore -> pflow **)

let store_to_flow ps =
  { pf_buckets = ps.ps_buckets; pf_alarms = ps.ps_alarms }

(** val pflow_is_empty : pflow -> bool **)

let pflow_is_empty pf =
  match pf.pf_buckets with
  | [] -> true
  | _ :: _ -> false

(** val pflow_card : pflow -> int **)

let pflow_card pf =
  length pf.pf_buckets

(** val pout_bottom : pout **)

let pout_bottom =
  { po_normal = pflow_empty; po_break = pflow_empty; po_continue =
    pflow_empty; po_return = pflow_empty; po_alarms = (ASJust []) }

(** val pout_top : pout **)

let pout_top =
  { po_normal = pflow_top; po_break = pflow_top; po_continue = pflow_top;
    po_return = pflow_top; po_alarms = (ASAllBut []) }

(** val pout_normal : pflow -> alarmset -> pout **)

let pout_normal pf al =
  { po_normal = pf; po_break = pflow_empty; po_continue = pflow_empty;
    po_return = pflow_empty; po_alarms = al }

(** val pout_break : pflow -> alarmset -> pout **)

let pout_break pf al =
  { po_normal = pflow_empty; po_break = pf; po_continue = pflow_empty;
    po_return = pflow_empty; po_alarms = al }

(** val pout_continue : pflow -> alarmset -> pout **)

let pout_continue pf al =
  { po_normal = pflow_empty; po_break = pflow_empty; po_continue = pf;
    po_return = pflow_empty; po_alarms = al }

(** val pout_return : pflow -> alarmset -> pout **)

let pout_return pf al =
  { po_normal = pflow_empty; po_break = pflow_empty; po_continue =
    pflow_empty; po_return = pf; po_alarms = al }

(** val pout_join : actx -> pout -> pout -> pout **)

let pout_join ax o1 o2 =
  { po_normal = (pflow_union ax o1.po_normal o2.po_normal); po_break =
    (pflow_union ax o1.po_break o2.po_break); po_continue =
    (pflow_union ax o1.po_continue o2.po_continue); po_return =
    (pflow_union ax o1.po_return o2.po_return); po_alarms =
    (ts_as_join o1.po_alarms o2.po_alarms) }

(** val pm_transfer_out :
    actx -> (abs_state -> abs_out) -> bucket_list -> pout **)

let rec pm_transfer_out ax tr = function
| [] -> pout_bottom
| p :: r ->
  let (k, st) = p in
  let o = tr st in
  let rest = pm_transfer_out ax tr r in
  { po_normal = (pflow_add ax k o.ao_normal rest.po_normal); po_break =
  (pflow_add ax k o.ao_break rest.po_break); po_continue =
  (pflow_add ax k o.ao_continue rest.po_continue); po_return =
  (pflow_add ax k o.ao_return rest.po_return); po_alarms =
  (ts_as_join o.ao_alarms rest.po_alarms) }

(** val pflow_transfer : actx -> (abs_state -> abs_out) -> pflow -> pout **)

let pflow_transfer ax tr pf =
  let o = pm_transfer_out ax tr pf.pf_buckets in
  { po_normal = o.po_normal; po_break = o.po_break; po_continue =
  o.po_continue; po_return = o.po_return; po_alarms =
  (ts_as_join pf.pf_alarms o.po_alarms) }

(** val sorted_pkeys_b : (part_key * 'a1) list -> bool **)

let rec sorted_pkeys_b = function
| [] -> true
| p :: r ->
  let (k, _) = p in
  (match r with
   | [] -> true
   | p0 :: _ ->
     let (k', _) = p0 in (&&) (part_key_ltb k k') (sorted_pkeys_b r))

(** val wf_buckets_b : actx -> bucket_list -> bool **)

let wf_buckets_b ax bs =
  (&&) (sorted_pkeys_b bs)
    (forallb (fun kv ->
      (&&) (negb (is_bottom_b (snd kv))) (ts_wf_state_b ax (snd kv))) bs)

(** val wf_pstore_b : actx -> pstore -> bool **)

let wf_pstore_b ax ps =
  (&&) (wf_buckets_b ax ps.ps_buckets) (ts_wf_alarmset_b ps.ps_alarms)

(** val wf_pflow_b : actx -> pflow -> bool **)

let wf_pflow_b ax pf =
  (&&) (wf_buckets_b ax pf.pf_buckets) (ts_wf_alarmset_b pf.pf_alarms)

(** val pstore_sanitize : actx -> pstore -> pstore **)

let pstore_sanitize ax ps =
  if wf_pstore_b ax ps then ps else pstore_top

(** val pflow_sanitize : actx -> pflow -> pflow **)

let pflow_sanitize ax pf =
  if wf_pflow_b ax pf then pf else pflow_top

(** val effective_period : widen_config -> int **)

let effective_period wc =
  Nat.max (Stdlib.succ 0) wc.wc_period

(** val should_widen : widen_config -> int -> bool **)

let should_widen wc iter0 =
  (&&) (Nat.leb wc.wc_delay iter0)
    (Nat.eqb
      (Nat.modulo
        ((fun a b -> let r = a - b in if r < 0 then 0 else r) iter0
          wc.wc_delay)
        (effective_period wc))
      0)

(** val hint_insert :
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec hint_insert x = function
| [] -> x :: []
| y :: r ->
  if Zarith_shim.z_ltb x y
  then x :: (y :: r)
  else if Zarith_shim.z_eqb x y then y :: r else y :: (hint_insert x r)

(** val merge_hints :
    Zarith_shim.z list -> Zarith_shim.z list -> Zarith_shim.z list **)

let rec merge_hints h1 h2 =
  match h1 with
  | [] -> h2
  | x :: r -> hint_insert x (merge_hints r h2)

(** val wto_ascend_flow :
    actx -> int -> widen_config -> (pflow -> Zarith_shim.z list) -> (pflow ->
    pflow) -> pflow -> int -> int -> pflow -> pflow option **)

let rec wto_ascend_flow ax slevel wc dyn_hints f entry iter0 fuel inv =
  if pflow_is_included ax (pflow_union ax entry (f inv)) inv
  then Some inv
  else ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
          (fun _ -> None)
          (fun k ->
          let joined =
            pflow_enforce_slevel ax slevel (pflow_union ax inv (f inv))
          in
          let next =
            if should_widen wc iter0
            then let hints = merge_hints wc.wc_hints (dyn_hints inv) in
                 pflow_enforce_slevel ax slevel
                   (pflow_widen ax hints inv joined)
            else joined
          in
          wto_ascend_flow ax slevel wc dyn_hints f entry (Stdlib.succ iter0) k
            next)
          fuel)

(** val wto_descend_flow :
    actx -> int -> (pflow -> pflow) -> pflow -> int -> pflow -> pflow **)

let rec wto_descend_flow ax slevel f entry fuel inv =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> inv)
    (fun k ->
    let cand =
      pflow_enforce_slevel ax slevel
        (pflow_narrow ax inv (pflow_union ax entry (f inv)))
    in
    if pflow_is_included ax (pflow_union ax entry (f cand)) cand
    then if pflow_is_included ax inv cand
         then inv
         else wto_descend_flow ax slevel f entry k cand
    else inv)
    fuel

(** val wto_fixpoint_flow :
    actx -> int -> widen_config -> (pflow -> Zarith_shim.z list) -> (pflow ->
    pflow) -> pflow -> pflow **)

let wto_fixpoint_flow ax slevel wc dyn_hints f entry =
  let init = pflow_enforce_slevel ax slevel entry in
  (match wto_ascend_flow ax slevel wc dyn_hints f entry 0 wc.wc_wfuel init with
   | Some inv -> wto_descend_flow ax slevel f entry wc.wc_nfuel inv
   | None -> pflow_top)

type cfg_env = (Zarith_shim.z * pstore) list

(** val cfg_get : cfg_env -> Zarith_shim.z -> pstore **)

let cfg_get env v =
  match am_find v env with
  | Some ps -> ps
  | None -> pstore_empty

(** val cfg_set : Zarith_shim.z -> pstore -> cfg_env -> cfg_env **)

let cfg_set =
  am_add

(** val cfg_propagate_edges :
    actx -> int -> (Zarith_shim.z * pflow) list -> cfg_env -> cfg_env **)

let rec cfg_propagate_edges ax slevel edges env =
  match edges with
  | [] -> env
  | p :: r ->
    let (dst, pf) = p in
    let cur = cfg_get env dst in
    let next = flow_to_store ax slevel pf cur in
    cfg_propagate_edges ax slevel r (cfg_set dst next env)

(** val cfg_eval_vertex :
    actx -> int -> (Zarith_shim.z -> pstore -> (Zarith_shim.z * pflow) list)
    -> Zarith_shim.z -> cfg_env -> cfg_env **)

let cfg_eval_vertex ax slevel node_tr v env =
  cfg_propagate_edges ax slevel (node_tr v (cfg_get env v)) env

(** val wto_iter_component :
    actx -> int -> widen_config -> (cfg_env -> cfg_env) -> Zarith_shim.z ->
    int -> int -> cfg_env -> cfg_env **)

let rec wto_iter_component ax slevel wc step_body head iter0 fuel env =
  let prev = cfg_get env head in
  let env1 = step_body env in
  let curr = cfg_get env1 head in
  if pstore_is_included ax curr prev
  then env1
  else ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
          (fun _ ->
          let env_top = cfg_set head pstore_top env1 in step_body env_top)
          (fun k ->
          let next =
            if should_widen wc iter0
            then pstore_enforce_slevel ax slevel
                   (pstore_widen ax wc.wc_hints prev curr)
            else pstore_enforce_slevel ax slevel (pstore_join ax prev curr)
          in
          wto_iter_component ax slevel wc step_body head (Stdlib.succ iter0) k
            (cfg_set head next env1))
          fuel)

(** val wto_eval_elem :
    actx -> int -> widen_config -> (Zarith_shim.z -> pstore ->
    (Zarith_shim.z * pflow) list) -> Zarith_shim.z wto_elem -> cfg_env ->
    cfg_env **)

let rec wto_eval_elem ax slevel wc node_tr e env =
  match e with
  | WTOVertex v -> cfg_eval_vertex ax slevel node_tr v env
  | WTOComponent (head, body) ->
    let step_body = fun env0 ->
      let env1 = cfg_eval_vertex ax slevel node_tr head env0 in
      let rec eval_body ws en =
        match ws with
        | [] -> en
        | w :: wr -> eval_body wr (wto_eval_elem ax slevel wc node_tr w en)
      in eval_body body env1
    in
    wto_iter_component ax slevel wc step_body head 0 wc.wc_wfuel env

(** val wto_eval_list :
    actx -> int -> widen_config -> (Zarith_shim.z -> pstore ->
    (Zarith_shim.z * pflow) list) -> Zarith_shim.z wto -> cfg_env -> cfg_env **)

let rec wto_eval_list ax slevel wc node_tr ws env =
  match ws with
  | [] -> env
  | e :: r ->
    wto_eval_list ax slevel wc node_tr r
      (wto_eval_elem ax slevel wc node_tr e env)

(** val int_min_val : Zarith_shim.z -> bool -> Zarith_shim.z **)

let int_min_val bits = function
| true ->
  Zarith_shim.z_opp
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one))
| false -> Zarith_shim.z_zero

(** val int_max_val : Zarith_shim.z -> bool -> Zarith_shim.z **)

let int_max_val bits = function
| true ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one))
    Zarith_shim.z_one
| false ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits)
    Zarith_shim.z_one

(** val in_int_range : Zarith_shim.z -> bool -> Zarith_shim.z -> bool **)

let in_int_range bits signed0 x =
  (&&) (Zarith_shim.z_leb (int_min_val bits signed0) x)
    (Zarith_shim.z_leb x (int_max_val bits signed0))

(** val counter_at :
    Zarith_shim.z -> Zarith_shim.z -> int -> Zarith_shim.z **)

let counter_at init step i =
  Zarith_shim.z_add init
    (Zarith_shim.z_mul
      ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
        i)
      step)

(** val no_wraparound_b :
    Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z -> int -> bool **)

let no_wraparound_b bits signed0 init step k =
  (&&)
    ((&&) (Zarith_shim.z_leb Zarith_shim.z_one bits)
      (in_int_range bits signed0 init))
    (in_int_range bits signed0 (counter_at init step k))

(** val safe_unroll_precond_b : loop_bound_spec -> bool **)

let safe_unroll_precond_b spec =
  (&&)
    ((&&)
      ((&&) ((&&) (negb spec.lbs_is_volatile) (negb spec.lbs_may_alias))
        (negb spec.lbs_inner_modified))
      (Zarith_shim.z_leb Zarith_shim.z_one spec.lbs_bits))
    (negb (Zarith_shim.z_eqb spec.lbs_step Zarith_shim.z_zero))

(** val compute_trip_count : loop_bound_spec -> int option **)

let compute_trip_count spec =
  let init = spec.lbs_init in
  let bound = spec.lbs_bound in
  let step = spec.lbs_step in
  (match spec.lbs_cmp with
   | CmpLt ->
     if Zarith_shim.z_ltb Zarith_shim.z_zero step
     then if Zarith_shim.z_leb bound init
          then Some 0
          else Some
                 ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   (Zarith_shim.z_fdiv
                     (Zarith_shim.z_sub
                       (Zarith_shim.z_add (Zarith_shim.z_sub bound init) step)
                       Zarith_shim.z_one)
                     step))
     else None
   | CmpLe ->
     if Zarith_shim.z_ltb Zarith_shim.z_zero step
     then if Zarith_shim.z_ltb bound init
          then Some 0
          else Some
                 ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   (Zarith_shim.z_fdiv
                     (Zarith_shim.z_add (Zarith_shim.z_sub bound init) step)
                     step))
     else None
   | CmpGt ->
     if Zarith_shim.z_ltb step Zarith_shim.z_zero
     then let s = Zarith_shim.z_opp step in
          if Zarith_shim.z_leb init bound
          then Some 0
          else Some
                 ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   (Zarith_shim.z_fdiv
                     (Zarith_shim.z_sub
                       (Zarith_shim.z_add (Zarith_shim.z_sub init bound) s)
                       Zarith_shim.z_one)
                     s))
     else None
   | CmpGe ->
     if Zarith_shim.z_ltb step Zarith_shim.z_zero
     then let s = Zarith_shim.z_opp step in
          if Zarith_shim.z_ltb init bound
          then Some 0
          else Some
                 ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   (Zarith_shim.z_fdiv
                     (Zarith_shim.z_add (Zarith_shim.z_sub init bound) s) s))
     else None
   | CmpNe ->
     if Zarith_shim.z_eqb init bound
     then Some 0
     else if (&&)
               ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero step)
                 (Zarith_shim.z_ltb init bound))
               (Zarith_shim.z_eqb
                 (Zarith_shim.z_fmod (Zarith_shim.z_sub bound init) step)
                 Zarith_shim.z_zero)
          then Some
                 ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   (Zarith_shim.z_fdiv (Zarith_shim.z_sub bound init) step))
          else if (&&)
                    ((&&) (Zarith_shim.z_ltb step Zarith_shim.z_zero)
                      (Zarith_shim.z_ltb bound init))
                    (Zarith_shim.z_eqb
                      (Zarith_shim.z_fmod (Zarith_shim.z_sub init bound)
                        (Zarith_shim.z_opp step))
                      Zarith_shim.z_zero)
               then Some
                      ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                        (Zarith_shim.z_fdiv (Zarith_shim.z_sub init bound)
                          (Zarith_shim.z_opp step)))
               else None)

(** val auto_loop_unroll : loop_bound_spec -> int -> unroll_decision **)

let auto_loop_unroll spec limit =
  if safe_unroll_precond_b spec
  then (match compute_trip_count spec with
        | Some k ->
          if (&&) (Nat.leb k limit)
               (no_wraparound_b spec.lbs_bits spec.lbs_signed spec.lbs_init
                 spec.lbs_step k)
          then UDUnroll k
          else UDNoUnroll
        | None -> UDNoUnroll)
  else UDNoUnroll

type unroll_res = { ur_residual : pflow; ur_break : pflow; ur_return : 
                    pflow; ur_alarms : alarmset }

(** val unroll_prefix :
    actx -> int -> Zarith_shim.z -> (pflow -> pout) -> int -> pflow ->
    unroll_res **)

let rec unroll_prefix ax slevel loop_id iter_body k cur =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> { ur_residual = cur; ur_break = pflow_empty; ur_return =
    pflow_empty; ur_alarms = cur.pf_alarms })
    (fun k' ->
    if pflow_is_empty cur
    then { ur_residual = pflow_empty; ur_break = pflow_empty; ur_return =
           pflow_empty; ur_alarms = cur.pf_alarms }
    else let o = iter_body cur in
         let back =
           pflow_enforce_slevel ax slevel
             (pflow_incr_loop ax loop_id o.po_normal)
         in
         let rest = unroll_prefix ax slevel loop_id iter_body k' back in
         { ur_residual = rest.ur_residual; ur_break =
         (pflow_union ax o.po_break rest.ur_break); ur_return =
         (pflow_union ax o.po_return rest.ur_return); ur_alarms =
         (ts_as_join cur.pf_alarms (ts_as_join o.po_alarms rest.ur_alarms)) })
    k

(** val unroll_loop_abstract :
    actx -> part_policy -> Zarith_shim.z -> int -> (pflow -> Zarith_shim.z
    list) -> (pflow -> pout) -> pflow -> pout **)

let unroll_loop_abstract ax pol loop_id unroll_k dyn_hints iter_body entry =
  let slevel = pol.pp_slevel in
  let entered =
    pflow_enforce_slevel ax slevel
      (pflow_enter_loop ax loop_id
        ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
          unroll_k)
        entry)
  in
  let ur = unroll_prefix ax slevel loop_id iter_body unroll_k entered in
  let res_head = ur.ur_residual in
  let inv =
    if pflow_is_empty res_head
    then pflow_empty
    else wto_fixpoint_flow ax slevel pol.pp_widen dyn_hints (fun f ->
           (iter_body f).po_normal) res_head
  in
  let res_out = if pflow_is_empty inv then pout_bottom else iter_body inv in
  let raw_exit = pflow_union ax ur.ur_break res_out.po_break in
  let final_exit =
    if pol.pp_merge_after_loop
    then pflow_merge_after_loop ax loop_id raw_exit
    else raw_exit
  in
  let final_ret = pflow_union ax ur.ur_return res_out.po_return in
  let final_alarms =
    ts_as_join ur.ur_alarms (ts_as_join inv.pf_alarms res_out.po_alarms)
  in
  { po_normal = final_exit; po_break = pflow_empty; po_continue = pflow_empty;
  po_return = final_ret; po_alarms = final_alarms }

(** val pm_branch_split :
    eval_ops -> actx -> int -> Zarith_shim.z -> expr -> bucket_list ->
    (pflow * pflow) * alarmset **)

let rec pm_branch_split ops ax hsz site a = function
| [] -> ((pflow_empty, pflow_empty), (ASJust []))
| p :: r ->
  let (k, st) = p in
  let res1 = pm_branch_split ops ax hsz site a r in
  let pf_t = fst (fst res1) in
  let pf_f = snd (fst res1) in
  let al_r = snd res1 in
  let al_e = snd (ops.ev_expr ax site a st) in
  let st_t = st_add_alarms al_e (ops.ev_reduce ax true a st) in
  let st_f = st_add_alarms al_e (ops.ev_reduce ax false a st) in
  let kt =
    key_add_branch hsz
      (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site) k
  in
  let kf =
    key_add_branch hsz
      (Zarith_shim.z_add
        (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site)
        Zarith_shim.z_one)
      k
  in
  (((pflow_add ax kt st_t pf_t), (pflow_add ax kf st_f pf_f)),
  (ts_as_join al_e al_r))

(** val pflow_branch_split :
    eval_ops -> actx -> int -> Zarith_shim.z -> expr -> pflow ->
    (pflow * pflow) * alarmset **)

let pflow_branch_split ops ax hsz site a pf =
  let res1 = pm_branch_split ops ax hsz site a pf.pf_buckets in
  (((fst (fst res1)), (snd (fst res1))), (ts_as_join pf.pf_alarms (snd res1)))

(** val hints_of_cval : cval -> Zarith_shim.z list **)

let hints_of_cval cv =
  let (a, p) = eng_summary cv in
  (match a with
   | VKInt ->
     let (o, o0) = p in
     (match o with
      | Some lo ->
        (match o0 with
         | Some hi ->
           if Zarith_shim.z_eqb lo hi then lo :: [] else lo :: (hi :: [])
         | None -> lo :: [])
      | None -> (match o0 with
                 | Some hi -> hi :: []
                 | None -> []))
   | _ -> [])

(** val hints_of_temps : temp_map -> Zarith_shim.z list **)

let rec hints_of_temps = function
| [] -> []
| p :: r ->
  let (_, tv) = p in merge_hints (hints_of_cval tv.tv_val) (hints_of_temps r)

(** val pflow_extract_hints_buckets : bucket_list -> Zarith_shim.z list **)

let rec pflow_extract_hints_buckets = function
| [] -> []
| p :: r ->
  let (_, a) = p in
  (match a with
   | ASBottom -> pflow_extract_hints_buckets r
   | ASState (tm, _, _) ->
     merge_hints (hints_of_temps tm) (pflow_extract_hints_buckets r))

(** val pflow_extract_hints : pflow -> Zarith_shim.z list **)

let pflow_extract_hints pf =
  pflow_extract_hints_buckets pf.pf_buckets

(** val return_key_of_expr :
    eval_ops -> actx -> Zarith_shim.z -> expr option -> abs_state ->
    Zarith_shim.z option **)

let return_key_of_expr ops ax site opt_e st =
  match opt_e with
  | Some a ->
    let cv = fst (ops.ev_expr ax site a st) in
    let (a0, p) = eng_summary cv in
    (match a0 with
     | VKInt ->
       let (o, o0) = p in
       (match o with
        | Some lo ->
          (match o0 with
           | Some hi -> if Zarith_shim.z_eqb lo hi then Some lo else None
           | None -> None)
        | None -> None)
     | _ -> None)
  | None -> None

(** val ptransfer_stmt_g :
    eval_ops -> actx -> part_policy -> Zarith_shim.z -> statement -> pflow ->
    pout **)

let rec ptransfer_stmt_g ops ax pol site s pf =
  match s with
  | Sskip -> pout_normal pf pf.pf_alarms
  | Sassign (a1, a2) -> pflow_transfer ax (ts_assign ops ax site a1 a2) pf
  | Sset (id, a) -> pflow_transfer ax (ts_set ops ax site id a) pf
  | Ssequence (s1, s2) ->
    let o1 =
      ptransfer_stmt_g ops ax pol
        (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site) s1 pf
    in
    let n1 = pflow_enforce_slevel ax pol.pp_slevel o1.po_normal in
    let o2 =
      ptransfer_stmt_g ops ax pol
        (Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site)
          Zarith_shim.z_one)
        s2 n1
    in
    { po_normal = o2.po_normal; po_break =
    (pflow_union ax o1.po_break o2.po_break); po_continue =
    (pflow_union ax o1.po_continue o2.po_continue); po_return =
    (pflow_union ax o1.po_return o2.po_return); po_alarms =
    (ts_as_join o1.po_alarms o2.po_alarms) }
  | Sifthenelse (a, s1, s2) ->
    let sp = pflow_branch_split ops ax pol.pp_history_size site a pf in
    let pf_t = pflow_enforce_slevel ax pol.pp_slevel (fst (fst sp)) in
    let pf_f = pflow_enforce_slevel ax pol.pp_slevel (snd (fst sp)) in
    let al_c = snd sp in
    let o1 =
      ptransfer_stmt_g ops ax pol
        (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site) s1 pf_t
    in
    let o2 =
      ptransfer_stmt_g ops ax pol
        (Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site)
          Zarith_shim.z_one)
        s2 pf_f
    in
    let j = pout_join ax o1 o2 in
    { po_normal = (pflow_enforce_slevel ax pol.pp_slevel j.po_normal);
    po_break = j.po_break; po_continue = j.po_continue; po_return =
    j.po_return; po_alarms = (ts_as_join al_c j.po_alarms) }
  | Sloop (s1, s2) ->
    let iter_body = fun f ->
      let o1 =
        ptransfer_stmt_g ops ax pol
          (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site) s1 f
      in
      let cont1 =
        pflow_enforce_slevel ax pol.pp_slevel
          (pflow_union ax o1.po_normal o1.po_continue)
      in
      let o2 =
        ptransfer_stmt_g ops ax pol
          (Zarith_shim.z_add
            (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site)
            Zarith_shim.z_one)
          s2 cont1
      in
      { po_normal = (pflow_union ax o2.po_normal o2.po_continue); po_break =
      (pflow_union ax o1.po_break o2.po_break); po_continue = pflow_empty;
      po_return = (pflow_union ax o1.po_return o2.po_return); po_alarms =
      (ts_as_join o1.po_alarms o2.po_alarms) }
    in
    unroll_loop_abstract ax pol site pol.pp_auto_unroll_limit
      pflow_extract_hints iter_body pf
  | Sbreak -> pout_break pf pf.pf_alarms
  | Scontinue -> pout_continue pf pf.pf_alarms
  | Sreturn o ->
    (match o with
     | Some a ->
       let o0 = pflow_transfer ax (ts_return ops ax site a) pf in
       let ret_tagged =
         pflow_tag_return ax pol.pp_split_return
           (return_key_of_expr ops ax site (Some a)) o0.po_return
       in
       { po_normal = o0.po_normal; po_break = o0.po_break; po_continue =
       o0.po_continue; po_return = ret_tagged; po_alarms = o0.po_alarms }
     | None ->
       let ret_tagged =
         pflow_tag_return ax pol.pp_split_return (fun _ -> None) pf
       in
       pout_return ret_tagged pf.pf_alarms)
  | Slabel (_, s1) -> ptransfer_stmt_g ops ax pol site s1 pf
  | _ -> pout_top

(** val ptransfer_stmt :
    eval_ops -> actx -> part_policy -> Zarith_shim.z -> statement -> pflow ->
    pout **)

let ptransfer_stmt ops ax pol site s pf =
  ptransfer_stmt_g (ts_guard_ops ops) ax pol site s pf

(** val enum_range : Zarith_shim.z -> int -> Zarith_shim.z list **)

let rec enum_range lo count =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k ->
    lo :: (enum_range (Zarith_shim.z_add lo Zarith_shim.z_one) k))
    count

(** val cval_small_ints : int -> cval -> Zarith_shim.z list option **)

let cval_small_ints limit = function
| CVTop (_, _) -> None
| CVMap m ->
  (match m with
   | [] -> None
   | p :: l ->
     let (b, iv) = p in
     (match l with
      | [] ->
        if Zarith_shim.z_eqb b Zarith_shim.z_zero
        then (match iv with
              | ISet xs -> if Nat.leb (length xs) limit then Some xs else None
              | ITop t0 ->
                (match t0.min with
                 | Some lo ->
                   (match t0.max0 with
                    | Some hi ->
                      let span =
                        Zarith_shim.z_add (Zarith_shim.z_sub hi lo)
                          Zarith_shim.z_one
                      in
                      if (&&) (Zarith_shim.z_leb Zarith_shim.z_one span)
                           (Zarith_shim.z_leb span
                             ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                               limit))
                      then Some
                             (enum_range lo
                               ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                                 span))
                      else None
                    | None -> None)
                 | None -> None)
              | _ -> None)
        else None
      | _ :: _ -> None))

(** val eq_const_expr : expr -> Zarith_shim.z -> expr **)

let eq_const_expr e v =
  let c =
    match typeof e with
    | Tlong0 (_, _) -> Econst_long ((Int64.repr v), (typeof e))
    | _ -> Econst_int ((Int.repr v), (typeof e))
  in
  Ebinop (Oeq, e, c, (Tint0 (I32, Signed, noattr)))

(** val split_state_on_expr :
    eval_ops -> actx -> int -> expr -> abs_state ->
    (Zarith_shim.z * abs_state) list **)

let split_state_on_expr ops ax limit e st =
  let res1 = ops.ev_expr ax Zarith_shim.z_zero e st in
  let cv = fst res1 in
  let al = snd res1 in
  if ts_status_eqb
       (as_find (alarm_key AKInitialization Zarith_shim.z_zero) al) STTrue
  then (match cval_small_ints limit cv with
        | Some vs ->
          (match vs with
           | [] -> (Zarith_shim.z_zero, st) :: []
           | _ :: _ ->
             map (fun v -> (v,
               (ops.ev_reduce ax true (eq_const_expr e v) st))) vs)
        | None -> (Zarith_shim.z_zero, st) :: [])
  else (Zarith_shim.z_zero, st) :: []

(** val pflow_split_on_expr :
    eval_ops -> actx -> Zarith_shim.z -> int -> expr -> pflow -> pflow **)

let pflow_split_on_expr ops ax split_id limit e pf =
  pflow_split_values ax split_id (split_state_on_expr ops ax limit e) pf

type part_stmt =
| PSMini of mini_stmt
| PSSeq of part_stmt * part_stmt
| PSIf of mini_expr * part_stmt * part_stmt
| PSLoop of Zarith_shim.z option * part_stmt * part_stmt
| PSSlevel of Zarith_shim.z * part_stmt
| PSMergeAll
| PSSplit of Zarith_shim.z * Zarith_shim.z * mini_expr
| PSMerge of Zarith_shim.z
| PSSplitReturn of split_return_mode * part_stmt

(** val pol_with_slevel : part_policy -> int -> part_policy **)

let pol_with_slevel pol n0 =
  { pp_slevel = n0; pp_merge_after_loop = pol.pp_merge_after_loop;
    pp_history_size = pol.pp_history_size; pp_auto_unroll_limit =
    pol.pp_auto_unroll_limit; pp_split_return = pol.pp_split_return;
    pp_widen = pol.pp_widen }

(** val pol_with_split_return :
    part_policy -> split_return_mode -> part_policy **)

let pol_with_split_return pol m =
  { pp_slevel = pol.pp_slevel; pp_merge_after_loop = pol.pp_merge_after_loop;
    pp_history_size = pol.pp_history_size; pp_auto_unroll_limit =
    pol.pp_auto_unroll_limit; pp_split_return = m; pp_widen = pol.pp_widen }

(** val ptransfer_part_stmt :
    eval_ops -> actx -> part_policy -> Zarith_shim.z -> part_stmt -> pflow ->
    pout **)

let rec ptransfer_part_stmt ops ax pol site ps pf =
  match ps with
  | PSMini s -> ptransfer_stmt_g ops ax pol site (mini_stmt_to_clight s) pf
  | PSSeq (s1, s2) ->
    let o1 =
      ptransfer_part_stmt ops ax pol
        (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site) s1 pf
    in
    let n1 = pflow_enforce_slevel ax pol.pp_slevel o1.po_normal in
    let o2 =
      ptransfer_part_stmt ops ax pol
        (Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site)
          Zarith_shim.z_one)
        s2 n1
    in
    { po_normal = o2.po_normal; po_break =
    (pflow_union ax o1.po_break o2.po_break); po_continue =
    (pflow_union ax o1.po_continue o2.po_continue); po_return =
    (pflow_union ax o1.po_return o2.po_return); po_alarms =
    (ts_as_join o1.po_alarms o2.po_alarms) }
  | PSIf (cond, s1, s2) ->
    let a = mini_expr_to_clight cond in
    let sp = pflow_branch_split ops ax pol.pp_history_size site a pf in
    let pf_t = pflow_enforce_slevel ax pol.pp_slevel (fst (fst sp)) in
    let pf_f = pflow_enforce_slevel ax pol.pp_slevel (snd (fst sp)) in
    let al_c = snd sp in
    let o1 =
      ptransfer_part_stmt ops ax pol
        (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site) s1 pf_t
    in
    let o2 =
      ptransfer_part_stmt ops ax pol
        (Zarith_shim.z_add
          (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site)
          Zarith_shim.z_one)
        s2 pf_f
    in
    let j = pout_join ax o1 o2 in
    { po_normal = (pflow_enforce_slevel ax pol.pp_slevel j.po_normal);
    po_break = j.po_break; po_continue = j.po_continue; po_return =
    j.po_return; po_alarms = (ts_as_join al_c j.po_alarms) }
  | PSLoop (unroll_ov, s1, s2) ->
    let k =
      match unroll_ov with
      | Some n0 ->
        (fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
          n0
      | None -> pol.pp_auto_unroll_limit
    in
    let iter_body = fun f ->
      let o1 =
        ptransfer_part_stmt ops ax pol
          (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site) s1 f
      in
      let cont1 =
        pflow_enforce_slevel ax pol.pp_slevel
          (pflow_union ax o1.po_normal o1.po_continue)
      in
      let o2 =
        ptransfer_part_stmt ops ax pol
          (Zarith_shim.z_add
            (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) site)
            Zarith_shim.z_one)
          s2 cont1
      in
      { po_normal = (pflow_union ax o2.po_normal o2.po_continue); po_break =
      (pflow_union ax o1.po_break o2.po_break); po_continue = pflow_empty;
      po_return = (pflow_union ax o1.po_return o2.po_return); po_alarms =
      (ts_as_join o1.po_alarms o2.po_alarms) }
    in
    unroll_loop_abstract ax pol site k pflow_extract_hints iter_body pf
  | PSSlevel (n0, body) ->
    let pol' =
      pol_with_slevel pol
        ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
          n0)
    in
    let pf' =
      pflow_enforce_slevel ax
        ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
          n0)
        pf
    in
    ptransfer_part_stmt ops ax pol' site body pf'
  | PSMergeAll ->
    let merged = pflow_merge_all ax pf in pout_normal merged merged.pf_alarms
  | PSSplit (sid, lim, e) ->
    let sp =
      pflow_split_on_expr ops ax sid
        ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
          lim)
        (mini_expr_to_clight e) pf
    in
    let bounded = pflow_enforce_slevel ax pol.pp_slevel sp in
    pout_normal bounded bounded.pf_alarms
  | PSMerge sid ->
    let merged = pflow_merge_split ax sid pf in
    pout_normal merged merged.pf_alarms
  | PSSplitReturn (m, body) ->
    ptransfer_part_stmt ops ax (pol_with_split_return pol m) site body pf

type api_part_config = { apc_engine : api_config; apc_slevel : Zarith_shim.z;
                         apc_merge_after_loop : bool;
                         apc_history_size : Zarith_shim.z;
                         apc_auto_unroll_limit : Zarith_shim.z;
                         apc_split_return : split_return_mode;
                         apc_widen_delay : Zarith_shim.z;
                         apc_widen_period : Zarith_shim.z }

(** val api_p_policy : api_part_config -> part_policy **)

let api_p_policy cfg =
  { pp_slevel =
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      cfg.apc_slevel);
    pp_merge_after_loop = cfg.apc_merge_after_loop; pp_history_size =
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      cfg.apc_history_size);
    pp_auto_unroll_limit =
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      cfg.apc_auto_unroll_limit);
    pp_split_return = cfg.apc_split_return; pp_widen = { wc_delay =
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      cfg.apc_widen_delay);
    wc_period =
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      cfg.apc_widen_period);
    wc_hints = cfg.apc_engine.ac_hints; wc_wfuel =
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      cfg.apc_engine.ac_wfuel);
    wc_nfuel =
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      cfg.apc_engine.ac_nfuel) } }

(** val api_p_actx : api_part_config -> actx **)

let api_p_actx cfg =
  api_actx cfg.apc_engine

(** val api_p_sanitize_flow : api_part_config -> pflow -> pflow **)

let api_p_sanitize_flow cfg pf =
  pflow_sanitize (api_p_actx cfg) pf

(** val api_p_sanitize_store : api_part_config -> pstore -> pstore **)

let api_p_sanitize_store cfg ps =
  pstore_sanitize (api_p_actx cfg) ps

(** val api_p_init_flow :
    api_part_config -> api_temp list -> api_cell list -> pflow **)

let api_p_init_flow cfg temps cells =
  pflow_singleton part_key_empty (api_init_state cfg.apc_engine temps cells)

(** val api_p_init_store :
    api_part_config -> api_temp list -> api_cell list -> pstore **)

let api_p_init_store cfg temps cells =
  pstore_singleton part_key_empty (api_init_state cfg.apc_engine temps cells)

(** val api_p_flow_empty : pflow **)

let api_p_flow_empty =
  pflow_empty

(** val api_p_flow_top : pflow **)

let api_p_flow_top =
  pflow_top

(** val api_p_store_empty : pstore **)

let api_p_store_empty =
  pstore_empty

(** val api_p_store_top : pstore **)

let api_p_store_top =
  pstore_top

(** val api_p_store_add :
    api_part_config -> part_key -> abs_state -> pstore -> pstore **)

let api_p_store_add cfg k st ps =
  pstore_add (api_p_actx cfg) k (api_sanitize cfg.apc_engine st)
    (api_p_sanitize_store cfg ps)

(** val api_p_store_join : api_part_config -> pstore -> pstore -> pstore **)

let api_p_store_join cfg p1 p2 =
  pstore_join (api_p_actx cfg) (api_p_sanitize_store cfg p1)
    (api_p_sanitize_store cfg p2)

(** val api_p_store_widen : api_part_config -> pstore -> pstore -> pstore **)

let api_p_store_widen cfg p1 p2 =
  pstore_widen (api_p_actx cfg) cfg.apc_engine.ac_hints
    (api_p_sanitize_store cfg p1) (api_p_sanitize_store cfg p2)

(** val api_p_store_narrow : api_part_config -> pstore -> pstore -> pstore **)

let api_p_store_narrow cfg p1 p2 =
  pstore_narrow (api_p_actx cfg) (api_p_sanitize_store cfg p1)
    (api_p_sanitize_store cfg p2)

(** val api_p_store_is_included :
    api_part_config -> pstore -> pstore -> bool **)

let api_p_store_is_included cfg p1 p2 =
  pstore_is_included (api_p_actx cfg) (api_p_sanitize_store cfg p1)
    (api_p_sanitize_store cfg p2)

(** val api_p_store_collapse : api_part_config -> pstore -> abs_state **)

let api_p_store_collapse cfg ps =
  pstore_collapse (api_p_actx cfg) (api_p_sanitize_store cfg ps)

(** val api_p_store_enforce_slevel :
    api_part_config -> Zarith_shim.z -> pstore -> pstore **)

let api_p_store_enforce_slevel cfg budget ps =
  pstore_enforce_slevel (api_p_actx cfg)
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      budget)
    (api_p_sanitize_store cfg ps)

(** val api_p_store_card : pstore -> Zarith_shim.z **)

let api_p_store_card ps =
  (let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
    (pstore_card ps)

(** val api_p_store_is_empty : pstore -> bool **)

let api_p_store_is_empty =
  pstore_is_empty

(** val api_p_flow_add :
    api_part_config -> part_key -> abs_state -> pflow -> pflow **)

let api_p_flow_add cfg k st pf =
  pflow_add (api_p_actx cfg) k (api_sanitize cfg.apc_engine st)
    (api_p_sanitize_flow cfg pf)

(** val api_p_flow_union : api_part_config -> pflow -> pflow -> pflow **)

let api_p_flow_union cfg f1 f2 =
  pflow_union (api_p_actx cfg) (api_p_sanitize_flow cfg f1)
    (api_p_sanitize_flow cfg f2)

(** val api_p_flow_widen : api_part_config -> pflow -> pflow -> pflow **)

let api_p_flow_widen cfg f1 f2 =
  pflow_widen (api_p_actx cfg) cfg.apc_engine.ac_hints
    (api_p_sanitize_flow cfg f1) (api_p_sanitize_flow cfg f2)

(** val api_p_flow_narrow : api_part_config -> pflow -> pflow -> pflow **)

let api_p_flow_narrow cfg f1 f2 =
  pflow_narrow (api_p_actx cfg) (api_p_sanitize_flow cfg f1)
    (api_p_sanitize_flow cfg f2)

(** val api_p_flow_is_included : api_part_config -> pflow -> pflow -> bool **)

let api_p_flow_is_included cfg f1 f2 =
  pflow_is_included (api_p_actx cfg) (api_p_sanitize_flow cfg f1)
    (api_p_sanitize_flow cfg f2)

(** val api_p_flow_collapse : api_part_config -> pflow -> abs_state **)

let api_p_flow_collapse cfg pf =
  pflow_collapse (api_p_actx cfg) (api_p_sanitize_flow cfg pf)

(** val api_p_flow_enforce_slevel :
    api_part_config -> Zarith_shim.z -> pflow -> pflow **)

let api_p_flow_enforce_slevel cfg budget pf =
  pflow_enforce_slevel (api_p_actx cfg)
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      budget)
    (api_p_sanitize_flow cfg pf)

(** val api_p_flow_ration :
    api_part_config -> Zarith_shim.z -> pflow -> pflow **)

let api_p_flow_ration cfg budget pf =
  pflow_ration (api_p_actx cfg)
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      budget)
    (api_p_sanitize_flow cfg pf)

(** val api_p_flow_split_branch :
    api_part_config -> Zarith_shim.z -> pflow -> pflow **)

let api_p_flow_split_branch cfg b pf =
  pflow_split_branch (api_p_actx cfg)
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      cfg.apc_history_size)
    b (api_p_sanitize_flow cfg pf)

(** val api_p_flow_split_on_expr :
    api_part_config -> Zarith_shim.z -> Zarith_shim.z -> mini_expr -> pflow ->
    pflow **)

let api_p_flow_split_on_expr cfg split_id limit e pf =
  pflow_split_on_expr (ts_guard_ops eng_ops) (api_p_actx cfg) split_id
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      limit)
    (mini_expr_to_clight e) (api_p_sanitize_flow cfg pf)

(** val api_p_flow_merge_split :
    api_part_config -> Zarith_shim.z -> pflow -> pflow **)

let api_p_flow_merge_split cfg split_id pf =
  pflow_merge_split (api_p_actx cfg) split_id (api_p_sanitize_flow cfg pf)

(** val api_p_flow_merge_all : api_part_config -> pflow -> pflow **)

let api_p_flow_merge_all cfg pf =
  pflow_merge_all (api_p_actx cfg) (api_p_sanitize_flow cfg pf)

(** val api_p_flow_merge_after_loop :
    api_part_config -> Zarith_shim.z -> pflow -> pflow **)

let api_p_flow_merge_after_loop cfg loop_id pf =
  pflow_merge_after_loop (api_p_actx cfg) loop_id (api_p_sanitize_flow cfg pf)

(** val api_p_flow_tag_return :
    api_part_config -> mini_expr option -> pflow -> pflow **)

let api_p_flow_tag_return cfg opt_e pf =
  let oe = option_map1 mini_expr_to_clight opt_e in
  pflow_tag_return (api_p_actx cfg) cfg.apc_split_return
    (return_key_of_expr (ts_guard_ops eng_ops) (api_p_actx cfg)
      Zarith_shim.z_zero oe)
    (api_p_sanitize_flow cfg pf)

(** val api_p_flow_card : pflow -> Zarith_shim.z **)

let api_p_flow_card pf =
  (let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
    (pflow_card pf)

(** val api_p_flow_is_empty : pflow -> bool **)

let api_p_flow_is_empty =
  pflow_is_empty

(** val api_p_flow_to_store : api_part_config -> pflow -> pstore -> pstore **)

let api_p_flow_to_store cfg pf ps =
  flow_to_store (api_p_actx cfg)
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      cfg.apc_slevel)
    (api_p_sanitize_flow cfg pf) (api_p_sanitize_store cfg ps)

(** val api_p_store_to_flow : pstore -> pflow **)

let api_p_store_to_flow =
  store_to_flow

(** val api_p_auto_loop_unroll :
    loop_bound_spec -> Zarith_shim.z -> unroll_decision **)

let api_p_auto_loop_unroll spec limit =
  auto_loop_unroll spec
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      limit)

(** val api_p_compute_trip_count : loop_bound_spec -> Zarith_shim.z option **)

let api_p_compute_trip_count spec =
  option_map1
    (let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
    (compute_trip_count spec)

(** val api_p_no_wraparound :
    Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z
    -> bool **)

let api_p_no_wraparound bits signed0 init step k =
  no_wraparound_b bits signed0 init step
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      k)

(** val api_p_should_widen :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_p_should_widen delay period iter0 =
  should_widen { wc_delay =
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      delay);
    wc_period =
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      period);
    wc_hints = []; wc_wfuel = 0; wc_nfuel = 0 }
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      iter0)

(** val api_p_wto_fixpoint_flow :
    api_part_config -> (pflow -> pflow) -> pflow -> pflow **)

let api_p_wto_fixpoint_flow cfg f entry =
  wto_fixpoint_flow (api_p_actx cfg)
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      cfg.apc_slevel)
    (api_p_policy cfg).pp_widen pflow_extract_hints (fun f0 ->
    api_p_sanitize_flow cfg (f f0)) (api_p_sanitize_flow cfg entry)

(** val api_p_wto_eval :
    api_part_config -> (Zarith_shim.z -> pstore -> (Zarith_shim.z * pflow)
    list) -> Zarith_shim.z wto -> cfg_env -> cfg_env **)

let api_p_wto_eval cfg node_tr w env =
  wto_eval_list (api_p_actx cfg)
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      cfg.apc_slevel)
    (api_p_policy cfg).pp_widen (fun n0 ps ->
    map (fun ef -> ((fst ef), (api_p_sanitize_flow cfg (snd ef))))
      (node_tr n0 ps))
    w env

(** val api_p_transfer_stmt :
    api_part_config -> Zarith_shim.z -> mini_stmt -> pflow -> pout **)

let api_p_transfer_stmt cfg site s pf =
  ptransfer_stmt eng_ops (api_p_actx cfg) (api_p_policy cfg) site
    (mini_stmt_to_clight s) (api_p_sanitize_flow cfg pf)

(** val api_p_analyze : api_part_config -> mini_stmt -> pflow -> pout **)

let api_p_analyze cfg s pf =
  api_p_transfer_stmt cfg Zarith_shim.z_one s pf

(** val api_p_analyze_part : api_part_config -> part_stmt -> pflow -> pout **)

let api_p_analyze_part cfg ps pf =
  ptransfer_part_stmt (ts_guard_ops eng_ops) (api_p_actx cfg)
    (api_p_policy cfg) Zarith_shim.z_one ps (api_p_sanitize_flow cfg pf)

(** val api_p_out_normal : pout -> pflow **)

let api_p_out_normal o =
  o.po_normal

(** val api_p_out_break : pout -> pflow **)

let api_p_out_break o =
  o.po_break

(** val api_p_out_continue : pout -> pflow **)

let api_p_out_continue o =
  o.po_continue

(** val api_p_out_return : pout -> pflow **)

let api_p_out_return o =
  o.po_return

(** val api_p_out_alarms : pout -> alarmset **)

let api_p_out_alarms o =
  o.po_alarms

(** val api_p_obs_flow_temp :
    api_part_config -> pflow -> Zarith_shim.z -> api_obs **)

let api_p_obs_flow_temp cfg pf id =
  api_obs_temp (api_p_flow_collapse cfg pf) id

(** val api_p_obs_flow_buckets_temp :
    pflow -> Zarith_shim.z -> api_obs list **)

let api_p_obs_flow_buckets_temp pf id =
  map (fun kv -> api_obs_temp (snd kv) id) pf.pf_buckets

(** val api_p_obs_flow_cell :
    api_part_config -> pflow -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool -> api_obs **)

let api_p_obs_flow_cell cfg pf b ofs sz sg =
  api_obs_cell cfg.apc_engine (api_p_flow_collapse cfg pf) b ofs sz sg

(** val api_p_key_empty : part_key **)

let api_p_key_empty =
  part_key_empty

(** val api_p_as_is_empty : alarmset -> bool **)

let api_p_as_is_empty =
  api_as_is_empty

(** val api_p_as_only_true : alarmset -> bool **)

let api_p_as_only_true =
  api_as_only_true

(** val api_p_as_find : Zarith_shim.z -> alarmset -> alarm_status **)

let api_p_as_find =
  api_as_find

(** val api_p_alarm_key : alarm_kind -> Zarith_shim.z -> Zarith_shim.z **)

let api_p_alarm_key =
  api_alarm_key

(** val api_p_alarm_list : alarmset -> (Zarith_shim.z * alarm_status) list **)

let api_p_alarm_list =
  api_alarm_list

(** val api_p_exported_ops : Zarith_shim.z **)

let api_p_exported_ops =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
