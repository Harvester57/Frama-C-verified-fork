
(** val xorb : bool -> bool -> bool **)

let xorb b1 b2 =
  if b1 then if b2 then false else true else b2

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

(** val compOpp : int -> int **)

let compOpp r =
  (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
    (fun _ -> 0)
    (fun _ -> 1)
    (fun _ -> (-1))
    r

type 'a sig0 = 'a
  (* singleton inductive, whose constructor was exist *)



(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Nat =
 struct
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

  (** val ltb : int -> int -> bool **)

  let ltb n0 m =
    leb (Stdlib.succ n0) m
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

  (** val iter : ('a1 -> 'a1) -> 'a1 -> Zarith_shim.z -> 'a1 **)

  let rec iter f x n0 =
    Zarith_shim.z_pos_case
      (fun n' -> f (iter f (iter f x n') n'))
      (fun n' -> iter f (iter f x n') n')
      (fun _ -> f x)
      n0

  (** val div2 : Zarith_shim.z -> Zarith_shim.z **)

  let div2 p =
    Zarith_shim.z_pos_case
      (fun p0 -> p0)
      (fun p0 -> p0)
      (fun _ -> Zarith_shim.z_one)
      p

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

  (** val square : Zarith_shim.z -> Zarith_shim.z **)

  let rec square p =
    Zarith_shim.z_pos_case
      (fun p0 -> Zarith_shim.z_2p1 (Zarith_shim.z_2p
      (Zarith_shim.z_add (square p0) p0)))
      (fun p0 -> Zarith_shim.z_2p (Zarith_shim.z_2p (square p0)))
      (fun _ -> Zarith_shim.z_one)
      p

  (** val shiftr_nat : Zarith_shim.z -> int -> Zarith_shim.z **)

  let rec shiftr_nat p n0 =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> p)
      (fun n1 -> div2 (shiftr_nat p n1))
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
  (** val to_nat : Zarith_shim.z -> int **)

  let to_nat z0 =
    Zarith_shim.z_case
      (fun _ -> 0)
      (fun p -> Pos.to_nat p)
      (fun _ -> 0)
      z0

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

  (** val log2_up : Zarith_shim.z -> Zarith_shim.z **)

  let log2_up a =
    (fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
      (fun _ -> Zarith_shim.z_zero)
      (fun _ ->
      Zarith_shim.z_succ (Zarith_shim.z_log2 (Zarith_shim.z_pred a)))
      (fun _ -> Zarith_shim.z_zero)
      (Zarith_shim.z_compare Zarith_shim.z_one a)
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

(** val nth : int -> 'a1 list -> 'a1 -> 'a1 **)

let rec nth n0 l default =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> match l with
              | [] -> default
              | x :: _ -> x)
    (fun m -> match l with
              | [] -> default
              | _ :: l' -> nth m l' default)
    n0

(** val nth_error : 'a1 list -> int -> 'a1 option **)

let rec nth_error l n0 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> match l with
              | [] -> None
              | x :: _ -> Some x)
    (fun n1 -> match l with
               | [] -> None
               | _ :: l' -> nth_error l' n1)
    n0

(** val fold_right : ('a2 -> 'a1 -> 'a1) -> 'a1 -> 'a2 list -> 'a1 **)

let rec fold_right f a0 = function
| [] -> a0
| b :: l0 -> f b (fold_right f a0 l0)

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

(** val ikind_eqb : ikind -> ikind -> bool **)

let ikind_eqb a b =
  match a with
  | IBool -> (match b with
              | IBool -> true
              | _ -> false)
  | IChar -> (match b with
              | IChar -> true
              | _ -> false)
  | ISChar -> (match b with
               | ISChar -> true
               | _ -> false)
  | IUChar -> (match b with
               | IUChar -> true
               | _ -> false)
  | IShort -> (match b with
               | IShort -> true
               | _ -> false)
  | IUShort -> (match b with
                | IUShort -> true
                | _ -> false)
  | IInt -> (match b with
             | IInt -> true
             | _ -> false)
  | IUInt -> (match b with
              | IUInt -> true
              | _ -> false)
  | ILong -> (match b with
              | ILong -> true
              | _ -> false)
  | IULong -> (match b with
               | IULong -> true
               | _ -> false)
  | ILongLong -> (match b with
                  | ILongLong -> true
                  | _ -> false)
  | IULongLong -> (match b with
                   | IULongLong -> true
                   | _ -> false)

(** val fkind_eqb : fkind -> fkind -> bool **)

let fkind_eqb a b =
  match a with
  | FFloat -> (match b with
               | FFloat -> true
               | FDouble -> false)
  | FDouble -> (match b with
                | FFloat -> false
                | FDouble -> true)

(** val all_ikinds : ikind list **)

let all_ikinds =
  IBool :: (IChar :: (ISChar :: (IUChar :: (IShort :: (IUShort :: (IInt :: (IUInt :: (ILong :: (IULong :: (ILongLong :: (IULongLong :: [])))))))))))

type machdep = { md_size_short : Zarith_shim.z; md_size_int : Zarith_shim.z;
                 md_size_long : Zarith_shim.z;
                 md_size_longlong : Zarith_shim.z;
                 md_size_ptr : Zarith_shim.z; md_size_float : Zarith_shim.z;
                 md_size_double : Zarith_shim.z;
                 md_align_short : Zarith_shim.z; md_align_int : Zarith_shim.z;
                 md_align_long : Zarith_shim.z;
                 md_align_longlong : Zarith_shim.z;
                 md_align_ptr : Zarith_shim.z; md_align_float : Zarith_shim.z;
                 md_align_double : Zarith_shim.z; md_char_signed : bool;
                 md_little_endian : bool }

(** val x86_64 : machdep **)

let x86_64 =
  { md_size_short = (Zarith_shim.z_2p Zarith_shim.z_one); md_size_int =
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)); md_size_long =
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))); md_size_longlong = (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))); md_size_ptr =
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))); md_size_float = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)); md_size_double = (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))); md_align_short = (Zarith_shim.z_2p
    Zarith_shim.z_one); md_align_int = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)); md_align_long = (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))); md_align_longlong =
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))); md_align_ptr = (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))); md_align_float = (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)); md_align_double = (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))); md_char_signed =
    true; md_little_endian = true }

(** val x86_32 : machdep **)

let x86_32 =
  { md_size_short = (Zarith_shim.z_2p Zarith_shim.z_one); md_size_int =
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)); md_size_long =
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one));
    md_size_longlong = (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))); md_size_ptr = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)); md_size_float = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)); md_size_double = (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one))); md_align_short = (Zarith_shim.z_2p
    Zarith_shim.z_one); md_align_int = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)); md_align_long = (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)); md_align_longlong = (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)); md_align_ptr = (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)); md_align_float = (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)); md_align_double = (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)); md_char_signed = true;
    md_little_endian = true }

(** val ik_size : machdep -> ikind -> Zarith_shim.z **)

let ik_size md = function
| IShort -> md.md_size_short
| IUShort -> md.md_size_short
| IInt -> md.md_size_int
| IUInt -> md.md_size_int
| ILong -> md.md_size_long
| IULong -> md.md_size_long
| ILongLong -> md.md_size_longlong
| IULongLong -> md.md_size_longlong
| _ -> Zarith_shim.z_one

(** val ik_align : machdep -> ikind -> Zarith_shim.z **)

let ik_align md = function
| IShort -> md.md_align_short
| IUShort -> md.md_align_short
| IInt -> md.md_align_int
| IUInt -> md.md_align_int
| ILong -> md.md_align_long
| IULong -> md.md_align_long
| ILongLong -> md.md_align_longlong
| IULongLong -> md.md_align_longlong
| _ -> Zarith_shim.z_one

(** val ik_bits : machdep -> ikind -> Zarith_shim.z **)

let ik_bits md k =
  Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))) (ik_size md k)

(** val ik_signed : machdep -> ikind -> bool **)

let ik_signed md = function
| IChar -> md.md_char_signed
| ISChar -> true
| IShort -> true
| IInt -> true
| ILong -> true
| ILongLong -> true
| _ -> false

(** val rank : ikind -> Zarith_shim.z **)

let rank = function
| IBool -> Zarith_shim.z_zero
| IShort -> (Zarith_shim.z_2p Zarith_shim.z_one)
| IUShort -> (Zarith_shim.z_2p Zarith_shim.z_one)
| IInt -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| IUInt -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| ILong -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| IULong -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| ILongLong -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| IULongLong -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
| _ -> Zarith_shim.z_one

(** val unsigned_of : ikind -> ikind **)

let unsigned_of k = match k with
| IChar -> IUChar
| ISChar -> IUChar
| IShort -> IUShort
| IInt -> IUInt
| ILong -> IULong
| ILongLong -> IULongLong
| _ -> k

(** val bits_min : Zarith_shim.z -> bool -> Zarith_shim.z **)

let bits_min w = function
| true ->
  Zarith_shim.z_opp
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub w Zarith_shim.z_one))
| false -> Zarith_shim.z_zero

(** val bits_max : Zarith_shim.z -> bool -> Zarith_shim.z **)

let bits_max w = function
| true ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub w Zarith_shim.z_one))
    Zarith_shim.z_one
| false ->
  Zarith_shim.z_sub (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) w)
    Zarith_shim.z_one

(** val ik_min : machdep -> ikind -> Zarith_shim.z **)

let ik_min md k = match k with
| IBool -> Zarith_shim.z_zero
| _ -> bits_min (ik_bits md k) (ik_signed md k)

(** val ik_max : machdep -> ikind -> Zarith_shim.z **)

let ik_max md k = match k with
| IBool -> Zarith_shim.z_one
| _ -> bits_max (ik_bits md k) (ik_signed md k)

(** val in_ik : machdep -> ikind -> Zarith_shim.z -> bool **)

let in_ik md k v =
  (&&) (Zarith_shim.z_leb (ik_min md k) v) (Zarith_shim.z_leb v (ik_max md k))

(** val wrap_bits :
    Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z **)

let wrap_bits w s v =
  if s
  then Zarith_shim.z_sub
         (Zarith_shim.z_fmod
           (Zarith_shim.z_add v
             (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
               (Zarith_shim.z_sub w Zarith_shim.z_one)))
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) w))
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub w Zarith_shim.z_one))
  else Zarith_shim.z_fmod v
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) w)

(** val conv_ik : machdep -> ikind -> Zarith_shim.z -> Zarith_shim.z **)

let conv_ik md k v =
  match k with
  | IBool ->
    if Zarith_shim.z_eqb v Zarith_shim.z_zero
    then Zarith_shim.z_zero
    else Zarith_shim.z_one
  | _ -> wrap_bits (ik_bits md k) (ik_signed md k) v

type atype =
| AInt of ikind
| ABit of ikind * Zarith_shim.z
| AFloat of fkind

(** val atype_eqb : atype -> atype -> bool **)

let atype_eqb a b =
  match a with
  | AInt k1 -> (match b with
                | AInt k2 -> ikind_eqb k1 k2
                | _ -> false)
  | ABit (k1, w1) ->
    (match b with
     | ABit (k2, w2) -> (&&) (ikind_eqb k1 k2) (Zarith_shim.z_eqb w1 w2)
     | _ -> false)
  | AFloat f1 -> (match b with
                  | AFloat f2 -> fkind_eqb f1 f2
                  | _ -> false)

(** val is_integral : atype -> bool **)

let is_integral = function
| AFloat _ -> false
| _ -> true

(** val at_min : machdep -> atype -> Zarith_shim.z **)

let at_min md = function
| AInt k -> ik_min md k
| ABit (k, w) ->
  (match k with
   | IBool -> Zarith_shim.z_zero
   | _ -> bits_min w (ik_signed md k))
| AFloat _ -> Zarith_shim.z_zero

(** val at_max : machdep -> atype -> Zarith_shim.z **)

let at_max md = function
| AInt k -> ik_max md k
| ABit (k, w) ->
  (match k with
   | IBool -> Zarith_shim.z_one
   | _ -> bits_max w (ik_signed md k))
| AFloat _ -> Zarith_shim.z_zero

(** val int_bits : machdep -> Zarith_shim.z **)

let int_bits md =
  ik_bits md IInt

(** val promote_ik : machdep -> ikind -> ikind **)

let promote_ik md k =
  if Zarith_shim.z_ltb (rank k) (rank IInt)
  then if Zarith_shim.z_leb (ik_max md k) (ik_max md IInt)
       then IInt
       else IUInt
  else k

(** val integer_promotion : machdep -> atype -> atype **)

let integer_promotion md = function
| AInt k -> AInt (promote_ik md k)
| ABit (k, w) ->
  if Zarith_shim.z_ltb w (int_bits md)
  then AInt IInt
  else if Zarith_shim.z_eqb w (int_bits md)
       then if ik_signed md k then AInt IInt else AInt IUInt
       else AInt (promote_ik md k)
| AFloat f -> AFloat f

(** val promoted_kind : machdep -> atype -> ikind **)

let promoted_kind md t =
  match integer_promotion md t with
  | AInt k -> k
  | _ -> IInt

(** val uac_kinds : machdep -> ikind -> ikind -> ikind **)

let uac_kinds md k1 k2 =
  if ikind_eqb k1 k2
  then k1
  else if eqb (ik_signed md k1) (ik_signed md k2)
       then if Zarith_shim.z_ltb (rank k1) (rank k2) then k2 else k1
       else if ik_signed md k1
            then if Zarith_shim.z_leb (rank k1) (rank k2)
                 then k2
                 else if Zarith_shim.z_leb (ik_max md k2) (ik_max md k1)
                      then k1
                      else unsigned_of k1
            else if Zarith_shim.z_leb (rank k2) (rank k1)
                 then k1
                 else if Zarith_shim.z_leb (ik_max md k1) (ik_max md k2)
                      then k2
                      else unsigned_of k2

(** val usual_arith_conv : machdep -> atype -> atype -> atype **)

let usual_arith_conv md t1 t2 =
  match t1 with
  | AFloat f ->
    (match f with
     | FFloat -> (match t2 with
                  | AFloat f0 -> AFloat f0
                  | _ -> AFloat FFloat)
     | FDouble -> AFloat FDouble)
  | _ ->
    (match t2 with
     | AFloat f -> AFloat f
     | _ -> AInt (uac_kinds md (promoted_kind md t1) (promoted_kind md t2)))

(** val arith_conv_upstream : machdep -> ikind -> ikind -> ikind **)

let arith_conv_upstream md k1 k2 =
  let bits = ik_bits md in
  let sgn = ik_signed md in
  (match k1 with
   | IUInt ->
     (match k2 with
      | ILong ->
        if Zarith_shim.z_leb (bits ILong) (bits IUInt) then IULong else k2
      | IULong -> k2
      | ILongLong ->
        if (&&) (Zarith_shim.z_leb (bits ILongLong) (bits k1)) (negb (sgn k1))
        then IULongLong
        else k2
      | IULongLong -> k2
      | _ -> k1)
   | ILong ->
     (match k2 with
      | IUInt ->
        if Zarith_shim.z_leb (bits ILong) (bits IUInt) then IULong else k1
      | IULong -> k2
      | ILongLong ->
        if (&&) (Zarith_shim.z_leb (bits ILongLong) (bits k1)) (negb (sgn k1))
        then IULongLong
        else k2
      | IULongLong -> k2
      | _ -> k1)
   | IULong ->
     (match k2 with
      | ILongLong ->
        if (&&) (Zarith_shim.z_leb (bits ILongLong) (bits k1)) (negb (sgn k1))
        then IULongLong
        else k2
      | IULongLong -> k2
      | _ -> k1)
   | ILongLong ->
     (match k2 with
      | IULongLong -> k2
      | _ ->
        if (&&) (Zarith_shim.z_leb (bits ILongLong) (bits k2)) (negb (sgn k2))
        then IULongLong
        else k1)
   | IULongLong -> k1
   | _ ->
     (match k2 with
      | IUInt -> k2
      | ILong -> k2
      | IULong -> k2
      | ILongLong ->
        if (&&) (Zarith_shim.z_leb (bits ILongLong) (bits k1)) (negb (sgn k1))
        then IULongLong
        else k2
      | IULongLong -> k2
      | _ -> IInt))

(** val literal_candidates : bool -> bool -> Zarith_shim.z -> ikind list **)

let literal_candidates decimal u nl =
  if u
  then (Zarith_shim.z_case
          (fun _ -> IUInt :: (IULong :: (IULongLong :: [])))
          (fun p ->
          Zarith_shim.z_pos_case
            (fun _ -> IULongLong :: [])
            (fun _ -> IULongLong :: [])
            (fun _ -> IULong :: (IULongLong :: []))
            p)
          (fun _ -> IULongLong :: [])
          nl)
  else (Zarith_shim.z_case
          (fun _ ->
          if decimal
          then IInt :: (ILong :: (ILongLong :: []))
          else IInt :: (IUInt :: (ILong :: (IULong :: (ILongLong :: (IULongLong :: []))))))
          (fun p ->
          Zarith_shim.z_pos_case
            (fun _ ->
            if decimal
            then ILongLong :: []
            else ILongLong :: (IULongLong :: []))
            (fun _ ->
            if decimal
            then ILongLong :: []
            else ILongLong :: (IULongLong :: []))
            (fun _ ->
            if decimal
            then ILong :: (ILongLong :: [])
            else ILong :: (IULong :: (ILongLong :: (IULongLong :: []))))
            p)
          (fun _ ->
          if decimal then ILongLong :: [] else ILongLong :: (IULongLong :: []))
          nl)

(** val first_fit : machdep -> Zarith_shim.z -> ikind list -> ikind option **)

let rec first_fit md v = function
| [] -> None
| k :: r -> if in_ik md k v then Some k else first_fit md v r

(** val literal_type :
    machdep -> Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> ikind option **)

let literal_type md v decimal u nl =
  first_fit md v (literal_candidates decimal u nl)

(** val need_cast_upstream : atype -> atype -> bool **)

let need_cast_upstream t1 t2 =
  negb (atype_eqb t1 t2)

(** val conv_at : machdep -> atype -> Zarith_shim.z -> Zarith_shim.z **)

let conv_at md t v =
  match t with
  | AInt k -> conv_ik md k v
  | ABit (k, w) ->
    (match k with
     | IBool ->
       if Zarith_shim.z_eqb v Zarith_shim.z_zero
       then Zarith_shim.z_zero
       else Zarith_shim.z_one
     | _ -> wrap_bits w (ik_signed md k) v)
  | AFloat _ -> v

(** val range_included : machdep -> atype -> atype -> bool **)

let range_included md t1 t2 =
  (&&)
    ((&&) ((&&) (is_integral t1) (is_integral t2))
      (Zarith_shim.z_leb (at_min md t2) (at_min md t1)))
    (Zarith_shim.z_leb (at_max md t1) (at_max md t2))

(** val need_cast : machdep -> atype -> atype -> bool **)

let need_cast md t1 t2 =
  negb ((||) (atype_eqb t1 t2) (range_included md t1 t2))

(** val ternary_type : machdep -> atype -> atype -> atype **)

let ternary_type =
  usual_arith_conv

type unop =
| ONeg
| OBNot
| OLNot

type binop =
| OAdd
| OSub
| OMul
| ODiv
| OMod
| OShl
| OShr
| OBAnd
| OBOr
| OBXor
| OEq
| ONe
| OLt
| OGt
| OLe
| OGe
| OLAnd
| OLOr

type expr =
| EConst of Zarith_shim.z * ikind
| EVar of int * ikind
| EUn of unop * expr * ikind
| EBin of binop * expr * expr * ikind * ikind
| ECast of ikind * expr
| ECond of expr * expr * expr * ikind

type env = int -> Zarith_shim.z

(** val bool_z : bool -> Zarith_shim.z **)

let bool_z = function
| true -> Zarith_shim.z_one
| false -> Zarith_shim.z_zero

(** val arith_result :
    machdep -> ikind -> Zarith_shim.z -> Zarith_shim.z option **)

let arith_result md k r =
  if ik_signed md k
  then if in_ik md k r then Some r else None
  else Some (conv_ik md k r)

(** val eval_unop :
    machdep -> unop -> ikind -> Zarith_shim.z -> Zarith_shim.z option **)

let eval_unop md op k v =
  match op with
  | ONeg -> arith_result md k (Zarith_shim.z_opp v)
  | OBNot -> Some (conv_ik md k (Zarith_shim.z_lnot v))
  | OLNot -> Some (bool_z (Zarith_shim.z_eqb v Zarith_shim.z_zero))

(** val shift_ok : machdep -> ikind -> Zarith_shim.z -> bool **)

let shift_ok md ko b =
  (&&) (Zarith_shim.z_leb Zarith_shim.z_zero b)
    (Zarith_shim.z_ltb b (ik_bits md ko))

(** val eval_binop :
    machdep -> binop -> ikind -> ikind -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z option **)

let eval_binop md op ko k a b =
  match op with
  | OAdd -> arith_result md k (Zarith_shim.z_add a b)
  | OSub -> arith_result md k (Zarith_shim.z_sub a b)
  | OMul -> arith_result md k (Zarith_shim.z_mul a b)
  | ODiv ->
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then None
    else if ik_signed md k
         then if in_ik md k (Zarith_shim.z_quot a b)
              then Some (Zarith_shim.z_quot a b)
              else None
         else Some (conv_ik md k (Zarith_shim.z_quot a b))
  | OMod ->
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then None
    else if ik_signed md k
         then if in_ik md k (Zarith_shim.z_quot a b)
              then Some (Zarith_shim.z_rem a b)
              else None
         else Some (conv_ik md k (Zarith_shim.z_rem a b))
  | OShl ->
    if negb (shift_ok md ko b)
    then None
    else if ik_signed md ko
         then if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero a)
                   (in_ik md ko
                     (Zarith_shim.z_mul a
                       (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                         b)))
              then Some
                     (Zarith_shim.z_mul a
                       (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                         b))
              else None
         else Some
                (conv_ik md ko
                  (Zarith_shim.z_mul a
                    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) b)))
  | OShr ->
    if negb (shift_ok md ko b) then None else Some (Zarith_shim.z_shiftr a b)
  | OBAnd -> Some (conv_ik md k (Zarith_shim.z_land a b))
  | OBOr -> Some (conv_ik md k (Zarith_shim.z_lor a b))
  | OBXor -> Some (conv_ik md k (Zarith_shim.z_lxor a b))
  | OEq -> Some (bool_z (Zarith_shim.z_eqb a b))
  | ONe -> Some (bool_z (negb (Zarith_shim.z_eqb a b)))
  | OLt -> Some (bool_z (Zarith_shim.z_ltb a b))
  | OGt -> Some (bool_z (Zarith_shim.z_ltb b a))
  | OLe -> Some (bool_z (Zarith_shim.z_leb a b))
  | OGe -> Some (bool_z (Zarith_shim.z_leb b a))
  | OLAnd ->
    Some
      (bool_z
        ((&&) (negb (Zarith_shim.z_eqb a Zarith_shim.z_zero))
          (negb (Zarith_shim.z_eqb b Zarith_shim.z_zero))))
  | OLOr ->
    Some
      (bool_z
        ((||) (negb (Zarith_shim.z_eqb a Zarith_shim.z_zero))
          (negb (Zarith_shim.z_eqb b Zarith_shim.z_zero))))

(** val eval : machdep -> env -> expr -> Zarith_shim.z option **)

let rec eval md rho = function
| EConst (v, _) -> Some v
| EVar (x, k) -> Some (conv_ik md k (rho x))
| EUn (op, e1, k) ->
  (match eval md rho e1 with
   | Some v -> eval_unop md op k v
   | None -> None)
| EBin (op, e1, e2, ko, k) ->
  (match op with
   | OLAnd ->
     (match eval md rho e1 with
      | Some a ->
        if Zarith_shim.z_eqb a Zarith_shim.z_zero
        then Some Zarith_shim.z_zero
        else (match eval md rho e2 with
              | Some b ->
                Some (bool_z (negb (Zarith_shim.z_eqb b Zarith_shim.z_zero)))
              | None -> None)
      | None -> None)
   | OLOr ->
     (match eval md rho e1 with
      | Some a ->
        if negb (Zarith_shim.z_eqb a Zarith_shim.z_zero)
        then Some Zarith_shim.z_one
        else (match eval md rho e2 with
              | Some b ->
                Some (bool_z (negb (Zarith_shim.z_eqb b Zarith_shim.z_zero)))
              | None -> None)
      | None -> None)
   | _ ->
     (match eval md rho e1 with
      | Some a ->
        (match eval md rho e2 with
         | Some b -> eval_binop md op ko k a b
         | None -> None)
      | None -> None))
| ECast (k, e1) ->
  (match eval md rho e1 with
   | Some v -> Some (conv_ik md k v)
   | None -> None)
| ECond (c, a, b, _) ->
  (match eval md rho c with
   | Some v ->
     if Zarith_shim.z_eqb v Zarith_shim.z_zero
     then eval md rho b
     else eval md rho a
   | None -> None)

(** val never_ub : expr -> bool **)

let rec never_ub = function
| EConst (_, _) -> true
| EVar (_, _) -> true
| ECast (_, e1) -> never_ub e1
| _ -> false

(** val is_mul : binop -> bool **)

let is_mul = function
| OMul -> true
| _ -> false

(** val fold_strict :
    machdep -> binop -> expr -> expr -> ikind -> ikind -> expr **)

let fold_strict md op e1 e2 ko k =
  match e1 with
  | EConst (a, _) ->
    (match e2 with
     | EConst (b, _) ->
       (match eval_binop md op ko k a b with
        | Some r -> EConst (r, k)
        | None -> EBin (op, e1, e2, ko, k))
     | _ ->
       if (&&) ((&&) (is_mul op) (Zarith_shim.z_eqb a Zarith_shim.z_zero))
            (never_ub e2)
       then EConst (Zarith_shim.z_zero, k)
       else EBin (op, e1, e2, ko, k))
  | _ ->
    (match e2 with
     | EConst (b, _) ->
       if (&&) ((&&) (is_mul op) (Zarith_shim.z_eqb b Zarith_shim.z_zero))
            (never_ub e1)
       then EConst (Zarith_shim.z_zero, k)
       else EBin (op, e1, e2, ko, k)
     | _ -> EBin (op, e1, e2, ko, k))

(** val fold_land : expr -> expr -> ikind -> ikind -> expr **)

let fold_land e1 e2 ko k =
  match e1 with
  | EConst (a, _) ->
    if Zarith_shim.z_eqb a Zarith_shim.z_zero
    then EConst (Zarith_shim.z_zero, k)
    else (match e2 with
          | EConst (b, _) ->
            EConst ((bool_z (negb (Zarith_shim.z_eqb b Zarith_shim.z_zero))),
              k)
          | _ -> EBin (OLAnd, e1, e2, ko, k))
  | _ -> EBin (OLAnd, e1, e2, ko, k)

(** val fold_lor : expr -> expr -> ikind -> ikind -> expr **)

let fold_lor e1 e2 ko k =
  match e1 with
  | EConst (a, _) ->
    if negb (Zarith_shim.z_eqb a Zarith_shim.z_zero)
    then EConst (Zarith_shim.z_one, k)
    else (match e2 with
          | EConst (b, _) ->
            EConst ((bool_z (negb (Zarith_shim.z_eqb b Zarith_shim.z_zero))),
              k)
          | _ -> EBin (OLOr, e1, e2, ko, k))
  | _ -> EBin (OLOr, e1, e2, ko, k)

(** val fold_bin :
    machdep -> binop -> expr -> expr -> ikind -> ikind -> expr **)

let fold_bin md op e1 e2 ko k =
  match op with
  | OLAnd -> fold_land e1 e2 ko k
  | OLOr -> fold_lor e1 e2 ko k
  | _ -> fold_strict md op e1 e2 ko k

(** val const_fold : machdep -> expr -> expr **)

let rec const_fold md e = match e with
| EUn (op, e1, k) ->
  let e1' = const_fold md e1 in
  (match e1' with
   | EConst (v, _) ->
     (match eval_unop md op k v with
      | Some r -> EConst (r, k)
      | None -> EUn (op, e1', k))
   | _ -> EUn (op, e1', k))
| EBin (op, e1, e2, ko, k) ->
  fold_bin md op (const_fold md e1) (const_fold md e2) ko k
| ECast (k, e1) ->
  (match const_fold md e1 with
   | EConst (v, _) -> EConst ((conv_ik md k v), k)
   | x -> ECast (k, x))
| ECond (c, a, b, k) ->
  (match const_fold md c with
   | EConst (v, _) ->
     if Zarith_shim.z_eqb v Zarith_shim.z_zero
     then const_fold md b
     else const_fold md a
   | x -> ECond (x, (const_fold md a), (const_fold md b), k))
| _ -> e

(** val shift_in_bounds : machdep -> ikind -> Zarith_shim.z -> bool **)

let shift_in_bounds md ko b =
  (&&) (Zarith_shim.z_leb Zarith_shim.z_zero b)
    (Zarith_shim.z_ltb b (ik_bits md ko))

(** val kint_up : machdep -> ikind -> Zarith_shim.z -> expr **)

let kint_up md k i =
  EConst ((wrap_bits (ik_bits md k) (ik_signed md k) i), k)

(** val is_zero_e : expr -> bool **)

let is_zero_e = function
| EConst (v, _) -> Zarith_shim.z_eqb v Zarith_shim.z_zero
| _ -> false

(** val is_one_e : expr -> bool **)

let is_one_e = function
| EConst (v, _) -> Zarith_shim.z_eqb v Zarith_shim.z_one
| _ -> false

(** val is_const_e : expr -> bool **)

let is_const_e = function
| EConst (_, _) -> true
| _ -> false

(** val same_kind_consts :
    expr -> expr -> (Zarith_shim.z * Zarith_shim.z) option **)

let same_kind_consts e1 e2 =
  match e1 with
  | EConst (a, ka) ->
    (match e2 with
     | EConst (b, kb) -> if ikind_eqb ka kb then Some (a, b) else None
     | _ -> None)
  | _ -> None

(** val cmp_consts :
    machdep -> expr -> expr -> (Zarith_shim.z * Zarith_shim.z) option **)

let cmp_consts md e1 e2 =
  match e1 with
  | EConst (a, ka) ->
    (match e2 with
     | EConst (b, kb) ->
       let kc = arith_conv_upstream md ka kb in
       Some ((wrap_bits (ik_bits md kc) (ik_signed md kc) a),
       (wrap_bits (ik_bits md kc) (ik_signed md kc) b))
     | _ -> None)
  | _ -> None

(** val shift_consts :
    expr -> expr -> ((Zarith_shim.z * ikind) * Zarith_shim.z) option **)

let shift_consts e1 e2 =
  match e1 with
  | EConst (a, ka) ->
    (match e2 with
     | EConst (b, _) -> Some ((a, ka), b)
     | _ -> None)
  | _ -> None

(** val div_consts :
    machdep -> expr -> expr -> (Zarith_shim.z * Zarith_shim.z) option **)

let div_consts md e1 e2 =
  match e1 with
  | EConst (a, ka) ->
    (match e2 with
     | EConst (b, kb) ->
       if (||) (ikind_eqb ka kb)
            (Zarith_shim.z_eqb (ik_size md ka) (ik_size md kb))
       then Some (a, b)
       else None
     | _ -> None)
  | _ -> None

(** val fold_bin_upstream :
    machdep -> binop -> expr -> expr -> ikind -> ikind -> expr **)

let fold_bin_upstream md op e1 e2 ko k =
  let keep = EBin (op, e1, e2, ko, k) in
  (match op with
   | OAdd ->
     if is_zero_e e1
     then e2
     else if is_zero_e e2
          then e1
          else (match same_kind_consts e1 e2 with
                | Some p ->
                  let (a, b) = p in kint_up md k (Zarith_shim.z_add a b)
                | None -> keep)
   | OSub ->
     if is_zero_e e2
     then e1
     else (match same_kind_consts e1 e2 with
           | Some p -> let (a, b) = p in kint_up md k (Zarith_shim.z_sub a b)
           | None -> keep)
   | OMul ->
     (match same_kind_consts e1 e2 with
      | Some p -> let (a, b) = p in kint_up md k (Zarith_shim.z_mul a b)
      | None ->
        if is_zero_e e1
        then e1
        else if is_one_e e1
             then e2
             else if is_zero_e e2
                  then e2
                  else if is_one_e e2 then e1 else keep)
   | ODiv ->
     (match div_consts md e1 e2 with
      | Some p ->
        let (a, b) = p in
        if Zarith_shim.z_eqb b Zarith_shim.z_zero
        then keep
        else kint_up md k (Zarith_shim.z_quot a b)
      | None -> if is_one_e e2 then e1 else keep)
   | OMod ->
     (match same_kind_consts e1 e2 with
      | Some p ->
        let (a, b) = p in
        if Zarith_shim.z_eqb b Zarith_shim.z_zero
        then keep
        else kint_up md k (Zarith_shim.z_rem a b)
      | None -> keep)
   | OShl ->
     (match shift_consts e1 e2 with
      | Some p ->
        let (p0, b) = p in
        let (a, ka) = p0 in
        if shift_in_bounds md ka b
        then kint_up md k
               (Zarith_shim.z_mul a
                 (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) b))
        else if is_zero_e e1 then e1 else if is_zero_e e2 then e1 else keep
      | None -> if is_zero_e e1 then e1 else if is_zero_e e2 then e1 else keep)
   | OShr ->
     (match shift_consts e1 e2 with
      | Some p ->
        let (p0, b) = p in
        let (a, ka) = p0 in
        if shift_in_bounds md ka b
        then kint_up md k (Zarith_shim.z_shiftr a b)
        else if is_zero_e e1 then e1 else if is_zero_e e2 then e1 else keep
      | None -> if is_zero_e e1 then e1 else if is_zero_e e2 then e1 else keep)
   | OBAnd ->
     (match same_kind_consts e1 e2 with
      | Some p -> let (a, b) = p in kint_up md k (Zarith_shim.z_land a b)
      | None -> if is_zero_e e1 then e1 else if is_zero_e e2 then e2 else keep)
   | OBOr ->
     (match same_kind_consts e1 e2 with
      | Some p -> let (a, b) = p in kint_up md k (Zarith_shim.z_lor a b)
      | None -> if is_zero_e e1 then e2 else if is_zero_e e2 then e1 else keep)
   | OBXor ->
     (match same_kind_consts e1 e2 with
      | Some p -> let (a, b) = p in kint_up md k (Zarith_shim.z_lxor a b)
      | None -> keep)
   | OEq ->
     (match cmp_consts md e1 e2 with
      | Some p ->
        let (a, b) = p in EConst ((bool_z (Zarith_shim.z_eqb a b)), IInt)
      | None -> keep)
   | ONe ->
     (match cmp_consts md e1 e2 with
      | Some p ->
        let (a, b) = p in
        EConst ((bool_z (negb (Zarith_shim.z_eqb a b))), IInt)
      | None -> keep)
   | OLt ->
     (match cmp_consts md e1 e2 with
      | Some p ->
        let (a, b) = p in EConst ((bool_z (Zarith_shim.z_ltb a b)), IInt)
      | None -> keep)
   | OGt ->
     (match cmp_consts md e1 e2 with
      | Some p ->
        let (a, b) = p in EConst ((bool_z (Zarith_shim.z_ltb b a)), IInt)
      | None -> keep)
   | OLe ->
     (match cmp_consts md e1 e2 with
      | Some p ->
        let (a, b) = p in EConst ((bool_z (Zarith_shim.z_leb a b)), IInt)
      | None -> keep)
   | OGe ->
     (match cmp_consts md e1 e2 with
      | Some p ->
        let (a, b) = p in EConst ((bool_z (Zarith_shim.z_leb b a)), IInt)
      | None -> keep)
   | OLAnd ->
     if (||) (is_zero_e e1) (is_zero_e e2)
     then EConst (Zarith_shim.z_zero, IInt)
     else if is_const_e e1 then e2 else if is_const_e e2 then e1 else keep
   | OLOr ->
     if is_zero_e e1
     then e2
     else if is_zero_e e2
          then e1
          else if (||) (is_const_e e1) (is_const_e e2)
               then EConst (Zarith_shim.z_one, IInt)
               else keep)

(** val const_fold_upstream : machdep -> expr -> expr **)

let rec const_fold_upstream md e = match e with
| EUn (op, e1, k) ->
  let e1' = const_fold_upstream md e1 in
  (match op with
   | ONeg ->
     (match e1' with
      | EConst (v, _) -> kint_up md k (Zarith_shim.z_opp v)
      | _ -> EUn (op, e1', k))
   | OBNot ->
     (match e1' with
      | EConst (v, _) -> kint_up md k (Zarith_shim.z_lnot v)
      | _ -> EUn (op, e1', k))
   | OLNot ->
     (match e1' with
      | EConst (v, _) ->
        EConst ((bool_z (Zarith_shim.z_eqb v Zarith_shim.z_zero)), IInt)
      | _ -> EUn (op, e1', k)))
| EBin (op, e1, e2, ko, k) ->
  fold_bin_upstream md op (const_fold_upstream md e1)
    (const_fold_upstream md e2) ko k
| ECast (k, e1) ->
  (match const_fold_upstream md e1 with
   | EConst (v, _) -> kint_up md k v
   | x -> ECast (k, x))
| ECond (c, a, b, k) ->
  (match const_fold_upstream md c with
   | EConst (v, _) ->
     if Zarith_shim.z_eqb v Zarith_shim.z_zero
     then const_fold_upstream md b
     else const_fold_upstream md a
   | x -> ECond (x, (const_fold_upstream md a), (const_fold_upstream md b), k))
| _ -> e

type cexp =
| CLit of Zarith_shim.z
| CNot of cexp
| CAnd of cexp * cexp
| COr of cexp * cexp

(** val cval : cexp -> Zarith_shim.z **)

let rec cval = function
| CLit v -> v
| CNot a -> bool_z (Zarith_shim.z_eqb (cval a) Zarith_shim.z_zero)
| CAnd (a, b) ->
  if Zarith_shim.z_eqb (cval a) Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else bool_z (negb (Zarith_shim.z_eqb (cval b) Zarith_shim.z_zero))
| COr (a, b) ->
  if negb (Zarith_shim.z_eqb (cval a) Zarith_shim.z_zero)
  then Zarith_shim.z_one
  else bool_z (negb (Zarith_shim.z_eqb (cval b) Zarith_shim.z_zero))

(** val cond_const : cexp -> Zarith_shim.z option **)

let cond_const c =
  Some (cval c)

type cshape =
| SConst of Zarith_shim.z
| SPure
| STemp

(** val cshape_upstream : cexp -> cshape **)

let rec cshape_upstream = function
| CLit v -> SConst v
| CNot a -> (match cshape_upstream a with
             | SConst _ -> SPure
             | x -> x)
| CAnd (a, b) ->
  (match cshape_upstream a with
   | SConst v ->
     if Zarith_shim.z_eqb v Zarith_shim.z_zero
     then SConst v
     else cshape_upstream b
   | _ -> STemp)
| COr (a, b) ->
  (match cshape_upstream a with
   | SConst v ->
     if Zarith_shim.z_eqb v Zarith_shim.z_zero
     then cshape_upstream b
     else SConst v
   | _ -> STemp)

(** val cond_const_upstream : cexp -> Zarith_shim.z option **)

let cond_const_upstream c =
  match cshape_upstream c with
  | STemp -> None
  | _ -> Some (cval c)

type spec_float =
| S754_zero of bool
| S754_infinity of bool
| S754_nan
| S754_finite of bool * Zarith_shim.z * Zarith_shim.z

(** val emin : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let emin prec emax =
  Zarith_shim.z_sub
    (Zarith_shim.z_sub (Zarith_shim.z_2p1 Zarith_shim.z_one) emax) prec

(** val fexp :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let fexp prec emax e =
  Zarith_shim.z_max (Zarith_shim.z_sub e prec) (emin prec emax)

(** val digits2_pos : Zarith_shim.z -> Zarith_shim.z **)

let rec digits2_pos n0 =
  Zarith_shim.z_pos_case
    (fun p -> Zarith_shim.z_succ (digits2_pos p))
    (fun p -> Zarith_shim.z_succ (digits2_pos p))
    (fun _ -> Zarith_shim.z_one)
    n0

(** val zdigits2 : Zarith_shim.z -> Zarith_shim.z **)

let zdigits2 n0 =
  Zarith_shim.z_case
    (fun _ -> n0)
    (fun p -> (digits2_pos p))
    (fun p -> (digits2_pos p))
    n0

(** val iter_pos : ('a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1 **)

let rec iter_pos f n0 x =
  Zarith_shim.z_pos_case
    (fun n' -> iter_pos f n' (iter_pos f n' (f x)))
    (fun n' -> iter_pos f n' (iter_pos f n' x))
    (fun _ -> f x)
    n0

type location =
| Loc_Exact
| Loc_Inexact of int

type shr_record = { shr_m : Zarith_shim.z; shr_r : bool; shr_s : bool }

(** val shr_1 : shr_record -> shr_record **)

let shr_1 mrs =
  let { shr_m = m; shr_r = r; shr_s = s } = mrs in
  let s0 = (||) r s in
  (Zarith_shim.z_case
     (fun _ -> { shr_m = Zarith_shim.z_zero; shr_r = false; shr_s =
     s0 })
     (fun p0 ->
     Zarith_shim.z_pos_case
       (fun p -> { shr_m = p; shr_r = true; shr_s = s0 })
       (fun p -> { shr_m = p; shr_r = false; shr_s = s0 })
       (fun _ -> { shr_m = Zarith_shim.z_zero; shr_r = true; shr_s = s0 })
       p0)
     (fun p0 ->
     Zarith_shim.z_pos_case
       (fun p -> { shr_m = (Zarith_shim.z_opp p); shr_r = true; shr_s =
       s0 })
       (fun p -> { shr_m = (Zarith_shim.z_opp p); shr_r = false; shr_s =
       s0 })
       (fun _ -> { shr_m = Zarith_shim.z_zero; shr_r = true; shr_s = s0 })
       p0)
     m)

(** val loc_of_shr_record : shr_record -> location **)

let loc_of_shr_record mrs =
  let { shr_m = _; shr_r = shr_r0; shr_s = shr_s0 } = mrs in
  if shr_r0
  then if shr_s0 then Loc_Inexact 1 else Loc_Inexact 0
  else if shr_s0 then Loc_Inexact (-1) else Loc_Exact

(** val shr_record_of_loc : Zarith_shim.z -> location -> shr_record **)

let shr_record_of_loc m = function
| Loc_Exact -> { shr_m = m; shr_r = false; shr_s = false }
| Loc_Inexact c ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> { shr_m = m; shr_r = true; shr_s = false })
     (fun _ -> { shr_m = m; shr_r = false; shr_s = true })
     (fun _ -> { shr_m = m; shr_r = true; shr_s = true })
     c)

(** val shr :
    shr_record -> Zarith_shim.z -> Zarith_shim.z -> shr_record * Zarith_shim.z **)

let shr mrs e n0 =
  Zarith_shim.z_case
    (fun _ -> (mrs, e))
    (fun p -> ((iter_pos shr_1 p mrs), (Zarith_shim.z_add e n0)))
    (fun _ -> (mrs, e))
    n0

(** val shr_fexp :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    location -> shr_record * Zarith_shim.z **)

let shr_fexp prec emax m e l =
  shr (shr_record_of_loc m l) e
    (Zarith_shim.z_sub (fexp prec emax (Zarith_shim.z_add (zdigits2 m) e)) e)

(** val shl_align :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let shl_align mx ex ex' =
  Zarith_shim.z_case
    (fun _ -> (mx, ex))
    (fun _ -> (mx, ex))
    (fun d -> ((Pos.iter (fun x -> Zarith_shim.z_2p x) mx d),
    ex'))
    (Zarith_shim.z_sub ex' ex)

(** val sFcompare : spec_float -> spec_float -> int option **)

let sFcompare f1 f2 =
  match f1 with
  | S754_zero _ ->
    (match f2 with
     | S754_zero _ -> Some 0
     | S754_infinity s -> Some (if s then 1 else (-1))
     | S754_nan -> None
     | S754_finite (s, _, _) -> Some (if s then 1 else (-1)))
  | S754_infinity s ->
    (match f2 with
     | S754_infinity s0 ->
       Some (if s then if s0 then 0 else (-1) else if s0 then 1 else 0)
     | S754_nan -> None
     | _ -> Some (if s then (-1) else 1))
  | S754_nan -> None
  | S754_finite (s1, m1, e1) ->
    (match f2 with
     | S754_zero _ -> Some (if s1 then (-1) else 1)
     | S754_infinity s -> Some (if s then 1 else (-1))
     | S754_nan -> None
     | S754_finite (s2, m2, e2) ->
       Some
         (if s1
          then if s2
               then ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                       (fun _ -> compOpp (Pos.compare_cont 0 m1 m2))
                       (fun _ -> 1)
                       (fun _ -> (-1))
                       (Zarith_shim.z_compare e1 e2))
               else (-1)
          else if s2
               then 1
               else ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
                       (fun _ -> Pos.compare_cont 0 m1 m2)
                       (fun _ -> (-1))
                       (fun _ -> 1)
                       (Zarith_shim.z_compare e1 e2))))

(** val cond_Zopp : bool -> Zarith_shim.z -> Zarith_shim.z **)

let cond_Zopp b m =
  if b then Zarith_shim.z_opp m else m

(** val new_location_even : Zarith_shim.z -> Zarith_shim.z -> location **)

let new_location_even nb_steps k =
  if Zarith_shim.z_eqb k Zarith_shim.z_zero
  then Loc_Exact
  else Loc_Inexact
         (Zarith_shim.z_compare
           (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) k)
           nb_steps)

(** val new_location_odd : Zarith_shim.z -> Zarith_shim.z -> location **)

let new_location_odd nb_steps k =
  if Zarith_shim.z_eqb k Zarith_shim.z_zero
  then Loc_Exact
  else Loc_Inexact
         ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
            (fun _ -> (-1))
            (fun _ -> (-1))
            (fun _ ->
            1)
            (Zarith_shim.z_compare
              (Zarith_shim.z_add
                (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) k)
                Zarith_shim.z_one)
              nb_steps))

(** val new_location : Zarith_shim.z -> Zarith_shim.z -> location **)

let new_location nb_steps =
  if (fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_zero)
       nb_steps
  then new_location_even nb_steps
  else new_location_odd nb_steps

(** val sFdiv_core_binary :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z ->
    (Zarith_shim.z * Zarith_shim.z) * location **)

let sFdiv_core_binary prec emax m1 e1 m2 e2 =
  let d1 = zdigits2 m1 in
  let d2 = zdigits2 m2 in
  let e' =
    Zarith_shim.z_min
      (fexp prec emax
        (Zarith_shim.z_sub (Zarith_shim.z_add d1 e1)
          (Zarith_shim.z_add d2 e2)))
      (Zarith_shim.z_sub e1 e2)
  in
  let s = Zarith_shim.z_sub (Zarith_shim.z_sub e1 e2) e' in
  let m' =
    Zarith_shim.z_case
      (fun _ -> m1)
      (fun _ -> Zarith_shim.z_shiftl m1 s)
      (fun _ -> Zarith_shim.z_zero)
      s
  in
  let (q, r) = Zarith_shim.z_fdiv_rem m' m2 in ((q, e'), (new_location m2 r))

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

(** val cond_incr : bool -> Zarith_shim.z -> Zarith_shim.z **)

let cond_incr b m =
  if b then Zarith_shim.z_add m Zarith_shim.z_one else m

(** val round_sign_DN : bool -> location -> bool **)

let round_sign_DN s = function
| Loc_Exact -> false
| Loc_Inexact _ -> s

(** val round_sign_UP : bool -> location -> bool **)

let round_sign_UP s = function
| Loc_Exact -> false
| Loc_Inexact _ -> negb s

(** val round_N : bool -> location -> bool **)

let round_N p = function
| Loc_Exact -> false
| Loc_Inexact c ->
  ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
     (fun _ -> p)
     (fun _ -> false)
     (fun _ -> true)
     c)

type binary_float =
| B754_zero of bool
| B754_infinity of bool
| B754_nan
| B754_finite of bool * Zarith_shim.z * Zarith_shim.z

(** val sF2B :
    Zarith_shim.z -> Zarith_shim.z -> spec_float -> binary_float **)

let sF2B _ _ = function
| S754_zero s -> B754_zero s
| S754_infinity s -> B754_infinity s
| S754_nan -> B754_nan
| S754_finite (s, m, e) -> B754_finite (s, m, e)

(** val b2SF :
    Zarith_shim.z -> Zarith_shim.z -> binary_float -> spec_float **)

let b2SF _ _ = function
| B754_zero s -> S754_zero s
| B754_infinity s -> S754_infinity s
| B754_nan -> S754_nan
| B754_finite (s, m, e) -> S754_finite (s, m, e)

(** val bcompare :
    Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float -> int
    option **)

let bcompare prec emax f1 f2 =
  sFcompare (b2SF prec emax f1) (b2SF prec emax f2)

type mode =
| Mode_NE
| Mode_ZR
| Mode_DN
| Mode_UP
| Mode_NA

(** val choice_mode :
    mode -> bool -> Zarith_shim.z -> location -> Zarith_shim.z **)

let choice_mode m sx mx lx =
  match m with
  | Mode_NE ->
    cond_incr
      (round_N
        (negb
          ((fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_zero)
            mx))
        lx)
      mx
  | Mode_ZR -> mx
  | Mode_DN -> cond_incr (round_sign_DN sx lx) mx
  | Mode_UP -> cond_incr (round_sign_UP sx lx) mx
  | Mode_NA -> cond_incr (round_N true lx) mx

(** val overflow_to_inf : mode -> bool -> bool **)

let overflow_to_inf m s =
  match m with
  | Mode_ZR -> false
  | Mode_DN -> s
  | Mode_UP -> negb s
  | _ -> true

(** val binary_overflow :
    Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> spec_float **)

let binary_overflow prec emax m s =
  if overflow_to_inf m s
  then S754_infinity s
  else S754_finite (s,
         ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x)
           (Zarith_shim.z_sub
             (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) prec)
             Zarith_shim.z_one)),
         (Zarith_shim.z_sub emax prec))

(** val binary_fit_aux :
    Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
    Zarith_shim.z -> spec_float **)

let binary_fit_aux prec emax mode0 sx mx ex =
  if Zarith_shim.z_leb ex (Zarith_shim.z_sub emax prec)
  then S754_finite (sx, mx, ex)
  else binary_overflow prec emax mode0 sx

(** val binary_round_aux :
    Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
    Zarith_shim.z -> location -> spec_float **)

let binary_round_aux prec emax mode0 sx mx ex lx =
  let (mrs', e') = shr_fexp prec emax mx ex lx in
  let (mrs'', e'') =
    shr_fexp prec emax
      (choice_mode mode0 sx mrs'.shr_m (loc_of_shr_record mrs')) e' Loc_Exact
  in
  (Zarith_shim.z_case
     (fun _ -> S754_zero sx)
     (fun m -> binary_fit_aux prec emax mode0 sx m e'')
     (fun _ -> S754_nan)
     mrs''.shr_m)

(** val shl_align_fexp :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let shl_align_fexp prec emax mx ex =
  shl_align mx ex (fexp prec emax (Zarith_shim.z_add (digits2_pos mx) ex))

(** val binary_round :
    Zarith_shim.z -> Zarith_shim.z -> mode -> bool -> Zarith_shim.z ->
    Zarith_shim.z -> spec_float **)

let binary_round prec emax m sx mx ex =
  let (mz, ez) = shl_align_fexp prec emax mx ex in
  binary_round_aux prec emax m sx mz ez Loc_Exact

(** val binary_normalize :
    Zarith_shim.z -> Zarith_shim.z -> mode -> Zarith_shim.z -> Zarith_shim.z
    -> bool -> binary_float **)

let binary_normalize prec emax mode0 m e szero =
  Zarith_shim.z_case
    (fun _ -> B754_zero szero)
    (fun m0 ->
    sF2B prec emax (binary_round prec emax mode0 false m0 e))
    (fun m0 -> sF2B prec emax (binary_round prec emax mode0 true m0 e))
    m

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

(** val bSN2B' :
    Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float0 **)

let bSN2B' = (fun _ _ x -> match x with B754_zero s -> B754_zero0 s | B754_infinity s -> B754_infinity0 s | B754_nan -> B754_nan0 (false, Zarith_shim.z_one) | B754_finite (s, m, e) -> B754_finite0 (s, m, e))

(** val bcompare0 :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float0 -> int
    option **)

let bcompare0 prec emax f1 f2 =
  bcompare prec emax (b2BSN prec emax f1) (b2BSN prec emax f2)

(** val binary_normalize0 :
    Zarith_shim.z -> Zarith_shim.z -> mode -> Zarith_shim.z -> Zarith_shim.z
    -> bool -> binary_float0 **)

let binary_normalize0 prec emax mode0 m e szero =
  bSN2B' prec emax (binary_normalize prec emax mode0 m e szero)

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
  | B754_zero0 sx -> join_bits mw ew sx Zarith_shim.z_zero Zarith_shim.z_zero
  | B754_infinity0 sx ->
    join_bits mw ew sx Zarith_shim.z_zero
      (Zarith_shim.z_sub
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew)
        Zarith_shim.z_one)
  | B754_nan0 (sx, plx) ->
    join_bits mw ew sx plx
      (Zarith_shim.z_sub
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) ew)
        Zarith_shim.z_one)
  | B754_finite0 (sx, mx, ex) ->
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

(** val zeq : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zeq =
  Coq_Z.eq_dec

(** val zlt : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zlt =
  z_lt_dec

(** val zle : Zarith_shim.z -> Zarith_shim.z -> bool **)

let zle =
  z_le_gt_dec

(** val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map f = function
| Some y -> Some (f y)
| None -> None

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

(** val float_conversion_default_nan : bool **)

let float_conversion_default_nan =
  false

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
 end

(** val bofZ :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> binary_float0 **)

let bofZ prec emax n0 =
  binary_normalize0 prec emax Mode_NE n0 Zarith_shim.z_zero false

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

(** val zofB_range :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z option **)

let zofB_range prec emax f zmin zmax =
  match zofB prec emax f with
  | Some z0 ->
    if (&&) (Zarith_shim.z_leb zmin z0) (Zarith_shim.z_leb z0 zmax)
    then Some z0
    else None
  | None -> None

(** val pos_pow : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let rec pos_pow x y =
  Zarith_shim.z_pos_case
    (fun y0 -> Zarith_shim.z_mul x (Coq_Pos.square (pos_pow x y0)))
    (fun y0 -> Coq_Pos.square (pos_pow x y0))
    (fun _ -> x)
    y

(** val bparse :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> binary_float0 **)

let bparse prec emax base m e =
  Zarith_shim.z_case
    (fun _ -> bofZ prec emax m)
    (fun p ->
    if Zarith_shim.z_ltb (Zarith_shim.z_mul e (Zarith_shim.z_log2 base)) emax
    then bofZ prec emax (Zarith_shim.z_mul m (pos_pow base p))
    else B754_infinity0 false)
    (fun p ->
    if Zarith_shim.z_ltb
         (Zarith_shim.z_add (Zarith_shim.z_mul e (Zarith_shim.z_log2 base))
           (Coq_Z.log2_up m))
         (emin prec emax)
    then B754_zero0 false
    else bSN2B' prec emax
           (sF2B prec emax
             (let (p0, lz) =
                sFdiv_core_binary prec emax m Zarith_shim.z_zero
                  (pos_pow base p) Zarith_shim.z_zero
              in
              let (mz, ez) = p0 in
              binary_round_aux prec emax Mode_NE (xorb false false) mz ez lz)))
    e

(** val bconv :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    (binary_float0 -> binary_float0) -> mode -> binary_float0 -> binary_float0 **)

let bconv _ _ prec2 emax2 conv_nan md f = match f with
| B754_nan0 (_, _) -> build_nan prec2 emax2 (conv_nan f)
| B754_finite0 (s, m, e) ->
  binary_normalize0 prec2 emax2 md (cond_Zopp s m) e s
| x -> x

type float = binary64

type float32 = binary32

(** val cmp_of_comparison : comparison0 -> int option -> bool **)

let cmp_of_comparison c x =
  match c with
  | Ceq ->
    (match x with
     | Some c0 ->
       ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
          (fun _ -> true)
          (fun _ -> false)
          (fun _ -> false)
          c0)
     | None -> false)
  | Cne ->
    (match x with
     | Some c0 ->
       ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
          (fun _ -> false)
          (fun _ -> true)
          (fun _ -> true)
          c0)
     | None -> true)
  | Clt ->
    (match x with
     | Some c0 ->
       ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
          (fun _ -> false)
          (fun _ -> true)
          (fun _ -> false)
          c0)
     | None -> false)
  | Cle ->
    (match x with
     | Some c0 ->
       ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
          (fun _ -> true)
          (fun _ -> true)
          (fun _ -> false)
          c0)
     | None -> false)
  | Cgt ->
    (match x with
     | Some c0 ->
       ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
          (fun _ -> false)
          (fun _ -> false)
          (fun _ -> true)
          c0)
     | None -> false)
  | Cge ->
    (match x with
     | Some c0 ->
       ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
          (fun _ -> true)
          (fun _ -> false)
          (fun _ -> true)
          c0)
     | None -> false)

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

(** val default_nan_0 : float32 **)

let default_nan_0 =
  quiet_nan_32 default_nan_32

module Float =
 struct
  (** val reduce_nan_payload : Zarith_shim.z -> Zarith_shim.z **)

  let reduce_nan_payload p =
    Coq_Pos.shiftr_nat (quiet_nan_64_payload p) (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ 0)))))))))))))))))))))))))))))

  (** val to_single_nan : float -> float32 **)

  let to_single_nan = function
  | B754_nan0 (s, p) ->
    if float_conversion_default_nan
    then default_nan_0
    else quiet_nan_32 (s, (reduce_nan_payload p))
  | _ -> default_nan_0

  (** val zero : float **)

  let zero =
    B754_zero0 false

  (** val compare : float -> float -> int option **)

  let compare f1 f2 =
    bcompare0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) f1 f2

  (** val cmp : comparison0 -> float -> float -> bool **)

  let cmp c f1 f2 =
    cmp_of_comparison c (compare f1 f2)

  (** val to_single : float -> float32 **)

  let to_single =
    bconv (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
      Zarith_shim.z_one)))) (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one))))))) to_single_nan Mode_NE

  (** val to_int : float -> Int.int option **)

  let to_int f =
    option_map Int.repr
      (zofB_range (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
        (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) f Int.min_signed
        Int.max_signed)

  (** val of_long : Int64.int -> float **)

  let of_long n0 =
    bofZ (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      (Int64.signed n0)

  (** val from_parsed :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> float **)

  let from_parsed base intPart expPart =
    bparse (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) base
      intPart expPart

  (** val to_bits : float -> Int64.int **)

  let to_bits f =
    Int64.repr (bits_of_b64 f)

  (** val of_bits : Int64.int -> float **)

  let of_bits b =
    b64_of_bits (Int64.unsigned b)
 end

module Float32 =
 struct
  (** val of_double : float -> float32 **)

  let of_double =
    Float.to_single

  (** val of_long : Int64.int -> float32 **)

  let of_long n0 =
    bofZ (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
      (Int64.signed n0)

  (** val from_parsed :
      Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> float32 **)

  let from_parsed base intPart expPart =
    bparse (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) base
      intPart expPart

  (** val to_bits : float32 -> Int.int **)

  let to_bits f =
    Int.repr (bits_of_b32 f)
 end

(** val fold_long_to_single : Zarith_shim.z -> float32 **)

let fold_long_to_single n0 =
  Float32.of_long (Int64.repr n0)

(** val fold_long_to_single_upstream : Zarith_shim.z -> float32 **)

let fold_long_to_single_upstream n0 =
  Float32.of_double (Float.of_long (Int64.repr n0))

(** val fold_long_to_double : Zarith_shim.z -> float **)

let fold_long_to_double n0 =
  Float.of_long (Int64.repr n0)

(** val single_bits : float32 -> Zarith_shim.z **)

let single_bits f =
  Int.unsigned (Float32.to_bits f)

(** val double_bits : float -> Zarith_shim.z **)

let double_bits f =
  Int64.unsigned (Float.to_bits f)

(** val parse_hex_single : Zarith_shim.z -> Zarith_shim.z -> float32 **)

let parse_hex_single m e =
  Float32.from_parsed (Zarith_shim.z_2p Zarith_shim.z_one) m e

(** val parse_hex_single_upstream :
    Zarith_shim.z -> Zarith_shim.z -> float32 **)

let parse_hex_single_upstream m e =
  Float32.of_double
    (Float.from_parsed (Zarith_shim.z_2p Zarith_shim.z_one) m e)

(** val parse_hex_double : Zarith_shim.z -> Zarith_shim.z -> float **)

let parse_hex_double m e =
  Float.from_parsed (Zarith_shim.z_2p Zarith_shim.z_one) m e

(** val bool_of_double : float -> Zarith_shim.z **)

let bool_of_double f =
  if Float.cmp Ceq f Float.zero then Zarith_shim.z_zero else Zarith_shim.z_one

(** val fold_double_to_int : float -> Zarith_shim.z option **)

let fold_double_to_int f =
  match Float.to_int f with
  | Some n0 -> Some (Int.signed n0)
  | None -> None

(** val align_up : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let align_up x a =
  if Zarith_shim.z_leb a Zarith_shim.z_zero
  then x
  else Zarith_shim.z_mul
         (Zarith_shim.z_fdiv
           (Zarith_shim.z_sub (Zarith_shim.z_add x a) Zarith_shim.z_one) a)
         a

type fdesc = { fd_size : Zarith_shim.z; fd_align : Zarith_shim.z;
               fd_bits : Zarith_shim.z option; fd_alignas : Zarith_shim.z }

(** val eff_align : bool -> fdesc -> Zarith_shim.z **)

let eff_align packed f =
  Zarith_shim.z_max (if packed then Zarith_shim.z_one else f.fd_align)
    f.fd_alignas

(** val place :
    bool -> Zarith_shim.z -> fdesc -> Zarith_shim.z * Zarith_shim.z **)

let place packed cur f =
  match f.fd_bits with
  | Some w ->
    if Zarith_shim.z_eqb w Zarith_shim.z_zero
    then ((align_up cur
            (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))) f.fd_align)),
           Zarith_shim.z_zero)
    else if packed
         then (cur, w)
         else let u =
                Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p Zarith_shim.z_one))) f.fd_size
              in
              let a =
                Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p Zarith_shim.z_one))) f.fd_align
              in
              if Zarith_shim.z_leb
                   (Zarith_shim.z_add (Zarith_shim.z_fmod cur u) w) u
              then (cur, w)
              else if (&&) (Zarith_shim.z_ltb f.fd_align f.fd_size)
                        (Zarith_shim.z_leb
                          (Zarith_shim.z_sub
                            (Zarith_shim.z_fdiv
                              (Zarith_shim.z_sub
                                (Zarith_shim.z_add (Zarith_shim.z_add cur w)
                                  a)
                                Zarith_shim.z_one)
                              a)
                            (Zarith_shim.z_fdiv cur a))
                          (Zarith_shim.z_fdiv u a))
                   then (cur, w)
                   else ((align_up cur a), w)
  | None ->
    ((align_up cur
       (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))) (eff_align packed f))),
      (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
        Zarith_shim.z_one))) f.fd_size))

(** val contrib_align : bool -> fdesc -> Zarith_shim.z **)

let contrib_align packed f =
  match f.fd_bits with
  | Some w ->
    if Zarith_shim.z_eqb w Zarith_shim.z_zero
    then Zarith_shim.z_one
    else eff_align packed f
  | None -> eff_align packed f

(** val layout_from :
    bool -> Zarith_shim.z -> fdesc list -> (Zarith_shim.z * Zarith_shim.z)
    list * Zarith_shim.z **)

let rec layout_from packed cur = function
| [] -> ([], cur)
| f :: r ->
  let (off, w) = place packed cur f in
  let (l, e) = layout_from packed (Zarith_shim.z_add off w) r in
  (((off, w) :: l), e)

(** val struct_align :
    bool -> Zarith_shim.z -> fdesc list -> Zarith_shim.z **)

let struct_align packed alignas fs =
  fold_right Zarith_shim.z_max (Zarith_shim.z_max Zarith_shim.z_one alignas)
    (map (contrib_align packed) fs)

(** val struct_end_bits : bool -> fdesc list -> Zarith_shim.z **)

let struct_end_bits packed fs =
  snd (layout_from packed Zarith_shim.z_zero fs)

(** val struct_size : bool -> Zarith_shim.z -> fdesc list -> Zarith_shim.z **)

let struct_size packed alignas fs =
  align_up
    (Zarith_shim.z_fdiv
      (Zarith_shim.z_add (struct_end_bits packed fs) (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 Zarith_shim.z_one)))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))
    (struct_align packed alignas fs)

(** val field_offsets :
    bool -> fdesc list -> (Zarith_shim.z * Zarith_shim.z) list **)

let field_offsets packed fs =
  fst (layout_from packed Zarith_shim.z_zero fs)

(** val member_bytes : fdesc -> Zarith_shim.z **)

let member_bytes f =
  match f.fd_bits with
  | Some w ->
    Zarith_shim.z_fdiv
      (Zarith_shim.z_add w (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        Zarith_shim.z_one)))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one)))
  | None -> f.fd_size

(** val union_size : bool -> Zarith_shim.z -> fdesc list -> Zarith_shim.z **)

let union_size packed alignas fs =
  align_up
    (fold_right Zarith_shim.z_max Zarith_shim.z_zero (map member_bytes fs))
    (struct_align packed alignas fs)

(** val place_upstream :
    bool -> Zarith_shim.z -> fdesc -> Zarith_shim.z * Zarith_shim.z **)

let place_upstream packed cur f =
  match f.fd_bits with
  | Some w ->
    if Zarith_shim.z_eqb w Zarith_shim.z_zero
    then ((align_up cur
            (Zarith_shim.z_mul (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one)))
              (if packed then Zarith_shim.z_one else f.fd_align))),
           Zarith_shim.z_zero)
    else if packed
         then if Zarith_shim.z_leb
                   (Zarith_shim.z_sub
                     (Zarith_shim.z_fdiv
                       (Zarith_shim.z_add (Zarith_shim.z_add cur w)
                         (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                         Zarith_shim.z_one)))
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))
                     (Zarith_shim.z_fdiv cur (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))
                   f.fd_size
              then (cur, w)
              else ((align_up cur (Zarith_shim.z_2p (Zarith_shim.z_2p
                      (Zarith_shim.z_2p Zarith_shim.z_one)))),
                     w)
         else place packed cur f
  | None -> place packed cur f

(** val layout_from_upstream :
    bool -> Zarith_shim.z -> fdesc list -> (Zarith_shim.z * Zarith_shim.z)
    list * Zarith_shim.z **)

let rec layout_from_upstream packed cur = function
| [] -> ([], cur)
| f :: r ->
  let (off, w) = place_upstream packed cur f in
  let (l, e) = layout_from_upstream packed (Zarith_shim.z_add off w) r in
  (((off, w) :: l), e)

(** val struct_size_upstream :
    bool -> Zarith_shim.z -> fdesc list -> Zarith_shim.z **)

let struct_size_upstream packed alignas fs =
  align_up
    (Zarith_shim.z_fdiv
      (Zarith_shim.z_add
        (snd (layout_from_upstream packed Zarith_shim.z_zero fs))
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      Zarith_shim.z_one))))
    (struct_align packed alignas fs)

(** val field_offsets_upstream :
    bool -> fdesc list -> (Zarith_shim.z * Zarith_shim.z) list **)

let field_offsets_upstream packed fs =
  fst (layout_from_upstream packed Zarith_shim.z_zero fs)

type otype =
| OScalar
| OArr of int * otype
| OStruct of otype list
| OUnion of otype list

type oval =
| VScalar of Zarith_shim.z
| VAgg of oval list
| VUnion of int option * oval

(** val zero0 : otype -> oval **)

let rec zero0 = function
| OScalar -> VScalar Zarith_shim.z_zero
| OArr (n0, te) -> VAgg (repeat (zero0 te) n0)
| OStruct ts -> VAgg (map zero0 ts)
| OUnion ts ->
  VUnion (None, (match ts with
                 | [] -> VAgg []
                 | t1 :: _ -> zero0 t1))

type init =
| IExpr of Zarith_shim.z
| IBrace of (int list * init) list

(** val replace_nth : 'a1 list -> int -> 'a1 -> 'a1 list **)

let rec replace_nth l i x =
  match l with
  | [] -> []
  | y :: r ->
    ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
       (fun _ -> x :: r)
       (fun i' -> y :: (replace_nth r i' x))
       i)

(** val child_type : otype -> int -> otype option **)

let child_type t i =
  match t with
  | OScalar -> None
  | OArr (n0, te) -> if Nat.ltb i n0 then Some te else None
  | OStruct ts -> nth_error ts i
  | OUnion ts -> nth_error ts i

(** val set_at :
    bool -> otype -> oval -> int list -> (otype -> oval -> oval option) ->
    oval option **)

let rec set_at strict t v p f =
  match p with
  | [] -> f t v
  | i :: r ->
    (match t with
     | OScalar -> None
     | OUnion ts ->
       (match v with
        | VUnion (act, u) ->
          (match nth_error ts i with
           | Some ti ->
             (match act with
              | Some j ->
                if Nat.eqb i j
                then (match set_at strict ti u r f with
                      | Some u' -> Some (VUnion ((Some i), u'))
                      | None -> None)
                else if strict
                     then None
                     else (match set_at strict ti (zero0 ti) r f with
                           | Some u' -> Some (VUnion ((Some i), u'))
                           | None -> None)
              | None ->
                (match set_at strict ti (zero0 ti) r f with
                 | Some u' -> Some (VUnion ((Some i), u'))
                 | None -> None))
           | None -> None)
        | _ -> None)
     | _ ->
       (match v with
        | VAgg vs ->
          (match child_type t i with
           | Some ti ->
             (match nth_error vs i with
              | Some vi ->
                (match set_at strict ti vi r f with
                 | Some vi' -> Some (VAgg (replace_nth vs i vi'))
                 | None -> None)
              | None -> None)
           | None -> None)
        | _ -> None))

(** val get_at : otype -> oval -> int list -> oval option **)

let rec get_at t v = function
| [] -> Some v
| i :: r ->
  (match t with
   | OScalar -> None
   | OUnion ts ->
     (match v with
      | VUnion (active, u) ->
        (match active with
         | Some j ->
           if Nat.eqb i j
           then (match nth_error ts i with
                 | Some ti -> get_at ti u r
                 | None -> None)
           else None
         | None -> None)
      | _ -> None)
   | _ ->
     (match v with
      | VAgg vs ->
        (match child_type t i with
         | Some ti ->
           (match nth_error vs i with
            | Some vi -> get_at ti vi r
            | None -> None)
         | None -> None)
      | _ -> None))

(** val elab : bool -> bool -> otype -> oval -> init -> oval option **)

let rec elab reset strict t v = function
| IExpr z0 -> (match t with
               | OScalar -> Some (VScalar z0)
               | _ -> None)
| IBrace items ->
  let rec go acc = function
  | [] -> Some acc
  | p0 :: r ->
    let (p, it') = p0 in
    (match set_at strict t acc p (fun ts vs -> elab reset strict ts vs it') with
     | Some acc' -> go acc' r
     | None -> None)
  in go (if reset then zero0 t else v) items

(** val initialize : otype -> (int list * init) list -> oval option **)

let initialize t items =
  elab true false t (zero0 t) (IBrace items)

(** val initialize_upstream :
    otype -> (int list * init) list -> oval option **)

let initialize_upstream t items =
  elab false true t (zero0 t) (IBrace items)

type cglobal = { cg_const : bool; cg_volatile : bool;
                 cg_init : Zarith_shim.z list }

type rexp =
| RConst of Zarith_shim.z
| RVar of int
| RRead of int * rexp
| RAdd of rexp * rexp

(** val eval_r :
    cglobal list -> (int -> Zarith_shim.z) -> (int -> Zarith_shim.z) -> rexp
    -> Zarith_shim.z option **)

let rec eval_r gs vol rho = function
| RConst z0 -> Some z0
| RVar x -> Some (rho x)
| RRead (g, i) ->
  (match eval_r gs vol rho i with
   | Some iv ->
     (match nth_error gs g with
      | Some gl ->
        if gl.cg_volatile
        then Some (vol g)
        else if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero iv)
                  (Zarith_shim.z_ltb iv (Coq_Z.of_nat (length gl.cg_init)))
             then Some (nth (Coq_Z.to_nat iv) gl.cg_init Zarith_shim.z_zero)
             else None
      | None -> None)
   | None -> None)
| RAdd (a, b) ->
  (match eval_r gs vol rho a with
   | Some x ->
     (match eval_r gs vol rho b with
      | Some y -> Some (Zarith_shim.z_add x y)
      | None -> None)
   | None -> None)

(** val subst : cglobal list -> rexp -> rexp **)

let rec subst gs e = match e with
| RRead (g, i) ->
  let i' = subst gs i in
  (match i' with
   | RConst iv ->
     (match nth_error gs g with
      | Some gl ->
        if (&&)
             ((&&) ((&&) gl.cg_const (negb gl.cg_volatile))
               (Zarith_shim.z_leb Zarith_shim.z_zero iv))
             (Zarith_shim.z_ltb iv (Coq_Z.of_nat (length gl.cg_init)))
        then RConst (nth (Coq_Z.to_nat iv) gl.cg_init Zarith_shim.z_zero)
        else RRead (g, i')
      | None -> RRead (g, i'))
   | _ -> RRead (g, i'))
| RAdd (a, b) -> RAdd ((subst gs a), (subst gs b))
| _ -> e

(** val subst_upstream : cglobal list -> rexp -> rexp **)

let rec subst_upstream gs e = match e with
| RRead (g, i) ->
  let i' = subst_upstream gs i in
  (match nth_error gs g with
   | Some gl ->
     if gl.cg_const
     then (match i' with
           | RConst iv ->
             if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero iv)
                  (Zarith_shim.z_ltb iv (Coq_Z.of_nat (length gl.cg_init)))
             then RConst (nth (Coq_Z.to_nat iv) gl.cg_init Zarith_shim.z_zero)
             else RConst Zarith_shim.z_zero
           | _ -> RConst Zarith_shim.z_zero)
     else RRead (g, i')
   | None -> RRead (g, i'))
| RAdd (a, b) -> RAdd ((subst_upstream gs a), (subst_upstream gs b))
| _ -> e

(** val sizeof_array :
    Zarith_shim.z -> bool -> Zarith_shim.z -> (Zarith_shim.z * int) option **)

let sizeof_array elem vla n_value =
  Some ((Zarith_shim.z_mul elem n_value), (if vla then Stdlib.succ 0 else 0))

(** val sizeof_array_upstream :
    Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> (Zarith_shim.z * int)
    option **)

let sizeof_array_upstream elem vla has_call n_value =
  if (&&) vla has_call
  then None
  else Some ((Zarith_shim.z_mul elem n_value),
         (if vla then Stdlib.succ 0 else 0))

(** val md_of : Zarith_shim.z -> machdep **)

let md_of c =
  if Zarith_shim.z_eqb c Zarith_shim.z_zero then x86_64 else x86_32

(** val ik_of : Zarith_shim.z -> ikind **)

let ik_of c =
  nth (Coq_Z.to_nat c) all_ikinds IInt

(** val index_of : ikind -> ikind list -> Zarith_shim.z -> Zarith_shim.z **)

let rec index_of k l i =
  match l with
  | [] -> Zarith_shim.z_opp Zarith_shim.z_one
  | x :: r ->
    if ikind_eqb k x
    then i
    else index_of k r (Zarith_shim.z_add i Zarith_shim.z_one)

(** val ik_code : ikind -> Zarith_shim.z **)

let ik_code k =
  index_of k all_ikinds Zarith_shim.z_zero

(** val at_of : Zarith_shim.z -> Zarith_shim.z -> atype **)

let at_of k w =
  if Zarith_shim.z_eqb k (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p1 Zarith_shim.z_one)))
  then AFloat FFloat
  else if Zarith_shim.z_eqb k (Zarith_shim.z_2p1 (Zarith_shim.z_2p
            (Zarith_shim.z_2p1 Zarith_shim.z_one)))
       then AFloat FDouble
       else if Zarith_shim.z_ltb w Zarith_shim.z_zero
            then AInt (ik_of k)
            else ABit ((ik_of k), w)

(** val at_code : atype -> Zarith_shim.z * Zarith_shim.z **)

let at_code = function
| AInt k -> ((ik_code k), (Zarith_shim.z_opp Zarith_shim.z_one))
| ABit (k, w) -> ((ik_code k), w)
| AFloat f ->
  (match f with
   | FFloat ->
     ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
       Zarith_shim.z_one))), (Zarith_shim.z_opp Zarith_shim.z_one))
   | FDouble ->
     ((Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
       Zarith_shim.z_one))), (Zarith_shim.z_opp Zarith_shim.z_one)))

(** val all_unops : unop list **)

let all_unops =
  ONeg :: (OBNot :: (OLNot :: []))

(** val all_binops : binop list **)

let all_binops =
  OAdd :: (OSub :: (OMul :: (ODiv :: (OMod :: (OShl :: (OShr :: (OBAnd :: (OBOr :: (OBXor :: (OEq :: (ONe :: (OLt :: (OGt :: (OLe :: (OGe :: (OLAnd :: (OLOr :: [])))))))))))))))))

(** val unop_of : Zarith_shim.z -> unop **)

let unop_of c =
  nth (Coq_Z.to_nat c) all_unops ONeg

(** val binop_of : Zarith_shim.z -> binop **)

let binop_of c =
  nth (Coq_Z.to_nat c) all_binops OAdd

(** val env_of : Zarith_shim.z list -> env **)

let env_of l n0 =
  nth n0 l Zarith_shim.z_zero

(** val fd_of :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) ->
    fdesc **)

let fd_of = function
| (p, al) ->
  let (p0, b) = p in
  let (s, a) = p0 in
  { fd_size = s; fd_align = a; fd_bits =
  (if Zarith_shim.z_ltb b Zarith_shim.z_zero then None else Some b);
  fd_alignas = al }

(** val api_ik_size : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_ik_size md k =
  ik_size (md_of md) (ik_of k)

(** val api_ik_align : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_ik_align md k =
  ik_align (md_of md) (ik_of k)

(** val api_ik_signed : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_ik_signed md k =
  ik_signed (md_of md) (ik_of k)

(** val api_ik_min : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_ik_min md k =
  ik_min (md_of md) (ik_of k)

(** val api_ik_max : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_ik_max md k =
  ik_max (md_of md) (ik_of k)

(** val api_rank : Zarith_shim.z -> Zarith_shim.z **)

let api_rank k =
  rank (ik_of k)

(** val api_conv_ik :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_conv_ik md k v =
  conv_ik (md_of md) (ik_of k) v

(** val api_in_ik :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_in_ik md k v =
  in_ik (md_of md) (ik_of k) v

(** val api_integer_promotion :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let api_integer_promotion md k w =
  at_code (integer_promotion (md_of md) (at_of k w))

(** val api_usual_arith_conv :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let api_usual_arith_conv md k1 w1 k2 w2 =
  at_code (usual_arith_conv (md_of md) (at_of k1 w1) (at_of k2 w2))

(** val api_arith_conv_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_arith_conv_upstream md k1 k2 =
  ik_code (arith_conv_upstream (md_of md) (ik_of k1) (ik_of k2))

(** val api_literal_type :
    Zarith_shim.z -> Zarith_shim.z -> bool -> bool -> Zarith_shim.z ->
    Zarith_shim.z option **)

let api_literal_type md v decimal u nl =
  match literal_type (md_of md) v decimal u nl with
  | Some k -> Some (ik_code k)
  | None -> None

(** val api_need_cast :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let api_need_cast md k1 w1 k2 w2 =
  need_cast (md_of md) (at_of k1 w1) (at_of k2 w2)

(** val api_need_cast_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_need_cast_upstream k1 w1 k2 w2 =
  need_cast_upstream (at_of k1 w1) (at_of k2 w2)

(** val api_conv_at :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let api_conv_at md k w v =
  conv_at (md_of md) (at_of k w) v

(** val api_ternary_type :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let api_ternary_type md k1 w1 k2 w2 =
  at_code (ternary_type (md_of md) (at_of k1 w1) (at_of k2 w2))

(** val api_eval_unop :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z option **)

let api_eval_unop md op k v =
  eval_unop (md_of md) (unop_of op) (ik_of k) v

(** val api_eval_binop :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_eval_binop md op ko k a b =
  eval_binop (md_of md) (binop_of op) (ik_of ko) (ik_of k) a b

(** val api_eval :
    Zarith_shim.z -> Zarith_shim.z list -> expr -> Zarith_shim.z option **)

let api_eval md rho e =
  eval (md_of md) (env_of rho) e

(** val api_const_fold : Zarith_shim.z -> expr -> expr **)

let api_const_fold md e =
  const_fold (md_of md) e

(** val api_const_fold_upstream : Zarith_shim.z -> expr -> expr **)

let api_const_fold_upstream md e =
  const_fold_upstream (md_of md) e

(** val api_const_value : expr -> Zarith_shim.z option **)

let api_const_value = function
| EConst (v, _) -> Some v
| _ -> None

(** val api_long_to_single_bits : Zarith_shim.z -> Zarith_shim.z **)

let api_long_to_single_bits n0 =
  single_bits (fold_long_to_single n0)

(** val api_long_to_single_bits_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_long_to_single_bits_upstream n0 =
  single_bits (fold_long_to_single_upstream n0)

(** val api_long_to_double_bits : Zarith_shim.z -> Zarith_shim.z **)

let api_long_to_double_bits n0 =
  double_bits (fold_long_to_double n0)

(** val api_hex_single_bits :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_hex_single_bits m e =
  single_bits
    (parse_hex_single ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x) m) e)

(** val api_hex_single_bits_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_hex_single_bits_upstream m e =
  single_bits
    (parse_hex_single_upstream
      ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x) m) e)

(** val api_hex_double_bits :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_hex_double_bits m e =
  double_bits
    (parse_hex_double ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x) m) e)

(** val api_bool_of_double_bits : Zarith_shim.z -> Zarith_shim.z **)

let api_bool_of_double_bits b =
  bool_of_double (Float.of_bits (Int64.repr b))

(** val api_double_to_int : Zarith_shim.z -> Zarith_shim.z option **)

let api_double_to_int b =
  fold_double_to_int (Float.of_bits (Int64.repr b))

(** val api_struct_size :
    bool -> Zarith_shim.z ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) list
    -> Zarith_shim.z **)

let api_struct_size packed alignas fs =
  struct_size packed alignas (map fd_of fs)

(** val api_struct_align :
    bool -> Zarith_shim.z ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) list
    -> Zarith_shim.z **)

let api_struct_align packed alignas fs =
  struct_align packed alignas (map fd_of fs)

(** val api_field_offsets :
    bool ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) list
    -> (Zarith_shim.z * Zarith_shim.z) list **)

let api_field_offsets packed fs =
  field_offsets packed (map fd_of fs)

(** val api_union_size :
    bool -> Zarith_shim.z ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) list
    -> Zarith_shim.z **)

let api_union_size packed alignas fs =
  union_size packed alignas (map fd_of fs)

(** val api_scalar_fd :
    Zarith_shim.z -> Zarith_shim.z ->
    ((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z **)

let api_scalar_fd md k =
  ((((ik_size (md_of md) (ik_of k)), (ik_align (md_of md) (ik_of k))),
    (Zarith_shim.z_opp Zarith_shim.z_one)), Zarith_shim.z_zero)

(** val api_initialize : otype -> (int list * init) list -> oval option **)

let api_initialize =
  initialize

(** val api_initialize_upstream :
    otype -> (int list * init) list -> oval option **)

let api_initialize_upstream =
  initialize_upstream

(** val api_get_at : otype -> oval -> int list -> oval option **)

let api_get_at =
  get_at

(** val cg_of : ((bool * bool) * Zarith_shim.z list) -> cglobal **)

let cg_of = function
| (p, i) -> let (c, v) = p in { cg_const = c; cg_volatile = v; cg_init = i }

(** val api_eval_r :
    ((bool * bool) * Zarith_shim.z list) list -> Zarith_shim.z list ->
    Zarith_shim.z list -> rexp -> Zarith_shim.z option **)

let api_eval_r gs vol rho e =
  eval_r (map cg_of gs) (fun n0 -> nth n0 vol Zarith_shim.z_zero) (fun n0 ->
    nth n0 rho Zarith_shim.z_zero) e

(** val api_subst :
    ((bool * bool) * Zarith_shim.z list) list -> rexp -> rexp **)

let api_subst gs e =
  subst (map cg_of gs) e

(** val api_subst_upstream :
    ((bool * bool) * Zarith_shim.z list) list -> rexp -> rexp **)

let api_subst_upstream gs e =
  subst_upstream (map cg_of gs) e

(** val api_sizeof_array :
    Zarith_shim.z -> bool -> Zarith_shim.z -> (Zarith_shim.z * int) option **)

let api_sizeof_array =
  sizeof_array

(** val api_sizeof_array_upstream :
    Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> (Zarith_shim.z * int)
    option **)

let api_sizeof_array_upstream =
  sizeof_array_upstream

(** val api_cond_const : cexp -> Zarith_shim.z option **)

let api_cond_const =
  cond_const

(** val api_cond_const_upstream : cexp -> Zarith_shim.z option **)

let api_cond_const_upstream =
  cond_const_upstream

(** val api_struct_size_upstream :
    bool -> Zarith_shim.z ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) list
    -> Zarith_shim.z **)

let api_struct_size_upstream packed alignas fs =
  struct_size_upstream packed alignas (map fd_of fs)

(** val api_field_offsets_upstream :
    bool ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z) list
    -> (Zarith_shim.z * Zarith_shim.z) list **)

let api_field_offsets_upstream packed fs =
  field_offsets_upstream packed (map fd_of fs)
