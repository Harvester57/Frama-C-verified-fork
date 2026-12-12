
(** val xorb : bool -> bool -> bool **)

let xorb b1 b2 =
  if b1 then if b2 then false else true else b2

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

  let rec coq_lor p q0 =
    Zarith_shim.z_pos_case
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun q1 -> Zarith_shim.z_2p1 (coq_lor p0 q1))
        (fun q1 -> Zarith_shim.z_2p1 (coq_lor p0 q1))
        (fun _ -> p)
        q0)
      (fun p0 ->
      Zarith_shim.z_pos_case
        (fun q1 -> Zarith_shim.z_2p1 (coq_lor p0 q1))
        (fun q1 -> Zarith_shim.z_2p (coq_lor p0 q1))
        (fun _ -> Zarith_shim.z_2p1 p0)
        q0)
      (fun _ ->
      Zarith_shim.z_pos_case
        (fun _ -> q0)
        (fun q1 -> Zarith_shim.z_2p1 q1)
        (fun _ -> q0)
        q0)
      p

  (** val pow : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let pow x =
    iter (Zarith_shim.z_mul x) Zarith_shim.z_one

  (** val shiftl_nat : Zarith_shim.z -> int -> Zarith_shim.z **)

  let rec shiftl_nat p n0 =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> p)
      (fun n1 -> Zarith_shim.z_2p (shiftl_nat p n1))
      n0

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
      let (q0, r) = pos_div_eucl a' b in
      let r' = Zarith_shim.z_succ_double r in
      if Zarith_shim.z_leb b r'
      then ((Zarith_shim.z_succ_double q0),
             ((fun a b -> Zarith_shim.z_max Zarith_shim.z_zero (Zarith_shim.z_sub a b))
               r' b))
      else ((Zarith_shim.z_double q0), r'))
      (fun a' ->
      let (q0, r) = pos_div_eucl a' b in
      let r' = Zarith_shim.z_double r in
      if Zarith_shim.z_leb b r'
      then ((Zarith_shim.z_succ_double q0),
             ((fun a b -> Zarith_shim.z_max Zarith_shim.z_zero (Zarith_shim.z_sub a b))
               r' b))
      else ((Zarith_shim.z_double q0), r'))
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

(** val existsb : ('a1 -> bool) -> 'a1 list -> bool **)

let rec existsb f = function
| [] -> false
| a :: l0 -> (||) (f a) (existsb f l0)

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
      (fun q0 -> Zarith_shim.z_succ_double (p_mod_two_p q0 m))
      (fun q0 -> Zarith_shim.z_double (p_mod_two_p q0 m))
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
    (fun q0 -> p_is_power2 q0)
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
  let (q0, r) = Zarith_shim.z_fdiv_rem m' m2 in
  ((q0, e'), (new_location m2 r))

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

(** val bmult :
    Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
    binary_float **)

let bmult prec emax m x y =
  match x with
  | B754_zero sx ->
    (match y with
     | B754_zero sy -> B754_zero (xorb sx sy)
     | B754_finite (sy, _, _) -> B754_zero (xorb sx sy)
     | _ -> B754_nan)
  | B754_infinity sx ->
    (match y with
     | B754_infinity sy -> B754_infinity (xorb sx sy)
     | B754_finite (sy, _, _) -> B754_infinity (xorb sx sy)
     | _ -> B754_nan)
  | B754_nan -> B754_nan
  | B754_finite (sx, mx, ex) ->
    (match y with
     | B754_zero sy -> B754_zero (xorb sx sy)
     | B754_infinity sy -> B754_infinity (xorb sx sy)
     | B754_nan -> B754_nan
     | B754_finite (sy, my, ey) ->
       sF2B prec emax
         (binary_round_aux prec emax m (xorb sx sy) (Zarith_shim.z_mul mx my)
           (Zarith_shim.z_add ex ey) Loc_Exact))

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

(** val fplus_naive :
    bool -> Zarith_shim.z -> Zarith_shim.z -> bool -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let fplus_naive sx mx ex sy my ey ez =
  Zarith_shim.z_add (cond_Zopp sx (fst (shl_align mx ex ez)))
    (cond_Zopp sy (fst (shl_align my ey ez)))

(** val bplus :
    Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
    binary_float **)

let bplus prec emax m x y =
  match x with
  | B754_zero sx ->
    (match y with
     | B754_zero sy ->
       if eqb sx sy
       then x
       else (match m with
             | Mode_DN -> B754_zero true
             | _ -> B754_zero false)
     | B754_nan -> B754_nan
     | _ -> y)
  | B754_infinity sx ->
    (match y with
     | B754_infinity sy -> if eqb sx sy then x else B754_nan
     | B754_nan -> B754_nan
     | _ -> x)
  | B754_nan -> B754_nan
  | B754_finite (sx, mx, ex) ->
    (match y with
     | B754_zero _ -> x
     | B754_infinity _ -> y
     | B754_nan -> B754_nan
     | B754_finite (sy, my, ey) ->
       let ez = Zarith_shim.z_min ex ey in
       binary_normalize prec emax m (fplus_naive sx mx ex sy my ey ez) ez
         (match m with
          | Mode_DN -> true
          | _ -> false))

(** val bminus :
    Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
    binary_float **)

let bminus prec emax m x y =
  match x with
  | B754_zero sx ->
    (match y with
     | B754_zero sy ->
       if eqb sx (negb sy)
       then x
       else (match m with
             | Mode_DN -> B754_zero true
             | _ -> B754_zero false)
     | B754_infinity sy -> B754_infinity (negb sy)
     | B754_nan -> B754_nan
     | B754_finite (sy, my, ey) -> B754_finite ((negb sy), my, ey))
  | B754_infinity sx ->
    (match y with
     | B754_infinity sy -> if eqb sx (negb sy) then x else B754_nan
     | B754_nan -> B754_nan
     | _ -> x)
  | B754_nan -> B754_nan
  | B754_finite (sx, mx, ex) ->
    (match y with
     | B754_zero _ -> x
     | B754_infinity sy -> B754_infinity (negb sy)
     | B754_nan -> B754_nan
     | B754_finite (sy, my, ey) ->
       let ez = Zarith_shim.z_min ex ey in
       binary_normalize prec emax m (fplus_naive sx mx ex (negb sy) my ey ez)
         ez (match m with
             | Mode_DN -> true
             | _ -> false))

(** val bdiv :
    Zarith_shim.z -> Zarith_shim.z -> mode -> binary_float -> binary_float ->
    binary_float **)

let bdiv prec emax m x y =
  match x with
  | B754_zero sx ->
    (match y with
     | B754_infinity sy -> B754_zero (xorb sx sy)
     | B754_finite (sy, _, _) -> B754_zero (xorb sx sy)
     | _ -> B754_nan)
  | B754_infinity sx ->
    (match y with
     | B754_zero sy -> B754_infinity (xorb sx sy)
     | B754_finite (sy, _, _) -> B754_infinity (xorb sx sy)
     | _ -> B754_nan)
  | B754_nan -> B754_nan
  | B754_finite (sx, mx, ex) ->
    (match y with
     | B754_zero sy -> B754_infinity (xorb sx sy)
     | B754_infinity sy -> B754_zero (xorb sx sy)
     | B754_nan -> B754_nan
     | B754_finite (sy, my, ey) ->
       sF2B prec emax
         (let (p, lz) = sFdiv_core_binary prec emax mx ex my ey in
          let (mz, ez) = p in
          binary_round_aux prec emax m (xorb sx sy) mz ez lz))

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

(** val is_finite :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> bool **)

let is_finite _ _ = function
| B754_zero0 _ -> true
| B754_finite0 (_, _, _) -> true
| _ -> false

(** val is_nan : Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> bool **)

let is_nan _ _ = function
| B754_nan0 (_, _) -> true
| _ -> false

(** val get_nan_pl :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> Zarith_shim.z **)

let get_nan_pl _ _ = function
| B754_nan0 (_, pl) -> pl
| _ -> Zarith_shim.z_one

(** val build_nan :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float0 **)

let build_nan prec emax x =
  B754_nan0 ((bsign prec emax x), (get_nan_pl prec emax x))

(** val bSN2B :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float ->
    binary_float0 **)

let bSN2B prec emax nan = function
| B754_zero s -> B754_zero0 s
| B754_infinity s -> B754_infinity0 s
| B754_nan -> build_nan prec emax nan
| B754_finite (s, m, e) -> B754_finite0 (s, m, e)

(** val bSN2B' :
    Zarith_shim.z -> Zarith_shim.z -> binary_float -> binary_float0 **)

let bSN2B' = (fun prec emax x -> bSN2B prec emax (B754_nan0 (false, Zarith_shim.z_one)) x)

(** val bopp :
    Zarith_shim.z -> Zarith_shim.z -> (binary_float0 -> binary_float0) ->
    binary_float0 -> binary_float0 **)

let bopp prec emax opp_nan x = match x with
| B754_zero0 sx -> B754_zero0 (negb sx)
| B754_infinity0 sx -> B754_infinity0 (negb sx)
| B754_nan0 (_, _) -> build_nan prec emax (opp_nan x)
| B754_finite0 (sx, mx, ex) -> B754_finite0 ((negb sx), mx, ex)

(** val bcompare0 :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> binary_float0 -> int
    option **)

let bcompare0 prec emax f1 f2 =
  bcompare prec emax (b2BSN prec emax f1) (b2BSN prec emax f2)

(** val bmult0 :
    Zarith_shim.z -> Zarith_shim.z -> (binary_float0 -> binary_float0 ->
    binary_float0) -> mode -> binary_float0 -> binary_float0 -> binary_float0 **)

let bmult0 prec emax mult_nan m x y =
  bSN2B prec emax (mult_nan x y)
    (bmult prec emax m (b2BSN prec emax x) (b2BSN prec emax y))

(** val binary_normalize0 :
    Zarith_shim.z -> Zarith_shim.z -> mode -> Zarith_shim.z -> Zarith_shim.z
    -> bool -> binary_float0 **)

let binary_normalize0 prec emax mode0 m e szero =
  bSN2B' prec emax (binary_normalize prec emax mode0 m e szero)

(** val bplus0 :
    Zarith_shim.z -> Zarith_shim.z -> (binary_float0 -> binary_float0 ->
    binary_float0) -> mode -> binary_float0 -> binary_float0 -> binary_float0 **)

let bplus0 prec emax plus_nan m x y =
  bSN2B prec emax (plus_nan x y)
    (bplus prec emax m (b2BSN prec emax x) (b2BSN prec emax y))

(** val bminus0 :
    Zarith_shim.z -> Zarith_shim.z -> (binary_float0 -> binary_float0 ->
    binary_float0) -> mode -> binary_float0 -> binary_float0 -> binary_float0 **)

let bminus0 prec emax minus_nan m x y =
  bSN2B prec emax (minus_nan x y)
    (bminus prec emax m (b2BSN prec emax x) (b2BSN prec emax y))

(** val bdiv0 :
    Zarith_shim.z -> Zarith_shim.z -> (binary_float0 -> binary_float0 ->
    binary_float0) -> mode -> binary_float0 -> binary_float0 -> binary_float0 **)

let bdiv0 prec emax div_nan m x y =
  bSN2B prec emax (div_nan x y)
    (bdiv prec emax m (b2BSN prec emax x) (b2BSN prec emax y))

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

(** val choose_nan_64 :
    (bool * Zarith_shim.z) list -> bool * Zarith_shim.z **)

let choose_nan_64 = function
| [] -> default_nan_64
| n0 :: _ -> n0

(** val choose_nan_32 :
    (bool * Zarith_shim.z) list -> bool * Zarith_shim.z **)

let choose_nan_32 = function
| [] -> default_nan_32
| n0 :: _ -> n0

(** val float_of_single_preserves_sNaN : bool **)

let float_of_single_preserves_sNaN =
  false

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
    else let (q0, r) =
           Zarith_shim.z_fdiv_rem
             (Zarith_shim.z_add (Zarith_shim.z_mul (unsigned nhi) modulus)
               (unsigned nlo))
             (unsigned d)
         in
         if zle q0 max_unsigned then Some ((repr q0), (repr r)) else None

  (** val divmods2 : int -> int -> int -> (int * int) option **)

  let divmods2 nhi nlo d =
    if eq_dec d zero
    then None
    else let (q0, r) =
           Zarith_shim.z_quot_rem
             (Zarith_shim.z_add (Zarith_shim.z_mul (signed nhi) modulus)
               (unsigned nlo))
             (signed d)
         in
         if (&&) (proj_sumbool (zle min_signed q0))
              (proj_sumbool (zle q0 max_signed))
         then Some ((repr q0), (repr r))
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
  (** val expand_nan_payload : Zarith_shim.z -> Zarith_shim.z **)

  let expand_nan_payload p =
    Coq_Pos.shiftl_nat p (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      0)))))))))))))))))))))))))))))

  (** val expand_nan : bool -> Zarith_shim.z -> binary_float0 **)

  let expand_nan s p =
    B754_nan0 (s, (expand_nan_payload p))

  (** val of_single_nan : float32 -> float **)

  let of_single_nan = function
  | B754_nan0 (s, p) ->
    if float_conversion_default_nan
    then default_nan_0
    else if float_of_single_preserves_sNaN
         then expand_nan s p
         else quiet_nan_64 (s, (expand_nan_payload p))
  | _ -> default_nan_0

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
    then default_nan_1
    else quiet_nan_32 (s, (reduce_nan_payload p))
  | _ -> default_nan_1

  (** val neg_nan : float -> float **)

  let neg_nan = function
  | B754_nan0 (s, p) -> B754_nan0 ((negb s), p)
  | _ -> default_nan_0

  (** val cons_pl :
      float -> (bool * Zarith_shim.z) list -> (bool * Zarith_shim.z) list **)

  let cons_pl x l =
    match x with
    | B754_nan0 (s, p) -> (s, p) :: l
    | _ -> l

  (** val binop_nan : float -> float -> float **)

  let binop_nan x y =
    quiet_nan_64 (choose_nan_64 (cons_pl x (cons_pl y [])))

  (** val zero : float **)

  let zero =
    B754_zero0 false

  (** val neg : float -> float **)

  let neg =
    bopp (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) neg_nan

  (** val add : float -> float -> float **)

  let add =
    bplus0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      binop_nan Mode_NE

  (** val sub : float -> float -> float **)

  let sub =
    bminus0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      binop_nan Mode_NE

  (** val mul : float -> float -> float **)

  let mul =
    bmult0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      binop_nan Mode_NE

  (** val div : float -> float -> float **)

  let div =
    bdiv0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      binop_nan Mode_NE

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

  (** val of_single : float32 -> float **)

  let of_single =
    bconv (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      of_single_nan Mode_NE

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

  (** val to_bits : float -> Int64.int **)

  let to_bits f =
    Int64.repr (bits_of_b64 f)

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

  (** val cons_pl :
      float32 -> (bool * Zarith_shim.z) list -> (bool * Zarith_shim.z) list **)

  let cons_pl x l =
    match x with
    | B754_nan0 (s, p) -> (s, p) :: l
    | _ -> l

  (** val binop_nan : float32 -> float32 -> float32 **)

  let binop_nan x y =
    quiet_nan_32 (choose_nan_32 (cons_pl x (cons_pl y [])))

  (** val zero : float32 **)

  let zero =
    B754_zero0 false

  (** val neg : float32 -> float32 **)

  let neg =
    bopp (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) neg_nan

  (** val add : float32 -> float32 -> float32 **)

  let add =
    bplus0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) binop_nan
      Mode_NE

  (** val sub : float32 -> float32 -> float32 **)

  let sub =
    bminus0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) binop_nan
      Mode_NE

  (** val mul : float32 -> float32 -> float32 **)

  let mul =
    bmult0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) binop_nan
      Mode_NE

  (** val div : float32 -> float32 -> float32 **)

  let div =
    bdiv0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) binop_nan
      Mode_NE

  (** val compare : float32 -> float32 -> int option **)

  let compare f1 f2 =
    bcompare0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) f1 f2

  (** val cmp : comparison0 -> float32 -> float32 -> bool **)

  let cmp c f1 f2 =
    cmp_of_comparison c (compare f1 f2)

  (** val to_bits : float32 -> Int.int **)

  let to_bits f =
    Int.repr (bits_of_b32 f)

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

(** val in_range : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let in_range lo hi z0 =
  (&&) (Zarith_shim.z_leb lo z0) (Zarith_shim.z_leb z0 hi)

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

(** val is_comp : typ -> bool **)

let is_comp t =
  match unroll t with
  | TComp (_, _, _) -> true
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

(** val typeof_lhost : lhost -> typ **)

let typeof_lhost = function
| LVar v -> v.vtype
| LMem e -> pointee (typeof e)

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

(** val alarm_code : alarm -> Zarith_shim.z **)

let alarm_code = function
| ADivByZero _ -> Zarith_shim.z_zero
| AMemAccess (_, _) -> Zarith_shim.z_one
| AIndexBound (_, _) -> (Zarith_shim.z_2p Zarith_shim.z_one)
| AInvalidShift (_, _) -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| AOverflow (k, _, _, _) ->
  (match k with
   | OSigned -> (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
   | OUnsigned -> (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
   | OSignedDowncast ->
     (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))
   | OUnsignedDowncast ->
     (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))
   | OPointerDowncast ->
     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one))))
| AFloatToInt (_, _, _) ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))
| AUninitialized _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| AIsNanOrInf (_, _) ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one)))
| AIsNan (_, _) ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| AFunctionPointer (_, _) ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| AInvalidBool _ ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))
| AInvalidPointer _ ->
  (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))
| AUnalignedPointer (_, _) ->
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))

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

(** val flags_all : flags **)

let flags_all =
  { f_remove_trivial = true; f_initialized = true; f_mem_access = true;
    f_div_mod = true; f_shift = true; f_left_shift_negative = true;
    f_right_shift_negative = true; f_signed_overflow = true;
    f_unsigned_overflow = true; f_signed_downcast = true;
    f_unsigned_downcast = true; f_pointer_downcast = true; f_float_to_int =
    true; f_finite_float = true; f_pointer_call = true; f_pointer_alignment =
    true; f_pointer_value = true; f_bool_value = true; f_safe_arrays = true;
    f_nan_only = false }

(** val with_trivial : flags -> flags **)

let with_trivial fl =
  { f_remove_trivial = false; f_initialized = fl.f_initialized; f_mem_access =
    fl.f_mem_access; f_div_mod = fl.f_div_mod; f_shift = fl.f_shift;
    f_left_shift_negative = fl.f_left_shift_negative; f_right_shift_negative =
    fl.f_right_shift_negative; f_signed_overflow = fl.f_signed_overflow;
    f_unsigned_overflow = fl.f_unsigned_overflow; f_signed_downcast =
    fl.f_signed_downcast; f_unsigned_downcast = fl.f_unsigned_downcast;
    f_pointer_downcast = fl.f_pointer_downcast; f_float_to_int =
    fl.f_float_to_int; f_finite_float = fl.f_finite_float; f_pointer_call =
    fl.f_pointer_call; f_pointer_alignment = fl.f_pointer_alignment;
    f_pointer_value = fl.f_pointer_value; f_bool_value = fl.f_bool_value;
    f_safe_arrays = fl.f_safe_arrays; f_nan_only = fl.f_nan_only }

type ub =
| UB_div_zero
| UB_signed_overflow
| UB_unsigned_overflow
| UB_shift
| UB_shift_neg_left
| UB_shift_neg_right
| UB_signed_downcast
| UB_unsigned_downcast
| UB_pointer_downcast
| UB_float_to_int
| UB_mem
| UB_align
| UB_uninit
| UB_bool
| UB_fptr
| UB_pointer_value
| UB_special_float

(** val ub_enabled : flags -> ub -> bool **)

let ub_enabled fl = function
| UB_div_zero -> fl.f_div_mod
| UB_signed_overflow -> fl.f_signed_overflow
| UB_unsigned_overflow -> fl.f_unsigned_overflow
| UB_shift -> fl.f_shift
| UB_shift_neg_left -> fl.f_left_shift_negative
| UB_shift_neg_right -> fl.f_right_shift_negative
| UB_signed_downcast -> fl.f_signed_downcast
| UB_unsigned_downcast -> fl.f_unsigned_downcast
| UB_pointer_downcast -> fl.f_pointer_downcast
| UB_float_to_int -> fl.f_float_to_int
| UB_mem -> fl.f_mem_access
| UB_align -> fl.f_pointer_alignment
| UB_uninit -> fl.f_initialized
| UB_bool -> fl.f_bool_value
| UB_fptr -> fl.f_pointer_call
| UB_pointer_value -> fl.f_pointer_value
| UB_special_float -> fl.f_finite_float

(** val ub_is_c99 : ub -> bool **)

let ub_is_c99 = function
| UB_unsigned_overflow -> false
| UB_shift_neg_right -> false
| UB_signed_downcast -> false
| UB_unsigned_downcast -> false
| UB_pointer_downcast -> false
| UB_special_float -> false
| _ -> true

type quirks = { q_f2i_raw_dst : bool; q_f2i_no_enum : bool;
                q_f2i_real_pred : bool; q_zero_len_no_valid : bool;
                q_shift_ge : bool; q_shift_crash : bool }

(** val q_upstream : quirks **)

let q_upstream =
  { q_f2i_raw_dst = true; q_f2i_no_enum = true; q_f2i_real_pred = true;
    q_zero_len_no_valid = true; q_shift_ge = true; q_shift_crash = true }

(** val q_verified : quirks **)

let q_verified =
  { q_f2i_raw_dst = false; q_f2i_no_enum = false; q_f2i_real_pred = false;
    q_zero_len_no_valid = false; q_shift_ge = false; q_shift_crash = false }

(** val ocaml_max_int : Zarith_shim.z **)

let ocaml_max_int =
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
    Zarith_shim.z_one

(** val dy_to_Q : bool -> Zarith_shim.z -> Zarith_shim.z -> q **)

let dy_to_Q s m e =
  Zarith_shim.z_case
    (fun _ -> { qnum = (if s then Zarith_shim.z_opp m else m); qden =
    Zarith_shim.z_one })
    (fun p -> { qnum =
    (Zarith_shim.z_mul (if s then Zarith_shim.z_opp m else m)
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) p));
    qden = Zarith_shim.z_one })
    (fun p -> { qnum = (if s then Zarith_shim.z_opp m else m); qden =
    (Coq_Pos.pow (Zarith_shim.z_2p Zarith_shim.z_one) p) })
    e

(** val bf_to_Q :
    Zarith_shim.z -> Zarith_shim.z -> binary_float0 -> q option **)

let bf_to_Q _ _ = function
| B754_zero0 _ -> Some { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
| B754_finite0 (s, m, e) -> Some (dy_to_Q s m e)
| _ -> None

(** val f64_to_Q : float -> q option **)

let f64_to_Q x =
  bf_to_Q (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x

(** val f32_to_Q : float32 -> q option **)

let f32_to_Q x =
  bf_to_Q (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) x

(** val qltb : q -> q -> bool **)

let qltb a b =
  negb (qle_bool b a)

(** val f32_of_Z : Zarith_shim.z -> float32 **)

let f32_of_Z z0 =
  bofZ (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) z0

(** val f64_of_Z : Zarith_shim.z -> float **)

let f64_of_Z z0 =
  bofZ (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) z0

type val0 =
| VInt of Zarith_shim.z
| VF32 of float32
| VF64 of float
| VPtr of Zarith_shim.z * Zarith_shim.z
| VFun of Zarith_shim.z

type 'a res =
| Ok of 'a
| Ub of ub
| Stuck

(** val bind : 'a1 res -> ('a1 -> 'a2 res) -> 'a2 res **)

let bind r f =
  match r with
  | Ok a -> f a
  | Ub k -> Ub k
  | Stuck -> Stuck

type mem = { m_size : (Zarith_shim.z -> Zarith_shim.z option);
             m_base : (Zarith_shim.z -> Zarith_shim.z);
             m_cont : (Zarith_shim.z -> Zarith_shim.z -> val0 option);
             m_fun : (Zarith_shim.z -> int option) }

type env =
  Zarith_shim.z -> Zarith_shim.z
  (* singleton inductive, whose constructor was mkenv *)

(** val blk : env -> var -> Zarith_shim.z **)

let blk en v =
  en v.vid

(** val valid_access :
    mem -> Zarith_shim.z -> Zarith_shim.z -> typ -> bool **)

let valid_access m b o t =
  match m.m_size b with
  | Some n0 ->
    (&&) (Zarith_shim.z_leb Zarith_shim.z_zero o)
      (Zarith_shim.z_leb (Zarith_shim.z_add o (sizeof t)) n0)
  | None -> false

(** val ptr_int : mem -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let ptr_int m b o =
  Zarith_shim.z_fmod (Zarith_shim.z_add (m.m_base b) o)
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p Zarith_shim.z_one)))))))

(** val aligned : mem -> Zarith_shim.z -> Zarith_shim.z -> typ -> bool **)

let aligned m b o t =
  match unroll t with
  | TVoid -> true
  | TFun _ -> true
  | _ ->
    Zarith_shim.z_eqb (Zarith_shim.z_fmod (ptr_int m b o) (alignof t))
      Zarith_shim.z_zero

(** val object_pointer : mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let object_pointer m b o =
  match m.m_size b with
  | Some n0 ->
    (&&) (Zarith_shim.z_leb Zarith_shim.z_zero o) (Zarith_shim.z_leb o n0)
  | None -> false

(** val is_null : Zarith_shim.z -> Zarith_shim.z -> bool **)

let is_null b o =
  (&&) (Zarith_shim.z_eqb b Zarith_shim.z_zero)
    (Zarith_shim.z_eqb o Zarith_shim.z_zero)

(** val raise : flags -> ub -> val0 -> val0 res **)

let raise fl k v =
  if (||) (ub_is_c99 k) (ub_enabled fl k) then Ub k else Ok v

(** val int_res : flags -> ikind -> Zarith_shim.z -> val0 res **)

let int_res fl k r =
  if in_range (ik_min k) (ik_max k) r
  then Ok (VInt r)
  else if ik_signed k
       then Ub UB_signed_overflow
       else raise fl UB_unsigned_overflow (VInt (wrap false (ik_bits k) r))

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

(** val special64 : flags -> float -> bool **)

let special64 fl x =
  if fl.f_nan_only
  then is_nan (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x
  else negb
         (is_finite (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x)

(** val special32 : flags -> float32 -> bool **)

let special32 fl x =
  if fl.f_nan_only
  then is_nan (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))) x
  else negb
         (is_finite (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) x)

(** val fres64 : flags -> float -> val0 res **)

let fres64 fl x =
  if special64 fl x then raise fl UB_special_float (VF64 x) else Ok (VF64 x)

(** val fres32 : flags -> float32 -> val0 res **)

let fres32 fl x =
  if special32 fl x then raise fl UB_special_float (VF32 x) else Ok (VF32 x)

(** val fop64 : binop -> float -> float -> float option **)

let fop64 op x y =
  match op with
  | PlusA -> Some (Float.add x y)
  | MinusA -> Some (Float.sub x y)
  | Mult -> Some (Float.mul x y)
  | Div -> Some (Float.div x y)
  | _ -> None

(** val fop32 : binop -> float32 -> float32 -> float32 option **)

let fop32 op x y =
  match op with
  | PlusA -> Some (Float32.add x y)
  | MinusA -> Some (Float32.sub x y)
  | Mult -> Some (Float32.mul x y)
  | Div -> Some (Float32.div x y)
  | _ -> None

(** val fcmp_op : binop -> comparison0 option **)

let fcmp_op = function
| Lt -> Some Clt
| Gt -> Some Cgt
| Le -> Some Cle
| Ge -> Some Cge
| Eq -> Some Ceq
| Ne -> Some Cne
| _ -> None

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

(** val unop_sem : flags -> unop -> typ -> val0 -> val0 res **)

let unop_sem fl op t v =
  match op with
  | Neg ->
    (match v with
     | VInt a ->
       (match ty_int_kind t with
        | Some k ->
          if ik_signed k
          then int_res fl k (Zarith_shim.z_opp a)
          else Ok (VInt (wrap false (ik_bits k) (Zarith_shim.z_opp a)))
        | None -> Stuck)
     | VF32 x -> fres32 fl (Float32.neg x)
     | VF64 x -> fres64 fl (Float.neg x)
     | _ -> Stuck)
  | BNot ->
    (match v with
     | VInt a ->
       (match ty_int_kind t with
        | Some k ->
          Ok (VInt (wrap (ik_signed k) (ik_bits k) (Zarith_shim.z_lnot a)))
        | None -> Stuck)
     | _ -> Stuck)
  | LNot ->
    (match v with
     | VInt a -> Ok (VInt (b2z (Zarith_shim.z_eqb a Zarith_shim.z_zero)))
     | VF32 x -> Ok (VInt (b2z (Float32.cmp Ceq x Float32.zero)))
     | VF64 x -> Ok (VInt (b2z (Float.cmp Ceq x Float.zero)))
     | VPtr (b, o) -> Ok (VInt (b2z (is_null b o)))
     | VFun _ -> Stuck)

(** val shift_count_ok : ikind -> Zarith_shim.z -> bool **)

let shift_count_ok k c =
  (&&) (Zarith_shim.z_leb Zarith_shim.z_zero c)
    (Zarith_shim.z_ltb c (ik_bits k))

(** val obj_check : mem -> Zarith_shim.z -> Zarith_shim.z -> val0 res **)

let obj_check m b o =
  if (||) (is_null b o) (object_pointer m b o)
  then Ok (VPtr (b, o))
  else Ub UB_pointer_value

(** val binop_sem :
    flags -> mem -> binop -> typ -> val0 -> val0 -> val0 res **)

let binop_sem fl m op t v1 v2 =
  match op with
  | PlusA ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt b ->
          (match ty_int_kind t with
           | Some k ->
             int_res fl k
               (match op with
                | PlusA -> Zarith_shim.z_add a b
                | MinusA -> Zarith_shim.z_sub a b
                | _ -> Zarith_shim.z_mul a b)
           | None -> Stuck)
        | _ -> Stuck)
     | VF32 x ->
       (match v2 with
        | VF32 y ->
          (match fop32 op x y with
           | Some r -> fres32 fl r
           | None -> Stuck)
        | _ -> Stuck)
     | VF64 x ->
       (match v2 with
        | VF64 y ->
          (match fop64 op x y with
           | Some r -> fres64 fl r
           | None -> Stuck)
        | _ -> Stuck)
     | _ -> Stuck)
  | MinusA ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt b ->
          (match ty_int_kind t with
           | Some k ->
             int_res fl k
               (match op with
                | PlusA -> Zarith_shim.z_add a b
                | MinusA -> Zarith_shim.z_sub a b
                | _ -> Zarith_shim.z_mul a b)
           | None -> Stuck)
        | _ -> Stuck)
     | VF32 x ->
       (match v2 with
        | VF32 y ->
          (match fop32 op x y with
           | Some r -> fres32 fl r
           | None -> Stuck)
        | _ -> Stuck)
     | VF64 x ->
       (match v2 with
        | VF64 y ->
          (match fop64 op x y with
           | Some r -> fres64 fl r
           | None -> Stuck)
        | _ -> Stuck)
     | _ -> Stuck)
  | Mult ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt b ->
          (match ty_int_kind t with
           | Some k ->
             int_res fl k
               (match op with
                | PlusA -> Zarith_shim.z_add a b
                | MinusA -> Zarith_shim.z_sub a b
                | _ -> Zarith_shim.z_mul a b)
           | None -> Stuck)
        | _ -> Stuck)
     | VF32 x ->
       (match v2 with
        | VF32 y ->
          (match fop32 op x y with
           | Some r -> fres32 fl r
           | None -> Stuck)
        | _ -> Stuck)
     | VF64 x ->
       (match v2 with
        | VF64 y ->
          (match fop64 op x y with
           | Some r -> fres64 fl r
           | None -> Stuck)
        | _ -> Stuck)
     | _ -> Stuck)
  | Div ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt b ->
          (match ty_int_kind t with
           | Some k ->
             if Zarith_shim.z_eqb b Zarith_shim.z_zero
             then Ub UB_div_zero
             else if (&&) (ik_signed k)
                       (negb
                         (in_range (ik_min k) (ik_max k)
                           (Zarith_shim.z_quot a b)))
                  then Ub UB_signed_overflow
                  else Ok (VInt
                         (match op with
                          | Div -> Zarith_shim.z_quot a b
                          | _ -> Zarith_shim.z_rem a b))
           | None -> Stuck)
        | _ -> Stuck)
     | VF32 x ->
       (match v2 with
        | VF32 y ->
          (match fop32 op x y with
           | Some r -> fres32 fl r
           | None -> Stuck)
        | _ -> Stuck)
     | VF64 x ->
       (match v2 with
        | VF64 y ->
          (match fop64 op x y with
           | Some r -> fres64 fl r
           | None -> Stuck)
        | _ -> Stuck)
     | _ -> Stuck)
  | Mod ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt b ->
          (match ty_int_kind t with
           | Some k ->
             if Zarith_shim.z_eqb b Zarith_shim.z_zero
             then Ub UB_div_zero
             else if (&&) (ik_signed k)
                       (negb
                         (in_range (ik_min k) (ik_max k)
                           (Zarith_shim.z_quot a b)))
                  then Ub UB_signed_overflow
                  else Ok (VInt
                         (match op with
                          | Div -> Zarith_shim.z_quot a b
                          | _ -> Zarith_shim.z_rem a b))
           | None -> Stuck)
        | _ -> Stuck)
     | _ -> Stuck)
  | Shiftlt ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt c ->
          (match ty_int_kind t with
           | Some k ->
             if negb (shift_count_ok k c)
             then Ub UB_shift
             else if (&&) (ik_signed k)
                       (Zarith_shim.z_ltb a Zarith_shim.z_zero)
                  then Ub UB_shift_neg_left
                  else int_res fl k
                         (Zarith_shim.z_mul a
                           (Zarith_shim.z_pow (Zarith_shim.z_2p
                             Zarith_shim.z_one) c))
           | None -> Stuck)
        | _ -> Stuck)
     | _ -> Stuck)
  | Shiftrt ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt c ->
          (match ty_int_kind t with
           | Some k ->
             if negb (shift_count_ok k c)
             then Ub UB_shift
             else if (&&) (ik_signed k)
                       (Zarith_shim.z_ltb a Zarith_shim.z_zero)
                  then raise fl UB_shift_neg_right (VInt
                         (Zarith_shim.z_shiftr a c))
                  else Ok (VInt (Zarith_shim.z_shiftr a c))
           | None -> Stuck)
        | _ -> Stuck)
     | _ -> Stuck)
  | Eq ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt b ->
          (match zcmp op a b with
           | Some r -> Ok (VInt (b2z r))
           | None -> Stuck)
        | _ -> Stuck)
     | VF32 x ->
       (match v2 with
        | VF32 y ->
          (match fcmp_op op with
           | Some c -> Ok (VInt (b2z (Float32.cmp c x y)))
           | None -> Stuck)
        | _ -> Stuck)
     | VF64 x ->
       (match v2 with
        | VF64 y ->
          (match fcmp_op op with
           | Some c -> Ok (VInt (b2z (Float.cmp c x y)))
           | None -> Stuck)
        | _ -> Stuck)
     | VPtr (b1, o1) ->
       (match v2 with
        | VPtr (b2, o2) ->
          let eq0 = (&&) (Zarith_shim.z_eqb b1 b2) (Zarith_shim.z_eqb o1 o2)
          in
          Ok (VInt (b2z (match op with
                         | Eq -> eq0
                         | _ -> negb eq0)))
        | _ -> Stuck)
     | VFun _ -> Stuck)
  | Ne ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt b ->
          (match zcmp op a b with
           | Some r -> Ok (VInt (b2z r))
           | None -> Stuck)
        | _ -> Stuck)
     | VF32 x ->
       (match v2 with
        | VF32 y ->
          (match fcmp_op op with
           | Some c -> Ok (VInt (b2z (Float32.cmp c x y)))
           | None -> Stuck)
        | _ -> Stuck)
     | VF64 x ->
       (match v2 with
        | VF64 y ->
          (match fcmp_op op with
           | Some c -> Ok (VInt (b2z (Float.cmp c x y)))
           | None -> Stuck)
        | _ -> Stuck)
     | VPtr (b1, o1) ->
       (match v2 with
        | VPtr (b2, o2) ->
          let eq0 = (&&) (Zarith_shim.z_eqb b1 b2) (Zarith_shim.z_eqb o1 o2)
          in
          Ok (VInt (b2z (match op with
                         | Eq -> eq0
                         | _ -> negb eq0)))
        | _ -> Stuck)
     | VFun _ -> Stuck)
  | BAnd ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt b ->
          (match ty_int_kind t with
           | Some k ->
             Ok (VInt
               (wrap (ik_signed k) (ik_bits k)
                 (match op with
                  | BAnd -> Zarith_shim.z_land a b
                  | BOr -> Zarith_shim.z_lor a b
                  | _ -> Zarith_shim.z_lxor a b)))
           | None -> Stuck)
        | _ -> Stuck)
     | _ -> Stuck)
  | BXor ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt b ->
          (match ty_int_kind t with
           | Some k ->
             Ok (VInt
               (wrap (ik_signed k) (ik_bits k)
                 (match op with
                  | BAnd -> Zarith_shim.z_land a b
                  | BOr -> Zarith_shim.z_lor a b
                  | _ -> Zarith_shim.z_lxor a b)))
           | None -> Stuck)
        | _ -> Stuck)
     | _ -> Stuck)
  | BOr ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt b ->
          (match ty_int_kind t with
           | Some k ->
             Ok (VInt
               (wrap (ik_signed k) (ik_bits k)
                 (match op with
                  | BAnd -> Zarith_shim.z_land a b
                  | BOr -> Zarith_shim.z_lor a b
                  | _ -> Zarith_shim.z_lxor a b)))
           | None -> Stuck)
        | _ -> Stuck)
     | _ -> Stuck)
  | PlusPI ->
    (match v1 with
     | VPtr (b, o) ->
       (match v2 with
        | VInt i ->
          obj_check m b
            (Zarith_shim.z_add o (Zarith_shim.z_mul i (sizeof (pointee t))))
        | _ -> Stuck)
     | _ -> Stuck)
  | MinusPI ->
    (match v1 with
     | VPtr (b, o) ->
       (match v2 with
        | VInt i ->
          obj_check m b
            (Zarith_shim.z_sub o (Zarith_shim.z_mul i (sizeof (pointee t))))
        | _ -> Stuck)
     | _ -> Stuck)
  | _ ->
    (match v1 with
     | VInt a ->
       (match v2 with
        | VInt b ->
          (match zcmp op a b with
           | Some r -> Ok (VInt (b2z r))
           | None -> Stuck)
        | _ -> Stuck)
     | VF32 x ->
       (match v2 with
        | VF32 y ->
          (match fcmp_op op with
           | Some c -> Ok (VInt (b2z (Float32.cmp c x y)))
           | None -> Stuck)
        | _ -> Stuck)
     | VF64 x ->
       (match v2 with
        | VF64 y ->
          (match fcmp_op op with
           | Some c -> Ok (VInt (b2z (Float.cmp c x y)))
           | None -> Stuck)
        | _ -> Stuck)
     | _ -> Stuck)

(** val cast_int : flags -> typ -> typ -> Zarith_shim.z -> val0 res **)

let cast_int fl src dst a =
  if is_bool_ty dst
  then Ok (VInt (b2z (negb (Zarith_shim.z_eqb a Zarith_shim.z_zero))))
  else (match dst_range dst with
        | Some p ->
          let (p0, hi) = p in
          let (p1, lo) = p0 in
          let (s, w) = p1 in
          if in_range lo hi a
          then Ok (VInt a)
          else let r = VInt (wrap s w a) in
               if is_narrowing src dst
               then raise fl
                      (if s then UB_signed_downcast else UB_unsigned_downcast)
                      r
               else Ok r
        | None -> Stuck)

(** val cast_f2i : typ -> Zarith_shim.z option -> bool -> val0 res **)

let cast_f2i dst z0 is_zero =
  if is_bool_ty dst
  then Ok (VInt (b2z (negb is_zero)))
  else (match dst_range dst with
        | Some p ->
          let (p0, hi) = p in
          let (_, lo) = p0 in
          (match z0 with
           | Some n0 ->
             if in_range lo hi n0 then Ok (VInt n0) else Ub UB_float_to_int
           | None -> Ub UB_float_to_int)
        | None -> Stuck)

(** val cast_sem : flags -> mem -> typ -> typ -> val0 -> val0 res **)

let cast_sem fl m src dst v =
  match unroll dst with
  | TInt _ ->
    (match v with
     | VInt a -> cast_int fl src dst a
     | VF32 x ->
       cast_f2i dst
         (zofB (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) x)
         (Float32.cmp Ceq x Float32.zero)
     | VF64 x ->
       cast_f2i dst
         (zofB (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x)
         (Float.cmp Ceq x Float.zero)
     | VPtr (b, o) ->
       if is_bool_ty dst
       then Ok (VInt (b2z (negb (is_null b o))))
       else (match dst_range dst with
             | Some p ->
               let (p0, hi) = p in
               let (p1, lo) = p0 in
               let (s, w) = p1 in
               let n0 = ptr_int m b o in
               if in_range lo hi n0
               then Ok (VInt n0)
               else if (&&) (is_narrowing (TPtr TVoid) dst)
                         (negb (is_intptr_name dst))
                    then raise fl UB_pointer_downcast (VInt (wrap s w n0))
                    else Ok (VInt (wrap s w n0))
             | None -> Stuck)
     | VFun _ -> Stuck)
  | TBitfield (_, _) ->
    (match v with
     | VInt a -> cast_int fl src dst a
     | VF32 x ->
       cast_f2i dst
         (zofB (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) x)
         (Float32.cmp Ceq x Float32.zero)
     | VF64 x ->
       cast_f2i dst
         (zofB (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x)
         (Float.cmp Ceq x Float.zero)
     | VPtr (b, o) ->
       if is_bool_ty dst
       then Ok (VInt (b2z (negb (is_null b o))))
       else (match dst_range dst with
             | Some p ->
               let (p0, hi) = p in
               let (p1, lo) = p0 in
               let (s, w) = p1 in
               let n0 = ptr_int m b o in
               if in_range lo hi n0
               then Ok (VInt n0)
               else if (&&) (is_narrowing (TPtr TVoid) dst)
                         (negb (is_intptr_name dst))
                    then raise fl UB_pointer_downcast (VInt (wrap s w n0))
                    else Ok (VInt (wrap s w n0))
             | None -> Stuck)
     | VFun _ -> Stuck)
  | TEnum _ ->
    (match v with
     | VInt a -> cast_int fl src dst a
     | VF32 x ->
       cast_f2i dst
         (zofB (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) x)
         (Float32.cmp Ceq x Float32.zero)
     | VF64 x ->
       cast_f2i dst
         (zofB (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x)
         (Float.cmp Ceq x Float.zero)
     | VPtr (b, o) ->
       if is_bool_ty dst
       then Ok (VInt (b2z (negb (is_null b o))))
       else (match dst_range dst with
             | Some p ->
               let (p0, hi) = p in
               let (p1, lo) = p0 in
               let (s, w) = p1 in
               let n0 = ptr_int m b o in
               if in_range lo hi n0
               then Ok (VInt n0)
               else if (&&) (is_narrowing (TPtr TVoid) dst)
                         (negb (is_intptr_name dst))
                    then raise fl UB_pointer_downcast (VInt (wrap s w n0))
                    else Ok (VInt (wrap s w n0))
             | None -> Stuck)
     | VFun _ -> Stuck)
  | TFloat f ->
    (match f with
     | FFloat ->
       (match v with
        | VInt a -> Ok (VF32 (f32_of_Z a))
        | VF32 x -> Ok (VF32 x)
        | VF64 x -> fres32 fl (Float.to_single x)
        | _ -> Stuck)
     | FDouble ->
       (match v with
        | VInt a -> Ok (VF64 (f64_of_Z a))
        | VF32 x -> Ok (VF64 (Float.of_single x))
        | VF64 x -> Ok (VF64 x)
        | _ -> Stuck))
  | TPtr u ->
    (match v with
     | VInt z0 ->
       (Zarith_shim.z_case
          (fun _ -> Ok (VPtr (Zarith_shim.z_zero,
          Zarith_shim.z_zero)))
          (fun _ -> Stuck)
          (fun _ -> Stuck)
          z0)
     | VPtr (b, o) ->
       if aligned m b o u then Ok (VPtr (b, o)) else Ub UB_align
     | VFun f -> Ok (VFun f)
     | _ -> Stuck)
  | _ -> Stuck

(** val is_scalar : typ -> bool **)

let is_scalar t =
  match unroll t with
  | TVoid -> false
  | TArray (_, _) -> false
  | TComp (_, _, _) -> false
  | TFun _ -> false
  | TNamed (_, _) -> false
  | _ -> true

(** val load : mem -> typ -> (Zarith_shim.z * Zarith_shim.z) -> val0 res **)

let load m t = function
| (b, o) ->
  if negb (is_scalar t)
  then Stuck
  else if negb (valid_access m b o t)
       then Ub UB_mem
       else (match m.m_cont b o with
             | Some v ->
               if is_bool_ty t
               then (match v with
                     | VInt z0 ->
                       (Zarith_shim.z_case
                          (fun _ -> Ok v)
                          (fun p ->
                          Zarith_shim.z_pos_case
                            (fun _ -> Ub UB_bool)
                            (fun _ -> Ub UB_bool)
                            (fun _ -> Ok v)
                            p)
                          (fun _ -> Ub UB_bool)
                          z0)
                     | _ -> Ub UB_bool)
               else Ok v
             | None -> Ub UB_uninit)

(** val fits : typ -> val0 -> bool **)

let fits t v =
  match unroll t with
  | TInt k ->
    (match v with
     | VInt z0 -> in_range (ik_min k) (ik_max k) z0
     | _ -> false)
  | TBitfield (k, _) ->
    (match v with
     | VInt z0 -> in_range (ik_min k) (ik_max k) z0
     | _ -> false)
  | TEnum k ->
    (match v with
     | VInt z0 -> in_range (ik_min k) (ik_max k) z0
     | _ -> false)
  | TFloat f ->
    (match f with
     | FFloat -> (match v with
                  | VF32 _ -> true
                  | _ -> false)
     | FDouble -> (match v with
                   | VF64 _ -> true
                   | _ -> false))
  | TPtr _ -> (match v with
               | VPtr (_, _) -> true
               | VFun _ -> true
               | _ -> false)
  | _ -> false

(** val tc : typ -> val0 res -> val0 res **)

let tc t r = match r with
| Ok v -> if fits t v then r else Stuck
| _ -> r

(** val eval : flags -> env -> mem -> exp -> val0 res **)

let rec eval fl en m e =
  tc (typeof e)
    (match e with
     | EConst (z0, _) -> Ok (VInt z0)
     | EFConst32 f -> fres32 fl f
     | EFConst64 f -> fres64 fl f
     | ELval lv ->
       bind (eval_lval fl en m lv) (fun a ->
         bind (eval_align fl en m lv) (fun _ -> load m (typeof_lval lv) a))
     | ESizeOf t -> Ok (VInt (sizeof t))
     | ESizeOfE e1 -> Ok (VInt (sizeof (typeof e1)))
     | EAlignOf t -> Ok (VInt (alignof t))
     | EUnOp (op, e1, t) ->
       bind (eval fl en m e1) (fun v -> unop_sem fl op t v)
     | EBinOp (op, e1, e2, t) ->
       bind (eval fl en m e1) (fun v1 ->
         bind (eval fl en m e2) (fun v2 -> binop_sem fl m op t v1 v2))
     | ECast (t, e1) ->
       bind (eval fl en m e1) (fun v -> cast_sem fl m (typeof e1) t v)
     | EAddrOf lv ->
       bind (eval_lval fl en m lv) (fun a ->
         let LV (_, o) = lv in
         (match o with
          | ONo -> Ok (VPtr ((fst a), (snd a)))
          | _ -> obj_check m (fst a) (snd a)))
     | EStartOf lv ->
       bind (eval_lval fl en m lv) (fun a ->
         let LV (_, o) = lv in
         (match o with
          | ONo -> Ok (VPtr ((fst a), (snd a)))
          | _ -> obj_check m (fst a) (snd a))))

(** val eval_lval :
    flags -> env -> mem -> lval -> (Zarith_shim.z * Zarith_shim.z) res **)

and eval_lval fl en m = function
| LV (h, o) ->
  bind (eval_lhost fl en m h) (fun a ->
    eval_offset fl en m (typeof_lhost h) o a)

(** val eval_lhost :
    flags -> env -> mem -> lhost -> (Zarith_shim.z * Zarith_shim.z) res **)

and eval_lhost fl en m = function
| LVar v -> Ok ((blk en v), Zarith_shim.z_zero)
| LMem e ->
  bind (eval fl en m e) (fun v ->
    match v with
    | VPtr (b, o) -> Ok (b, o)
    | _ -> Stuck)

(** val eval_offset :
    flags -> env -> mem -> typ -> offset -> (Zarith_shim.z * Zarith_shim.z) ->
    (Zarith_shim.z * Zarith_shim.z) res **)

and eval_offset fl en m t o a =
  match o with
  | ONo -> Ok a
  | OField (fty, foff, o') ->
    eval_offset fl en m fty o' ((fst a), (Zarith_shim.z_add (snd a) foff))
  | OIndex (i, o') ->
    bind (eval fl en m i) (fun v ->
      match v with
      | VInt z0 ->
        (match unroll t with
         | TArray (bt, _) ->
           eval_offset fl en m bt o' ((fst a),
             (Zarith_shim.z_add (snd a) (Zarith_shim.z_mul z0 (sizeof bt))))
         | _ -> Stuck)
      | _ -> Stuck)

(** val eval_align : flags -> env -> mem -> lval -> unit res **)

and eval_align fl en m = function
| LV (h, _) ->
  (match h with
   | LVar _ -> Ok ()
   | LMem e ->
     bind (eval fl en m e) (fun v ->
       match v with
       | VPtr (b, o) ->
         if aligned m b o (pointee (typeof e)) then Ok () else Ub UB_align
       | _ -> Stuck))

type tval =
| TVZ of Zarith_shim.z
| TVQ of q

(** val tv_Q : tval -> q **)

let tv_Q = function
| TVZ z0 -> inject_Z z0
| TVQ q0 -> q0

(** val val_term : mem -> val0 -> tval option **)

let val_term m = function
| VInt z0 -> Some (TVZ z0)
| VF32 x -> option_map (fun x0 -> TVQ x0) (f32_to_Q x)
| VF64 x -> option_map (fun x0 -> TVQ x0) (f64_to_Q x)
| VPtr (b, o) -> Some (TVZ (ptr_int m b o))
| VFun _ -> None

(** val eval_tc : flags -> env -> mem -> exp -> tval option **)

let eval_tc fl en m e =
  match eval fl en m e with
  | Ok v -> val_term m v
  | _ -> None

(** val raw_fits : typ -> val0 -> bool **)

let raw_fits t v =
  match unroll t with
  | TInt _ -> (match v with
               | VInt _ -> true
               | _ -> false)
  | TBitfield (_, _) -> (match v with
                         | VInt _ -> true
                         | _ -> false)
  | TEnum _ -> (match v with
                | VInt _ -> true
                | _ -> false)
  | TFloat f ->
    (match f with
     | FFloat -> (match v with
                  | VF32 _ -> true
                  | _ -> false)
     | FDouble -> (match v with
                   | VF64 _ -> true
                   | _ -> false))
  | TPtr _ -> (match v with
               | VPtr (_, _) -> true
               | VFun _ -> true
               | _ -> false)
  | _ -> false

(** val eval_raw : flags -> env -> mem -> exp -> val0 option **)

let eval_raw fl en m e = match e with
| EFConst32 f -> Some (VF32 f)
| EFConst64 f -> Some (VF64 f)
| ELval lv ->
  (match eval_lval fl en m lv with
   | Ok a ->
     let (b, o) = a in
     (match eval_align fl en m lv with
      | Ok _ ->
        if (&&) (is_scalar (typeof_lval lv))
             (valid_access m b o (typeof_lval lv))
        then (match m.m_cont b o with
              | Some v -> if raw_fits (typeof_lval lv) v then Some v else None
              | None -> None)
        else None
      | _ -> None)
   | _ -> None)
| EUnOp (op, e1, _) ->
  (match op with
   | Neg ->
     (match eval fl en m e1 with
      | Ok a ->
        (match a with
         | VF32 x -> Some (VF32 (Float32.neg x))
         | VF64 x -> Some (VF64 (Float.neg x))
         | _ -> (match eval fl en m e with
                 | Ok v -> Some v
                 | _ -> None))
      | _ -> (match eval fl en m e with
              | Ok v -> Some v
              | _ -> None))
   | _ -> (match eval fl en m e with
           | Ok v -> Some v
           | _ -> None))
| EBinOp (op, e1, e2, t) ->
  (match op with
   | PlusA ->
     (match eval fl en m e1 with
      | Ok a ->
        (match a with
         | VF32 x ->
           (match eval fl en m e2 with
            | Ok a0 ->
              (match a0 with
               | VF32 y -> option_map (fun x0 -> VF32 x0) (fop32 op x y)
               | _ -> (match eval fl en m e with
                       | Ok v -> Some v
                       | _ -> None))
            | _ -> (match eval fl en m e with
                    | Ok v -> Some v
                    | _ -> None))
         | VF64 x ->
           (match eval fl en m e2 with
            | Ok a0 ->
              (match a0 with
               | VF64 y -> option_map (fun x0 -> VF64 x0) (fop64 op x y)
               | _ -> (match eval fl en m e with
                       | Ok v -> Some v
                       | _ -> None))
            | _ -> (match eval fl en m e with
                    | Ok v -> Some v
                    | _ -> None))
         | _ -> (match eval fl en m e with
                 | Ok v -> Some v
                 | _ -> None))
      | _ -> (match eval fl en m e with
              | Ok v -> Some v
              | _ -> None))
   | MinusA ->
     (match eval fl en m e1 with
      | Ok a ->
        (match a with
         | VF32 x ->
           (match eval fl en m e2 with
            | Ok a0 ->
              (match a0 with
               | VF32 y -> option_map (fun x0 -> VF32 x0) (fop32 op x y)
               | _ -> (match eval fl en m e with
                       | Ok v -> Some v
                       | _ -> None))
            | _ -> (match eval fl en m e with
                    | Ok v -> Some v
                    | _ -> None))
         | VF64 x ->
           (match eval fl en m e2 with
            | Ok a0 ->
              (match a0 with
               | VF64 y -> option_map (fun x0 -> VF64 x0) (fop64 op x y)
               | _ -> (match eval fl en m e with
                       | Ok v -> Some v
                       | _ -> None))
            | _ -> (match eval fl en m e with
                    | Ok v -> Some v
                    | _ -> None))
         | _ -> (match eval fl en m e with
                 | Ok v -> Some v
                 | _ -> None))
      | _ -> (match eval fl en m e with
              | Ok v -> Some v
              | _ -> None))
   | Mult ->
     (match eval fl en m e1 with
      | Ok a ->
        (match a with
         | VF32 x ->
           (match eval fl en m e2 with
            | Ok a0 ->
              (match a0 with
               | VF32 y -> option_map (fun x0 -> VF32 x0) (fop32 op x y)
               | _ -> (match eval fl en m e with
                       | Ok v -> Some v
                       | _ -> None))
            | _ -> (match eval fl en m e with
                    | Ok v -> Some v
                    | _ -> None))
         | VF64 x ->
           (match eval fl en m e2 with
            | Ok a0 ->
              (match a0 with
               | VF64 y -> option_map (fun x0 -> VF64 x0) (fop64 op x y)
               | _ -> (match eval fl en m e with
                       | Ok v -> Some v
                       | _ -> None))
            | _ -> (match eval fl en m e with
                    | Ok v -> Some v
                    | _ -> None))
         | _ -> (match eval fl en m e with
                 | Ok v -> Some v
                 | _ -> None))
      | _ -> (match eval fl en m e with
              | Ok v -> Some v
              | _ -> None))
   | Div ->
     (match eval fl en m e1 with
      | Ok a ->
        (match a with
         | VF32 x ->
           (match eval fl en m e2 with
            | Ok a0 ->
              (match a0 with
               | VF32 y -> option_map (fun x0 -> VF32 x0) (fop32 op x y)
               | _ -> (match eval fl en m e with
                       | Ok v -> Some v
                       | _ -> None))
            | _ -> (match eval fl en m e with
                    | Ok v -> Some v
                    | _ -> None))
         | VF64 x ->
           (match eval fl en m e2 with
            | Ok a0 ->
              (match a0 with
               | VF64 y -> option_map (fun x0 -> VF64 x0) (fop64 op x y)
               | _ -> (match eval fl en m e with
                       | Ok v -> Some v
                       | _ -> None))
            | _ -> (match eval fl en m e with
                    | Ok v -> Some v
                    | _ -> None))
         | _ -> (match eval fl en m e with
                 | Ok v -> Some v
                 | _ -> None))
      | _ -> (match eval fl en m e with
              | Ok v -> Some v
              | _ -> None))
   | PlusPI ->
     (match eval fl en m e1 with
      | Ok a ->
        (match a with
         | VPtr (b, o) ->
           (match eval fl en m e2 with
            | Ok a0 ->
              (match a0 with
               | VInt i ->
                 Some (VPtr (b,
                   (Zarith_shim.z_add o
                     (Zarith_shim.z_mul i (sizeof (pointee t))))))
               | _ -> (match eval fl en m e with
                       | Ok v -> Some v
                       | _ -> None))
            | _ -> (match eval fl en m e with
                    | Ok v -> Some v
                    | _ -> None))
         | _ -> (match eval fl en m e with
                 | Ok v -> Some v
                 | _ -> None))
      | _ -> (match eval fl en m e with
              | Ok v -> Some v
              | _ -> None))
   | MinusPI ->
     (match eval fl en m e1 with
      | Ok a ->
        (match a with
         | VPtr (b, o) ->
           (match eval fl en m e2 with
            | Ok a0 ->
              (match a0 with
               | VInt i ->
                 Some (VPtr (b,
                   (Zarith_shim.z_sub o
                     (Zarith_shim.z_mul i (sizeof (pointee t))))))
               | _ -> (match eval fl en m e with
                       | Ok v -> Some v
                       | _ -> None))
            | _ -> (match eval fl en m e with
                    | Ok v -> Some v
                    | _ -> None))
         | _ -> (match eval fl en m e with
                 | Ok v -> Some v
                 | _ -> None))
      | _ -> (match eval fl en m e with
              | Ok v -> Some v
              | _ -> None))
   | _ -> (match eval fl en m e with
           | Ok v -> Some v
           | _ -> None))
| ECast (t, e1) ->
  (match unroll t with
   | TFloat f ->
     (match f with
      | FFloat ->
        (match eval fl en m e1 with
         | Ok a ->
           (match a with
            | VF64 x -> Some (VF32 (Float.to_single x))
            | _ -> (match eval fl en m e with
                    | Ok v -> Some v
                    | _ -> None))
         | _ -> (match eval fl en m e with
                 | Ok v -> Some v
                 | _ -> None))
      | FDouble -> (match eval fl en m e with
                    | Ok v -> Some v
                    | _ -> None))
   | _ -> (match eval fl en m e with
           | Ok v -> Some v
           | _ -> None))
| EAddrOf lv ->
  (match eval_lval fl en m lv with
   | Ok a -> let (b, o) = a in Some (VPtr (b, o))
   | _ -> None)
| EStartOf lv ->
  (match eval_lval fl en m lv with
   | Ok a -> let (b, o) = a in Some (VPtr (b, o))
   | _ -> None)
| _ -> (match eval fl en m e with
        | Ok v -> Some v
        | _ -> None)

(** val eval_traw : flags -> env -> mem -> exp -> tval option **)

let eval_traw fl en m e =
  match eval_raw fl en m e with
  | Some v -> val_term m v
  | None -> None

(** val shift_cap : Zarith_shim.z **)

let shift_cap =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))

(** val math_bin : binop -> tval -> tval -> tval option **)

let math_bin op a b =
  match a with
  | TVZ x ->
    (match b with
     | TVZ y ->
       (match op with
        | PlusA -> Some (TVZ (Zarith_shim.z_add x y))
        | MinusA -> Some (TVZ (Zarith_shim.z_sub x y))
        | Mult -> Some (TVZ (Zarith_shim.z_mul x y))
        | Div ->
          if Zarith_shim.z_eqb y Zarith_shim.z_zero
          then None
          else Some (TVZ (Zarith_shim.z_quot x y))
        | Mod ->
          if Zarith_shim.z_eqb y Zarith_shim.z_zero
          then None
          else Some (TVZ (Zarith_shim.z_rem x y))
        | Shiftlt ->
          if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero y)
               (Zarith_shim.z_leb y shift_cap)
          then Some (TVZ
                 (Zarith_shim.z_mul x
                   (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) y)))
          else None
        | Shiftrt ->
          if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero y)
               (Zarith_shim.z_leb y shift_cap)
          then Some (TVZ (Zarith_shim.z_shiftr x y))
          else None
        | _ -> None)
     | TVQ _ ->
       (match op with
        | PlusA -> Some (TVQ (qplus (tv_Q a) (tv_Q b)))
        | MinusA -> Some (TVQ (qminus (tv_Q a) (tv_Q b)))
        | Mult -> Some (TVQ (qmult (tv_Q a) (tv_Q b)))
        | Div ->
          if qeq_bool (tv_Q b) { qnum = Zarith_shim.z_zero; qden =
               Zarith_shim.z_one }
          then None
          else Some (TVQ (qdiv (tv_Q a) (tv_Q b)))
        | _ -> None))
  | TVQ _ ->
    (match op with
     | PlusA -> Some (TVQ (qplus (tv_Q a) (tv_Q b)))
     | MinusA -> Some (TVQ (qminus (tv_Q a) (tv_Q b)))
     | Mult -> Some (TVQ (qmult (tv_Q a) (tv_Q b)))
     | Div ->
       if qeq_bool (tv_Q b) { qnum = Zarith_shim.z_zero; qden =
            Zarith_shim.z_one }
       then None
       else Some (TVQ (qdiv (tv_Q a) (tv_Q b)))
     | _ -> None)

(** val math_op : binop -> bool **)

let math_op = function
| PlusA -> true
| MinusA -> true
| Mult -> true
| Div -> true
| Mod -> true
| Shiftlt -> true
| Shiftrt -> true
| _ -> false

(** val obind : 'a1 option -> ('a1 -> 'a2 option) -> 'a2 option **)

let obind o f =
  match o with
  | Some a -> f a
  | None -> None

(** val eval_term : flags -> env -> mem -> term -> tval option **)

let eval_term fl en m = function
| TmC e -> eval_tc fl en m e
| TmMath e ->
  (match e with
   | EUnOp (op, e1, _) ->
     (match op with
      | Neg ->
        obind (eval_tc fl en m e1) (fun a ->
          match a with
          | TVZ z0 -> Some (TVZ (Zarith_shim.z_opp z0))
          | TVQ q0 -> Some (TVQ (qopp q0)))
      | _ -> eval_tc fl en m e)
   | EBinOp (op, e1, e2, _) ->
     if math_op op
     then obind (eval_tc fl en m e1) (fun a ->
            obind (eval_tc fl en m e2) (fun b -> math_bin op a b))
     else eval_tc fl en m e
   | _ -> eval_tc fl en m e)
| TmRaw e -> eval_traw fl en m e
| TmZ z0 -> Some (TVZ z0)
| TmUintptr e ->
  (match eval fl en m e with
   | Ok a ->
     (match a with
      | VInt z0 ->
        Some (TVZ
          (Zarith_shim.z_fmod z0
            (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one)))))))))
      | VPtr (b, o) -> Some (TVZ (ptr_int m b o))
      | _ -> None)
   | _ -> None)

(** val eval_rel : rel -> tval -> tval -> bool **)

let eval_rel r a b =
  match a with
  | TVZ x ->
    (match b with
     | TVZ y ->
       (match r with
        | RLt -> Zarith_shim.z_ltb x y
        | RLe -> Zarith_shim.z_leb x y
        | REq -> Zarith_shim.z_eqb x y
        | RNe -> negb (Zarith_shim.z_eqb x y))
     | TVQ _ ->
       let x0 = tv_Q a in
       let y = tv_Q b in
       (match r with
        | RLt -> qltb x0 y
        | RLe -> qle_bool x0 y
        | REq -> qeq_bool x0 y
        | RNe -> negb (qeq_bool x0 y)))
  | TVQ _ ->
    let x = tv_Q a in
    let y = tv_Q b in
    (match r with
     | RLt -> qltb x y
     | RLe -> qle_bool x y
     | REq -> qeq_bool x y
     | RNe -> negb (qeq_bool x y))

(** val eval_pred : flags -> env -> mem -> pred -> bool option **)

let rec eval_pred fl en m = function
| PTrue -> Some true
| PRel (r, t1, t2) ->
  obind (eval_term fl en m t1) (fun a ->
    obind (eval_term fl en m t2) (fun b -> Some (eval_rel r a b)))
| PAnd (p1, p2) ->
  (match eval_pred fl en m p1 with
   | Some b -> if b then eval_pred fl en m p2 else Some false
   | None -> None)
| POr (p1, p2) ->
  (match eval_pred fl en m p1 with
   | Some b -> if b then Some true else eval_pred fl en m p2
   | None -> None)
| PNot p1 -> option_map negb (eval_pred fl en m p1)
| PValid lv ->
  (match eval_lval fl en m lv with
   | Ok a -> let (b, o) = a in Some (valid_access m b o (typeof_lval lv))
   | _ -> None)
| PValidRead lv ->
  (match eval_lval fl en m lv with
   | Ok a -> let (b, o) = a in Some (valid_access m b o (typeof_lval lv))
   | _ -> None)
| PInitialized lv ->
  (match eval_lval fl en m lv with
   | Ok a ->
     let (b, o) = a in
     Some
     ((&&) (valid_access m b o (typeof_lval lv))
       (match m.m_cont b o with
        | Some _ -> true
        | None -> false))
   | _ -> None)
| PIsFinite (e, _) ->
  (match eval_raw fl en m e with
   | Some v ->
     (match v with
      | VF32 x ->
        Some
          (is_finite (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one))))))) x)
      | VF64 x ->
        Some
          (is_finite (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
            (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x)
      | _ -> None)
   | None -> None)
| PIsNaN (e, _) ->
  (match eval_raw fl en m e with
   | Some v ->
     (match v with
      | VF32 x ->
        Some
          (is_nan (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one))))))) x)
      | VF64 x ->
        Some
          (is_nan (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
            (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x)
      | _ -> None)
   | None -> None)
| PValidFunction (e, n0) ->
  (match eval fl en m e with
   | Ok a ->
     (match a with
      | VFun f ->
        Some (match m.m_fun f with
              | Some n' -> Nat.eqb n0 n'
              | None -> false)
      | _ -> Some false)
   | _ -> None)
| PObjectPointerOrNull e ->
  (match eval_raw fl en m e with
   | Some v ->
     (match v with
      | VPtr (b, o) -> Some ((||) (is_null b o) (object_pointer m b o))
      | _ -> None)
   | None -> None)
| PAligned (e, a) ->
  (match eval fl en m e with
   | Ok a0 ->
     (match a0 with
      | VInt z0 ->
        Some (Zarith_shim.z_eqb (Zarith_shim.z_fmod z0 a) Zarith_shim.z_zero)
      | VPtr (b, o) ->
        Some
          (Zarith_shim.z_eqb (Zarith_shim.z_fmod (ptr_int m b o) a)
            Zarith_shim.z_zero)
      | _ -> None)
   | _ -> None)

(** val bound_rel : bkind -> Zarith_shim.z -> term -> pred **)

let bound_rel b n0 t =
  match b with
  | Lower -> PRel (RLe, (TmZ n0), t)
  | Upper -> PRel (RLe, t, (TmZ n0))

(** val create_pred : quirks -> alarm -> pred **)

let create_pred q0 = function
| ADivByZero e -> PRel (RNe, (TmC e), (TmZ Zarith_shim.z_zero))
| AMemAccess (lv, a0) ->
  (match a0 with
   | ForReading -> PValidRead lv
   | ForWriting -> PValid lv)
| AIndexBound (i, sz) ->
  (match sz with
   | Some n0 -> PRel (RLt, (TmC i), (TmZ n0))
   | None -> PRel (RLe, (TmZ Zarith_shim.z_zero), (TmC i)))
| AInvalidShift (e, ub0) ->
  (match ub0 with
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
  let t = if q0.q_f2i_real_pred then TmMath e else TmC e in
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

let valid_index q0 rt e n0 =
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
  ((&&) (negb q0.q_zero_len_no_valid)
    (Zarith_shim.z_leb n0 Zarith_shim.z_zero)))

(** val check_access :
    quirks -> flags -> lval -> access -> bool -> offset -> typ -> bool -> gen **)

let rec check_access q0 fl lv acc def o t in_s =
  match o with
  | ONo -> if def then ((AMemAccess (lv, acc)), false) :: [] else []
  | OField (fty, _, o') -> check_access q0 fl lv acc def o' fty true
  | OIndex (i, o') ->
    (match unroll t with
     | TArray (bt, n0) ->
       (match n0 with
        | Some n1 ->
          if (||) fl.f_safe_arrays (negb in_s)
          then let (al, fb) = valid_index q0 fl.f_remove_trivial i n1 in
               app al (check_access q0 fl lv acc ((||) def fb) o' bt in_s)
          else check_access q0 fl lv acc true o' bt in_s
        | None -> check_access q0 fl lv acc true o' bt in_s)
     | _ -> [])

(** val lval_assertion : quirks -> flags -> lval -> access -> gen **)

let lval_assertion q0 fl lv acc =
  let LV (h, o) = lv in
  (match h with
   | LVar v -> check_access q0 fl lv acc false o v.vtype false
   | LMem e ->
     if is_fun (typeof_lval lv)
     then []
     else check_access q0 fl lv acc true o (pointee (typeof e)) false)

(** val init_assertion : lval -> gen **)

let init_assertion lv =
  let t = typeof_lval lv in
  let LV (h, o) = lv in
  (match h with
   | LVar v ->
     (match o with
      | ONo ->
        if (&&) (negb ((||) ((||) v.vglob v.vformal) v.vtemp))
             (negb (is_comp t))
        then ((AUninitialized lv), false) :: []
        else []
      | _ ->
        if negb ((||) (is_fun t) (is_comp t))
        then ((AUninitialized lv), false) :: []
        else [])
   | LMem _ ->
     if negb ((||) (is_fun t) (is_comp t))
     then ((AUninitialized lv), false) :: []
     else [])

(** val uminus : bool -> exp -> ikind -> gen **)

let uminus rt e1 k =
  let mn = min_signed0 (ik_bits k) in
  let a = AOverflow (OSigned, e1, (Zarith_shim.z_add mn Zarith_shim.z_one),
    Lower)
  in
  if rt
  then (match cfold e1 with
        | Some c -> if Zarith_shim.z_eqb c mn then (a, true) :: [] else []
        | None -> (a, false) :: [])
  else (a, false) :: []

(** val msa : bool -> bool -> exp -> binop -> exp -> exp -> ikind -> gen **)

let msa rt signed0 e op l r k =
  let w = ik_bits k in
  let mn = if signed0 then min_signed0 w else Zarith_shim.z_zero in
  let mx = if signed0 then max_signed0 w else max_unsigned0 w in
  let ok = if signed0 then OSigned else OUnsigned in
  let al = fun b inv -> ((AOverflow (ok, e,
    (match b with
     | Lower -> mn
     | Upper -> mx),
    b)), inv)
  in
  let both = (al Lower false) :: ((al Upper false) :: []) in
  if rt
  then (match cfold l with
        | Some v ->
          (match cfold r with
           | Some b ->
             let v0 =
               match op with
               | PlusA -> Zarith_shim.z_add v b
               | MinusA -> Zarith_shim.z_sub v b
               | _ -> Zarith_shim.z_mul v b
             in
             if Zarith_shim.z_ltb mx v0
             then (al Upper true) :: []
             else if Zarith_shim.z_ltb v0 mn
                  then (al Lower true) :: []
                  else []
           | None ->
             (match op with
              | PlusA ->
                if Zarith_shim.z_ltb Zarith_shim.z_zero v
                then (al Upper false) :: []
                else if Zarith_shim.z_ltb v Zarith_shim.z_zero
                     then (al Lower false) :: []
                     else []
              | MinusA ->
                (match cfold r with
                 | Some v' ->
                   if Zarith_shim.z_ltb Zarith_shim.z_zero v'
                   then (al Lower false) :: []
                   else if Zarith_shim.z_ltb v' Zarith_shim.z_zero
                        then (al Upper false) :: []
                        else []
                 | None ->
                   if signed0
                   then if Zarith_shim.z_ltb (Zarith_shim.z_opp
                             Zarith_shim.z_one) v
                        then (al Upper false) :: []
                        else if Zarith_shim.z_ltb v (Zarith_shim.z_opp
                                  Zarith_shim.z_one)
                             then (al Lower false) :: []
                             else []
                   else (al Lower false) :: [])
              | _ ->
                if (||) (Zarith_shim.z_eqb v Zarith_shim.z_zero)
                     (Zarith_shim.z_eqb v Zarith_shim.z_one)
                then []
                else both))
        | None ->
          (match cfold r with
           | Some v ->
             (match op with
              | PlusA ->
                if Zarith_shim.z_ltb Zarith_shim.z_zero v
                then (al Upper false) :: []
                else if Zarith_shim.z_ltb v Zarith_shim.z_zero
                     then (al Lower false) :: []
                     else []
              | MinusA ->
                (match cfold r with
                 | Some v' ->
                   if Zarith_shim.z_ltb Zarith_shim.z_zero v'
                   then (al Lower false) :: []
                   else if Zarith_shim.z_ltb v' Zarith_shim.z_zero
                        then (al Upper false) :: []
                        else []
                 | None ->
                   if signed0
                   then if Zarith_shim.z_ltb (Zarith_shim.z_opp
                             Zarith_shim.z_one) v
                        then (al Upper false) :: []
                        else if Zarith_shim.z_ltb v (Zarith_shim.z_opp
                                  Zarith_shim.z_one)
                             then (al Lower false) :: []
                             else []
                   else (al Lower false) :: [])
              | _ ->
                if (||) (Zarith_shim.z_eqb v Zarith_shim.z_zero)
                     (Zarith_shim.z_eqb v Zarith_shim.z_one)
                then []
                else both)
           | None -> both))
  else both

(** val divmod : bool -> exp -> gen **)

let divmod rt d =
  if rt
  then (match cfold d with
        | Some v ->
          if Zarith_shim.z_eqb v Zarith_shim.z_zero
          then ((ADivByZero d), true) :: []
          else []
        | None -> ((ADivByZero d), false) :: [])
  else ((ADivByZero d), false) :: []

(** val signed_div : bool -> exp -> exp -> exp -> gen **)

let signed_div rt e l r =
  let w = bits_bf (typeof r) in
  let a = AOverflow (OSigned, e, (max_signed0 w), Upper) in
  if rt
  then (match cfold l with
        | Some c ->
          if negb (Zarith_shim.z_eqb c (min_signed0 w))
          then []
          else (match cfold r with
                | Some d ->
                  if negb
                       (Zarith_shim.z_eqb d (Zarith_shim.z_opp
                         Zarith_shim.z_one))
                  then []
                  else (a, true) :: []
                | None -> (a, false) :: [])
        | None ->
          (match cfold r with
           | Some d ->
             if negb
                  (Zarith_shim.z_eqb d (Zarith_shim.z_opp Zarith_shim.z_one))
             then []
             else (a, false) :: []
           | None -> (a, false) :: []))
  else (a, false) :: []

(** val shift_check : bool -> exp -> Zarith_shim.z option -> gen **)

let shift_check rt e ub0 =
  let a = AInvalidShift (e, ub0) in
  if rt
  then (match cfold e with
        | Some c ->
          let up_ok =
            match ub0 with
            | Some u -> Zarith_shim.z_ltb c u
            | None -> true
          in
          if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero c) up_ok
          then []
          else (a, true) :: []
        | None -> (a, false) :: [])
  else (a, false) :: []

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

(** val shift_overflow :
    quirks -> bool -> bool -> exp -> binop -> exp -> exp -> ikind -> gen **)

let shift_overflow q0 rt signed0 e op l r k =
  match op with
  | Shiftlt ->
    let mx = rng_max signed0 (ik_bits k) in
    let a = AOverflow ((if signed0 then OSigned else OUnsigned), e, mx, Upper)
    in
    if rt
    then (match cfold l with
          | Some lv ->
            (match cfold r with
             | Some rv ->
               if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero rv)
                    (shl_exceeds (negb q0.q_shift_ge) lv rv mx)
               then (a, true) :: []
               else []
             | None -> (a, false) :: [])
          | None -> (a, false) :: [])
    else (a, false) :: []
  | _ -> []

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

let f2i q0 rt ty e =
  if is_bool_ty ty
  then []
  else let dst = if q0.q_f2i_raw_dst then ty else unroll ty in
       let kind =
         match dst with
         | TVoid -> None
         | TInt k -> Some k
         | TBitfield (k, _) -> Some k
         | TEnum k -> if q0.q_f2i_no_enum then None else Some k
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

(** val bool_value : bool -> lval -> gen **)

let bool_value rt lv =
  if (&&) rt
       (let LV (h, o) = lv in
        (match h with
         | LVar v ->
           (match o with
            | ONo -> (&&) (negb v.vglob) (negb v.vaddrof)
            | _ -> false)
         | LMem _ -> false))
  then []
  else ((AInvalidBool lv), false) :: []

(** val fk_rank : fkind -> Zarith_shim.z **)

let fk_rank = function
| FFloat -> Zarith_shim.z_zero
| FDouble -> Zarith_shim.z_one

(** val host_emits_alignment : exp -> bool **)

let host_emits_alignment = function
| ELval _ -> true
| ECast (t, x) ->
  (match unroll t with
   | TPtr _ ->
     (match unroll (typeof x) with
      | TInt _ -> true
      | TBitfield (_, _) -> true
      | TEnum _ -> true
      | TPtr _ -> true
      | _ -> false)
   | _ -> false)
| _ -> false

(** val aligned_access : flags -> lval -> gen **)

let aligned_access fl = function
| LV (h, _) ->
  (match h with
   | LVar _ -> []
   | LMem e ->
     if host_emits_alignment e
     then []
     else gate fl.f_pointer_alignment
            (pointer_alignment fl.f_remove_trivial e (typeof e)))

(** val lval_node : quirks -> flags -> lval -> gen **)

let lval_node q0 fl lv =
  let rt = fl.f_remove_trivial in
  let t = typeof_lval lv in
  let e = ELval lv in
  app
    (match unroll t with
     | TPtr _ ->
       app (gate fl.f_pointer_value (pointer_value rt e))
         (gate fl.f_pointer_alignment (pointer_alignment rt e t))
     | _ -> gate ((&&) (is_bool_ty t) fl.f_bool_value) (bool_value rt lv))
    (app (aligned_access fl lv)
      (app (gate fl.f_mem_access (lval_assertion q0 fl lv ForReading))
        (gate fl.f_initialized (init_assertion lv))))

(** val node_has_finite_alarm : exp -> bool **)

let node_has_finite_alarm = function
| EFConst32 x ->
  negb
    (is_finite (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) x)
| EFConst64 x ->
  negb
    (is_finite (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x)
| EBinOp (op, _, _, t) ->
  (match op with
   | PlusA -> (match unroll t with
               | TFloat _ -> true
               | _ -> false)
   | MinusA -> (match unroll t with
                | TFloat _ -> true
                | _ -> false)
   | Mult -> (match unroll t with
              | TFloat _ -> true
              | _ -> false)
   | Div -> (match unroll t with
             | TFloat _ -> true
             | _ -> false)
   | _ -> false)
| ECast (t, x) ->
  (match unroll t with
   | TFloat tf ->
     (match unroll (typeof x) with
      | TFloat ff -> Zarith_shim.z_ltb (fk_rank tf) (fk_rank ff)
      | _ -> false)
   | _ -> false)
| _ -> false

(** val unop_node : flags -> exp -> unop -> exp -> typ -> gen **)

let unop_node fl _ op e1 t =
  match op with
  | Neg ->
    (match unroll t with
     | TInt k ->
       gate ((&&) fl.f_signed_overflow (ik_signed k))
         (uminus fl.f_remove_trivial e1 k)
     | TFloat fk ->
       if node_has_finite_alarm e1
       then []
       else gate fl.f_finite_float (finite_alarm fl e1 fk)
     | _ -> [])
  | _ -> []

(** val binop_node :
    quirks -> flags -> exp -> binop -> exp -> exp -> typ -> gen **)

let binop_node q0 fl e op e1 e2 t =
  let rt = fl.f_remove_trivial in
  (match op with
   | PlusA ->
     (match unroll t with
      | TInt k ->
        if ik_signed k
        then gate fl.f_signed_overflow (msa rt true e op e1 e2 k)
        else gate fl.f_unsigned_overflow (msa rt false e op e1 e2 k)
      | TFloat fk -> gate fl.f_finite_float (finite_alarm fl e fk)
      | _ -> [])
   | MinusA ->
     (match unroll t with
      | TInt k ->
        if ik_signed k
        then gate fl.f_signed_overflow (msa rt true e op e1 e2 k)
        else gate fl.f_unsigned_overflow (msa rt false e op e1 e2 k)
      | TFloat fk -> gate fl.f_finite_float (finite_alarm fl e fk)
      | _ -> [])
   | Mult ->
     (match unroll t with
      | TInt k ->
        if ik_signed k
        then gate fl.f_signed_overflow (msa rt true e op e1 e2 k)
        else gate fl.f_unsigned_overflow (msa rt false e op e1 e2 k)
      | TFloat fk -> gate fl.f_finite_float (finite_alarm fl e fk)
      | _ -> [])
   | Div ->
     (match unroll t with
      | TInt k ->
        app (gate fl.f_div_mod (divmod rt e2))
          (gate ((&&) fl.f_signed_overflow (ik_signed k))
            (signed_div rt (EBinOp (Div, e1, e2, t)) e1 e2))
      | TFloat fk -> gate fl.f_finite_float (finite_alarm fl e fk)
      | _ -> [])
   | Mod ->
     (match unroll t with
      | TInt k ->
        app (gate fl.f_div_mod (divmod rt e2))
          (gate ((&&) fl.f_signed_overflow (ik_signed k))
            (signed_div rt (EBinOp (Div, e1, e2, t)) e1 e2))
      | TFloat fk -> gate fl.f_finite_float (finite_alarm fl e fk)
      | _ -> [])
   | Shiftlt ->
     (match unroll t with
      | TInt k ->
        let s = ik_signed k in
        app (gate fl.f_shift (shift_check rt e2 (Some (ik_bits k))))
          (app
            (gate
              ((&&) s
                (match op with
                 | Shiftlt -> fl.f_left_shift_negative
                 | _ -> fl.f_right_shift_negative))
              (shift_check rt e1 None))
            (gate
              ((||) ((&&) fl.f_signed_overflow s)
                ((&&) fl.f_unsigned_overflow (negb s)))
              (shift_overflow q0 rt s e op e1 e2 k)))
      | _ -> [])
   | Shiftrt ->
     (match unroll t with
      | TInt k ->
        let s = ik_signed k in
        app (gate fl.f_shift (shift_check rt e2 (Some (ik_bits k))))
          (app
            (gate
              ((&&) s
                (match op with
                 | Shiftlt -> fl.f_left_shift_negative
                 | _ -> fl.f_right_shift_negative))
              (shift_check rt e1 None))
            (gate
              ((||) ((&&) fl.f_signed_overflow s)
                ((&&) fl.f_unsigned_overflow (negb s)))
              (shift_overflow q0 rt s e op e1 e2 k)))
      | _ -> [])
   | PlusPI -> gate fl.f_pointer_value (pointer_value rt e)
   | MinusPI -> gate fl.f_pointer_value (pointer_value rt e)
   | _ -> [])

(** val intlike : quirks -> typ -> bool **)

let intlike q0 t =
  match unroll t with
  | TInt _ -> true
  | TBitfield (_, _) -> true
  | TEnum _ -> negb q0.q_f2i_no_enum
  | _ -> false

(** val cast_node : quirks -> flags -> exp -> typ -> exp -> gen **)

let cast_node q0 fl e ty e1 =
  let rt = fl.f_remove_trivial in
  let src = typeof e1 in
  if intlike q0 ty
  then (match unroll src with
        | TFloat _ -> gate fl.f_float_to_int (f2i q0 rt ty e1)
        | TPtr _ -> gate fl.f_pointer_downcast (downcast rt ty e1)
        | _ ->
          if intlike q0 src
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

(** val fconst_node : flags -> exp -> bool -> fkind -> gen **)

let fconst_node fl e fin fk =
  gate ((&&) fl.f_finite_float (negb fin)) (finite_alarm fl e fk)

(** val rte_exp : quirks -> flags -> exp -> gen **)

let rec rte_exp q0 fl e = match e with
| EFConst32 x ->
  fconst_node fl e
    (is_finite (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) x)
    FFloat
| EFConst64 x ->
  fconst_node fl e
    (is_finite (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x)
    FDouble
| ELval lv -> app (rte_lchildren q0 fl lv) (lval_node q0 fl lv)
| EUnOp (op, e1, t) -> app (rte_exp q0 fl e1) (unop_node fl e op e1 t)
| EBinOp (op, e1, e2, t) ->
  app (rte_exp q0 fl e1)
    (app (rte_exp q0 fl e2) (binop_node q0 fl e op e1 e2 t))
| ECast (t, e1) -> app (rte_exp q0 fl e1) (cast_node q0 fl e t e1)
| EAddrOf lv ->
  app (rte_lchildren q0 fl lv)
    (gate fl.f_pointer_value (pointer_value fl.f_remove_trivial e))
| EStartOf lv ->
  app (rte_lchildren q0 fl lv)
    (gate fl.f_pointer_value (pointer_value fl.f_remove_trivial e))
| _ -> []

(** val rte_lchildren : quirks -> flags -> lval -> gen **)

and rte_lchildren q0 fl = function
| LV (h, o) -> app (rte_lhost q0 fl h) (rte_off q0 fl o)

(** val rte_lhost : quirks -> flags -> lhost -> gen **)

and rte_lhost q0 fl = function
| LVar _ -> []
| LMem e -> rte_exp q0 fl e

(** val rte_off : quirks -> flags -> offset -> gen **)

and rte_off q0 fl = function
| ONo -> []
| OField (_, _, o') -> rte_off q0 fl o'
| OIndex (i, o') -> app (rte_exp q0 fl i) (rte_off q0 fl o')

type instr =
| ISet of lval * exp
| ICall of lval option * exp * exp list
| IDirectCall of lval option * exp list

(** val write_node : quirks -> flags -> lval -> gen **)

let write_node q0 fl lv =
  app (aligned_access fl lv)
    (gate fl.f_mem_access (lval_assertion q0 fl lv ForWriting))

(** val rte_args : quirks -> flags -> exp list -> gen **)

let rec rte_args q0 fl = function
| [] -> []
| a :: l' -> app (rte_exp q0 fl a) (rte_args q0 fl l')

(** val rte_instr : quirks -> flags -> instr -> gen **)

let rte_instr q0 fl = function
| ISet (lv, e) ->
  app (write_node q0 fl lv) (app (rte_lchildren q0 fl lv) (rte_exp q0 fl e))
| ICall (ret, fn, args) ->
  app (match ret with
       | Some lv -> write_node q0 fl lv
       | None -> [])
    (app (match ret with
          | Some lv -> rte_lchildren q0 fl lv
          | None -> [])
      (app (rte_exp q0 fl fn)
        (app (rte_args q0 fl args)
          (gate fl.f_pointer_call (((AFunctionPointer (fn, (length args))),
            false) :: [])))))
| IDirectCall (ret, args) ->
  app (match ret with
       | Some lv -> write_node q0 fl lv
       | None -> [])
    (app (match ret with
          | Some lv -> rte_lchildren q0 fl lv
          | None -> [])
      (rte_args q0 fl args))

(** val shift_crash_node :
    quirks -> flags -> binop -> exp -> exp -> typ -> bool **)

let shift_crash_node q0 fl op e1 e2 t =
  match op with
  | Shiftlt ->
    (match unroll t with
     | TInt k ->
       let s = ik_signed k in
       (&&)
         ((&&) ((&&) q0.q_shift_crash fl.f_remove_trivial)
           ((||) ((&&) fl.f_signed_overflow s)
             ((&&) fl.f_unsigned_overflow (negb s))))
         (match cfold e1 with
          | Some _ ->
            (match cfold e2 with
             | Some rv -> Zarith_shim.z_ltb ocaml_max_int rv
             | None -> false)
          | None -> false)
     | _ -> false)
  | _ -> false

(** val crash_exp : quirks -> flags -> exp -> bool **)

let rec crash_exp q0 fl = function
| ELval lv -> crash_lval q0 fl lv
| EUnOp (_, e1, _) -> crash_exp q0 fl e1
| EBinOp (op, e1, e2, t) ->
  (||) ((||) (crash_exp q0 fl e1) (crash_exp q0 fl e2))
    (shift_crash_node q0 fl op e1 e2 t)
| ECast (_, e1) -> crash_exp q0 fl e1
| EAddrOf lv -> crash_lval q0 fl lv
| EStartOf lv -> crash_lval q0 fl lv
| _ -> false

(** val crash_lval : quirks -> flags -> lval -> bool **)

and crash_lval q0 fl = function
| LV (h, o) ->
  (match h with
   | LVar _ -> crash_off q0 fl o
   | LMem e -> (||) (crash_exp q0 fl e) (crash_off q0 fl o))

(** val crash_off : quirks -> flags -> offset -> bool **)

and crash_off q0 fl = function
| ONo -> false
| OField (_, _, o') -> crash_off q0 fl o'
| OIndex (i, o') -> (||) (crash_exp q0 fl i) (crash_off q0 fl o')

(** val store : mem -> Zarith_shim.z -> Zarith_shim.z -> val0 -> mem **)

let store m b o v =
  { m_size = m.m_size; m_base = m.m_base; m_cont = (fun b' o' ->
    if (&&) (Zarith_shim.z_eqb b' b) (Zarith_shim.z_eqb o' o)
    then Some v
    else m.m_cont b' o'); m_fun = m.m_fun }

(** val eval_args : flags -> env -> mem -> exp list -> val0 list res **)

let rec eval_args fl en m = function
| [] -> Ok []
| a :: l' ->
  bind (eval fl en m a) (fun v ->
    bind (eval_args fl en m l') (fun vs -> Ok (v :: vs)))

(** val write : flags -> env -> mem -> lval -> val0 -> mem res **)

let write fl en m lv v =
  bind (eval_lval fl en m lv) (fun a ->
    bind (eval_align fl en m lv) (fun _ ->
      let t = typeof_lval lv in
      if negb (is_scalar t)
      then Stuck
      else if negb (valid_access m (fst a) (snd a) t)
           then Ub UB_mem
           else Ok (store m (fst a) (snd a) v)))

(** val default_val : typ -> val0 **)

let default_val t =
  match unroll t with
  | TFloat f ->
    (match f with
     | FFloat -> VF32 Float32.zero
     | FDouble -> VF64 Float.zero)
  | TPtr _ -> VPtr (Zarith_shim.z_zero, Zarith_shim.z_zero)
  | _ -> VInt Zarith_shim.z_zero

(** val exec_instr : flags -> env -> mem -> instr -> mem res **)

let exec_instr fl en m = function
| ISet (lv, e) -> bind (eval fl en m e) (fun v -> write fl en m lv v)
| ICall (ret, fn, args) ->
  bind (eval fl en m fn) (fun f ->
    bind (eval_args fl en m args) (fun _ ->
      match f with
      | VFun id ->
        (match m.m_fun id with
         | Some n0 ->
           if Nat.eqb n0 (length args)
           then (match ret with
                 | Some lv -> write fl en m lv (default_val (typeof_lval lv))
                 | None -> Ok m)
           else Ub UB_fptr
         | None -> Ub UB_fptr)
      | _ -> Ub UB_fptr))
| IDirectCall (ret, args) ->
  bind (eval_args fl en m args) (fun _ ->
    match ret with
    | Some lv -> write fl en m lv (default_val (typeof_lval lv))
    | None -> Ok m)

type stmt =
| SSkip
| SInstr of instr
| SSeq of stmt * stmt
| SIf of exp * stmt * stmt
| SLoop of stmt * exp * stmt
| SAssert of pred

type outcome =
| ONormal of mem
| OAssertFail
| OUb of ub
| OStuck
| OTimeout

(** val truthy : val0 -> bool option **)

let truthy = function
| VInt z0 -> Some (negb (Zarith_shim.z_eqb z0 Zarith_shim.z_zero))
| VF32 x -> Some (negb (Float32.cmp Ceq x Float32.zero))
| VF64 x -> Some (negb (Float.cmp Ceq x Float.zero))
| VPtr (b, o) -> Some (negb (is_null b o))
| VFun _ -> Some true

(** val exec : int -> flags -> env -> mem -> stmt -> outcome **)

let rec exec fuel fl en m s =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> OTimeout)
    (fun n0 ->
    match s with
    | SSkip -> ONormal m
    | SInstr i ->
      (match exec_instr fl en m i with
       | Ok m' -> ONormal m'
       | Ub k -> OUb k
       | Stuck -> OStuck)
    | SSeq (s1, s2) ->
      (match exec n0 fl en m s1 with
       | ONormal m' -> exec n0 fl en m' s2
       | x -> x)
    | SIf (c, s1, s2) ->
      (match eval fl en m c with
       | Ok v ->
         (match truthy v with
          | Some b -> if b then exec n0 fl en m s1 else exec n0 fl en m s2
          | None -> OStuck)
       | Ub k -> OUb k
       | Stuck -> OStuck)
    | SLoop (pre, c, body) ->
      (match exec n0 fl en m pre with
       | ONormal m1 ->
         (match eval fl en m1 c with
          | Ok v ->
            (match truthy v with
             | Some b ->
               if b
               then (match exec n0 fl en m1 body with
                     | ONormal m2 -> exec n0 fl en m2 (SLoop (pre, c, body))
                     | x -> x)
               else ONormal m1
             | None -> OStuck)
          | Ub k -> OUb k
          | Stuck -> OStuck)
       | x -> x)
    | SAssert p ->
      (match eval_pred fl en m p with
       | Some b -> if b then ONormal m else OAssertFail
       | None -> OAssertFail))
    fuel

(** val asserts : quirks -> gen -> stmt **)

let rec asserts q0 = function
| [] -> SSkip
| p :: l' ->
  let (a, _) = p in SSeq ((SAssert (create_pred q0 a)), (asserts q0 l'))

(** val annotate : quirks -> flags -> stmt -> stmt **)

let rec annotate q0 fl = function
| SInstr i -> SSeq ((asserts q0 (rte_instr q0 fl i)), (SInstr i))
| SSeq (s1, s2) -> SSeq ((annotate q0 fl s1), (annotate q0 fl s2))
| SIf (c, s1, s2) ->
  SSeq ((asserts q0 (rte_exp q0 fl c)), (SIf (c, (annotate q0 fl s1),
    (annotate q0 fl s2))))
| SLoop (pre, c, body) ->
  SLoop ((SSeq ((annotate q0 fl pre), (asserts q0 (rte_exp q0 fl c)))), c,
    (annotate q0 fl body))
| x -> x

(** val api_flags_default : flags **)

let api_flags_default =
  flags_default

(** val api_flags_all : flags **)

let api_flags_all =
  flags_all

(** val api_with_trivial : flags -> flags **)

let api_with_trivial =
  with_trivial

(** val api_rte_exp : flags -> exp -> gen **)

let api_rte_exp fl e =
  rte_exp q_verified fl e

(** val api_rte_exp_upstream : flags -> exp -> gen **)

let api_rte_exp_upstream fl e =
  rte_exp q_upstream fl e

(** val api_rte_instr : flags -> instr -> gen **)

let api_rte_instr fl i =
  rte_instr q_verified fl i

(** val api_rte_instr_upstream : flags -> instr -> gen **)

let api_rte_instr_upstream fl i =
  rte_instr q_upstream fl i

(** val crash_instr : quirks -> flags -> instr -> bool **)

let crash_instr q0 fl i =
  let ce = crash_exp q0 fl in
  let cl = crash_lval q0 fl in
  (match i with
   | ISet (lv, e) -> (||) (cl lv) (ce e)
   | ICall (ret, fn, args) ->
     (||) ((||) (match ret with
                 | Some lv -> cl lv
                 | None -> false) (ce fn))
       (existsb ce args)
   | IDirectCall (ret, args) ->
     (||) (match ret with
           | Some lv -> cl lv
           | None -> false) (existsb ce args))

(** val api_crash_instr : flags -> instr -> bool **)

let api_crash_instr fl i =
  crash_instr q_verified fl i

(** val api_crash_instr_upstream : flags -> instr -> bool **)

let api_crash_instr_upstream fl i =
  crash_instr q_upstream fl i

(** val api_alarm_code : alarm -> Zarith_shim.z **)

let api_alarm_code =
  alarm_code

(** val api_codes : gen -> (Zarith_shim.z * bool) list **)

let api_codes g =
  map (fun p -> ((alarm_code (fst p)), (snd p))) g

(** val api_f2i : flags -> typ -> exp -> gen **)

let api_f2i fl ty e =
  f2i q_verified fl.f_remove_trivial ty e

(** val api_f2i_upstream : flags -> typ -> exp -> gen **)

let api_f2i_upstream fl ty e =
  f2i q_upstream fl.f_remove_trivial ty e

(** val api_cast_node : flags -> typ -> exp -> gen **)

let api_cast_node fl ty e =
  cast_node q_verified fl (ECast (ty, e)) ty e

(** val api_cast_node_upstream : flags -> typ -> exp -> gen **)

let api_cast_node_upstream fl ty e =
  cast_node q_upstream fl (ECast (ty, e)) ty e

(** val api_lval_assertion : flags -> lval -> gen **)

let api_lval_assertion fl lv =
  lval_assertion q_verified fl lv ForReading

(** val api_lval_assertion_upstream : flags -> lval -> gen **)

let api_lval_assertion_upstream fl lv =
  lval_assertion q_upstream fl lv ForReading

(** val api_shl_exceeds :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_shl_exceeds l r mx =
  shl_exceeds true l r mx

(** val api_shl_exceeds_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_shl_exceeds_upstream l r mx =
  shl_exceeds false l r mx

(** val api_cfold : exp -> Zarith_shim.z option **)

let api_cfold =
  cfold

(** val api_create_pred : alarm -> pred **)

let api_create_pred a =
  create_pred q_verified a

(** val api_create_pred_upstream : alarm -> pred **)

let api_create_pred_upstream a =
  create_pred q_upstream a

(** val api_holds : flags -> env -> mem -> alarm -> bool option **)

let api_holds fl en m a =
  eval_pred fl en m (create_pred q_verified a)

(** val api_holds_upstream : flags -> env -> mem -> alarm -> bool option **)

let api_holds_upstream fl en m a =
  eval_pred fl en m (create_pred q_upstream a)

(** val api_eval : flags -> env -> mem -> exp -> val0 res **)

let api_eval =
  eval

(** val api_exec_instr : flags -> env -> mem -> instr -> mem res **)

let api_exec_instr =
  exec_instr

(** val api_store : mem -> Zarith_shim.z -> Zarith_shim.z -> val0 -> mem **)

let api_store =
  store

(** val api_typeof : exp -> typ **)

let api_typeof =
  typeof

(** val api_sizeof : typ -> Zarith_shim.z **)

let api_sizeof =
  sizeof

(** val api_ub_enabled : flags -> ub -> bool **)

let api_ub_enabled =
  ub_enabled

(** val api_ik_min : ikind -> Zarith_shim.z **)

let api_ik_min =
  ik_min

(** val api_ik_max : ikind -> Zarith_shim.z **)

let api_ik_max =
  ik_max

(** val api_wrap : bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_wrap =
  wrap

(** val api_f64_of_bits : Zarith_shim.z -> float **)

let api_f64_of_bits z0 =
  Float.of_bits (Int64.repr z0)

(** val api_f32_of_bits : Zarith_shim.z -> float32 **)

let api_f32_of_bits z0 =
  Float32.of_bits (Int.repr z0)

(** val api_bits_of_f64 : float -> Zarith_shim.z **)

let api_bits_of_f64 x =
  Int64.unsigned (Float.to_bits x)

(** val api_bits_of_f32 : float32 -> Zarith_shim.z **)

let api_bits_of_f32 x =
  Int.unsigned (Float32.to_bits x)

(** val api_zofb64 : float -> Zarith_shim.z option **)

let api_zofb64 x =
  zofB (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x

(** val api_zofb32 : float32 -> Zarith_shim.z option **)

let api_zofb32 x =
  zofB (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) x

(** val api_f64_to_Q : float -> q option **)

let api_f64_to_Q =
  f64_to_Q

(** val api_f64_add : float -> float -> float **)

let api_f64_add =
  Float.add

(** val api_f32_add : float32 -> float32 -> float32 **)

let api_f32_add =
  Float32.add

(** val api_annotate : flags -> stmt -> stmt **)

let api_annotate fl s =
  annotate q_verified fl s

(** val api_annotate_upstream : flags -> stmt -> stmt **)

let api_annotate_upstream fl s =
  annotate q_upstream fl s

(** val api_exec : int -> flags -> env -> mem -> stmt -> outcome **)

let api_exec =
  exec
