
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

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)



type uint =
| Nil
| D0 of uint
| D1 of uint
| D2 of uint
| D3 of uint
| D4 of uint
| D5 of uint
| D6 of uint
| D7 of uint
| D8 of uint
| D9 of uint

(** val revapp : uint -> uint -> uint **)

let rec revapp d d' =
  match d with
  | Nil -> d'
  | D0 d0 -> revapp d0 (D0 d')
  | D1 d0 -> revapp d0 (D1 d')
  | D2 d0 -> revapp d0 (D2 d')
  | D3 d0 -> revapp d0 (D3 d')
  | D4 d0 -> revapp d0 (D4 d')
  | D5 d0 -> revapp d0 (D5 d')
  | D6 d0 -> revapp d0 (D6 d')
  | D7 d0 -> revapp d0 (D7 d')
  | D8 d0 -> revapp d0 (D8 d')
  | D9 d0 -> revapp d0 (D9 d')

(** val rev : uint -> uint **)

let rev d =
  revapp d Nil

module Little =
 struct
  (** val succ : uint -> uint **)

  let rec succ = function
  | Nil -> D1 Nil
  | D0 d0 -> D1 d0
  | D1 d0 -> D2 d0
  | D2 d0 -> D3 d0
  | D3 d0 -> D4 d0
  | D4 d0 -> D5 d0
  | D5 d0 -> D6 d0
  | D6 d0 -> D7 d0
  | D7 d0 -> D8 d0
  | D8 d0 -> D9 d0
  | D9 d0 -> D0 (succ d0)
 end

module Nat =
 struct
  (** val eqb : int -> int -> bool **)

  let rec eqb n0 m =
    (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
      (fun _ ->
      (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
        (fun _ -> true)
        (fun _ -> false)
        m)
      (fun n' ->
      (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
        (fun _ -> false)
        (fun m' -> eqb n' m')
        m)
      n0

  (** val leb : int -> int -> bool **)

  let rec leb n0 m =
    (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
      (fun _ -> true)
      (fun n' ->
      (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
        (fun _ -> false)
        (fun m' -> leb n' m')
        m)
      n0

  (** val ltb : int -> int -> bool **)

  let ltb n0 m =
    leb (Stdlib.succ n0) m

  (** val to_little_uint : int -> uint -> uint **)

  let rec to_little_uint n0 acc =
    (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
      (fun _ -> acc)
      (fun n1 -> to_little_uint n1 (Little.succ acc))
      n0

  (** val to_uint : int -> uint **)

  let to_uint n0 =
    rev (to_little_uint n0 (D0 Nil))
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

  (** val iter_op : ('a1 -> 'a1 -> 'a1) -> Zarith_shim.z -> 'a1 -> 'a1 **)

  let rec iter_op op p a =
    Zarith_shim.z_pos_case
      (fun p0 -> op a (iter_op op p0 (op a a)))
      (fun p0 -> iter_op op p0 (op a a))
      (fun _ -> a)
      p

  (** val to_nat : Zarith_shim.z -> int **)

  let to_nat x =
    iter_op (fun a b -> Stdlib.max 0 a + Stdlib.max 0 b) x (Stdlib.succ 0)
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
  (** val add : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let add n0 m =
    Zarith_shim.z_n_case
      (fun _ -> m)
      (fun p ->
      Zarith_shim.z_n_case
        (fun _ -> n0)
        (fun q0 -> (Zarith_shim.z_add p q0))
        m)
      n0

  (** val mul : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

  let mul n0 m =
    Zarith_shim.z_n_case
      (fun _ -> Zarith_shim.z_zero)
      (fun p ->
      Zarith_shim.z_n_case
        (fun _ -> Zarith_shim.z_zero)
        (fun q0 -> (Zarith_shim.z_mul p q0))
        m)
      n0

  (** val testbit : Zarith_shim.z -> Zarith_shim.z -> bool **)

  let testbit a n0 =
    Zarith_shim.z_n_case
      (fun _ -> false)
      (fun p -> Coq_Pos.testbit p n0)
      a

  (** val to_nat : Zarith_shim.z -> int **)

  let to_nat a =
    Zarith_shim.z_n_case
      (fun _ -> 0)
      (fun p -> Pos.to_nat p)
      a

  (** val of_nat : int -> Zarith_shim.z **)

  let of_nat n0 =
    (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_zero)
      (fun n' ->
      ((fun n -> let rec go k = if k <= 1 then Zarith_shim.z_one else if k land 1 = 0 then Zarith_shim.z_double (go (k lsr 1)) else Zarith_shim.z_succ_double (go (k lsr 1)) in go (Stdlib.max 0 n + 1))
        n'))
      n0
 end

(** val zero : char **)

let zero = '\000'

(** val one : char **)

let one = '\001'

(** val shift : bool -> char -> char **)

let shift = fun b c -> Char.chr (((Char.code c) lsl 1) land 255 + if b then 1 else 0)

(** val ascii_of_pos : Zarith_shim.z -> char **)

let ascii_of_pos =
  let rec loop n0 p =
    (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
      (fun _ -> zero)
      (fun n' ->
      Zarith_shim.z_pos_case
        (fun p' -> shift true (loop n' p'))
        (fun p' -> shift false (loop n' p'))
        (fun _ -> one)
        p)
      n0
  in loop (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
       (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))))))))

(** val ascii_of_N : Zarith_shim.z -> char **)

let ascii_of_N n0 =
  Zarith_shim.z_n_case
    (fun _ -> zero)
    (fun p -> ascii_of_pos p)
    n0

(** val ascii_of_nat : int -> char **)

let ascii_of_nat a =
  ascii_of_N (Coq_N.of_nat a)

(** val n_of_digits : bool list -> Zarith_shim.z **)

let rec n_of_digits = function
| [] -> Zarith_shim.z_zero
| b :: l' ->
  Coq_N.add (if b then Zarith_shim.z_one else Zarith_shim.z_zero)
    (Coq_N.mul (Zarith_shim.z_2p Zarith_shim.z_one) (n_of_digits l'))

(** val n_of_ascii : char -> Zarith_shim.z **)

let n_of_ascii a =
  (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
    (fun a0 a1 a2 a3 a4 a5 a6 a7 ->
    n_of_digits
      (a0 :: (a1 :: (a2 :: (a3 :: (a4 :: (a5 :: (a6 :: (a7 :: [])))))))))
    a

(** val nat_of_ascii : char -> int **)

let nat_of_ascii a =
  Coq_N.to_nat (n_of_ascii a)

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

(** val nth_error : 'a1 list -> int -> 'a1 option **)

let rec nth_error l n0 =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> match l with
              | [] -> None
              | x :: _ -> Some x)
    (fun n1 -> match l with
               | [] -> None
               | _ :: l' -> nth_error l' n1)
    n0

(** val last : 'a1 list -> 'a1 -> 'a1 **)

let rec last l d =
  match l with
  | [] -> d
  | a :: l' -> (match l' with
                | [] -> a
                | _ :: _ -> last l' d)

(** val rev0 : 'a1 list -> 'a1 list **)

let rec rev0 = function
| [] -> []
| x :: l' -> app (rev0 l') (x :: [])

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

(** val find : ('a1 -> bool) -> 'a1 list -> 'a1 option **)

let rec find f = function
| [] -> None
| x :: tl -> if f x then Some x else find f tl

module Z =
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

type term =
| TVar of int
| TCst of Zarith_shim.z
| TAdd of term * term
| TSub of term * term
| TMul of term * term
| TQuot of term * term
| TRem of term * term
| TFun of int * term
| TLand of term * term
| TLsl of term * term
| TLsr of term * term
| TGet of aterm * term
and aterm =
| AVar of int
| ASet of aterm * term * term

type form =
| FTrue
| FFalse
| FEq of term * term
| FLe of term * term
| FLt of term * term
| FPred of int * term
| FBit of term * Zarith_shim.z
| FNot of form
| FAnd of form * form
| FOr of form * form
| FImp of form * form
| FIf of form * form * form
| FAll of int * form
| FEx of int * form

type step =
| SHave of form
| SBranch of form * seq * seq
| SEither of cases
and seq =
| SNil
| SCons of step * seq
and cases =
| CNil
| CCons of seq * cases

type sequent = seq * form

type model = { mv : (int -> Zarith_shim.z);
               mf : (int -> Zarith_shim.z -> Zarith_shim.z);
               mp : (int -> Zarith_shim.z -> bool);
               ma : (int -> Zarith_shim.z -> Zarith_shim.z) }

(** val upd : model -> int -> Zarith_shim.z -> model **)

let upd m x v =
  { mv = (fun y -> if Nat.eqb y x then v else m.mv y); mf = m.mf; mp = m.mp;
    ma = m.ma }

(** val teval : model -> term -> Zarith_shim.z **)

let rec teval m = function
| TVar x -> m.mv x
| TCst z0 -> z0
| TAdd (a, b) -> Zarith_shim.z_add (teval m a) (teval m b)
| TSub (a, b) -> Zarith_shim.z_sub (teval m a) (teval m b)
| TMul (a, b) -> Zarith_shim.z_mul (teval m a) (teval m b)
| TQuot (a, b) -> Zarith_shim.z_quot (teval m a) (teval m b)
| TRem (a, b) -> Zarith_shim.z_rem (teval m a) (teval m b)
| TFun (f, a) -> m.mf f (teval m a)
| TLand (a, b) -> Zarith_shim.z_land (teval m a) (teval m b)
| TLsl (a, b) -> Zarith_shim.z_shiftl (teval m a) (teval m b)
| TLsr (a, b) -> Zarith_shim.z_shiftr (teval m a) (teval m b)
| TGet (a, i) -> aeval m a (teval m i)

(** val aeval : model -> aterm -> Zarith_shim.z -> Zarith_shim.z **)

and aeval m = function
| AVar n0 -> m.ma n0
| ASet (a0, i, v) ->
  (fun z0 ->
    if Zarith_shim.z_eqb z0 (teval m i) then teval m v else aeval m a0 z0)

(** val feval : Zarith_shim.z list -> model -> form -> bool **)

let rec feval dom m = function
| FTrue -> true
| FFalse -> false
| FEq (a, b) -> Zarith_shim.z_eqb (teval m a) (teval m b)
| FLe (a, b) -> Zarith_shim.z_leb (teval m a) (teval m b)
| FLt (a, b) -> Zarith_shim.z_ltb (teval m a) (teval m b)
| FPred (q0, a) -> m.mp q0 (teval m a)
| FBit (a, k) ->
  (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)
    (teval m a) k
| FNot p0 -> negb (feval dom m p0)
| FAnd (p0, q0) -> (&&) (feval dom m p0) (feval dom m q0)
| FOr (p0, q0) -> (||) (feval dom m p0) (feval dom m q0)
| FImp (p0, q0) -> implb (feval dom m p0) (feval dom m q0)
| FIf (c, p0, q0) -> if feval dom m c then feval dom m p0 else feval dom m q0
| FAll (x, p0) -> forallb (fun v -> feval dom (upd m x v) p0) dom
| FEx (x, p0) -> existsb (fun v -> feval dom (upd m x v) p0) dom

(** val step_eval : Zarith_shim.z list -> model -> step -> bool **)

let rec step_eval dom m = function
| SHave p -> feval dom m p
| SBranch (c, a, b) ->
  if feval dom m c then seq_eval dom m a else seq_eval dom m b
| SEither cs -> cases_eval dom m cs

(** val seq_eval : Zarith_shim.z list -> model -> seq -> bool **)

and seq_eval dom m = function
| SNil -> true
| SCons (s, r) -> (&&) (step_eval dom m s) (seq_eval dom m r)

(** val cases_eval : Zarith_shim.z list -> model -> cases -> bool **)

and cases_eval dom m = function
| CNil -> false
| CCons (q0, r) -> (||) (seq_eval dom m q0) (cases_eval dom m r)

(** val refutes : Zarith_shim.z list -> model -> sequent -> bool **)

let refutes dom m s =
  (&&) (seq_eval dom m (fst s)) (negb (feval dom m (snd s)))

type tactic = sequent -> sequent list option

(** val term_eqb : term -> term -> bool **)

let rec term_eqb a b =
  match a with
  | TVar x -> (match b with
               | TVar y -> Nat.eqb x y
               | _ -> false)
  | TCst x -> (match b with
               | TCst y -> Zarith_shim.z_eqb x y
               | _ -> false)
  | TAdd (a1, a2) ->
    (match b with
     | TAdd (b1, b2) -> (&&) (term_eqb a1 b1) (term_eqb a2 b2)
     | _ -> false)
  | TSub (a1, a2) ->
    (match b with
     | TSub (b1, b2) -> (&&) (term_eqb a1 b1) (term_eqb a2 b2)
     | _ -> false)
  | TMul (a1, a2) ->
    (match b with
     | TMul (b1, b2) -> (&&) (term_eqb a1 b1) (term_eqb a2 b2)
     | _ -> false)
  | TQuot (a1, a2) ->
    (match b with
     | TQuot (b1, b2) -> (&&) (term_eqb a1 b1) (term_eqb a2 b2)
     | _ -> false)
  | TRem (a1, a2) ->
    (match b with
     | TRem (b1, b2) -> (&&) (term_eqb a1 b1) (term_eqb a2 b2)
     | _ -> false)
  | TFun (f, a1) ->
    (match b with
     | TFun (g, b1) -> (&&) (Nat.eqb f g) (term_eqb a1 b1)
     | _ -> false)
  | TLand (a1, a2) ->
    (match b with
     | TLand (b1, b2) -> (&&) (term_eqb a1 b1) (term_eqb a2 b2)
     | _ -> false)
  | TLsl (a1, a2) ->
    (match b with
     | TLsl (b1, b2) -> (&&) (term_eqb a1 b1) (term_eqb a2 b2)
     | _ -> false)
  | TLsr (a1, a2) ->
    (match b with
     | TLsr (b1, b2) -> (&&) (term_eqb a1 b1) (term_eqb a2 b2)
     | _ -> false)
  | TGet (a1, i1) ->
    (match b with
     | TGet (b1, j1) -> (&&) (aterm_eqb a1 b1) (term_eqb i1 j1)
     | _ -> false)

(** val aterm_eqb : aterm -> aterm -> bool **)

and aterm_eqb a b =
  match a with
  | AVar x -> (match b with
               | AVar y -> Nat.eqb x y
               | ASet (_, _, _) -> false)
  | ASet (a1, i1, v1) ->
    (match b with
     | AVar _ -> false
     | ASet (b1, j1, w1) ->
       (&&) ((&&) (aterm_eqb a1 b1) (term_eqb i1 j1)) (term_eqb v1 w1))

(** val tfree : int -> term -> bool **)

let rec tfree x = function
| TVar y -> Nat.eqb x y
| TCst _ -> false
| TAdd (a, b) -> (||) (tfree x a) (tfree x b)
| TSub (a, b) -> (||) (tfree x a) (tfree x b)
| TMul (a, b) -> (||) (tfree x a) (tfree x b)
| TQuot (a, b) -> (||) (tfree x a) (tfree x b)
| TRem (a, b) -> (||) (tfree x a) (tfree x b)
| TFun (_, a) -> tfree x a
| TLand (a, b) -> (||) (tfree x a) (tfree x b)
| TLsl (a, b) -> (||) (tfree x a) (tfree x b)
| TLsr (a, b) -> (||) (tfree x a) (tfree x b)
| TGet (a, i) -> (||) (afree x a) (tfree x i)

(** val afree : int -> aterm -> bool **)

and afree x = function
| AVar _ -> false
| ASet (a0, i, v) -> (||) ((||) (afree x a0) (tfree x i)) (tfree x v)

(** val ffree : int -> form -> bool **)

let rec ffree x = function
| FEq (a, b) -> (||) (tfree x a) (tfree x b)
| FLe (a, b) -> (||) (tfree x a) (tfree x b)
| FLt (a, b) -> (||) (tfree x a) (tfree x b)
| FPred (_, a) -> tfree x a
| FBit (a, _) -> tfree x a
| FNot p0 -> ffree x p0
| FAnd (p0, q0) -> (||) (ffree x p0) (ffree x q0)
| FOr (p0, q0) -> (||) (ffree x p0) (ffree x q0)
| FImp (p0, q0) -> (||) (ffree x p0) (ffree x q0)
| FIf (c, p0, q0) -> (||) ((||) (ffree x c) (ffree x p0)) (ffree x q0)
| FAll (y, p0) -> (&&) (negb (Nat.eqb x y)) (ffree x p0)
| FEx (y, p0) -> (&&) (negb (Nat.eqb x y)) (ffree x p0)
| _ -> false

(** val tsubst : term -> term -> term -> term **)

let rec tsubst s t u =
  if term_eqb u s
  then t
  else (match u with
        | TAdd (a, b) -> TAdd ((tsubst s t a), (tsubst s t b))
        | TSub (a, b) -> TSub ((tsubst s t a), (tsubst s t b))
        | TMul (a, b) -> TMul ((tsubst s t a), (tsubst s t b))
        | TQuot (a, b) -> TQuot ((tsubst s t a), (tsubst s t b))
        | TRem (a, b) -> TRem ((tsubst s t a), (tsubst s t b))
        | TFun (f, a) -> TFun (f, (tsubst s t a))
        | TLand (a, b) -> TLand ((tsubst s t a), (tsubst s t b))
        | TLsl (a, b) -> TLsl ((tsubst s t a), (tsubst s t b))
        | TLsr (a, b) -> TLsr ((tsubst s t a), (tsubst s t b))
        | TGet (a, i) -> TGet ((asubst s t a), (tsubst s t i))
        | _ -> u)

(** val asubst : term -> term -> aterm -> aterm **)

and asubst s t = function
| AVar n0 -> AVar n0
| ASet (a0, i, v) -> ASet ((asubst s t a0), (tsubst s t i), (tsubst s t v))

(** val fsubst : term -> term -> form -> form **)

let rec fsubst s t p = match p with
| FEq (a, b) -> FEq ((tsubst s t a), (tsubst s t b))
| FLe (a, b) -> FLe ((tsubst s t a), (tsubst s t b))
| FLt (a, b) -> FLt ((tsubst s t a), (tsubst s t b))
| FPred (q0, a) -> FPred (q0, (tsubst s t a))
| FBit (a, k) -> FBit ((tsubst s t a), k)
| FNot p0 -> FNot (fsubst s t p0)
| FAnd (p0, q0) -> FAnd ((fsubst s t p0), (fsubst s t q0))
| FOr (p0, q0) -> FOr ((fsubst s t p0), (fsubst s t q0))
| FImp (p0, q0) -> FImp ((fsubst s t p0), (fsubst s t q0))
| FIf (c, p0, q0) -> FIf ((fsubst s t c), (fsubst s t p0), (fsubst s t q0))
| FAll (x, q0) ->
  if (||) (tfree x s) (tfree x t) then p else FAll (x, (fsubst s t q0))
| FEx (x, q0) ->
  if (||) (tfree x s) (tfree x t) then p else FEx (x, (fsubst s t q0))
| _ -> p

(** val ssubst_step : term -> term -> step -> step **)

let rec ssubst_step s t = function
| SHave p -> SHave (fsubst s t p)
| SBranch (c, a, b) ->
  SBranch ((fsubst s t c), (ssubst_seq s t a), (ssubst_seq s t b))
| SEither cs -> SEither (ssubst_cases s t cs)

(** val ssubst_seq : term -> term -> seq -> seq **)

and ssubst_seq s t = function
| SNil -> SNil
| SCons (x, r) -> SCons ((ssubst_step s t x), (ssubst_seq s t r))

(** val ssubst_cases : term -> term -> cases -> cases **)

and ssubst_cases s t = function
| CNil -> CNil
| CCons (q0, r) -> CCons ((ssubst_seq s t q0), (ssubst_cases s t r))

(** val sequent_subst : term -> term -> sequent -> sequent **)

let sequent_subst s t sq =
  ((ssubst_seq s t (fst sq)), (fsubst s t (snd sq)))

(** val ssize : step -> int **)

let rec ssize = function
| SHave _ -> Stdlib.succ 0
| SBranch (_, a, b) ->
  Stdlib.succ
    ((fun a b -> Stdlib.max 0 a + Stdlib.max 0 b) (qsize a) (qsize b))
| SEither cs -> Stdlib.succ (csize cs)

(** val qsize : seq -> int **)

and qsize = function
| SNil -> 0
| SCons (x, r) ->
  (fun a b -> Stdlib.max 0 a + Stdlib.max 0 b) (ssize x) (qsize r)

(** val csize : cases -> int **)

and csize = function
| CNil -> 0
| CCons (q0, r) ->
  (fun a b -> Stdlib.max 0 a + Stdlib.max 0 b) (qsize q0) (csize r)

(** val s_at : step -> int -> step option **)

let rec s_at x k =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> Some x)
    (fun k' ->
    match x with
    | SHave _ -> None
    | SBranch (_, a, b) ->
      if Nat.ltb k' (qsize a)
      then q_at a k'
      else q_at b
             ((fun a b -> Stdlib.max 0 (Stdlib.max 0 a - Stdlib.max 0 b)) k'
               (qsize a))
    | SEither cs -> c_at cs k')
    k

(** val q_at : seq -> int -> step option **)

and q_at q0 k =
  match q0 with
  | SNil -> None
  | SCons (x, r) ->
    if Nat.ltb k (ssize x)
    then s_at x k
    else q_at r
           ((fun a b -> Stdlib.max 0 (Stdlib.max 0 a - Stdlib.max 0 b)) k
             (ssize x))

(** val c_at : cases -> int -> step option **)

and c_at cs k =
  match cs with
  | CNil -> None
  | CCons (q0, r) ->
    if Nat.ltb k (qsize q0)
    then q_at q0 k
    else c_at r
           ((fun a b -> Stdlib.max 0 (Stdlib.max 0 a - Stdlib.max 0 b)) k
             (qsize q0))

(** val q_top : seq -> int -> step option **)

let rec q_top q0 k =
  match q0 with
  | SNil -> None
  | SCons (x, r) ->
    if Nat.eqb k 0
    then Some x
    else if Nat.ltb k (ssize x)
         then None
         else q_top r
                ((fun a b -> Stdlib.max 0 (Stdlib.max 0 a - Stdlib.max 0 b)) k
                  (ssize x))

(** val s_rep : step -> int -> step -> step **)

let rec s_rep x k n0 =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> n0)
    (fun k' ->
    match x with
    | SHave _ -> x
    | SBranch (c, a, b) ->
      if Nat.ltb k' (qsize a)
      then SBranch (c, (q_rep a k' n0), b)
      else SBranch (c, a,
             (q_rep b
               ((fun a b -> Stdlib.max 0 (Stdlib.max 0 a - Stdlib.max 0 b)) k'
                 (qsize a))
               n0))
    | SEither cs -> SEither (c_rep cs k' n0))
    k

(** val q_rep : seq -> int -> step -> seq **)

and q_rep q0 k n0 =
  match q0 with
  | SNil -> SNil
  | SCons (x, r) ->
    if Nat.ltb k (ssize x)
    then SCons ((s_rep x k n0), r)
    else SCons (x,
           (q_rep r
             ((fun a b -> Stdlib.max 0 (Stdlib.max 0 a - Stdlib.max 0 b)) k
               (ssize x))
             n0))

(** val c_rep : cases -> int -> step -> cases **)

and c_rep cs k n0 =
  match cs with
  | CNil -> CNil
  | CCons (q0, r) ->
    if Nat.ltb k (qsize q0)
    then CCons ((q_rep q0 k n0), r)
    else CCons (q0,
           (c_rep r
             ((fun a b -> Stdlib.max 0 (Stdlib.max 0 a - Stdlib.max 0 b)) k
               (qsize q0))
             n0))

(** val s_ins : step -> int -> step -> step **)

let rec s_ins x k n0 =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> x)
    (fun k' ->
    match x with
    | SHave _ -> x
    | SBranch (c, a, b) ->
      if Nat.ltb k' (qsize a)
      then SBranch (c, (q_ins a k' n0), b)
      else SBranch (c, a,
             (q_ins b
               ((fun a b -> Stdlib.max 0 (Stdlib.max 0 a - Stdlib.max 0 b)) k'
                 (qsize a))
               n0))
    | SEither cs -> SEither (c_ins cs k' n0))
    k

(** val q_ins : seq -> int -> step -> seq **)

and q_ins q0 k n0 =
  match q0 with
  | SNil -> SCons (n0, SNil)
  | SCons (x, r) ->
    if Nat.eqb k 0
    then SCons (n0, q0)
    else if Nat.ltb k (ssize x)
         then SCons ((s_ins x k n0), r)
         else SCons (x,
                (q_ins r
                  ((fun a b -> Stdlib.max 0 (Stdlib.max 0 a - Stdlib.max 0 b))
                    k (ssize x))
                  n0))

(** val c_ins : cases -> int -> step -> cases **)

and c_ins cs k n0 =
  match cs with
  | CNil -> CNil
  | CCons (q0, r) ->
    if Nat.ltb k (qsize q0)
    then CCons ((q_ins q0 k n0), r)
    else CCons (q0,
           (c_ins r
             ((fun a b -> Stdlib.max 0 (Stdlib.max 0 a - Stdlib.max 0 b)) k
               (qsize q0))
             n0))

type lookup = seq -> int -> step option

(** val rewrite_core : lookup -> bool -> int -> tactic **)

let rewrite_core lk dir k sq =
  match lk (fst sq) k with
  | Some s ->
    (match s with
     | SHave p ->
       (match p with
        | FEq (a, b) ->
          if dir
          then Some ((sequent_subst a b sq) :: [])
          else Some ((sequent_subst b a sq) :: [])
        | _ -> None)
     | _ -> None)
  | None -> None

(** val tac_rewrite_upstream : bool -> int -> tactic **)

let tac_rewrite_upstream =
  rewrite_core q_at

(** val tac_rewrite : bool -> int -> tactic **)

let tac_rewrite =
  rewrite_core q_top

(** val absurd_core : lookup -> int -> tactic **)

let absurd_core lk k sq =
  match lk (fst sq) k with
  | Some s ->
    (match s with
     | SHave p -> Some (((q_rep (fst sq) k (SHave FTrue)), (FNot p)) :: [])
     | _ -> None)
  | None -> None

(** val tac_absurd_upstream : int -> tactic **)

let tac_absurd_upstream =
  absurd_core q_at

(** val tac_absurd : int -> tactic **)

let tac_absurd =
  absurd_core q_top

(** val contrapose_core : lookup -> int -> tactic **)

let contrapose_core lk k sq =
  match lk (fst sq) k with
  | Some s ->
    (match s with
     | SHave p ->
       Some (((q_rep (fst sq) k (SHave (FNot (snd sq)))), (FNot p)) :: [])
     | _ -> None)
  | None -> None

(** val tac_contrapose_upstream : int -> tactic **)

let tac_contrapose_upstream =
  contrapose_core q_at

(** val tac_contrapose : int -> tactic **)

let tac_contrapose =
  contrapose_core q_top

(** val tac_absurd_goal : tactic **)

let tac_absurd_goal sq =
  Some (((q_ins (fst sq) (qsize (fst sq)) (SHave (FNot (snd sq)))),
    FFalse) :: [])

(** val tac_choice : bool -> tactic **)

let tac_choice left sq =
  match snd sq with
  | FOr (p, q0) -> Some (((fst sq), (if left then p else q0)) :: [])
  | _ -> None

(** val tac_split_branch : int -> tactic **)

let tac_split_branch k sq =
  match q_at (fst sq) k with
  | Some s ->
    (match s with
     | SBranch (c, _, _) ->
       Some (((q_ins (fst sq) k (SHave c)),
         (snd sq)) :: (((q_ins (fst sq) k (SHave (FNot c))), (snd sq)) :: []))
     | _ -> None)
  | None -> None

(** val tac_cut : form -> int -> tactic **)

let tac_cut p pos sq =
  Some (((fst sq), p) :: (((q_ins (fst sq) pos (SHave p)), (snd sq)) :: []))

(** val tac_clear : int -> tactic **)

let tac_clear k sq =
  Some (((q_rep (fst sq) k (SHave FTrue)), (snd sq)) :: [])

(** val split_forall_if_core : bool -> int -> tactic **)

let split_forall_if_core ex k sq =
  let hs = fst sq in
  let g = snd sq in
  let q0 = fun x p -> if ex then FEx (x, p) else FAll (x, p) in
  (match q_at hs k with
   | Some s ->
     (match s with
      | SHave p0 ->
        (match p0 with
         | FAll (x, p1) ->
           (match p1 with
            | FIf (c, p, q1) ->
              if ffree x c
              then Some
                     (((q_rep hs k (SHave (FAnd ((q0 x (FImp (c, p))),
                         (q0 x (FImp ((FNot c), q1))))))),
                     g) :: [])
              else Some (((q_rep hs k (SHave (FAnd (c, (q0 x p))))),
                     g) :: (((q_rep hs k (SHave (FAnd ((FNot c), (q0 x q1))))),
                     g) :: []))
            | _ -> None)
         | _ -> None)
      | _ -> None)
   | None -> None)

(** val tac_split_forall_if_upstream : int -> tactic **)

let tac_split_forall_if_upstream =
  split_forall_if_core true

(** val tac_split_forall_if : int -> tactic **)

let tac_split_forall_if =
  split_forall_if_core false

(** val bittest_inf : term -> Zarith_shim.z -> form **)

let bittest_inf n0 k =
  FAnd ((FBit (n0, k)), (FImp ((FLe ((TCst Zarith_shim.z_zero), n0)), (FLe
    ((TCst (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) k)),
    n0)))))

(** val bittest_sup : term -> Zarith_shim.z -> form **)

let bittest_sup n0 k =
  FAnd ((FNot (FBit (n0, k))), (FImp ((FAnd ((FLe ((TCst Zarith_shim.z_zero),
    n0)), (FLt (n0, (TCst
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_add k Zarith_shim.z_one))))))),
    (FLt (n0, (TCst
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) k)))))))

(** val tac_bittest : term -> Zarith_shim.z -> int -> tactic **)

let tac_bittest n0 k pos sq =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero k)
       (Zarith_shim.z_ltb k (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))
  then Some (((q_ins (fst sq) pos (SHave (bittest_inf n0 k))),
         (snd sq)) :: (((q_ins (fst sq) pos (SHave (bittest_sup n0 k))),
         (snd sq)) :: []))
  else None

(** val wrap63 : Zarith_shim.z -> Zarith_shim.z **)

let wrap63 z0 =
  Zarith_shim.z_sub
    (Zarith_shim.z_fmod
      (Zarith_shim.z_add z0
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
          (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
          (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
        (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 Zarith_shim.z_one))))))

(** val mask_upstream : int -> Zarith_shim.z **)

let mask_upstream k =
  wrap63
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      ((fun n -> let rec go k = if k <= 0 then Zarith_shim.z_zero else if k = 1 then Zarith_shim.z_one else if k land 1 = 0 then Zarith_shim.z_double (go (k lsr 1)) else Zarith_shim.z_succ_double (go (k lsr 1)) in go n)
        k))

(** val mask_exact : int -> Zarith_shim.z **)

let mask_exact k =
  Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
    ((fun n -> let rec go k = if k <= 0 then Zarith_shim.z_zero else if k = 1 then Zarith_shim.z_one else if k land 1 = 0 then Zarith_shim.z_double (go (k lsr 1)) else Zarith_shim.z_succ_double (go (k lsr 1)) in go n)
      k)

(** val bits_conj : (int -> Zarith_shim.z) -> term -> term -> int -> form **)

let rec bits_conj mask0 a b k =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> FTrue)
    (fun k' -> FAnd ((FEq ((TLand (a, (TCst (mask0 k')))), (TLand (b, (TCst
    (mask0 k')))))), (bits_conj mask0 a b k')))
    k

(** val range_form : term -> int -> form **)

let range_form a n0 =
  FAnd ((FLe ((TCst Zarith_shim.z_zero), a)), (FLt (a, (TCst
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      ((fun n -> let rec go k = if k <= 0 then Zarith_shim.z_zero else if k = 1 then Zarith_shim.z_one else if k land 1 = 0 then Zarith_shim.z_double (go (k lsr 1)) else Zarith_shim.z_succ_double (go (k lsr 1)) in go n)
        n0))))))

(** val bitwised_core : (int -> Zarith_shim.z) -> Zarith_shim.z -> tactic **)

let bitwised_core mask0 n0 sq =
  if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero n0)
       (Zarith_shim.z_leb n0 (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))
  then let nn = Z.to_nat n0 in
       (match snd sq with
        | FEq (a, b) ->
          Some (((fst sq), (FAnd ((range_form a nn),
            (range_form b nn)))) :: (((fst sq),
            (bits_conj mask0 a b nn)) :: []))
        | FNot p ->
          (match p with
           | FEq (a, b) ->
             Some (((fst sq), (FAnd ((range_form a nn),
               (range_form b nn)))) :: (((fst sq), (FNot
               (bits_conj mask0 a b nn))) :: []))
           | _ -> None)
        | _ -> None)
  else None

(** val tac_bitwised_upstream : Zarith_shim.z -> tactic **)

let tac_bitwised_upstream =
  bitwised_core mask_upstream

(** val tac_bitwised : Zarith_shim.z -> tactic **)

let tac_bitwised =
  bitwised_core mask_exact

(** val guarded_rewrite : form -> term -> term -> tactic **)

let guarded_rewrite guard src tgt sq =
  Some (((fst sq), guard) :: ((sequent_subst src tgt sq) :: []))

(** val tac_shift : term -> tactic **)

let tac_shift e sq =
  match e with
  | TLsl (a, b) ->
    (match b with
     | TCst n0 ->
       if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero n0)
            (Zarith_shim.z_leb n0 (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one)))))))
       then Some
              ((sequent_subst e (TMul (a, (TCst
                 (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) n0))))
                 sq) :: [])
       else None
     | _ -> None)
  | TLsr (a, b) ->
    (match b with
     | TCst n0 ->
       if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero n0)
            (Zarith_shim.z_leb n0 (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one)))))))
       then guarded_rewrite (FLe ((TCst Zarith_shim.z_zero), a)) e (TQuot (a,
              (TCst
              (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) n0))))
              sq
       else None
     | _ -> None)
  | _ -> None

(** val is_pow2 : Zarith_shim.z -> bool **)

let is_pow2 z0 =
  (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero z0)
    (Zarith_shim.z_eqb z0
      (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
        (Zarith_shim.z_log2 z0)))

(** val tac_modmask : term -> tactic **)

let tac_modmask e sq =
  match e with
  | TRem (a, b) ->
    (match b with
     | TCst m ->
       if is_pow2 m
       then guarded_rewrite (FLe ((TCst Zarith_shim.z_zero), a)) e (TLand (a,
              (TCst (Zarith_shim.z_sub m Zarith_shim.z_one)))) sq
       else None
     | _ -> None)
  | TLand (a, b) ->
    (match b with
     | TCst m ->
       if is_pow2 (Zarith_shim.z_add m Zarith_shim.z_one)
       then guarded_rewrite (FLe ((TCst Zarith_shim.z_zero), a)) e (TRem (a,
              (TCst (Zarith_shim.z_add m Zarith_shim.z_one)))) sq
       else None
     | _ -> None)
  | _ -> None

(** val case_rewrite : int -> term -> (form * term) list -> tactic **)

let case_rewrite pos src cs sq =
  Some
    (map (fun c ->
      let (gd, tgt) = c in
      let sq' = sequent_subst src tgt sq in
      ((q_ins (fst sq') pos (SHave gd)), (snd sq'))) cs)

(** val tac_array : int -> term -> tactic **)

let tac_array pos e sq =
  match e with
  | TGet (a0, j) ->
    (match a0 with
     | AVar _ -> None
     | ASet (a, i, v) ->
       case_rewrite pos e (((FEq (i, j)), v) :: (((FNot (FEq (i, j))), (TGet
         (a, j))) :: [])) sq)
  | _ -> None

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

(** val inject_Z : Zarith_shim.z -> q **)

let inject_Z x =
  { qnum = x; qden = Zarith_shim.z_one }

(** val qmult : q -> q -> q **)

let qmult x y =
  { qnum = (Zarith_shim.z_mul x.qnum y.qnum); qden =
    (Zarith_shim.z_mul x.qden y.qden) }

module NilEmpty =
 struct
  (** val string_of_uint : uint -> string **)

  let rec string_of_uint = function
  | Nil -> ""
  | D0 d0 ->
    (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

      ('0', (string_of_uint d0))
  | D1 d0 ->
    (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

      ('1', (string_of_uint d0))
  | D2 d0 ->
    (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

      ('2', (string_of_uint d0))
  | D3 d0 ->
    (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

      ('3', (string_of_uint d0))
  | D4 d0 ->
    (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

      ('4', (string_of_uint d0))
  | D5 d0 ->
    (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

      ('5', (string_of_uint d0))
  | D6 d0 ->
    (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

      ('6', (string_of_uint d0))
  | D7 d0 ->
    (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

      ('7', (string_of_uint d0))
  | D8 d0 ->
    (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

      ('8', (string_of_uint d0))
  | D9 d0 ->
    (* If this appears, you're using String internals. Please don't *)
  (fun (c, s) -> String.make 1 c ^ s)

      ('9', (string_of_uint d0))
 end

type lsym = { lname : string; luid : int }

(** val lsym_eqb : lsym -> lsym -> bool **)

let lsym_eqb a b =
  (&&) ((=) a.lname b.lname) (Nat.eqb a.luid b.luid)

(** val nat2str : int -> string **)

let nat2str k =
  NilEmpty.string_of_uint (Nat.to_uint k)

(** val index_of : lsym -> lsym list -> int option **)

let rec index_of l = function
| [] -> None
| x :: r ->
  if lsym_eqb x l
  then Some (Stdlib.succ 0)
  else option_map (fun x0 -> Stdlib.succ x0) (index_of l r)

(** val group : lsym list -> lsym -> lsym list **)

let group db l =
  filter (fun x -> (=) x.lname l.lname) db

type wid =
| WId of string
| WOver of string * int

(** val logic_wid : lsym list -> lsym -> wid **)

let logic_wid db l =
  match group db l with
  | [] -> WId l.lname
  | l0 :: l1 ->
    (match l1 with
     | [] -> WId l.lname
     | l2 :: l3 ->
       (match index_of l (l0 :: (l2 :: l3)) with
        | Some k -> WOver (l.lname, k)
        | None -> WOver (l.lname, 0)))

(** val print_upstream : wid -> string **)

let print_upstream = function
| WId s -> s
| WOver (s, k) -> (^) s ((^) "_" ((^) (nat2str k) "_"))

(** val print_fixed : wid -> string **)

let print_fixed = function
| WId s -> s
| WOver (s, k) -> (^) s ((^) "'" (nat2str k))

(** val export_index :
    (wid -> string) -> lsym list -> (lsym -> Zarith_shim.z -> Zarith_shim.z)
    -> (string * (Zarith_shim.z -> Zarith_shim.z)) list **)

let export_index print db defs =
  rev0 (map (fun l -> ((print (logic_wid db l)), (defs l))) db)

(** val assoc_str : string -> (string * 'a1) list -> 'a1 option **)

let rec assoc_str k = function
| [] -> None
| p :: r -> let (k', v) = p in if (=) k k' then Some v else assoc_str k r

(** val export_call :
    (wid -> string) -> lsym list -> (lsym -> Zarith_shim.z -> Zarith_shim.z)
    -> lsym -> Zarith_shim.z -> Zarith_shim.z option **)

let export_call print db defs l x =
  if existsb (lsym_eqb l) db
  then (match assoc_str (print (logic_wid db l)) (export_index print db defs) with
        | Some f -> Some (f x)
        | None -> None)
  else None

type theory = { th_name : string; th_props : string list }

(** val suffix_after_dot_aux : char list -> char list -> char list **)

let rec suffix_after_dot_aux l acc =
  match l with
  | [] -> rev0 acc
  | c :: r ->
    if (=) c '.'
    then suffix_after_dot_aux r []
    else suffix_after_dot_aux r (c :: acc)

(** val th_basename : string -> string **)

let th_basename name =
  (fun l ->
      let a = Array.of_list l in
      String.init (Array.length a) (fun i -> a.(i)))
    (suffix_after_dot_aux
      ((fun s -> List.init (String.length s) (fun i -> s.[i])) name) [])

(** val use_unqualified_scope :
    (string * string) list -> theory -> (string * string) list option **)

let use_unqualified_scope scope th =
  let sname = (^) "use'" (th_basename th.th_name) in
  let names = map (fun p -> (sname, p)) th.th_props in
  if existsb (fun q0 ->
       existsb (fun r -> (&&) ((=) (fst q0) (fst r)) ((=) (snd q0) (snd r)))
         scope)
       names
  then None
  else Some (app scope names)

(** val import_upstream :
    (string * string) list -> theory list -> (string * string) list option **)

let rec import_upstream scope = function
| [] -> Some scope
| th :: r ->
  (match use_unqualified_scope scope th with
   | Some s -> import_upstream s r
   | None -> None)

(** val use_qualified :
    (string * string) list -> theory -> (string * string) list option **)

let use_qualified scope th =
  let names = map (fun p -> (th.th_name, p)) th.th_props in
  if existsb (fun q0 ->
       existsb (fun r -> (&&) ((=) (fst q0) (fst r)) ((=) (snd q0) (snd r)))
         scope)
       names
  then None
  else Some (app scope names)

(** val import_fixed :
    (string * string) list -> theory list -> (string * string) list option **)

let rec import_fixed scope = function
| [] -> Some scope
| th :: r ->
  (match use_qualified scope th with
   | Some s -> import_fixed s r
   | None -> None)

type trigger =
| TgAny
| TgVar of int
| TgGet of trigger * trigger
| TgSet of trigger * trigger * trigger
| TgFun of string * trigger

type wterm =
| WVar of int
| WApp1 of string * wterm
| WApp2 of string * wterm * wterm
| WApp3 of string * wterm * wterm * wterm

(** val set_symbol_upstream : string **)

let set_symbol_upstream =
  "mapMap.set"

(** val set_symbol_fixed : string **)

let set_symbol_fixed =
  "map.Map.set"

(** val get_symbol : string **)

let get_symbol =
  "map.Map.get"

(** val in_lib : string list -> string -> bool **)

let in_lib lib f =
  existsb ((=) f) lib

(** val cc_trigger :
    string -> string list -> int list -> trigger -> wterm option **)

let rec cc_trigger setsym lib bound = function
| TgAny -> None
| TgVar x -> if existsb (Nat.eqb x) bound then Some (WVar x) else None
| TgGet (m, k) ->
  if in_lib lib get_symbol
  then (match cc_trigger setsym lib bound m with
        | Some a ->
          (match cc_trigger setsym lib bound k with
           | Some b -> Some (WApp2 (get_symbol, a, b))
           | None -> None)
        | None -> None)
  else None
| TgSet (m, k, v) ->
  if in_lib lib setsym
  then (match cc_trigger setsym lib bound m with
        | Some a ->
          (match cc_trigger setsym lib bound k with
           | Some b ->
             (match cc_trigger setsym lib bound v with
              | Some c -> Some (WApp3 (setsym, a, b, c))
              | None -> None)
           | None -> None)
        | None -> None)
  else None
| TgFun (f, a) ->
  if in_lib lib f
  then (match cc_trigger setsym lib bound a with
        | Some w -> Some (WApp1 (f, w))
        | None -> None)
  else None

(** val tg_vars : trigger -> int list **)

let rec tg_vars = function
| TgAny -> []
| TgVar x -> x :: []
| TgGet (m, k) -> app (tg_vars m) (tg_vars k)
| TgSet (m, k, v) -> app (tg_vars m) (app (tg_vars k) (tg_vars v))
| TgFun (_, a) -> tg_vars a

(** val tg_any : trigger -> bool **)

let rec tg_any = function
| TgAny -> true
| TgVar _ -> false
| TgGet (m, k) -> (||) (tg_any m) (tg_any k)
| TgSet (m, k, v) -> (||) ((||) (tg_any m) (tg_any k)) (tg_any v)
| TgFun (_, a) -> tg_any a

(** val scoped : int list -> trigger -> bool **)

let scoped bound t =
  (&&) (negb (tg_any t))
    (forallb (fun x -> existsb (Nat.eqb x) bound) (tg_vars t))

(** val export_triggers_upstream :
    string list -> int list -> trigger list -> wterm list option **)

let export_triggers_upstream lib bound ts =
  fold_right (fun t acc ->
    match acc with
    | Some ws ->
      (match cc_trigger set_symbol_upstream lib bound t with
       | Some w -> Some (w :: ws)
       | None -> None)
    | None -> None) (Some []) (filter (fun t -> negb (tg_any t)) ts)

(** val export_triggers_fixed :
    string list -> int list -> trigger list -> wterm list option **)

let export_triggers_fixed lib bound ts =
  fold_right (fun t acc ->
    match acc with
    | Some ws ->
      (match cc_trigger set_symbol_fixed lib bound t with
       | Some w -> Some (w :: ws)
       | None -> None)
    | None -> None) (Some []) (filter (scoped bound) ts)

(** val std_lib : string list -> string list **)

let std_lib user =
  get_symbol :: (set_symbol_fixed :: user)

(** val is_dec : char -> bool **)

let is_dec c =
  let n0 = nat_of_ascii c in
  (&&)
    (Nat.leb (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ
      0)))))))))))))))))))))))))))))))))))))))))))))))) n0)
    (Nat.leb n0 (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
      0))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val hex_val : char -> Zarith_shim.z option **)

let hex_val c =
  let n0 = nat_of_ascii c in
  if (&&)
       (Nat.leb (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
         (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
         (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
         (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
         (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
         (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
         (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
         (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
         (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
         (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
         0)))))))))))))))))))))))))))))))))))))))))))))))) n0)
       (Nat.leb n0 (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
         0))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
  then Some
         (Zarith_shim.z_sub
           ((fun n -> let rec go k = if k <= 0 then Zarith_shim.z_zero else if k = 1 then Zarith_shim.z_one else if k land 1 = 0 then Zarith_shim.z_double (go (k lsr 1)) else Zarith_shim.z_succ_double (go (k lsr 1)) in go n)
             n0)
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
  else if (&&)
            (Nat.leb (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
              0)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
              n0)
            (Nat.leb n0 (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
              0)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
       then Some
              (Zarith_shim.z_sub
                ((fun n -> let rec go k = if k <= 0 then Zarith_shim.z_zero else if k = 1 then Zarith_shim.z_one else if k land 1 = 0 then Zarith_shim.z_double (go (k lsr 1)) else Zarith_shim.z_succ_double (go (k lsr 1)) in go n)
                  n0)
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                Zarith_shim.z_one)))))))
       else if (&&)
                 (Nat.leb (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ
                   0)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
                   n0)
                 (Nat.leb n0 (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   0)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
            then Some
                   (Zarith_shim.z_sub
                     ((fun n -> let rec go k = if k <= 0 then Zarith_shim.z_zero else if k = 1 then Zarith_shim.z_one else if k land 1 = 0 then Zarith_shim.z_double (go (k lsr 1)) else Zarith_shim.z_succ_double (go (k lsr 1)) in go n)
                       n0)
                     (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
                     (Zarith_shim.z_2p (Zarith_shim.z_2p1
                     Zarith_shim.z_one))))))
            else None

(** val is_hex : char -> bool **)

let is_hex c =
  match hex_val c with
  | Some _ -> true
  | None -> false

(** val dec_val : char -> Zarith_shim.z option **)

let dec_val c =
  if is_dec c
  then Some
         (Zarith_shim.z_sub
           ((fun n -> let rec go k = if k <= 0 then Zarith_shim.z_zero else if k = 1 then Zarith_shim.z_one else if k land 1 = 0 then Zarith_shim.z_double (go (k lsr 1)) else Zarith_shim.z_succ_double (go (k lsr 1)) in go n)
             (nat_of_ascii c))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))))
  else None

(** val span : (char -> bool) -> char list -> char list * char list **)

let rec span p l = match l with
| [] -> ([], [])
| c :: r -> if p c then let (a, b) = span p r in ((c :: a), b) else ([], l)

(** val digits_val :
    Zarith_shim.z -> (char -> Zarith_shim.z option) -> Zarith_shim.z -> char
    list -> Zarith_shim.z option **)

let rec digits_val base val0 acc = function
| [] -> Some acc
| c :: r ->
  (match val0 c with
   | Some d ->
     digits_val base val0 (Zarith_shim.z_add (Zarith_shim.z_mul base acc) d) r
   | None -> None)

(** val max_hex_exp : Zarith_shim.z **)

let max_hex_exp =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))))))

(** val max_dec_exp : Zarith_shim.z **)

let max_dec_exp =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))))

(** val qpow2 : Zarith_shim.z -> q **)

let qpow2 e =
  if Zarith_shim.z_leb Zarith_shim.z_zero e
  then inject_Z (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) e)
  else { qnum = Zarith_shim.z_one; qden =
         ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x)
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
             (Zarith_shim.z_opp e))) }

(** val qpow10 : Zarith_shim.z -> q **)

let qpow10 e =
  if Zarith_shim.z_leb Zarith_shim.z_zero e
  then inject_Z
         (Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p Zarith_shim.z_one))) e)
  else { qnum = Zarith_shim.z_one; qden =
         ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x)
           (Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1
             (Zarith_shim.z_2p Zarith_shim.z_one))) (Zarith_shim.z_opp e))) }

(** val is_suffix : char -> bool **)

let is_suffix c =
  existsb ((=) c) ('f' :: ('l' :: ('d' :: ('F' :: ('L' :: ('D' :: []))))))

(** val suffix_ok : char list -> bool **)

let suffix_ok rest = match rest with
| [] -> true
| _ :: _ -> is_suffix (last rest ' ')

(** val float_suffix_ok : char list -> bool **)

let float_suffix_ok = function
| [] -> true
| c :: l ->
  (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
    (fun b b0 b1 b2 b3 _ b5 b6 ->
    if b
    then (match l with
          | [] -> is_suffix c
          | _ :: _ -> false)
    else if b0
         then if b1
              then if b2
                   then (match l with
                         | [] -> is_suffix c
                         | _ :: _ -> false)
                   else if b3
                        then (match l with
                              | [] -> is_suffix c
                              | _ :: _ -> false)
                        else if b5
                             then if b6
                                  then (match l with
                                        | [] -> is_suffix c
                                        | _ :: _ -> false)
                                  else (match l with
                                        | [] -> is_suffix c
                                        | a :: l0 ->
                                          (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                            (fun b7 b8 b9 b10 b11 b12 b13 b14 ->
                                            if b7
                                            then if b8
                                                 then if b9
                                                      then false
                                                      else if b10
                                                           then false
                                                           else if b11
                                                                then 
                                                                  if b12
                                                                  then 
                                                                    if b13
                                                                    then false
                                                                    else 
                                                                    if b14
                                                                    then false
                                                                    else 
                                                                    (match l0 with
                                                                    | [] ->
                                                                    false
                                                                    | a0 :: l1 ->
                                                                    (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                                    (fun b15 b16 b17 b18 b19 b20 b21 b22 ->
                                                                    if b15
                                                                    then false
                                                                    else 
                                                                    if b16
                                                                    then 
                                                                    if b17
                                                                    then false
                                                                    else 
                                                                    if b18
                                                                    then false
                                                                    else 
                                                                    if b19
                                                                    then 
                                                                    if b20
                                                                    then 
                                                                    if b21
                                                                    then false
                                                                    else 
                                                                    if b22
                                                                    then false
                                                                    else 
                                                                    (match l1 with
                                                                    | [] ->
                                                                    true
                                                                    | _ :: _ ->
                                                                    false)
                                                                    else false
                                                                    else false
                                                                    else false)
                                                                    a0)
                                                                  else false
                                                                else false
                                                 else false
                                            else if b8
                                                 then if b9
                                                      then if b10
                                                           then false
                                                           else if b11
                                                                then 
                                                                  if b12
                                                                  then 
                                                                    if b13
                                                                    then false
                                                                    else 
                                                                    if b14
                                                                    then false
                                                                    else 
                                                                    (match l0 with
                                                                    | [] ->
                                                                    false
                                                                    | a0 :: l1 ->
                                                                    (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                                    (fun b15 b16 b17 b18 b19 b20 b21 b22 ->
                                                                    if b15
                                                                    then false
                                                                    else 
                                                                    if b16
                                                                    then false
                                                                    else 
                                                                    if b17
                                                                    then 
                                                                    if b18
                                                                    then false
                                                                    else 
                                                                    if b19
                                                                    then 
                                                                    if b20
                                                                    then 
                                                                    if b21
                                                                    then false
                                                                    else 
                                                                    if b22
                                                                    then false
                                                                    else 
                                                                    (match l1 with
                                                                    | [] ->
                                                                    true
                                                                    | _ :: _ ->
                                                                    false)
                                                                    else false
                                                                    else false
                                                                    else false)
                                                                    a0)
                                                                  else false
                                                                else false
                                                      else false
                                                 else false)
                                            a)
                             else (match l with
                                   | [] -> is_suffix c
                                   | _ :: _ -> false)
              else (match l with
                    | [] -> is_suffix c
                    | _ :: _ -> false)
         else (match l with
               | [] -> is_suffix c
               | _ :: _ -> false))
    c

(** val sign_of : char list -> Zarith_shim.z * char list **)

let sign_of l = match l with
| [] -> (Zarith_shim.z_one, l)
| a :: r ->
  (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
    (fun b b0 b1 b2 b3 b4 b5 b6 ->
    if b
    then if b0
         then if b1
              then (Zarith_shim.z_one, l)
              else if b2
                   then if b3
                        then (Zarith_shim.z_one, l)
                        else if b4
                             then if b5
                                  then (Zarith_shim.z_one, l)
                                  else if b6
                                       then (Zarith_shim.z_one, l)
                                       else (Zarith_shim.z_one, r)
                             else (Zarith_shim.z_one, l)
                   else (Zarith_shim.z_one, l)
         else if b1
              then if b2
                   then if b3
                        then (Zarith_shim.z_one, l)
                        else if b4
                             then if b5
                                  then (Zarith_shim.z_one, l)
                                  else if b6
                                       then (Zarith_shim.z_one, l)
                                       else ((Zarith_shim.z_opp
                                              Zarith_shim.z_one), r)
                             else (Zarith_shim.z_one, l)
                   else (Zarith_shim.z_one, l)
              else (Zarith_shim.z_one, l)
    else (Zarith_shim.z_one, l))
    a

(** val parse_upstream : char list -> q option **)

let parse_upstream s =
  let (sg, r0) = sign_of s in
  let (mant, r1) = span is_dec r0 in
  let (dec, r2) =
    match r1 with
    | [] -> ([], r1)
    | a :: r ->
      (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
        (fun b b0 b1 b2 b3 b4 b5 b6 ->
        if b
        then ([], r1)
        else if b0
             then if b1
                  then if b2
                       then if b3
                            then ([], r1)
                            else if b4
                                 then if b5
                                      then ([], r1)
                                      else if b6
                                           then ([], r1)
                                           else span is_dec r
                                 else ([], r1)
                       else ([], r1)
                  else ([], r1)
             else ([], r1))
        a
  in
  let expo =
    match r2 with
    | [] -> Some (Zarith_shim.z_zero, r2)
    | a :: r ->
      (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
        (fun b b0 b1 b2 b3 _ b5 b6 ->
        if b
        then if b0
             then Some (Zarith_shim.z_zero, r2)
             else if b1
                  then if b2
                       then Some (Zarith_shim.z_zero, r2)
                       else if b3
                            then Some (Zarith_shim.z_zero, r2)
                            else if b5
                                 then if b6
                                      then Some (Zarith_shim.z_zero, r2)
                                      else let (es, r') = sign_of r in
                                           let (ed, r'') = span is_dec r' in
                                           (match ed with
                                            | [] -> None
                                            | _ :: _ ->
                                              (match digits_val
                                                       (Zarith_shim.z_2p
                                                       (Zarith_shim.z_2p1
                                                       (Zarith_shim.z_2p
                                                       Zarith_shim.z_one)))
                                                       dec_val
                                                       Zarith_shim.z_zero ed with
                                               | Some e ->
                                                 Some
                                                   ((Zarith_shim.z_mul es e),
                                                   r'')
                                               | None -> None))
                                 else Some (Zarith_shim.z_zero, r2)
                  else Some (Zarith_shim.z_zero, r2)
        else Some (Zarith_shim.z_zero, r2))
        a
  in
  (match expo with
   | Some p ->
     let (e, rest) = p in
     if suffix_ok rest
     then (match app mant dec with
           | [] -> None
           | a :: l ->
             let eff =
               Zarith_shim.z_sub e
                 ((fun n -> let rec go k = if k <= 0 then Zarith_shim.z_zero else if k = 1 then Zarith_shim.z_one else if k land 1 = 0 then Zarith_shim.z_double (go (k lsr 1)) else Zarith_shim.z_succ_double (go (k lsr 1)) in go n)
                   (length dec))
             in
             if Zarith_shim.z_leb (Zarith_shim.z_abs eff) max_dec_exp
             then (match digits_val (Zarith_shim.z_2p (Zarith_shim.z_2p1
                           (Zarith_shim.z_2p Zarith_shim.z_one))) dec_val
                           Zarith_shim.z_zero (a :: l) with
                   | Some d ->
                     Some
                       (qmult (inject_Z (Zarith_shim.z_mul sg d))
                         (qpow10 eff))
                   | None -> None)
             else None)
     else None
   | None -> None)

(** val split_frac_hex : char list -> char list * char list **)

let split_frac_hex r1 = match r1 with
| [] -> ([], r1)
| a :: r ->
  (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
    (fun b b0 b1 b2 b3 b4 b5 b6 ->
    if b
    then ([], r1)
    else if b0
         then if b1
              then if b2
                   then if b3
                        then ([], r1)
                        else if b4
                             then if b5
                                  then ([], r1)
                                  else if b6 then ([], r1) else span is_hex r
                             else ([], r1)
                   else ([], r1)
              else ([], r1)
         else ([], r1))
    a

(** val split_frac_dec : char list -> char list * char list **)

let split_frac_dec r1 = match r1 with
| [] -> ([], r1)
| a :: r ->
  (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
    (fun b b0 b1 b2 b3 b4 b5 b6 ->
    if b
    then ([], r1)
    else if b0
         then if b1
              then if b2
                   then if b3
                        then ([], r1)
                        else if b4
                             then if b5
                                  then ([], r1)
                                  else if b6 then ([], r1) else span is_dec r
                             else ([], r1)
                   else ([], r1)
              else ([], r1)
         else ([], r1))
    a

(** val parse_hex : Zarith_shim.z -> char list -> q option **)

let parse_hex sg r =
  let (mant, r1) = span is_hex r in
  let (frac, r2) = split_frac_hex r1 in
  (match r2 with
   | [] -> None
   | a :: r3 ->
     (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
       (fun b b0 b1 b2 b3 _ b5 b6 ->
       if b
       then None
       else if b0
            then None
            else if b1
                 then None
                 else if b2
                      then None
                      else if b3
                           then if b5
                                then if b6
                                     then None
                                     else let (es, r4) = sign_of r3 in
                                          let (ed, rest) = span is_dec r4 in
                                          (match ed with
                                           | [] -> None
                                           | _ :: _ ->
                                             (match app mant frac with
                                              | [] -> None
                                              | a0 :: l ->
                                                (match digits_val
                                                         (Zarith_shim.z_2p
                                                         (Zarith_shim.z_2p1
                                                         (Zarith_shim.z_2p
                                                         Zarith_shim.z_one)))
                                                         dec_val
                                                         Zarith_shim.z_zero ed with
                                                 | Some e ->
                                                   (match digits_val
                                                            (Zarith_shim.z_2p
                                                            (Zarith_shim.z_2p
                                                            (Zarith_shim.z_2p
                                                            (Zarith_shim.z_2p
                                                            Zarith_shim.z_one))))
                                                            hex_val
                                                            Zarith_shim.z_zero
                                                            (a0 :: l) with
                                                    | Some d ->
                                                      let eff =
                                                        Zarith_shim.z_sub
                                                          (Zarith_shim.z_mul
                                                            es e)
                                                          (Zarith_shim.z_mul
                                                            (Zarith_shim.z_2p
                                                            (Zarith_shim.z_2p
                                                            Zarith_shim.z_one))
                                                            ((fun n -> let rec go k = if k <= 0 then Zarith_shim.z_zero else if k = 1 then Zarith_shim.z_one else if k land 1 = 0 then Zarith_shim.z_double (go (k lsr 1)) else Zarith_shim.z_succ_double (go (k lsr 1)) in go n)
                                                              (length frac)))
                                                      in
                                                      if (&&)
                                                           (float_suffix_ok
                                                             rest)
                                                           (Zarith_shim.z_leb
                                                             (Zarith_shim.z_abs
                                                               eff)
                                                             max_hex_exp)
                                                      then Some
                                                             (qmult
                                                               (inject_Z
                                                                 (Zarith_shim.z_mul
                                                                   sg d))
                                                               (qpow2 eff))
                                                      else None
                                                    | None -> None)
                                                 | None -> None)))
                                else None
                           else None)
       a)

(** val parse_dec_fixed : Zarith_shim.z -> char list -> q option **)

let parse_dec_fixed sg r0 =
  let (mant, r1) = span is_dec r0 in
  let (dec, r2) = split_frac_dec r1 in
  let expo =
    match r2 with
    | [] -> Some (Zarith_shim.z_zero, r2)
    | a :: r ->
      (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
        (fun b b0 b1 b2 b3 _ b5 b6 ->
        if b
        then if b0
             then Some (Zarith_shim.z_zero, r2)
             else if b1
                  then if b2
                       then Some (Zarith_shim.z_zero, r2)
                       else if b3
                            then Some (Zarith_shim.z_zero, r2)
                            else if b5
                                 then if b6
                                      then Some (Zarith_shim.z_zero, r2)
                                      else let (es, r') = sign_of r in
                                           let (ed, r'') = span is_dec r' in
                                           (match ed with
                                            | [] -> None
                                            | _ :: _ ->
                                              (match digits_val
                                                       (Zarith_shim.z_2p
                                                       (Zarith_shim.z_2p1
                                                       (Zarith_shim.z_2p
                                                       Zarith_shim.z_one)))
                                                       dec_val
                                                       Zarith_shim.z_zero ed with
                                               | Some e ->
                                                 Some
                                                   ((Zarith_shim.z_mul es e),
                                                   r'')
                                               | None -> None))
                                 else Some (Zarith_shim.z_zero, r2)
                  else Some (Zarith_shim.z_zero, r2)
        else Some (Zarith_shim.z_zero, r2))
        a
  in
  (match expo with
   | Some p ->
     let (e, rest) = p in
     if float_suffix_ok rest
     then (match app mant dec with
           | [] -> None
           | a :: l ->
             let eff =
               Zarith_shim.z_sub e
                 ((fun n -> let rec go k = if k <= 0 then Zarith_shim.z_zero else if k = 1 then Zarith_shim.z_one else if k land 1 = 0 then Zarith_shim.z_double (go (k lsr 1)) else Zarith_shim.z_succ_double (go (k lsr 1)) in go n)
                   (length dec))
             in
             if Zarith_shim.z_leb (Zarith_shim.z_abs eff) max_dec_exp
             then (match digits_val (Zarith_shim.z_2p (Zarith_shim.z_2p1
                           (Zarith_shim.z_2p Zarith_shim.z_one))) dec_val
                           Zarith_shim.z_zero (a :: l) with
                   | Some d ->
                     Some
                       (qmult (inject_Z (Zarith_shim.z_mul sg d))
                         (qpow10 eff))
                   | None -> None)
             else None)
     else None
   | None -> None)

(** val parse_fixed : char list -> q option **)

let parse_fixed s =
  let (sg, r0) = sign_of s in
  (match r0 with
   | [] -> parse_dec_fixed sg r0
   | c0 :: l ->
     (match l with
      | [] -> parse_dec_fixed sg r0
      | c1 :: r ->
        if (&&) ((=) c0 '0') ((||) ((=) c1 'x') ((=) c1 'X'))
        then parse_hex sg r
        else parse_dec_fixed sg r0))

type goal = { g_pid : int; g_bhv : int; g_valid : bool }

(** val status_upstream : int -> goal list -> bool **)

let status_upstream pid gs =
  existsb (fun g -> (&&) (Nat.eqb g.g_pid pid) g.g_valid) gs

(** val covered : int -> int -> goal list -> bool **)

let covered pid b gs =
  existsb (fun g ->
    (&&) ((&&) (Nat.eqb g.g_pid pid) (Nat.eqb g.g_bhv b)) g.g_valid) gs

(** val status_fixed : int -> int list -> goal list -> bool **)

let status_fixed pid bhvs gs =
  match bhvs with
  | [] -> false
  | _ :: _ -> forallb (fun b -> covered pid b gs) bhvs

type json =
| JNull
| JBool of bool
| JNum of char list
| JStr of char list
| JArr of json list
| JObj of (char list * json) list

(** val is_ws : char -> bool **)

let is_ws c =
  (||)
    ((||)
      ((||) ((=) c ' ')
        ((=) c
          (ascii_of_nat (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
            (Stdlib.succ 0)))))))))))))
      ((=) c
        (ascii_of_nat (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
          (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ 0))))))))))))))))
    ((=) c
      (ascii_of_nat (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
        (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
        0)))))))))))

(** val is_digit : char -> bool **)

let is_digit c =
  let n0 = nat_of_ascii c in
  (&&)
    (Nat.leb (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ
      0)))))))))))))))))))))))))))))))))))))))))))))))) n0)
    (Nat.leb n0 (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
      0))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val is_nonzero_digit : char -> bool **)

let is_nonzero_digit c =
  let n0 = nat_of_ascii c in
  (&&)
    (Nat.leb (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
      0))))))))))))))))))))))))))))))))))))))))))))))))) n0)
    (Nat.leb n0 (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
      0))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val skip_ws : char list -> char list **)

let rec skip_ws l = match l with
| [] -> []
| c :: r -> if is_ws c then skip_ws r else l

(** val span_digits : char list -> char list * char list **)

let rec span_digits l = match l with
| [] -> ([], [])
| c :: r ->
  if is_digit c then let (a, b) = span_digits r in ((c :: a), b) else ([], l)

(** val unescape_char : char -> char option **)

let unescape_char c =
  (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
    (fun b b0 b1 b2 b3 b4 b5 b6 ->
    if b
    then if b0
         then if b1
              then if b2
                   then if b3
                        then None
                        else if b4
                             then if b5
                                  then None
                                  else if b6 then None else Some '/'
                             else None
                   else None
              else None
         else None
    else if b0
         then if b1
              then if b2
                   then if b3
                        then None
                        else if b4
                             then if b5
                                  then if b6
                                       then None
                                       else Some
                                              (ascii_of_nat (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ 0)))))))))))
                                  else None
                             else None
                   else if b3
                        then None
                        else if b4
                             then if b5
                                  then if b6
                                       then None
                                       else Some
                                              (ascii_of_nat (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ 0)))))))))))))
                                  else None
                             else None
              else if b2
                   then None
                   else if b3
                        then if b4
                             then if b5
                                  then if b6
                                       then None
                                       else Some
                                              (ascii_of_nat (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                0))))))))))))))
                                  else None
                             else None
                        else if b4
                             then if b5
                                  then if b6
                                       then None
                                       else Some
                                              (ascii_of_nat (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ 0)))))))))
                                  else if b6 then None else Some '"'
                             else None
         else if b1
              then if b2
                   then if b3
                        then if b4
                             then None
                             else if b5
                                  then if b6 then None else Some '\\'
                                  else None
                        else None
                   else if b3
                        then if b4
                             then if b5
                                  then if b6
                                       then None
                                       else Some
                                              (ascii_of_nat (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                (Stdlib.succ (Stdlib.succ
                                                0))))))))))
                                  else None
                             else None
                        else None
              else None)
    c

(** val pstr : char list -> char list -> (char list * char list) option **)

let rec pstr l acc =
  match l with
  | [] -> None
  | c :: r ->
    if (=) c '"'
    then Some ((rev0 acc), r)
    else if (=) c '\\'
         then (match r with
               | [] -> None
               | e :: r' ->
                 (match unescape_char e with
                  | Some u -> pstr r' (u :: acc)
                  | None -> None))
         else if Nat.ltb (nat_of_ascii c) (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                   (Stdlib.succ (Stdlib.succ 0))))))))))))))))))))))))))))))))
              then None
              else pstr r (c :: acc)

(** val pnum_exp : char list -> (char list * char list) option **)

let pnum_exp l = match l with
| [] -> Some ([], [])
| ec :: r ->
  if (||) ((=) ec 'e') ((=) ec 'E')
  then (match r with
        | [] ->
          let sg = [] in
          let r1 = [] in
          let (ed, r2) = span_digits r1 in
          (match ed with
           | [] -> None
           | _ :: _ -> Some ((ec :: (app sg ed)), r2))
        | sc :: r' ->
          if (||) ((=) sc '+') ((=) sc '-')
          then let sg = sc :: [] in
               let (ed, r2) = span_digits r' in
               (match ed with
                | [] -> None
                | _ :: _ -> Some ((ec :: (app sg ed)), r2))
          else let sg = [] in
               let (ed, r2) = span_digits r in
               (match ed with
                | [] -> None
                | _ :: _ -> Some ((ec :: (app sg ed)), r2)))
  else Some ([], l)

(** val pnum_frac : char list -> (char list * char list) option **)

let pnum_frac l = match l with
| [] -> Some ([], l)
| a :: r ->
  (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
    (fun b b0 b1 b2 b3 b4 b5 b6 ->
    if b
    then Some ([], l)
    else if b0
         then if b1
              then if b2
                   then if b3
                        then Some ([], l)
                        else if b4
                             then if b5
                                  then Some ([], l)
                                  else if b6
                                       then Some ([], l)
                                       else let (fd, r1) = span_digits r in
                                            (match fd with
                                             | [] -> None
                                             | _ :: _ ->
                                               Some (('.' :: fd), r1))
                             else Some ([], l)
                   else Some ([], l)
              else Some ([], l)
         else Some ([], l))
    a

(** val pnum_int : char list -> (char list * char list) option **)

let pnum_int = function
| [] -> None
| c :: r1 ->
  if (=) c '0'
  then Some (('0' :: []), r1)
  else if is_nonzero_digit c
       then let (ds, r2) = span_digits r1 in Some ((c :: ds), r2)
       else None

(** val pnum : char list -> (char list * char list) option **)

let pnum l = match l with
| [] ->
  let sg = [] in
  let r0 = [] in
  (match pnum_int r0 with
   | Some p ->
     let (idigs, r1) = p in
     (match pnum_frac r1 with
      | Some p0 ->
        let (fdigs, r2) = p0 in
        (match pnum_exp r2 with
         | Some p1 ->
           let (edigs, r3) = p1 in
           Some ((app sg (app idigs (app fdigs edigs))), r3)
         | None -> None)
      | None -> None)
   | None -> None)
| c :: r ->
  if (=) c '-'
  then let sg = '-' :: [] in
       (match pnum_int r with
        | Some p ->
          let (idigs, r1) = p in
          (match pnum_frac r1 with
           | Some p0 ->
             let (fdigs, r2) = p0 in
             (match pnum_exp r2 with
              | Some p1 ->
                let (edigs, r3) = p1 in
                Some ((app sg (app idigs (app fdigs edigs))), r3)
              | None -> None)
           | None -> None)
        | None -> None)
  else let sg = [] in
       (match pnum_int l with
        | Some p ->
          let (idigs, r1) = p in
          (match pnum_frac r1 with
           | Some p0 ->
             let (fdigs, r2) = p0 in
             (match pnum_exp r2 with
              | Some p1 ->
                let (edigs, r3) = p1 in
                Some ((app sg (app idigs (app fdigs edigs))), r3)
              | None -> None)
           | None -> None)
        | None -> None)

(** val pv : int -> char list -> (json * char list) option **)

let rec pv n0 l =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> None)
    (fun m ->
    match skip_ws l with
    | [] -> None
    | c :: r ->
      (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
        (fun b b0 b1 b2 b3 b4 b5 b6 ->
        if b
        then if b0
             then if b1
                  then if is_digit c
                       then (match pnum (c :: r) with
                             | Some p ->
                               let (ds, r') = p in Some ((JNum ds), r')
                             | None -> None)
                       else None
                  else if b2
                       then if b3
                            then if b4
                                 then if b5
                                      then if b6
                                           then if is_digit c
                                                then (match pnum (c :: r) with
                                                      | Some p ->
                                                        let (ds, r') = p in
                                                        Some ((JNum ds), r')
                                                      | None -> None)
                                                else None
                                           else (match skip_ws r with
                                                 | [] -> pmembers m r []
                                                 | a :: r' ->
                                                   (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                     (fun b7 b8 b9 b10 b11 b12 b13 b14 ->
                                                     if b7
                                                     then if b8
                                                          then pmembers m r []
                                                          else if b9
                                                               then if b10
                                                                    then 
                                                                    if b11
                                                                    then 
                                                                    if b12
                                                                    then 
                                                                    if b13
                                                                    then 
                                                                    if b14
                                                                    then 
                                                                    pmembers m
                                                                    r []
                                                                    else 
                                                                    Some
                                                                    ((JObj
                                                                    []), r')
                                                                    else 
                                                                    pmembers m
                                                                    r []
                                                                    else 
                                                                    pmembers m
                                                                    r []
                                                                    else 
                                                                    pmembers m
                                                                    r []
                                                                    else 
                                                                    pmembers m
                                                                    r []
                                                               else pmembers m
                                                                    r []
                                                     else pmembers m r [])
                                                     a)
                                      else if is_digit c
                                           then (match pnum (c :: r) with
                                                 | Some p ->
                                                   let (ds, r') = p in
                                                   Some ((JNum ds), r')
                                                 | None -> None)
                                           else None
                                 else if b5
                                      then if b6
                                           then if is_digit c
                                                then (match pnum (c :: r) with
                                                      | Some p ->
                                                        let (ds, r') = p in
                                                        Some ((JNum ds), r')
                                                      | None -> None)
                                                else None
                                           else (match skip_ws r with
                                                 | [] -> pelems m r []
                                                 | a :: r' ->
                                                   (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                     (fun b7 b8 b9 b10 b11 b12 b13 b14 ->
                                                     if b7
                                                     then if b8
                                                          then pelems m r []
                                                          else if b9
                                                               then if b10
                                                                    then 
                                                                    if b11
                                                                    then 
                                                                    if b12
                                                                    then 
                                                                    pelems m r
                                                                    []
                                                                    else 
                                                                    if b13
                                                                    then 
                                                                    if b14
                                                                    then 
                                                                    pelems m r
                                                                    []
                                                                    else 
                                                                    Some
                                                                    ((JArr
                                                                    []), r')
                                                                    else 
                                                                    pelems m r
                                                                    []
                                                                    else 
                                                                    pelems m r
                                                                    []
                                                                    else 
                                                                    pelems m r
                                                                    []
                                                               else pelems m r
                                                                    []
                                                     else pelems m r [])
                                                     a)
                                      else if is_digit c
                                           then (match pnum (c :: r) with
                                                 | Some p ->
                                                   let (ds, r') = p in
                                                   Some ((JNum ds), r')
                                                 | None -> None)
                                           else None
                            else if is_digit c
                                 then (match pnum (c :: r) with
                                       | Some p ->
                                         let (ds, r') = p in
                                         Some ((JNum ds), r')
                                       | None -> None)
                                 else None
                       else if is_digit c
                            then (match pnum (c :: r) with
                                  | Some p ->
                                    let (ds, r') = p in Some ((JNum ds), r')
                                  | None -> None)
                            else None
             else if b1
                  then if b2
                       then if b3
                            then if is_digit c
                                 then (match pnum (c :: r) with
                                       | Some p ->
                                         let (ds, r') = p in
                                         Some ((JNum ds), r')
                                       | None -> None)
                                 else None
                            else if b4
                                 then if b5
                                      then if is_digit c
                                           then (match pnum (c :: r) with
                                                 | Some p ->
                                                   let (ds, r') = p in
                                                   Some ((JNum ds), r')
                                                 | None -> None)
                                           else None
                                      else if b6
                                           then if is_digit c
                                                then (match pnum (c :: r) with
                                                      | Some p ->
                                                        let (ds, r') = p in
                                                        Some ((JNum ds), r')
                                                      | None -> None)
                                                else None
                                           else (match pnum ('-' :: r) with
                                                 | Some p ->
                                                   let (ds, r') = p in
                                                   Some ((JNum ds), r')
                                                 | None -> None)
                                 else if is_digit c
                                      then (match pnum (c :: r) with
                                            | Some p ->
                                              let (ds, r') = p in
                                              Some ((JNum ds), r')
                                            | None -> None)
                                      else None
                       else if is_digit c
                            then (match pnum (c :: r) with
                                  | Some p ->
                                    let (ds, r') = p in Some ((JNum ds), r')
                                  | None -> None)
                            else None
                  else if is_digit c
                       then (match pnum (c :: r) with
                             | Some p ->
                               let (ds, r') = p in Some ((JNum ds), r')
                             | None -> None)
                       else None
        else if b0
             then if b1
                  then if b2
                       then if b3
                            then if is_digit c
                                 then (match pnum (c :: r) with
                                       | Some p ->
                                         let (ds, r') = p in
                                         Some ((JNum ds), r')
                                       | None -> None)
                                 else None
                            else if b4
                                 then if b5
                                      then if b6
                                           then if is_digit c
                                                then (match pnum (c :: r) with
                                                      | Some p ->
                                                        let (ds, r') = p in
                                                        Some ((JNum ds), r')
                                                      | None -> None)
                                                else None
                                           else (match r with
                                                 | [] ->
                                                   if is_digit c
                                                   then (match pnum (c :: r) with
                                                         | Some p ->
                                                           let (ds, r') = p in
                                                           Some ((JNum ds),
                                                           r')
                                                         | None -> None)
                                                   else None
                                                 | a :: l0 ->
                                                   (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                     (fun b7 b8 b9 b10 b11 b12 b13 b14 ->
                                                     if b7
                                                     then if b8
                                                          then if is_digit c
                                                               then (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                               else None
                                                          else if b9
                                                               then if b10
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b11
                                                                    then 
                                                                    if b12
                                                                    then 
                                                                    if b13
                                                                    then 
                                                                    if b14
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    (match l0 with
                                                                    | [] ->
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    | a0 :: l1 ->
                                                                    (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                                    (fun b15 b16 b17 b18 b19 b20 b21 b22 ->
                                                                    if b15
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b16
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b17
                                                                    then 
                                                                    if b18
                                                                    then 
                                                                    if b19
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b20
                                                                    then 
                                                                    if b21
                                                                    then 
                                                                    if b22
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    (match l1 with
                                                                    | [] ->
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    | a1 :: r0 ->
                                                                    (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                                    (fun b23 b24 b25 b26 b27 b28 b29 b30 ->
                                                                    if b23
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b24
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b25
                                                                    then 
                                                                    if b26
                                                                    then 
                                                                    if b27
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b28
                                                                    then 
                                                                    if b29
                                                                    then 
                                                                    if b30
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    Some
                                                                    (JNull,
                                                                    r0)
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None)
                                                                    a1)
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None)
                                                                    a0)
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                               else if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                     else if is_digit c
                                                          then (match 
                                                                pnum (c :: r) with
                                                                | Some p ->
                                                                  let (
                                                                    ds, r') =
                                                                    p
                                                                  in
                                                                  Some ((JNum
                                                                  ds), r')
                                                                | None -> None)
                                                          else None)
                                                     a)
                                      else if is_digit c
                                           then (match pnum (c :: r) with
                                                 | Some p ->
                                                   let (ds, r') = p in
                                                   Some ((JNum ds), r')
                                                 | None -> None)
                                           else None
                                 else if is_digit c
                                      then (match pnum (c :: r) with
                                            | Some p ->
                                              let (ds, r') = p in
                                              Some ((JNum ds), r')
                                            | None -> None)
                                      else None
                       else if b3
                            then if is_digit c
                                 then (match pnum (c :: r) with
                                       | Some p ->
                                         let (ds, r') = p in
                                         Some ((JNum ds), r')
                                       | None -> None)
                                 else None
                            else if b4
                                 then if b5
                                      then if b6
                                           then if is_digit c
                                                then (match pnum (c :: r) with
                                                      | Some p ->
                                                        let (ds, r') = p in
                                                        Some ((JNum ds), r')
                                                      | None -> None)
                                                else None
                                           else (match r with
                                                 | [] ->
                                                   if is_digit c
                                                   then (match pnum (c :: r) with
                                                         | Some p ->
                                                           let (ds, r') = p in
                                                           Some ((JNum ds),
                                                           r')
                                                         | None -> None)
                                                   else None
                                                 | a :: l0 ->
                                                   (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                     (fun b7 b8 b9 b10 b11 b12 b13 b14 ->
                                                     if b7
                                                     then if b8
                                                          then if is_digit c
                                                               then (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                               else None
                                                          else if b9
                                                               then if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                               else if b10
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b11
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b12
                                                                    then 
                                                                    if b13
                                                                    then 
                                                                    if b14
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    (match l0 with
                                                                    | [] ->
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    | a0 :: l1 ->
                                                                    (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                                    (fun b15 b16 b17 b18 b19 b20 b21 b22 ->
                                                                    if b15
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b16
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b17
                                                                    then 
                                                                    if b18
                                                                    then 
                                                                    if b19
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b20
                                                                    then 
                                                                    if b21
                                                                    then 
                                                                    if b22
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    (match l1 with
                                                                    | [] ->
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    | a1 :: l2 ->
                                                                    (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                                    (fun b23 b24 b25 b26 b27 b28 b29 b30 ->
                                                                    if b23
                                                                    then 
                                                                    if b24
                                                                    then 
                                                                    if b25
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b26
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b27
                                                                    then 
                                                                    if b28
                                                                    then 
                                                                    if b29
                                                                    then 
                                                                    if b30
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    (match l2 with
                                                                    | [] ->
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    | a2 :: r0 ->
                                                                    (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                                    (fun b31 b32 b33 b34 b35 b36 b37 b38 ->
                                                                    if b31
                                                                    then 
                                                                    if b32
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b33
                                                                    then 
                                                                    if b34
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b35
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b36
                                                                    then 
                                                                    if b37
                                                                    then 
                                                                    if b38
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    Some
                                                                    ((JBool
                                                                    false),
                                                                    r0)
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None)
                                                                    a2)
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None)
                                                                    a1)
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None)
                                                                    a0)
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                     else if is_digit c
                                                          then (match 
                                                                pnum (c :: r) with
                                                                | Some p ->
                                                                  let (
                                                                    ds, r') =
                                                                    p
                                                                  in
                                                                  Some ((JNum
                                                                  ds), r')
                                                                | None -> None)
                                                          else None)
                                                     a)
                                      else if is_digit c
                                           then (match pnum (c :: r) with
                                                 | Some p ->
                                                   let (ds, r') = p in
                                                   Some ((JNum ds), r')
                                                 | None -> None)
                                           else None
                                 else if is_digit c
                                      then (match pnum (c :: r) with
                                            | Some p ->
                                              let (ds, r') = p in
                                              Some ((JNum ds), r')
                                            | None -> None)
                                      else None
                  else if b2
                       then if is_digit c
                            then (match pnum (c :: r) with
                                  | Some p ->
                                    let (ds, r') = p in Some ((JNum ds), r')
                                  | None -> None)
                            else None
                       else if b3
                            then if is_digit c
                                 then (match pnum (c :: r) with
                                       | Some p ->
                                         let (ds, r') = p in
                                         Some ((JNum ds), r')
                                       | None -> None)
                                 else None
                            else if b4
                                 then if b5
                                      then if is_digit c
                                           then (match pnum (c :: r) with
                                                 | Some p ->
                                                   let (ds, r') = p in
                                                   Some ((JNum ds), r')
                                                 | None -> None)
                                           else None
                                      else if b6
                                           then if is_digit c
                                                then (match pnum (c :: r) with
                                                      | Some p ->
                                                        let (ds, r') = p in
                                                        Some ((JNum ds), r')
                                                      | None -> None)
                                                else None
                                           else (match pstr r [] with
                                                 | Some p ->
                                                   let (s, r') = p in
                                                   Some ((JStr s), r')
                                                 | None -> None)
                                 else if is_digit c
                                      then (match pnum (c :: r) with
                                            | Some p ->
                                              let (ds, r') = p in
                                              Some ((JNum ds), r')
                                            | None -> None)
                                      else None
             else if b1
                  then if b2
                       then if is_digit c
                            then (match pnum (c :: r) with
                                  | Some p ->
                                    let (ds, r') = p in Some ((JNum ds), r')
                                  | None -> None)
                            else None
                       else if b3
                            then if b4
                                 then if b5
                                      then if b6
                                           then if is_digit c
                                                then (match pnum (c :: r) with
                                                      | Some p ->
                                                        let (ds, r') = p in
                                                        Some ((JNum ds), r')
                                                      | None -> None)
                                                else None
                                           else (match r with
                                                 | [] ->
                                                   if is_digit c
                                                   then (match pnum (c :: r) with
                                                         | Some p ->
                                                           let (ds, r') = p in
                                                           Some ((JNum ds),
                                                           r')
                                                         | None -> None)
                                                   else None
                                                 | a :: l0 ->
                                                   (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                     (fun b7 b8 b9 b10 b11 b12 b13 b14 ->
                                                     if b7
                                                     then if is_digit c
                                                          then (match 
                                                                pnum (c :: r) with
                                                                | Some p ->
                                                                  let (
                                                                    ds, r') =
                                                                    p
                                                                  in
                                                                  Some ((JNum
                                                                  ds), r')
                                                                | None -> None)
                                                          else None
                                                     else if b8
                                                          then if b9
                                                               then if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                               else if b10
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b11
                                                                    then 
                                                                    if b12
                                                                    then 
                                                                    if b13
                                                                    then 
                                                                    if b14
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    (match l0 with
                                                                    | [] ->
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    | a0 :: l1 ->
                                                                    (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                                    (fun b15 b16 b17 b18 b19 b20 b21 b22 ->
                                                                    if b15
                                                                    then 
                                                                    if b16
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b17
                                                                    then 
                                                                    if b18
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b19
                                                                    then 
                                                                    if b20
                                                                    then 
                                                                    if b21
                                                                    then 
                                                                    if b22
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    (match l1 with
                                                                    | [] ->
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    | a1 :: r0 ->
                                                                    (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                                    (fun b23 b24 b25 b26 b27 b28 b29 b30 ->
                                                                    if b23
                                                                    then 
                                                                    if b24
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b25
                                                                    then 
                                                                    if b26
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b27
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if b28
                                                                    then 
                                                                    if b29
                                                                    then 
                                                                    if b30
                                                                    then 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    Some
                                                                    ((JBool
                                                                    true), r0)
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None)
                                                                    a1)
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None)
                                                                    a0)
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else 
                                                                    if 
                                                                    is_digit c
                                                                    then 
                                                                    (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                          else if is_digit c
                                                               then (match 
                                                                    pnum
                                                                    (c :: r) with
                                                                    | Some p ->
                                                                    let (
                                                                    ds, r') =
                                                                    p
                                                                    in
                                                                    Some
                                                                    ((JNum
                                                                    ds), r')
                                                                    | None ->
                                                                    None)
                                                               else None)
                                                     a)
                                      else if is_digit c
                                           then (match pnum (c :: r) with
                                                 | Some p ->
                                                   let (ds, r') = p in
                                                   Some ((JNum ds), r')
                                                 | None -> None)
                                           else None
                                 else if is_digit c
                                      then (match pnum (c :: r) with
                                            | Some p ->
                                              let (ds, r') = p in
                                              Some ((JNum ds), r')
                                            | None -> None)
                                      else None
                            else if is_digit c
                                 then (match pnum (c :: r) with
                                       | Some p ->
                                         let (ds, r') = p in
                                         Some ((JNum ds), r')
                                       | None -> None)
                                 else None
                  else if is_digit c
                       then (match pnum (c :: r) with
                             | Some p ->
                               let (ds, r') = p in Some ((JNum ds), r')
                             | None -> None)
                       else None)
        c)
    n0

(** val pmembers :
    int -> char list -> (char list * json) list -> (json * char list) option **)

and pmembers n0 l acc =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> None)
    (fun m ->
    match skip_ws l with
    | [] -> None
    | a :: r ->
      (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
        (fun b b0 b1 b2 b3 b4 b5 b6 ->
        if b
        then None
        else if b0
             then if b1
                  then None
                  else if b2
                       then None
                       else if b3
                            then None
                            else if b4
                                 then if b5
                                      then None
                                      else if b6
                                           then None
                                           else (match pstr r [] with
                                                 | Some p ->
                                                   let (k, r1) = p in
                                                   (match skip_ws r1 with
                                                    | [] -> None
                                                    | a0 :: r2 ->
                                                      (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                        (fun b7 b8 b9 b10 b11 b12 b13 b14 ->
                                                        if b7
                                                        then None
                                                        else if b8
                                                             then if b9
                                                                  then None
                                                                  else 
                                                                    if b10
                                                                    then 
                                                                    if b11
                                                                    then 
                                                                    if b12
                                                                    then 
                                                                    if b13
                                                                    then None
                                                                    else 
                                                                    if b14
                                                                    then None
                                                                    else 
                                                                    (match 
                                                                    pv m r2 with
                                                                    | Some p0 ->
                                                                    let (
                                                                    v, r3) =
                                                                    p0
                                                                    in
                                                                    (
                                                                    match 
                                                                    skip_ws r3 with
                                                                    | [] ->
                                                                    None
                                                                    | a1 :: r4 ->
                                                                    (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
                                                                    (fun b15 b16 b17 b18 b19 b20 b21 b22 ->
                                                                    if b15
                                                                    then 
                                                                    if b16
                                                                    then None
                                                                    else 
                                                                    if b17
                                                                    then 
                                                                    if b18
                                                                    then 
                                                                    if b19
                                                                    then 
                                                                    if b20
                                                                    then 
                                                                    if b21
                                                                    then 
                                                                    if b22
                                                                    then None
                                                                    else 
                                                                    Some
                                                                    ((JObj
                                                                    (rev0 ((k,
                                                                    v) :: acc))),
                                                                    r4)
                                                                    else None
                                                                    else None
                                                                    else None
                                                                    else None
                                                                    else None
                                                                    else 
                                                                    if b16
                                                                    then None
                                                                    else 
                                                                    if b17
                                                                    then 
                                                                    if b18
                                                                    then 
                                                                    if b19
                                                                    then None
                                                                    else 
                                                                    if b20
                                                                    then 
                                                                    if b21
                                                                    then None
                                                                    else 
                                                                    if b22
                                                                    then None
                                                                    else 
                                                                    pmembers m
                                                                    r4 ((k,
                                                                    v) :: acc)
                                                                    else None
                                                                    else None
                                                                    else None)
                                                                    a1)
                                                                    | None ->
                                                                    None)
                                                                    else None
                                                                    else None
                                                                    else None
                                                             else None)
                                                        a0)
                                                 | None -> None)
                                 else None
             else None)
        a)
    n0

(** val pelems :
    int -> char list -> json list -> (json * char list) option **)

and pelems n0 l acc =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> None)
    (fun m ->
    match pv m l with
    | Some p ->
      let (v, r1) = p in
      (match skip_ws r1 with
       | [] -> None
       | a :: r2 ->
         (* If this appears, you're using Ascii internals. Please don't *)
 (fun f c ->
  let n = Char.code c in
  let h i = (n land (1 lsl i)) <> 0 in
  f (h 0) (h 1) (h 2) (h 3) (h 4) (h 5) (h 6) (h 7))
           (fun b b0 b1 b2 b3 b4 b5 b6 ->
           if b
           then if b0
                then None
                else if b1
                     then if b2
                          then if b3
                               then if b4
                                    then None
                                    else if b5
                                         then if b6
                                              then None
                                              else Some ((JArr
                                                     (rev0 (v :: acc))), r2)
                                         else None
                               else None
                          else None
                     else None
           else if b0
                then None
                else if b1
                     then if b2
                          then if b3
                               then None
                               else if b4
                                    then if b5
                                         then None
                                         else if b6
                                              then None
                                              else pelems m r2 (v :: acc)
                                    else None
                          else None
                     else None)
           a)
    | None -> None)
    n0

(** val parse_json : char list -> json option **)

let parse_json txt =
  match pv
          ((fun a b -> Stdlib.max 0 a + Stdlib.max 0 b)
            ((fun a b -> Stdlib.max 0 a * Stdlib.max 0 b) (Stdlib.succ
              (Stdlib.succ 0)) (length txt))
            (Stdlib.succ (Stdlib.succ 0)))
          txt with
  | Some p ->
    let (j, r) = p in (match skip_ws r with
                       | [] -> Some j
                       | _ :: _ -> None)
  | None -> None

(** val decode : json -> json list option **)

let decode = function
| JArr l -> Some l
| _ -> None

type outcome =
| OCrash
| OScript of json list
| OFallback

(** val script_of : json -> outcome **)

let script_of j =
  match decode j with
  | Some s -> OScript s
  | None -> OFallback

(** val load_upstream : char list option -> outcome **)

let load_upstream = function
| Some txt ->
  (match parse_json txt with
   | Some j -> script_of j
   | None -> OCrash)
| None -> OFallback

(** val load_fixed : char list option -> outcome **)

let load_fixed = function
| Some txt ->
  (match parse_json txt with
   | Some j -> script_of j
   | None -> OFallback)
| None -> OFallback

type nkind =
| KPlain
| KLoop
| KAsmGoto of int list
| KReturn

type node = { nk : nkind; nsucc : int list }

type cfg = node list

(** val succ_fixed : cfg -> int -> int list **)

let succ_fixed g n0 =
  match nth_error g n0 with
  | Some nd -> app nd.nsucc (match nd.nk with
                             | KAsmGoto ts -> ts
                             | _ -> [])
  | None -> []

(** val succ_upstream : cfg -> int -> int list **)

let succ_upstream g n0 =
  match nth_error g n0 with
  | Some nd -> nd.nsucc
  | None -> []

(** val mem : int -> int list -> bool **)

let mem x l =
  existsb (Nat.eqb x) l

(** val add_new : int list -> int list -> int list **)

let rec add_new r = function
| [] -> r
| x :: r0 -> add_new (if mem x r then r else app r (x :: [])) r0

(** val cfg_step : (int -> int list) -> int list -> int list **)

let cfg_step succ0 r =
  add_new r (flat_map succ0 r)

(** val closure : (int -> int list) -> int -> int list -> int list option **)

let rec closure succ0 fuel r =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> None)
    (fun f ->
    let r' = cfg_step succ0 r in
    if Nat.eqb (length r') (length r) then Some r else closure succ0 f r')
    fuel

(** val reachable : (int -> int list) -> int -> int -> int -> bool **)

let reachable succ0 bound entry n0 =
  match closure succ0 (Stdlib.succ bound) (entry :: []) with
  | Some r -> mem n0 r
  | None -> true

(** val dead_fixed : cfg -> int -> int -> bool **)

let dead_fixed g entry n0 =
  negb (reachable (succ_fixed g) (length g) entry n0)

(** val dead_upstream : cfg -> int -> int -> bool **)

let dead_upstream g entry n0 =
  negb (reachable (succ_upstream g) (length g) entry n0)

(** val terminates_upstream : cfg -> bool **)

let terminates_upstream g =
  negb (existsb (fun nd -> match nd.nk with
                           | KLoop -> true
                           | _ -> false) g)

(** val frontier : (int -> int list) -> int -> int list -> int list **)

let rec frontier succ0 k f =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> f)
    (fun k' -> frontier succ0 k' (add_new [] (flat_map succ0 f)))
    k

(** val terminates_fixed : cfg -> int -> bool **)

let terminates_fixed g entry =
  match frontier (succ_fixed g) (Stdlib.succ (length g)) (entry :: []) with
  | [] -> true
  | _ :: _ -> false

type store = int -> Zarith_shim.z

(** val write : store -> int -> Zarith_shim.z -> store **)

let write s x v y =
  if Nat.eqb y x then v else s y

type ctor = (int * Zarith_shim.z) list

(** val run_ctor : store -> ctor -> store **)

let run_ctor s c =
  fold_left (fun s' w -> write s' (fst w) (snd w)) c s

(** val run_ctors : store -> ctor list -> store **)

let run_ctors s cs =
  fold_left run_ctor cs s

(** val written : ctor list -> int -> bool **)

let written cs x =
  existsb (fun c -> existsb (fun w -> Nat.eqb (fst w) x) c) cs

(** val init_hyp_upstream : int list -> ctor list -> int list **)

let init_hyp_upstream globals _ =
  globals

(** val init_hyp_fixed : int list -> ctor list -> int list **)

let init_hyp_fixed globals cs =
  filter (fun x -> negb (written cs x)) globals

type verdict =
| VValid
| VInvalid
| VUnknown
| VTimeout
| VStepout
| VFailed
| VNoResult

type centry = { c_verdict : verdict; c_time : Zarith_shim.z;
                c_steps : Zarith_shim.z }

type ckey = int * int

(** val key_eqb : ckey -> ckey -> bool **)

let key_eqb a b =
  (&&) (Nat.eqb (fst a) (fst b)) (Nat.eqb (snd a) (snd b))

(** val lookup0 : (ckey * centry) list -> ckey -> centry option **)

let lookup0 db k =
  match find (fun e -> key_eqb (fst e) k) db with
  | Some e -> Some (snd e)
  | None -> None

(** val promote : centry -> Zarith_shim.z -> Zarith_shim.z -> verdict **)

let promote e timeout steplimit =
  match e.c_verdict with
  | VValid ->
    if Zarith_shim.z_leb e.c_steps steplimit
    then if Zarith_shim.z_leb e.c_time timeout then e.c_verdict else VTimeout
    else VStepout
  | VUnknown ->
    if Zarith_shim.z_leb e.c_steps steplimit
    then if Zarith_shim.z_leb e.c_time timeout then e.c_verdict else VTimeout
    else VStepout
  | VTimeout ->
    if Zarith_shim.z_leb timeout e.c_time then VTimeout else VNoResult
  | VStepout ->
    if Zarith_shim.z_leb steplimit e.c_steps then VStepout else VNoResult
  | _ -> VNoResult

type cmode =
| MNoCache
| MUpdate
| MReplay
| MRebuild
| MOffline
| MCleanup

(** val get_result :
    cmode -> (ckey * centry) list -> ckey -> Zarith_shim.z -> Zarith_shim.z ->
    verdict -> verdict **)

let get_result m db k timeout steplimit run =
  match m with
  | MNoCache -> run
  | MRebuild -> run
  | MOffline ->
    (match lookup0 db k with
     | Some e -> e.c_verdict
     | None -> VNoResult)
  | _ ->
    (match lookup0 db k with
     | Some e ->
       (match promote e timeout steplimit with
        | VNoResult -> run
        | x -> x)
     | None -> run)

type heap = int -> Zarith_shim.z

(** val hwrite : heap -> int -> Zarith_shim.z -> heap **)

let hwrite h l v l' =
  if Nat.eqb l' l then v else h l'

(** val exec_writes : heap -> (int * Zarith_shim.z) list -> heap **)

let exec_writes h ws =
  fold_left (fun h' w -> hwrite h' (fst w) (snd w)) ws h

(** val assigns_ok : int list -> (int * Zarith_shim.z) list -> bool **)

let assigns_ok a ws =
  forallb (fun w -> existsb (Nat.eqb (fst w)) a) ws

type amodel = { am_vars : (int * Zarith_shim.z) list;
                am_funs : ((int * Zarith_shim.z) * Zarith_shim.z) list;
                am_preds : (int * Zarith_shim.z) list;
                am_arrays : ((int * Zarith_shim.z) * Zarith_shim.z) list }

(** val lookup_z : (int * Zarith_shim.z) list -> int -> Zarith_shim.z **)

let lookup_z l x =
  match find (fun e -> Nat.eqb (fst e) x) l with
  | Some e -> snd e
  | None -> Zarith_shim.z_zero

(** val lookup_z2 :
    ((int * Zarith_shim.z) * Zarith_shim.z) list -> int -> Zarith_shim.z ->
    Zarith_shim.z **)

let lookup_z2 l f z0 =
  match find (fun e ->
          (&&) (Nat.eqb (fst (fst e)) f) (Zarith_shim.z_eqb (snd (fst e)) z0))
          l with
  | Some e -> snd e
  | None -> Zarith_shim.z_zero

(** val model_of : amodel -> model **)

let model_of am =
  { mv = (lookup_z am.am_vars); mf = (lookup_z2 am.am_funs); mp = (fun p z0 ->
    existsb (fun e -> (&&) (Nat.eqb (fst e) p) (Zarith_shim.z_eqb (snd e) z0))
      am.am_preds);
    ma = (lookup_z2 am.am_arrays) }

(** val api_refutes : Zarith_shim.z list -> amodel -> sequent -> bool **)

let api_refutes dom am sq =
  refutes dom (model_of am) sq

(** val api_local_check :
    Zarith_shim.z list -> amodel -> sequent -> sequent list option -> bool **)

let api_local_check dom am sq = function
| Some subs ->
  implb (api_refutes dom am sq) (existsb (api_refutes dom am) subs)
| None -> true

(** val api_tac_rewrite : bool -> int -> sequent -> sequent list option **)

let api_tac_rewrite =
  tac_rewrite

(** val api_tac_rewrite_upstream :
    bool -> int -> sequent -> sequent list option **)

let api_tac_rewrite_upstream =
  tac_rewrite_upstream

(** val api_tac_absurd : int -> sequent -> sequent list option **)

let api_tac_absurd =
  tac_absurd

(** val api_tac_absurd_upstream : int -> sequent -> sequent list option **)

let api_tac_absurd_upstream =
  tac_absurd_upstream

(** val api_tac_contrapose : int -> sequent -> sequent list option **)

let api_tac_contrapose =
  tac_contrapose

(** val api_tac_contrapose_upstream :
    int -> sequent -> sequent list option **)

let api_tac_contrapose_upstream =
  tac_contrapose_upstream

(** val api_tac_split_forall_if : int -> sequent -> sequent list option **)

let api_tac_split_forall_if =
  tac_split_forall_if

(** val api_tac_split_forall_if_upstream :
    int -> sequent -> sequent list option **)

let api_tac_split_forall_if_upstream =
  tac_split_forall_if_upstream

(** val api_tac_bitwised : Zarith_shim.z -> sequent -> sequent list option **)

let api_tac_bitwised =
  tac_bitwised

(** val api_tac_bitwised_upstream :
    Zarith_shim.z -> sequent -> sequent list option **)

let api_tac_bitwised_upstream =
  tac_bitwised_upstream

(** val api_tac_shift : term -> sequent -> sequent list option **)

let api_tac_shift =
  tac_shift

(** val api_tac_modmask : term -> sequent -> sequent list option **)

let api_tac_modmask =
  tac_modmask

(** val api_tac_bittest :
    term -> Zarith_shim.z -> int -> sequent -> sequent list option **)

let api_tac_bittest =
  tac_bittest

(** val api_tac_array : int -> term -> sequent -> sequent list option **)

let api_tac_array =
  tac_array

(** val api_tac_cut : form -> int -> sequent -> sequent list option **)

let api_tac_cut =
  tac_cut

(** val api_tac_clear : int -> sequent -> sequent list option **)

let api_tac_clear =
  tac_clear

(** val api_tac_choice : bool -> sequent -> sequent list option **)

let api_tac_choice =
  tac_choice

(** val api_tac_split_branch : int -> sequent -> sequent list option **)

let api_tac_split_branch =
  tac_split_branch

(** val api_tac_absurd_goal : sequent -> sequent list option **)

let api_tac_absurd_goal =
  tac_absurd_goal

(** val db_of : (string * int) list -> lsym list **)

let db_of db =
  map (fun e -> { lname = (fst e); luid = (snd e) }) db

(** val api_defs : lsym -> Zarith_shim.z -> Zarith_shim.z **)

let api_defs l x =
  Zarith_shim.z_add
    (Zarith_shim.z_mul
      ((fun n -> let rec go k = if k <= 0 then Zarith_shim.z_zero else if k = 1 then Zarith_shim.z_one else if k land 1 = 0 then Zarith_shim.z_double (go (k lsr 1)) else Zarith_shim.z_succ_double (go (k lsr 1)) in go n)
        l.luid)
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 Zarith_shim.z_one))))))))))
    x

(** val api_why3_name : (string * int) list -> string -> int -> string **)

let api_why3_name db name uid =
  print_fixed (logic_wid (db_of db) { lname = name; luid = uid })

(** val api_why3_name_upstream :
    (string * int) list -> string -> int -> string **)

let api_why3_name_upstream db name uid =
  print_upstream (logic_wid (db_of db) { lname = name; luid = uid })

(** val api_export_call :
    (string * int) list -> string -> int -> Zarith_shim.z -> Zarith_shim.z
    option **)

let api_export_call db name uid x =
  export_call print_fixed (db_of db) api_defs { lname = name; luid = uid } x

(** val api_export_call_upstream :
    (string * int) list -> string -> int -> Zarith_shim.z -> Zarith_shim.z
    option **)

let api_export_call_upstream db name uid x =
  export_call print_upstream (db_of db) api_defs { lname = name; luid = uid }
    x

(** val ths_of : (string * string list) list -> theory list **)

let ths_of ths =
  map (fun e -> { th_name = (fst e); th_props = (snd e) }) ths

(** val api_import : (string * string list) list -> bool **)

let api_import ths =
  match import_fixed [] (ths_of ths) with
  | Some _ -> true
  | None -> false

(** val api_import_upstream : (string * string list) list -> bool **)

let api_import_upstream ths =
  match import_upstream [] (ths_of ths) with
  | Some _ -> true
  | None -> false

(** val api_export_triggers :
    string list -> int list -> trigger list -> wterm list option **)

let api_export_triggers user bound ts =
  export_triggers_fixed (std_lib user) bound ts

(** val api_export_triggers_upstream :
    string list -> int list -> trigger list -> wterm list option **)

let api_export_triggers_upstream user bound ts =
  export_triggers_upstream (std_lib user) bound ts

(** val qpair : q -> Zarith_shim.z * Zarith_shim.z **)

let qpair q0 =
  (q0.qnum, q0.qden)

(** val api_parse_literal :
    string -> (Zarith_shim.z * Zarith_shim.z) option **)

let api_parse_literal s =
  option_map qpair
    (parse_fixed ((fun s -> List.init (String.length s) (fun i -> s.[i])) s))

(** val api_parse_literal_upstream :
    string -> (Zarith_shim.z * Zarith_shim.z) option **)

let api_parse_literal_upstream s =
  option_map qpair
    (parse_upstream
      ((fun s -> List.init (String.length s) (fun i -> s.[i])) s))

(** val goals_of : ((int * int) * bool) list -> goal list **)

let goals_of gs =
  map (fun e -> { g_pid = (fst (fst e)); g_bhv = (snd (fst e)); g_valid =
    (snd e) }) gs

(** val api_status : int -> int list -> ((int * int) * bool) list -> bool **)

let api_status pid bhvs gs =
  status_fixed pid bhvs (goals_of gs)

(** val api_status_upstream :
    int -> int list -> ((int * int) * bool) list -> bool **)

let api_status_upstream pid _ gs =
  status_upstream pid (goals_of gs)

(** val outcome_code : outcome -> int **)

let outcome_code = function
| OCrash -> 0
| OScript _ -> Stdlib.succ 0
| OFallback -> Stdlib.succ (Stdlib.succ 0)

(** val api_load_script : string option -> int **)

let api_load_script file =
  outcome_code
    (load_fixed
      (option_map (fun s -> List.init (String.length s) (fun i -> s.[i]))
        file))

(** val api_load_script_upstream : string option -> int **)

let api_load_script_upstream file =
  outcome_code
    (load_upstream
      (option_map (fun s -> List.init (String.length s) (fun i -> s.[i]))
        file))

(** val api_parse_json : string -> bool **)

let api_parse_json s =
  match parse_json ((fun s -> List.init (String.length s) (fun i -> s.[i])) s) with
  | Some _ -> true
  | None -> false

(** val cfg_of : (nkind * int list) list -> cfg **)

let cfg_of g =
  map (fun e -> { nk = (fst e); nsucc = (snd e) }) g

(** val api_dead : (nkind * int list) list -> int -> int -> bool **)

let api_dead g entry n0 =
  dead_fixed (cfg_of g) entry n0

(** val api_dead_upstream : (nkind * int list) list -> int -> int -> bool **)

let api_dead_upstream g entry n0 =
  dead_upstream (cfg_of g) entry n0

(** val api_terminates : (nkind * int list) list -> int -> bool **)

let api_terminates g entry =
  terminates_fixed (cfg_of g) entry

(** val api_terminates_upstream : (nkind * int list) list -> int -> bool **)

let api_terminates_upstream g _ =
  terminates_upstream (cfg_of g)

(** val api_init_hyp :
    int list -> (int * Zarith_shim.z) list list -> int list **)

let api_init_hyp =
  init_hyp_fixed

(** val api_init_hyp_upstream :
    int list -> (int * Zarith_shim.z) list list -> int list **)

let api_init_hyp_upstream =
  init_hyp_upstream

(** val api_run_ctors :
    (int * Zarith_shim.z) list -> (int * Zarith_shim.z) list list -> int ->
    Zarith_shim.z **)

let api_run_ctors init cs x =
  run_ctors (lookup_z init) cs x

(** val cmode_of : int -> cmode **)

let cmode_of n0 =
  (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
    (fun _ -> MNoCache)
    (fun n1 ->
    (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
      (fun _ -> MUpdate)
      (fun n2 ->
      (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
        (fun _ -> MReplay)
        (fun n3 ->
        (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
          (fun _ -> MRebuild)
          (fun n4 ->
          (fun fO fS n -> if n <= 0 then fO () else fS (n - 1))
            (fun _ -> MOffline)
            (fun _ -> MCleanup)
            n4)
          n3)
        n2)
      n1)
    n0

(** val api_cache_get :
    int -> (ckey * centry) list -> int -> int -> Zarith_shim.z ->
    Zarith_shim.z -> verdict -> verdict **)

let api_cache_get mode db prover task timeout steplimit run =
  get_result (cmode_of mode) db (prover, task) timeout steplimit run

(** val api_assigns_ok : int list -> (int * Zarith_shim.z) list -> bool **)

let api_assigns_ok =
  assigns_ok

(** val api_exec_writes :
    (int * Zarith_shim.z) list -> (int * Zarith_shim.z) list -> int ->
    Zarith_shim.z **)

let api_exec_writes h0 ws l =
  exec_writes (lookup_z h0) ws l
