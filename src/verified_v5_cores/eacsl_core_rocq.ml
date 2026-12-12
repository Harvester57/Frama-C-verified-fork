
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
    iter_op (+) x (Stdlib.succ 0)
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

(** val last : 'a1 list -> 'a1 -> 'a1 **)

let rec last l d =
  match l with
  | [] -> d
  | a :: l' -> (match l' with
                | [] -> a
                | _ :: _ -> last l' d)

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

type cty =
| CInt of Zarith_shim.z * bool
| Gmpz
| CFloat of bool
| RealQ
| NanTy

(** val cint_min : Zarith_shim.z -> bool -> Zarith_shim.z **)

let cint_min bits = function
| true ->
  Zarith_shim.z_opp
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one))
| false -> Zarith_shim.z_zero

(** val cint_max : Zarith_shim.z -> bool -> Zarith_shim.z **)

let cint_max bits = function
| true ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
      (Zarith_shim.z_sub bits Zarith_shim.z_one))
    Zarith_shim.z_one
| false ->
  Zarith_shim.z_sub
    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits)
    Zarith_shim.z_one

(** val in_cint : Zarith_shim.z -> bool -> Zarith_shim.z -> bool **)

let in_cint bits signed v =
  (&&) (Zarith_shim.z_leb (cint_min bits signed) v)
    (Zarith_shim.z_leb v (cint_max bits signed))

(** val wrap : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z **)

let wrap bits signed v =
  if signed
  then Zarith_shim.z_sub
         (Zarith_shim.z_fmod
           (Zarith_shim.z_add v
             (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
               (Zarith_shim.z_sub bits Zarith_shim.z_one)))
           (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits))
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub bits Zarith_shim.z_one))
  else Zarith_shim.z_fmod v
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) bits)

(** val c_int : cty **)

let c_int =
  CInt ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))), true)

(** val c_long : cty **)

let c_long =
  CInt ((Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))), true)

type binop =
| OAdd
| OSub
| OMul
| ODiv
| OMod
| OShl
| OShr
| OAnd
| OOr
| OXor

type rel =
| RLt
| RLe
| RGt
| RGe
| REq
| RNe

type term =
| TInt of Zarith_shim.z
| TVar of int
| TBound of int
| TNeg of term
| TBin of binop * term * term
| TDeref of int * Zarith_shim.z
| TIf of pred * term * term
| TLet of term * term
and pred =
| PTrue
| PFalse
| PRel of rel * term * term
| PNot of pred
| PAnd of pred * pred
| POr of pred * pred
| PImpl of pred * pred
| PForall of term * term * pred
| PExists of term * term * pred
| PValid of int * Zarith_shim.z * term * term
| PValidRead of int * Zarith_shim.z * term * term
| PInitialized of int * Zarith_shim.z * term * term
| PSeparated of int * Zarith_shim.z * int * Zarith_shim.z

type block = { b_base : Zarith_shim.z; b_size : Zarith_shim.z; b_alive : 
               bool; b_readonly : bool; b_heap : bool;
               b_init : (Zarith_shim.z -> bool) }

type mem = block list

(** val in_block : block -> Zarith_shim.z -> bool **)

let in_block b a =
  (&&) (Zarith_shim.z_leb b.b_base a)
    (Zarith_shim.z_ltb a (Zarith_shim.z_add b.b_base b.b_size))

(** val find_block : mem -> Zarith_shim.z -> block option **)

let rec find_block m a =
  match m with
  | [] -> None
  | b :: m' ->
    if (&&) b.b_alive (in_block b a) then Some b else find_block m' a

(** val range_in_block :
    mem -> Zarith_shim.z -> Zarith_shim.z -> block option **)

let range_in_block m a n0 =
  match find_block m a with
  | Some b ->
    if Zarith_shim.z_leb (Zarith_shim.z_add a n0)
         (Zarith_shim.z_add b.b_base b.b_size)
    then Some b
    else None
  | None -> None

(** val all_init_from :
    (Zarith_shim.z -> bool) -> Zarith_shim.z -> int -> bool **)

let rec all_init_from f off k =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> true)
    (fun k' ->
    (&&) (f off)
      (all_init_from f (Zarith_shim.z_add off Zarith_shim.z_one) k'))
    k

(** val sem_valid : mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let sem_valid m a n0 =
  (||) (Zarith_shim.z_leb n0 Zarith_shim.z_zero)
    (match range_in_block m a n0 with
     | Some b -> negb b.b_readonly
     | None -> false)

(** val sem_valid_read : mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let sem_valid_read m a n0 =
  (||) (Zarith_shim.z_leb n0 Zarith_shim.z_zero)
    (match range_in_block m a n0 with
     | Some _ -> true
     | None -> false)

(** val sem_initialized : mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let sem_initialized m a n0 =
  (||) (Zarith_shim.z_leb n0 Zarith_shim.z_zero)
    (match range_in_block m a n0 with
     | Some b ->
       all_init_from b.b_init (Zarith_shim.z_sub a b.b_base) (Coq_Z.to_nat n0)
     | None -> false)

(** val sem_separated :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let sem_separated a1 n1 a2 n2 =
  (||)
    ((||)
      ((||) (Zarith_shim.z_leb n1 Zarith_shim.z_zero)
        (Zarith_shim.z_leb n2 Zarith_shim.z_zero))
      (Zarith_shim.z_leb (Zarith_shim.z_add a1 n1) a2))
    (Zarith_shim.z_leb (Zarith_shim.z_add a2 n2) a1)

type state = { st_var : (int -> Zarith_shim.z);
               st_ptr : (int -> Zarith_shim.z);
               st_load : (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z);
               st_mem : mem }

(** val eval_binop :
    binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let eval_binop op a b =
  match op with
  | OAdd -> Some (Zarith_shim.z_add a b)
  | OSub -> Some (Zarith_shim.z_sub a b)
  | OMul -> Some (Zarith_shim.z_mul a b)
  | ODiv ->
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_quot a b)
  | OMod ->
    if Zarith_shim.z_eqb b Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_rem a b)
  | OShl ->
    if Zarith_shim.z_ltb b Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_shiftl a b)
  | OShr ->
    if Zarith_shim.z_ltb b Zarith_shim.z_zero
    then None
    else Some (Zarith_shim.z_shiftr a b)
  | OAnd -> Some (Zarith_shim.z_land a b)
  | OOr -> Some (Zarith_shim.z_lor a b)
  | OXor -> Some (Zarith_shim.z_lxor a b)

(** val eval_rel : rel -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let eval_rel r a b =
  match r with
  | RLt -> Zarith_shim.z_ltb a b
  | RLe -> Zarith_shim.z_leb a b
  | RGt -> Zarith_shim.z_ltb b a
  | RGe -> Zarith_shim.z_leb b a
  | REq -> Zarith_shim.z_eqb a b
  | RNe -> negb (Zarith_shim.z_eqb a b)

(** val bind_opt : 'a1 option -> ('a1 -> 'a2 option) -> 'a2 option **)

let bind_opt o f =
  match o with
  | Some a -> f a
  | None -> None

(** val q_count : Zarith_shim.z -> Zarith_shim.z -> int **)

let q_count lo hi =
  Coq_Z.to_nat (Zarith_shim.z_add (Zarith_shim.z_sub hi lo) Zarith_shim.z_one)

(** val eval_term :
    state -> Zarith_shim.z list -> term -> Zarith_shim.z option **)

let rec eval_term s env = function
| TInt z0 -> Some z0
| TVar x -> Some (s.st_var x)
| TBound i -> nth_error env i
| TNeg t1 ->
  bind_opt (eval_term s env t1) (fun v -> Some (Zarith_shim.z_opp v))
| TBin (op, t1, t2) ->
  bind_opt (eval_term s env t1) (fun a ->
    bind_opt (eval_term s env t2) (fun b -> eval_binop op a b))
| TDeref (x, esz) ->
  if (&&) (sem_valid_read s.st_mem (s.st_ptr x) esz)
       (Zarith_shim.z_ltb Zarith_shim.z_zero esz)
  then Some (s.st_load (s.st_ptr x) esz)
  else None
| TIf (c, t1, t2) ->
  (match eval_pred s env c with
   | Some b -> if b then eval_term s env t1 else eval_term s env t2
   | None -> None)
| TLet (t1, t2) ->
  bind_opt (eval_term s env t1) (fun v -> eval_term s (v :: env) t2)

(** val eval_pred : state -> Zarith_shim.z list -> pred -> bool option **)

and eval_pred s env = function
| PTrue -> Some true
| PFalse -> Some false
| PRel (r, t1, t2) ->
  bind_opt (eval_term s env t1) (fun a ->
    bind_opt (eval_term s env t2) (fun b -> Some (eval_rel r a b)))
| PNot p1 -> bind_opt (eval_pred s env p1) (fun b -> Some (negb b))
| PAnd (p1, p2) ->
  (match eval_pred s env p1 with
   | Some b -> if b then eval_pred s env p2 else Some false
   | None -> None)
| POr (p1, p2) ->
  (match eval_pred s env p1 with
   | Some b -> if b then Some true else eval_pred s env p2
   | None -> None)
| PImpl (p1, p2) ->
  (match eval_pred s env p1 with
   | Some b -> if b then eval_pred s env p2 else Some true
   | None -> None)
| PForall (lo, hi, body) ->
  bind_opt (eval_term s env lo) (fun l ->
    bind_opt (eval_term s env hi) (fun h ->
      let rec go i k =
        (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
          (fun _ -> Some true)
          (fun k' ->
          match eval_pred s (i :: env) body with
          | Some b ->
            if b
            then go (Zarith_shim.z_add i Zarith_shim.z_one) k'
            else Some false
          | None -> None)
          k
      in go l (q_count l h)))
| PExists (lo, hi, body) ->
  bind_opt (eval_term s env lo) (fun l ->
    bind_opt (eval_term s env hi) (fun h ->
      let rec go i k =
        (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
          (fun _ -> Some false)
          (fun k' ->
          match eval_pred s (i :: env) body with
          | Some b ->
            if b
            then Some true
            else go (Zarith_shim.z_add i Zarith_shim.z_one) k'
          | None -> None)
          k
      in go l (q_count l h)))
| PValid (x, esz, lo, hi) ->
  bind_opt (eval_term s env lo) (fun l ->
    bind_opt (eval_term s env hi) (fun h -> Some
      (sem_valid s.st_mem
        (Zarith_shim.z_add (s.st_ptr x) (Zarith_shim.z_mul esz l))
        (Zarith_shim.z_mul esz
          (Zarith_shim.z_add (Zarith_shim.z_sub h l) Zarith_shim.z_one)))))
| PValidRead (x, esz, lo, hi) ->
  bind_opt (eval_term s env lo) (fun l ->
    bind_opt (eval_term s env hi) (fun h -> Some
      (sem_valid_read s.st_mem
        (Zarith_shim.z_add (s.st_ptr x) (Zarith_shim.z_mul esz l))
        (Zarith_shim.z_mul esz
          (Zarith_shim.z_add (Zarith_shim.z_sub h l) Zarith_shim.z_one)))))
| PInitialized (x, esz, lo, hi) ->
  bind_opt (eval_term s env lo) (fun l ->
    bind_opt (eval_term s env hi) (fun h -> Some
      (sem_initialized s.st_mem
        (Zarith_shim.z_add (s.st_ptr x) (Zarith_shim.z_mul esz l))
        (Zarith_shim.z_mul esz
          (Zarith_shim.z_add (Zarith_shim.z_sub h l) Zarith_shim.z_one)))))
| PSeparated (x, esz1, y, esz2) ->
  Some (sem_separated (s.st_ptr x) esz1 (s.st_ptr y) esz2)

type itv = { ilo : Zarith_shim.z; ihi : Zarith_shim.z }

(** val itv_join : itv -> itv -> itv **)

let itv_join a b =
  { ilo = (Zarith_shim.z_min a.ilo b.ilo); ihi =
    (Zarith_shim.z_max a.ihi b.ihi) }

(** val itv_of_cint : Zarith_shim.z -> bool -> itv **)

let itv_of_cint bits signed =
  { ilo = (cint_min bits signed); ihi = (cint_max bits signed) }

(** val itv_subset : itv -> itv -> bool **)

let itv_subset a b =
  (&&) (Zarith_shim.z_leb b.ilo a.ilo) (Zarith_shim.z_leb a.ihi b.ihi)

(** val fits : itv -> Zarith_shim.z -> bool -> bool **)

let fits i bits signed =
  itv_subset i (itv_of_cint bits signed)

(** val itv_add : itv -> itv -> itv **)

let itv_add a b =
  { ilo = (Zarith_shim.z_add a.ilo b.ilo); ihi =
    (Zarith_shim.z_add a.ihi b.ihi) }

(** val itv_sub : itv -> itv -> itv **)

let itv_sub a b =
  { ilo = (Zarith_shim.z_sub a.ilo b.ihi); ihi =
    (Zarith_shim.z_sub a.ihi b.ilo) }

(** val itv_neg : itv -> itv **)

let itv_neg a =
  { ilo = (Zarith_shim.z_opp a.ihi); ihi = (Zarith_shim.z_opp a.ilo) }

(** val min4 :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let min4 a b c d =
  Zarith_shim.z_min (Zarith_shim.z_min a b) (Zarith_shim.z_min c d)

(** val max4 :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let max4 a b c d =
  Zarith_shim.z_max (Zarith_shim.z_max a b) (Zarith_shim.z_max c d)

(** val itv_mul : itv -> itv -> itv **)

let itv_mul a b =
  { ilo =
    (min4 (Zarith_shim.z_mul a.ilo b.ilo) (Zarith_shim.z_mul a.ilo b.ihi)
      (Zarith_shim.z_mul a.ihi b.ilo) (Zarith_shim.z_mul a.ihi b.ihi));
    ihi =
    (max4 (Zarith_shim.z_mul a.ilo b.ilo) (Zarith_shim.z_mul a.ilo b.ihi)
      (Zarith_shim.z_mul a.ihi b.ilo) (Zarith_shim.z_mul a.ihi b.ihi)) }

(** val maxabs : itv -> Zarith_shim.z **)

let maxabs a =
  Zarith_shim.z_max (Zarith_shim.z_abs a.ilo) (Zarith_shim.z_abs a.ihi)

(** val itv_quot : itv -> itv **)

let itv_quot a =
  { ilo = (Zarith_shim.z_opp (maxabs a)); ihi = (maxabs a) }

(** val itv_shl : itv -> itv -> itv **)

let itv_shl a b =
  { ilo =
    (Zarith_shim.z_min
      (Zarith_shim.z_mul a.ilo
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) b.ilo))
      (Zarith_shim.z_mul a.ilo
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) b.ihi)));
    ihi =
    (Zarith_shim.z_max
      (Zarith_shim.z_mul a.ihi
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) b.ilo))
      (Zarith_shim.z_mul a.ihi
        (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) b.ihi))) }

(** val itv_shr : itv -> itv **)

let itv_shr a =
  { ilo = (Zarith_shim.z_min a.ilo Zarith_shim.z_zero); ihi =
    (Zarith_shim.z_max a.ihi Zarith_shim.z_zero) }

(** val itv_land_nonneg : itv -> itv -> itv **)

let itv_land_nonneg a b =
  { ilo = Zarith_shim.z_zero; ihi = (Zarith_shim.z_min a.ihi b.ihi) }

type tenv = { te_var : (int -> itv); te_deref : (int -> itv) }

(** val opt_itv2 :
    (itv -> itv -> itv option) -> itv option -> itv option -> itv option **)

let opt_itv2 f a b =
  match a with
  | Some x -> (match b with
               | Some y -> f x y
               | None -> None)
  | None -> None

(** val interval_of_term : tenv -> itv list -> term -> itv option **)

let rec interval_of_term te benv = function
| TInt z0 -> Some { ilo = z0; ihi = z0 }
| TVar x -> Some (te.te_var x)
| TBound i -> nth_error benv i
| TNeg t1 -> option_map itv_neg (interval_of_term te benv t1)
| TBin (op, t1, t2) ->
  let a = interval_of_term te benv t1 in
  let b = interval_of_term te benv t2 in
  (match op with
   | OAdd -> opt_itv2 (fun x y -> Some (itv_add x y)) a b
   | OSub -> opt_itv2 (fun x y -> Some (itv_sub x y)) a b
   | OMul -> opt_itv2 (fun x y -> Some (itv_mul x y)) a b
   | ODiv -> opt_itv2 (fun x _ -> Some (itv_quot x)) a b
   | OMod -> opt_itv2 (fun x _ -> Some (itv_quot x)) a b
   | OShl ->
     opt_itv2 (fun x y ->
       if Zarith_shim.z_leb Zarith_shim.z_zero y.ilo
       then Some (itv_shl x y)
       else None) a b
   | OShr -> opt_itv2 (fun x _ -> Some (itv_shr x)) a b
   | OAnd ->
     opt_itv2 (fun x y ->
       if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero x.ilo)
            (Zarith_shim.z_leb Zarith_shim.z_zero y.ilo)
       then Some (itv_land_nonneg x y)
       else None) a b
   | _ -> None)
| TDeref (x, _) -> Some (te.te_deref x)
| TIf (_, t1, t2) ->
  opt_itv2 (fun x y -> Some (itv_join x y)) (interval_of_term te benv t1)
    (interval_of_term te benv t2)
| TLet (t1, t2) ->
  (match interval_of_term te benv t1 with
   | Some i -> interval_of_term te (i :: benv) t2
   | None -> None)

(** val fits_all :
    tenv -> itv list -> Zarith_shim.z -> bool -> term -> bool **)

let rec fits_all te benv bits signed t =
  match interval_of_term te benv t with
  | Some i ->
    (&&) (fits i bits signed)
      (match t with
       | TNeg t1 -> fits_all te benv bits signed t1
       | TBin (_, t1, t2) ->
         (&&) (fits_all te benv bits signed t1)
           (fits_all te benv bits signed t2)
       | TIf (_, t1, t2) ->
         (&&) (fits_all te benv bits signed t1)
           (fits_all te benv bits signed t2)
       | TLet (t1, t2) ->
         (&&) (fits_all te benv bits signed t1)
           (match interval_of_term te benv t1 with
            | Some i1 -> fits_all te (i1 :: benv) bits signed t2
            | None -> false)
       | _ -> true)
  | None -> false

(** val type_of_term : tenv -> itv list -> term -> cty **)

let type_of_term te benv t =
  if fits_all te benv (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) true t
  then c_int
  else if fits_all te benv (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p Zarith_shim.z_one)))))) true t
       then c_long
       else Gmpz

(** val type_of_itv : itv option -> cty **)

let type_of_itv = function
| Some i ->
  if fits i (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) true
  then c_int
  else if fits i (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one)))))) true
       then c_long
       else Gmpz
| None -> Gmpz

(** val is_divmod : binop -> bool **)

let is_divmod = function
| ODiv -> true
| OMod -> true
| _ -> false

(** val c_div_overflow :
    Zarith_shim.z -> bool -> binop -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let c_div_overflow bits signed op a b =
  (&&)
    ((&&) ((&&) signed (is_divmod op))
      (Zarith_shim.z_eqb a (cint_min bits true)))
    (Zarith_shim.z_eqb b (Zarith_shim.z_opp Zarith_shim.z_one))

(** val machine_eval :
    Zarith_shim.z -> bool -> state -> Zarith_shim.z list -> term ->
    Zarith_shim.z option **)

let rec machine_eval bits signed s env = function
| TInt z0 -> Some (wrap bits signed z0)
| TVar x -> Some (wrap bits signed (s.st_var x))
| TBound i -> option_map (wrap bits signed) (nth_error env i)
| TNeg t1 ->
  option_map (fun v -> wrap bits signed (Zarith_shim.z_opp v))
    (machine_eval bits signed s env t1)
| TBin (op, t1, t2) ->
  bind_opt (machine_eval bits signed s env t1) (fun a ->
    bind_opt (machine_eval bits signed s env t2) (fun b ->
      if c_div_overflow bits signed op a b
      then None
      else option_map (wrap bits signed) (eval_binop op a b)))
| TDeref (x, esz) ->
  option_map (wrap bits signed) (eval_term s env (TDeref (x, esz)))
| TIf (c, t1, t2) ->
  (match eval_pred s env c with
   | Some b ->
     if b
     then machine_eval bits signed s env t1
     else machine_eval bits signed s env t2
   | None -> None)
| TLet (t1, t2) ->
  bind_opt (machine_eval bits signed s env t1) (fun v ->
    machine_eval bits signed s (v :: env) t2)

(** val operand_ub : cty -> cty -> bool **)

let operand_ub ctx operand =
  match ctx with
  | Gmpz -> (match operand with
             | CInt (_, _) -> true
             | _ -> false)
  | _ -> false

(** val operand_ok : cty -> cty -> bool **)

let operand_ok ctx operand =
  negb (operand_ub ctx operand)

(** val cty_rank : cty -> Zarith_shim.z **)

let cty_rank = function
| CInt (bits, signed) ->
  (Zarith_shim.z_case
     (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
     (fun p ->
     Zarith_shim.z_pos_case
       (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
       (fun p0 ->
       Zarith_shim.z_pos_case
         (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
         (fun p1 ->
         Zarith_shim.z_pos_case
           (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
           (fun p2 ->
           Zarith_shim.z_pos_case
             (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
             (fun p3 ->
             Zarith_shim.z_pos_case
               (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
               (fun p4 ->
               Zarith_shim.z_pos_case
                 (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
                 (fun p5 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
                   (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
                   (fun _ ->
                   if signed
                   then Zarith_shim.z_one
                   else (Zarith_shim.z_2p1 Zarith_shim.z_one))
                   p5)
                 (fun _ ->
                 if signed
                 then Zarith_shim.z_zero
                 else (Zarith_shim.z_2p1 Zarith_shim.z_one))
                 p4)
               (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
               p3)
             (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
             p2)
           (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
           p1)
         (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
         p0)
       (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
       p)
     (fun _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one))
     bits)
| Gmpz -> (Zarith_shim.z_2p Zarith_shim.z_one)
| _ -> (Zarith_shim.z_2p1 Zarith_shim.z_one)

(** val cty_join : cty -> cty -> cty **)

let cty_join a b =
  if Zarith_shim.z_ltb (cty_rank a) (cty_rank b) then b else a

(** val binder_kind : (Zarith_shim.z * bool) option -> cty **)

let binder_kind = function
| Some p ->
  let (z0, b) = p in
  (Zarith_shim.z_case
     (fun _ -> c_int)
     (fun p0 ->
     Zarith_shim.z_pos_case
       (fun _ -> c_int)
       (fun p1 ->
       Zarith_shim.z_pos_case
         (fun _ -> c_int)
         (fun p2 ->
         Zarith_shim.z_pos_case
           (fun _ -> c_int)
           (fun p3 ->
           Zarith_shim.z_pos_case
             (fun _ -> c_int)
             (fun p4 ->
             Zarith_shim.z_pos_case
               (fun _ -> c_int)
               (fun p5 ->
               Zarith_shim.z_pos_case
                 (fun _ -> c_int)
                 (fun p6 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> c_int)
                   (fun _ -> c_int)
                   (fun _ -> c_long)
                   p6)
                 (fun _ -> if b then c_int else c_long)
                 p5)
               (fun _ -> c_int)
               p4)
             (fun _ -> c_int)
             p3)
           (fun _ -> c_int)
           p2)
         (fun _ -> c_int)
         p1)
       (fun _ -> c_int)
       p0)
     (fun _ -> c_int)
     z0)
| None -> c_int

(** val counter_itv : itv -> itv -> itv **)

let counter_itv l h =
  { ilo = l.ilo; ihi =
    (Zarith_shim.z_add h.ihi (Zarith_shim.z_2p Zarith_shim.z_one)) }

(** val counter_type : (Zarith_shim.z * bool) option -> itv -> itv -> cty **)

let counter_type binder l h =
  cty_join (type_of_itv (Some (counter_itv l h))) (binder_kind binder)

(** val quantif_guard_types_upstream :
    (Zarith_shim.z * bool) option -> itv -> itv -> cty * cty **)

let quantif_guard_types_upstream binder l h =
  ((counter_type binder l h), (type_of_itv (Some h)))

(** val quantif_guard_types :
    (Zarith_shim.z * bool) option -> itv -> itv -> cty * cty **)

let quantif_guard_types binder l h =
  ((counter_type binder l h), (counter_type binder l h))

(** val range_size_itv : Zarith_shim.z -> itv -> itv -> itv **)

let range_size_itv esz n1 n2 =
  itv_mul { ilo = esz; ihi = esz }
    (itv_add (itv_sub n2 n1) { ilo = Zarith_shim.z_one; ihi =
      Zarith_shim.z_one })

(** val range_size_types_upstream :
    Zarith_shim.z -> itv -> itv -> (cty * cty) * cty **)

let range_size_types_upstream esz n1 n2 =
  let ctx = type_of_itv (Some (range_size_itv esz n1 n2)) in
  ((ctx, ctx), (type_of_itv (Some n2)))

(** val range_size_types :
    Zarith_shim.z -> itv -> itv -> (cty * cty) * cty **)

let range_size_types esz n1 n2 =
  let ctx = type_of_itv (Some (range_size_itv esz n1 n2)) in ((ctx, ctx), ctx)

type ltype =
| LInteger
| LReal

(** val real_binop_type_upstream : itv option -> ltype -> bool -> cty **)

let real_binop_type_upstream i lt ops_integral =
  match lt with
  | LInteger -> type_of_itv i
  | LReal -> if ops_integral then type_of_itv i else RealQ

(** val real_binop_type : itv option -> ltype -> bool -> cty **)

let real_binop_type i lt _ =
  match lt with
  | LInteger -> type_of_itv i
  | LReal -> RealQ

(** val translate_arith_dispatch : cty -> ltype -> cty option **)

let translate_arith_dispatch ty lt =
  match ty with
  | CInt (b, s) ->
    (match lt with
     | LInteger -> Some (CInt (b, s))
     | LReal -> None)
  | CFloat d -> (match lt with
                 | LInteger -> Some (CFloat d)
                 | LReal -> None)
  | NanTy -> None
  | x -> Some x

(** val itv_rem_upstream : itv -> itv **)

let itv_rem_upstream b =
  { ilo =
    (Zarith_shim.z_opp (Zarith_shim.z_sub (maxabs b) Zarith_shim.z_one));
    ihi = (Zarith_shim.z_sub (maxabs b) Zarith_shim.z_one) }

(** val rem_type_upstream : itv -> itv -> cty **)

let rem_type_upstream ia ib =
  if (&&)
       ((&&)
         (fits ia (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) true)
         (fits ib (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) true))
       (fits (itv_rem_upstream ib) (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))) true)
  then c_int
  else if (&&)
            ((&&)
              (fits ia (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one)))))) true)
              (fits ib (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one)))))) true))
            (fits (itv_rem_upstream ib) (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one)))))) true)
       then c_long
       else Gmpz

(** val rem_type : itv -> itv -> cty **)

let rem_type ia ib =
  if (&&)
       ((&&)
         (fits ia (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) true)
         (fits ib (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) true))
       (fits (itv_quot ia) (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))) true)
  then c_int
  else if (&&)
            ((&&)
              (fits ia (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one)))))) true)
              (fits ib (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one)))))) true))
            (fits (itv_quot ia) (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one)))))) true)
       then c_long
       else Gmpz

(** val clamp_size : Zarith_shim.z -> Zarith_shim.z **)

let clamp_size n0 =
  if Zarith_shim.z_leb n0 Zarith_shim.z_zero then Zarith_shim.z_zero else n0

(** val rt_valid : mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rt_valid m a n0 =
  if Zarith_shim.z_eqb n0 Zarith_shim.z_zero
  then true
  else (match range_in_block m a n0 with
        | Some b -> negb b.b_readonly
        | None -> false)

(** val rt_valid_read : mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rt_valid_read m a n0 =
  if Zarith_shim.z_eqb n0 Zarith_shim.z_zero
  then true
  else (match range_in_block m a n0 with
        | Some _ -> true
        | None -> false)

(** val rt_initialized : mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rt_initialized m a n0 =
  if Zarith_shim.z_eqb n0 Zarith_shim.z_zero
  then true
  else (match range_in_block m a n0 with
        | Some b ->
          all_init_from b.b_init (Zarith_shim.z_sub a b.b_base)
            (Coq_Z.to_nat n0)
        | None -> false)

(** val rt_initialized_upstream :
    mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rt_initialized_upstream m a n0 =
  match find_block m a with
  | Some b ->
    if Zarith_shim.z_eqb n0 Zarith_shim.z_zero
    then true
    else if Zarith_shim.z_leb (Zarith_shim.z_add a n0)
              (Zarith_shim.z_add b.b_base b.b_size)
         then all_init_from b.b_init (Zarith_shim.z_sub a b.b_base)
                (Coq_Z.to_nat n0)
         else false
  | None -> false

(** val rac_valid : mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rac_valid m a n0 =
  rt_valid m a (clamp_size n0)

(** val rac_valid_read : mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rac_valid_read m a n0 =
  rt_valid_read m a (clamp_size n0)

(** val rac_initialized : mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rac_initialized m a n0 =
  rt_initialized m a (clamp_size n0)

(** val rac_initialized_upstream :
    mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let rac_initialized_upstream m a n0 =
  rt_initialized_upstream m a (clamp_size n0)

(** val rt_base_addr : mem -> Zarith_shim.z -> Zarith_shim.z option **)

let rt_base_addr m a =
  option_map (fun b -> b.b_base) (find_block m a)

(** val rt_block_length : mem -> Zarith_shim.z -> Zarith_shim.z option **)

let rt_block_length m a =
  option_map (fun b -> b.b_size) (find_block m a)

(** val rt_offset : mem -> Zarith_shim.z -> Zarith_shim.z option **)

let rt_offset m a =
  option_map (fun b -> Zarith_shim.z_sub a b.b_base) (find_block m a)

(** val rt_freeable : mem -> Zarith_shim.z -> bool **)

let rt_freeable m a =
  match find_block m a with
  | Some b -> (&&) b.b_heap (Zarith_shim.z_eqb b.b_base a)
  | None -> false

(** val slice : (Zarith_shim.z -> bool) -> mem -> mem **)

let slice keep m =
  filter (fun b -> keep b.b_base) m

type tblock = { t_base : Zarith_shim.z; t_size : Zarith_shim.z;
                t_alive : bool; t_ts : Zarith_shim.z }

type tmem = { t_blocks : tblock list; t_clock : Zarith_shim.z }

type tptr = { p_addr : Zarith_shim.z; p_referent : Zarith_shim.z }

(** val t_find : tblock list -> Zarith_shim.z -> tblock option **)

let rec t_find l a =
  match l with
  | [] -> None
  | b :: l' ->
    if (&&) ((&&) b.t_alive (Zarith_shim.z_leb b.t_base a))
         (Zarith_shim.z_ltb a (Zarith_shim.z_add b.t_base b.t_size))
    then Some b
    else t_find l' a

(** val t_alloc : tmem -> Zarith_shim.z -> Zarith_shim.z -> tmem * tptr **)

let t_alloc m base size =
  ({ t_blocks = ({ t_base = base; t_size = size; t_alive = true; t_ts =
    m.t_clock } :: m.t_blocks); t_clock =
    (Zarith_shim.z_add m.t_clock Zarith_shim.z_one) }, { p_addr = base;
    p_referent = m.t_clock })

(** val t_free : tmem -> Zarith_shim.z -> tmem **)

let t_free m base =
  { t_blocks =
    (map (fun b ->
      if Zarith_shim.z_eqb b.t_base base
      then { t_base = b.t_base; t_size = b.t_size; t_alive = false; t_ts =
             b.t_ts }
      else b) m.t_blocks);
    t_clock = m.t_clock }

(** val t_valid : tmem -> tptr -> bool **)

let t_valid m p =
  match t_find m.t_blocks p.p_addr with
  | Some b -> Zarith_shim.z_eqb b.t_ts p.p_referent
  | None -> false

(** val t_dangling : tmem -> tptr -> bool **)

let t_dangling m p =
  negb (t_valid m p)

(** val aligned : Zarith_shim.z -> Zarith_shim.z -> bool **)

let aligned a k =
  Zarith_shim.z_eqb (Zarith_shim.z_fmod a k) Zarith_shim.z_zero

(** val shadow_of : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let shadow_of off a =
  Zarith_shim.z_sub a off

(** val shadow_word_access_ok_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let shadow_word_access_ok_upstream off a =
  aligned (shadow_of off a) (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))

(** val shadow_word_access_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let shadow_word_access_ok off a =
  aligned (shadow_of off a) Zarith_shim.z_one

type memkind =
| MValid
| MValidRead
| MInit
| MInitUpstream

type arith_mode =
| AMMachine of Zarith_shim.z * bool
| AMGmpz

type cexp =
| EConst of Zarith_shim.z
| EVar of int
| EBound of int
| EPtr of int
| ELoad of cexp * Zarith_shim.z
| EMCast of Zarith_shim.z * bool * cexp
| ENeg of arith_mode * cexp
| EBin of arith_mode * binop * cexp * cexp
| ECmp of rel * cexp * cexp
| ENot of cexp
| EAndThen of cexp * cexp
| EOrElse of cexp * cexp
| ECond of cexp * cexp * cexp
| ELet of cexp * cexp
| EGuard of cexp * cexp
| EForall of cexp * cexp * cexp
| EExists of cexp * cexp * cexp
| EMem of memkind * int * Zarith_shim.z * cexp * cexp
| ESep of int * Zarith_shim.z * int * Zarith_shim.z
| EMix of cexp

type res =
| RVal of Zarith_shim.z
| RAbort
| RUB

(** val b2z : bool -> Zarith_shim.z **)

let b2z = function
| true -> Zarith_shim.z_one
| false -> Zarith_shim.z_zero

(** val truthy : Zarith_shim.z -> Zarith_shim.z **)

let truthy v =
  if Zarith_shim.z_eqb v Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else Zarith_shim.z_one

(** val eval_machine_val : Zarith_shim.z -> bool -> Zarith_shim.z -> res **)

let eval_machine_val bits signed v =
  if (&&) signed (negb (in_cint bits true v))
  then RUB
  else RVal (wrap bits signed v)

(** val mem_query :
    memkind -> mem -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let mem_query k m a n0 =
  match k with
  | MValid -> rac_valid m a n0
  | MValidRead -> rac_valid_read m a n0
  | MInit -> rac_initialized m a n0
  | MInitUpstream -> rac_initialized_upstream m a n0

(** val eval_cexp : state -> Zarith_shim.z list -> cexp -> res **)

let rec eval_cexp s env = function
| EConst z0 -> RVal z0
| EVar x -> RVal (s.st_var x)
| EBound i -> (match nth_error env i with
               | Some v -> RVal v
               | None -> RAbort)
| EPtr x -> RVal (s.st_ptr x)
| ELoad (a, esz) ->
  (match eval_cexp s env a with
   | RVal ad ->
     if (&&) (sem_valid_read s.st_mem ad esz)
          (Zarith_shim.z_ltb Zarith_shim.z_zero esz)
     then RVal (s.st_load ad esz)
     else RUB
   | x -> x)
| EMCast (bits, signed, e1) ->
  (match eval_cexp s env e1 with
   | RVal v -> eval_machine_val bits signed v
   | x -> x)
| ENeg (am, e1) ->
  (match eval_cexp s env e1 with
   | RVal v ->
     (match am with
      | AMMachine (bits, sg) -> eval_machine_val bits sg (Zarith_shim.z_opp v)
      | AMGmpz -> RVal (Zarith_shim.z_opp v))
   | x -> x)
| EBin (am, op, e1, e2) ->
  (match eval_cexp s env e1 with
   | RVal a ->
     (match eval_cexp s env e2 with
      | RVal b ->
        (match am with
         | AMMachine (bits, sg) ->
           if c_div_overflow bits sg op a b
           then RUB
           else (match eval_binop op a b with
                 | Some v -> eval_machine_val bits sg v
                 | None -> RUB)
         | AMGmpz ->
           (match eval_binop op a b with
            | Some v -> RVal v
            | None -> RUB))
      | x -> x)
   | x -> x)
| ECmp (r, e1, e2) ->
  (match eval_cexp s env e1 with
   | RVal a ->
     (match eval_cexp s env e2 with
      | RVal b -> RVal (b2z (eval_rel r a b))
      | x -> x)
   | x -> x)
| ENot e1 ->
  (match eval_cexp s env e1 with
   | RVal v -> RVal (Zarith_shim.z_sub Zarith_shim.z_one (truthy v))
   | x -> x)
| EAndThen (e1, e2) ->
  (match eval_cexp s env e1 with
   | RVal v ->
     if Zarith_shim.z_eqb v Zarith_shim.z_zero
     then RVal Zarith_shim.z_zero
     else (match eval_cexp s env e2 with
           | RVal w -> RVal (truthy w)
           | x -> x)
   | x -> x)
| EOrElse (e1, e2) ->
  (match eval_cexp s env e1 with
   | RVal v ->
     if Zarith_shim.z_eqb v Zarith_shim.z_zero
     then (match eval_cexp s env e2 with
           | RVal w -> RVal (truthy w)
           | x -> x)
     else RVal Zarith_shim.z_one
   | x -> x)
| ECond (c, e1, e2) ->
  (match eval_cexp s env c with
   | RVal v ->
     if Zarith_shim.z_eqb v Zarith_shim.z_zero
     then eval_cexp s env e2
     else eval_cexp s env e1
   | x -> x)
| ELet (e1, e2) ->
  (match eval_cexp s env e1 with
   | RVal v -> eval_cexp s (v :: env) e2
   | x -> x)
| EGuard (g, e1) ->
  (match eval_cexp s env g with
   | RVal v ->
     if Zarith_shim.z_eqb v Zarith_shim.z_zero
     then RAbort
     else eval_cexp s env e1
   | x -> x)
| EForall (lo, hi, body) ->
  (match eval_cexp s env lo with
   | RVal l ->
     (match eval_cexp s env hi with
      | RVal h ->
        let rec go i k =
          (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
            (fun _ -> RVal Zarith_shim.z_one)
            (fun k' ->
            match eval_cexp s (i :: env) body with
            | RVal v ->
              if Zarith_shim.z_eqb v Zarith_shim.z_zero
              then RVal Zarith_shim.z_zero
              else go (Zarith_shim.z_add i Zarith_shim.z_one) k'
            | x -> x)
            k
        in go l (q_count l h)
      | x -> x)
   | x -> x)
| EExists (lo, hi, body) ->
  (match eval_cexp s env lo with
   | RVal l ->
     (match eval_cexp s env hi with
      | RVal h ->
        let rec go i k =
          (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
            (fun _ -> RVal Zarith_shim.z_zero)
            (fun k' ->
            match eval_cexp s (i :: env) body with
            | RVal v ->
              if Zarith_shim.z_eqb v Zarith_shim.z_zero
              then go (Zarith_shim.z_add i Zarith_shim.z_one) k'
              else RVal Zarith_shim.z_one
            | x -> x)
            k
        in go l (q_count l h)
      | x -> x)
   | x -> x)
| EMem (k, x, esz, lo, hi) ->
  (match eval_cexp s env lo with
   | RVal l ->
     (match eval_cexp s env hi with
      | RVal h ->
        RVal
          (b2z
            (mem_query k s.st_mem
              (Zarith_shim.z_add (s.st_ptr x) (Zarith_shim.z_mul esz l))
              (Zarith_shim.z_mul esz
                (Zarith_shim.z_add (Zarith_shim.z_sub h l) Zarith_shim.z_one))))
      | x0 -> x0)
   | x0 -> x0)
| ESep (x, esz1, y, esz2) ->
  RVal (b2z (sem_separated (s.st_ptr x) esz1 (s.st_ptr y) esz2))
| EMix e1 -> (match eval_cexp s env e1 with
              | RVal _ -> RUB
              | x -> x)

(** val binop_guard : arith_mode -> binop -> cexp -> cexp -> cexp **)

let binop_guard am op e1 e2 =
  match op with
  | ODiv ->
    EGuard ((ECmp (RNe, e2, (EConst Zarith_shim.z_zero))), (EBin (am, op, e1,
      e2)))
  | OMod ->
    EGuard ((ECmp (RNe, e2, (EConst Zarith_shim.z_zero))), (EBin (am, op, e1,
      e2)))
  | OShl ->
    EGuard ((ECmp (RGe, e2, (EConst Zarith_shim.z_zero))), (EBin (am, op, e1,
      e2)))
  | OShr ->
    EGuard ((ECmp (RGe, e2, (EConst Zarith_shim.z_zero))), (EBin (am, op, e1,
      e2)))
  | _ -> EBin (am, op, e1, e2)

(** val deref_guard : int -> Zarith_shim.z -> cexp **)

let deref_guard x esz =
  EAndThen ((ECmp (RLt, (EConst Zarith_shim.z_zero), (EConst esz))), (EMem
    (MValidRead, x, esz, (EConst Zarith_shim.z_zero), (EConst
    Zarith_shim.z_zero))))

(** val tr_term : term -> cexp **)

let rec tr_term = function
| TInt z0 -> EConst z0
| TVar x -> EVar x
| TBound i -> EBound i
| TNeg t1 -> ENeg (AMGmpz, (tr_term t1))
| TBin (op, t1, t2) -> binop_guard AMGmpz op (tr_term t1) (tr_term t2)
| TDeref (x, esz) -> EGuard ((deref_guard x esz), (ELoad ((EPtr x), esz)))
| TIf (c, t1, t2) -> ECond ((tr_pred c), (tr_term t1), (tr_term t2))
| TLet (t1, t2) -> ELet ((tr_term t1), (tr_term t2))

(** val tr_pred : pred -> cexp **)

and tr_pred = function
| PTrue -> EConst Zarith_shim.z_one
| PFalse -> EConst Zarith_shim.z_zero
| PRel (r, t1, t2) -> ECmp (r, (tr_term t1), (tr_term t2))
| PNot p1 -> ENot (tr_pred p1)
| PAnd (p1, p2) -> EAndThen ((tr_pred p1), (tr_pred p2))
| POr (p1, p2) -> EOrElse ((tr_pred p1), (tr_pred p2))
| PImpl (p1, p2) -> EOrElse ((ENot (tr_pred p1)), (tr_pred p2))
| PForall (lo, hi, body) ->
  EForall ((tr_term lo), (tr_term hi), (tr_pred body))
| PExists (lo, hi, body) ->
  EExists ((tr_term lo), (tr_term hi), (tr_pred body))
| PValid (x, esz, lo, hi) -> EMem (MValid, x, esz, (tr_term lo), (tr_term hi))
| PValidRead (x, esz, lo, hi) ->
  EMem (MValidRead, x, esz, (tr_term lo), (tr_term hi))
| PInitialized (x, esz, lo, hi) ->
  EMem (MInit, x, esz, (tr_term lo), (tr_term hi))
| PSeparated (x, esz1, y, esz2) -> ESep (x, esz1, y, esz2)

type outcome =
| ONormal
| OAbort
| OUB

(** val run_regs : state -> cexp list -> bool **)

let run_regs s regs =
  forallb (fun e -> match eval_cexp s [] e with
                    | RUB -> false
                    | _ -> true) regs

(** val run_check : state -> cexp list -> cexp -> outcome **)

let run_check s regs e =
  if run_regs s regs
  then (match eval_cexp s [] e with
        | RVal v ->
          if Zarith_shim.z_eqb v Zarith_shim.z_zero then OAbort else ONormal
        | RAbort -> OAbort
        | RUB -> OUB)
  else OUB

(** val reg_deref : int -> Zarith_shim.z -> cexp **)

let reg_deref x esz =
  ECond ((deref_guard x esz), (ELoad ((EPtr x), esz)), (EConst
    Zarith_shim.z_zero))

(** val regs_term : term -> cexp list **)

let rec regs_term = function
| TVar x -> (EVar x) :: []
| TNeg t1 -> regs_term t1
| TBin (_, t1, t2) -> app (regs_term t1) (regs_term t2)
| TDeref (x, esz) -> (reg_deref x esz) :: []
| TIf (c, t1, t2) -> app (regs_pred c) (app (regs_term t1) (regs_term t2))
| TLet (t1, _) -> regs_term t1
| _ -> []

(** val regs_pred : pred -> cexp list **)

and regs_pred = function
| PRel (_, t1, t2) -> app (regs_term t1) (regs_term t2)
| PNot p1 -> regs_pred p1
| PAnd (p1, p2) -> app (regs_pred p1) (regs_pred p2)
| POr (p1, p2) -> app (regs_pred p1) (regs_pred p2)
| PImpl (p1, p2) -> app (regs_pred p1) (regs_pred p2)
| PValid (_, _, lo, hi) -> app (regs_term lo) (regs_term hi)
| PValidRead (_, _, lo, hi) -> app (regs_term lo) (regs_term hi)
| PInitialized (_, _, lo, hi) -> app (regs_term lo) (regs_term hi)
| _ -> []

(** val rac : pred -> cexp list * cexp **)

let rac p =
  ((regs_pred p), (tr_pred p))

(** val rac_exec : state -> pred -> outcome **)

let rac_exec s p =
  let (regs, e) = rac p in run_check s regs e

(** val arith_mode_of : cty -> arith_mode **)

let arith_mode_of = function
| CInt (bits, signed) -> AMMachine (bits, signed)
| _ -> AMGmpz

(** val tr_term_mode : tenv -> itv list -> arith_mode -> term -> cexp **)

let rec tr_term_mode te benv am t =
  let sub_mode = fun t' ->
    match am with
    | AMMachine (bits, signed) -> AMMachine (bits, signed)
    | AMGmpz -> arith_mode_of (type_of_term te benv t')
  in
  (match t with
   | TInt z0 ->
     (match am with
      | AMMachine (b, s) -> EMCast (b, s, (EConst z0))
      | AMGmpz -> EConst z0)
   | TVar x ->
     (match am with
      | AMMachine (b, s) -> EMCast (b, s, (EVar x))
      | AMGmpz -> EVar x)
   | TBound i ->
     (match am with
      | AMMachine (b, s) -> EMCast (b, s, (EBound i))
      | AMGmpz -> EBound i)
   | TNeg t1 -> ENeg (am, (tr_term_mode te benv (sub_mode t1) t1))
   | TBin (op, t1, t2) ->
     binop_guard am op (tr_term_mode te benv (sub_mode t1) t1)
       (tr_term_mode te benv (sub_mode t2) t2)
   | TDeref (x, esz) ->
     let ld = ELoad ((EPtr x), esz) in
     EGuard ((deref_guard x esz),
     (match am with
      | AMMachine (b, s) -> EMCast (b, s, ld)
      | AMGmpz -> ld))
   | TIf (c, t1, t2) ->
     ECond ((tr_pred_typed te benv c),
       (tr_term_mode te benv (sub_mode t1) t1),
       (tr_term_mode te benv (sub_mode t2) t2))
   | TLet (t1, t2) ->
     let e1 = tr_term_mode te benv (sub_mode t1) t1 in
     (match interval_of_term te benv t1 with
      | Some i1 ->
        let m2 =
          match am with
          | AMMachine (b, s) -> AMMachine (b, s)
          | AMGmpz -> arith_mode_of (type_of_term te (i1 :: benv) t2)
        in
        ELet (e1, (tr_term_mode te (i1 :: benv) m2 t2))
      | None -> ELet (e1, (tr_term t2))))

(** val tr_pred_typed : tenv -> itv list -> pred -> cexp **)

and tr_pred_typed te benv p =
  let tr_t = fun t ->
    tr_term_mode te benv (arith_mode_of (type_of_term te benv t)) t
  in
  (match p with
   | PTrue -> EConst Zarith_shim.z_one
   | PFalse -> EConst Zarith_shim.z_zero
   | PRel (r, t1, t2) -> ECmp (r, (tr_t t1), (tr_t t2))
   | PNot p1 -> ENot (tr_pred_typed te benv p1)
   | PAnd (p1, p2) ->
     EAndThen ((tr_pred_typed te benv p1), (tr_pred_typed te benv p2))
   | POr (p1, p2) ->
     EOrElse ((tr_pred_typed te benv p1), (tr_pred_typed te benv p2))
   | PImpl (p1, p2) ->
     EOrElse ((ENot (tr_pred_typed te benv p1)), (tr_pred_typed te benv p2))
   | PForall (lo, hi, body) ->
     let ebody =
       match interval_of_term te benv lo with
       | Some il ->
         (match interval_of_term te benv hi with
          | Some ih ->
            tr_pred_typed te ({ ilo = il.ilo; ihi = ih.ihi } :: benv) body
          | None -> tr_pred body)
       | None -> tr_pred body
     in
     EForall ((tr_t lo), (tr_t hi), ebody)
   | PExists (lo, hi, body) ->
     let ebody =
       match interval_of_term te benv lo with
       | Some il ->
         (match interval_of_term te benv hi with
          | Some ih ->
            tr_pred_typed te ({ ilo = il.ilo; ihi = ih.ihi } :: benv) body
          | None -> tr_pred body)
       | None -> tr_pred body
     in
     EExists ((tr_t lo), (tr_t hi), ebody)
   | PValid (x, esz, lo, hi) -> EMem (MValid, x, esz, (tr_t lo), (tr_t hi))
   | PValidRead (x, esz, lo, hi) ->
     EMem (MValidRead, x, esz, (tr_t lo), (tr_t hi))
   | PInitialized (x, esz, lo, hi) ->
     EMem (MInit, x, esz, (tr_t lo), (tr_t hi))
   | PSeparated (x, esz1, y, esz2) -> ESep (x, esz1, y, esz2))

(** val rac_typed : tenv -> pred -> cexp list * cexp **)

let rac_typed te p =
  ((regs_pred p), (tr_pred_typed te [] p))

(** val rac_exec_typed : tenv -> state -> pred -> outcome **)

let rac_exec_typed te s p =
  let (regs, e) = rac_typed te p in run_check s regs e

(** val regs_term_upstream : bool -> term -> cexp list **)

let rec regs_term_upstream guarded = function
| TVar x -> (EVar x) :: []
| TNeg t1 -> regs_term_upstream guarded t1
| TBin (_, t1, t2) ->
  app (regs_term_upstream guarded t1) (regs_term_upstream guarded t2)
| TDeref (x, esz) ->
  if guarded then (ELoad ((EPtr x), esz)) :: [] else (reg_deref x esz) :: []
| TIf (c, t1, t2) ->
  app (regs_pred c)
    (app (regs_term_upstream true t1) (regs_term_upstream true t2))
| TLet (t1, _) -> regs_term_upstream guarded t1
| _ -> []

(** val regs_pred_upstream : pred -> cexp list **)

let regs_pred_upstream p = match p with
| PRel (_, t1, t2) ->
  app (regs_term_upstream false t1) (regs_term_upstream false t2)
| _ -> regs_pred p

(** val rac_exec_regs_upstream : state -> pred -> outcome **)

let rac_exec_regs_upstream s p =
  run_check s (regs_pred_upstream p) (tr_pred p)

(** val tr_forall_upstream :
    (Zarith_shim.z * bool) option -> itv -> itv -> term -> term -> pred ->
    cexp **)

let tr_forall_upstream binder li hi_ lo hi body =
  let (cnt, bnd) = quantif_guard_types_upstream binder li hi_ in
  EForall ((tr_term lo),
  (if operand_ok cnt bnd then tr_term hi else EMix (tr_term hi)),
  (tr_pred body))

(** val tr_forall_typed :
    (Zarith_shim.z * bool) option -> itv -> itv -> term -> term -> pred ->
    cexp **)

let tr_forall_typed binder li hi_ lo hi body =
  let (cnt, bnd) = quantif_guard_types binder li hi_ in
  EForall ((tr_term lo),
  (if operand_ok cnt bnd then tr_term hi else EMix (tr_term hi)),
  (tr_pred body))

(** val tr_mem_upstream :
    memkind -> int -> Zarith_shim.z -> itv -> itv -> term -> term -> cexp **)

let tr_mem_upstream k x esz n1i n2i lo hi =
  let (p, t2) = range_size_types_upstream esz n1i n2i in
  let (ctx, _) = p in
  EMem (k, x, esz, (tr_term lo),
  (if operand_ok ctx t2 then tr_term hi else EMix (tr_term hi)))

(** val tr_mem_typed :
    memkind -> int -> Zarith_shim.z -> itv -> itv -> term -> term -> cexp **)

let tr_mem_typed k x esz n1i n2i lo hi =
  let (p, t2) = range_size_types esz n1i n2i in
  let (ctx, _) = p in
  EMem (k, x, esz, (tr_term lo),
  (if operand_ok ctx t2 then tr_term hi else EMix (tr_term hi)))

(** val tr_pred_init_upstream : pred -> cexp **)

let rec tr_pred_init_upstream p = match p with
| PNot p1 -> ENot (tr_pred_init_upstream p1)
| PAnd (p1, p2) ->
  EAndThen ((tr_pred_init_upstream p1), (tr_pred_init_upstream p2))
| POr (p1, p2) ->
  EOrElse ((tr_pred_init_upstream p1), (tr_pred_init_upstream p2))
| PImpl (p1, p2) ->
  EOrElse ((ENot (tr_pred_init_upstream p1)), (tr_pred_init_upstream p2))
| PInitialized (x, esz, lo, hi) ->
  EMem (MInitUpstream, x, esz, (tr_term lo), (tr_term hi))
| _ -> tr_pred p

(** val rac_exec_init_upstream : state -> pred -> outcome **)

let rac_exec_init_upstream s p =
  run_check s (regs_pred p) (tr_pred_init_upstream p)

type lval_kind =
| LvVar
| LvField
| LvBitfield

type gmp_init_code =
| InitSetSi
| InitSetUi
| ImportFromAddress
| ImportFromTemp

(** val gmp_init_strategy : cty -> gmp_init_code **)

let gmp_init_strategy = function
| CInt (bits, signed) ->
  (Zarith_shim.z_case
     (fun _ -> if signed then InitSetSi else InitSetUi)
     (fun p ->
     Zarith_shim.z_pos_case
       (fun _ -> if signed then InitSetSi else InitSetUi)
       (fun p0 ->
       Zarith_shim.z_pos_case
         (fun _ -> if signed then InitSetSi else InitSetUi)
         (fun p1 ->
         Zarith_shim.z_pos_case
           (fun _ -> if signed then InitSetSi else InitSetUi)
           (fun p2 ->
           Zarith_shim.z_pos_case
             (fun _ -> if signed then InitSetSi else InitSetUi)
             (fun p3 ->
             Zarith_shim.z_pos_case
               (fun _ -> if signed then InitSetSi else InitSetUi)
               (fun p4 ->
               Zarith_shim.z_pos_case
                 (fun _ -> if signed then InitSetSi else InitSetUi)
                 (fun p5 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> if signed then InitSetSi else InitSetUi)
                   (fun _ -> if signed then InitSetSi else InitSetUi)
                   (fun _ ->
                   if signed then InitSetSi else ImportFromAddress)
                   p5)
                 (fun _ -> if signed then InitSetSi else InitSetUi)
                 p4)
               (fun _ -> if signed then InitSetSi else InitSetUi)
               p3)
             (fun _ -> if signed then InitSetSi else InitSetUi)
             p2)
           (fun _ -> if signed then InitSetSi else InitSetUi)
           p1)
         (fun _ -> if signed then InitSetSi else InitSetUi)
         p0)
       (fun _ -> if signed then InitSetSi else InitSetUi)
       p)
     (fun _ -> if signed then InitSetSi else InitSetUi)
     bits)
| _ -> InitSetSi

(** val gmp_init_upstream : lval_kind -> cty -> gmp_init_code option **)

let gmp_init_upstream lk ty =
  match gmp_init_strategy ty with
  | ImportFromAddress ->
    let c = ImportFromAddress in
    (match lk with
     | LvBitfield -> None
     | _ -> Some c)
  | x -> Some x

(** val gmp_init_verified : lval_kind -> cty -> gmp_init_code option **)

let gmp_init_verified lk ty =
  match gmp_init_strategy ty with
  | ImportFromAddress ->
    let c = ImportFromAddress in
    (match lk with
     | LvBitfield -> Some ImportFromTemp
     | _ -> Some c)
  | x -> Some x

(** val term_no_bound : term -> bool **)

let rec term_no_bound = function
| TBound _ -> false
| TNeg t1 -> term_no_bound t1
| TBin (_, t1, t2) -> (&&) (term_no_bound t1) (term_no_bound t2)
| TIf (c, t1, t2) ->
  (&&) ((&&) (pred_no_bound c) (term_no_bound t1)) (term_no_bound t2)
| TLet (_, _) -> false
| _ -> true

(** val pred_no_bound : pred -> bool **)

and pred_no_bound = function
| PRel (_, t1, t2) -> (&&) (term_no_bound t1) (term_no_bound t2)
| PNot p1 -> pred_no_bound p1
| PAnd (p1, p2) -> (&&) (pred_no_bound p1) (pred_no_bound p2)
| POr (p1, p2) -> (&&) (pred_no_bound p1) (pred_no_bound p2)
| PImpl (p1, p2) -> (&&) (pred_no_bound p1) (pred_no_bound p2)
| PForall (_, _, _) -> false
| PExists (_, _, _) -> false
| PValid (_, _, lo, hi) -> (&&) (term_no_bound lo) (term_no_bound hi)
| PValidRead (_, _, lo, hi) -> (&&) (term_no_bound lo) (term_no_bound hi)
| PInitialized (_, _, lo, hi) -> (&&) (term_no_bound lo) (term_no_bound hi)
| _ -> true

(** val conjoin_opt : pred option -> pred option -> pred option **)

let conjoin_opt g1 g2 =
  match g1 with
  | Some p1 -> (match g2 with
                | Some p2 -> Some (PAnd (p1, p2))
                | None -> g1)
  | None -> g2

(** val as_lo_bound : pred -> term option **)

let as_lo_bound = function
| PRel (r, t, t0) ->
  (match r with
   | RLe ->
     (match t0 with
      | TBound i ->
        ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
           (fun _ -> if term_no_bound t then Some t else None)
           (fun _ -> None)
           i)
      | _ -> None)
   | RGe ->
     (match t with
      | TBound i ->
        ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
           (fun _ -> if term_no_bound t0 then Some t0 else None)
           (fun _ -> None)
           i)
      | _ -> None)
   | _ -> None)
| _ -> None

(** val as_hi_bound : pred -> term option **)

let as_hi_bound = function
| PRel (r, t, t0) ->
  (match r with
   | RLe ->
     (match t with
      | TBound i ->
        ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
           (fun _ -> if term_no_bound t0 then Some t0 else None)
           (fun _ -> None)
           i)
      | _ -> None)
   | RGe ->
     (match t0 with
      | TBound i ->
        ((fun fO fS n -> if n = 0 then fO () else fS (n - 1))
           (fun _ -> if term_no_bound t then Some t else None)
           (fun _ -> None)
           i)
      | _ -> None)
   | _ -> None)
| _ -> None

(** val extract_exists_leaf :
    bool -> term option -> term option -> pred option -> pred -> (term
    option * term option) * pred option **)

let extract_exists_leaf keep_prev lo hi og p =
  match lo with
  | Some _ ->
    (match hi with
     | Some _ ->
       ((lo, hi), (if keep_prev then conjoin_opt og (Some p) else Some p))
     | None ->
       (match as_hi_bound p with
        | Some t -> ((lo, (Some t)), og)
        | None ->
          ((lo, hi), (if keep_prev then conjoin_opt og (Some p) else Some p))))
  | None ->
    (match as_lo_bound p with
     | Some t -> (((Some t), hi), og)
     | None ->
       (match hi with
        | Some _ ->
          ((lo, hi), (if keep_prev then conjoin_opt og (Some p) else Some p))
        | None ->
          (match as_hi_bound p with
           | Some t -> ((lo, (Some t)), og)
           | None ->
             ((lo, hi),
               (if keep_prev then conjoin_opt og (Some p) else Some p)))))

(** val extract_exists_go :
    bool -> term option -> term option -> pred option -> pred -> (term
    option * term option) * pred option **)

let rec extract_exists_go keep_prev lo hi og p = match p with
| PAnd (p1, p2) ->
  let (p0, g1) = extract_exists_go keep_prev lo hi og p1 in
  let (lo1, hi1) = p0 in extract_exists_go keep_prev lo1 hi1 g1 p2
| _ -> extract_exists_leaf keep_prev lo hi og p

(** val extract_exists_ast : pred -> ((term * term) * pred) option **)

let extract_exists_ast p =
  let (p0, og) = extract_exists_go true None None None p in
  let (o, o0) = p0 in
  (match o with
   | Some lo ->
     (match o0 with
      | Some hi ->
        Some ((lo, hi), (match og with
                         | Some g -> g
                         | None -> PTrue))
      | None -> None)
   | None -> None)

(** val extract_exists_ast_upstream :
    pred -> ((term * term) * pred) option **)

let extract_exists_ast_upstream p =
  let (p0, og) = extract_exists_go false None None None p in
  let (o, o0) = p0 in
  (match o with
   | Some lo ->
     (match o0 with
      | Some hi ->
        Some ((lo, hi), (match og with
                         | Some g -> g
                         | None -> PTrue))
      | None -> None)
   | None -> None)

(** val tr_exists_ast : pred -> cexp option **)

let tr_exists_ast p =
  option_map (fun pat ->
    let (y, g) = pat in
    let (lo, hi) = y in EExists ((tr_term lo), (tr_term hi), (tr_pred g)))
    (extract_exists_ast p)

(** val tr_exists_ast_upstream : pred -> cexp option **)

let tr_exists_ast_upstream p =
  option_map (fun pat ->
    let (y, g) = pat in
    let (lo, hi) = y in EExists ((tr_term lo), (tr_term hi), (tr_pred g)))
    (extract_exists_ast_upstream p)

(** val conj_left : pred -> pred list -> pred **)

let rec conj_left acc = function
| [] -> acc
| c :: cs' -> conj_left (PAnd (acc, c)) cs'

(** val exists_body : pred list -> pred **)

let exists_body = function
| [] -> PTrue
| c :: cs' -> conj_left c cs'

(** val exists_ast_of : term -> term -> pred list -> pred **)

let exists_ast_of lo hi cs =
  PAnd ((PAnd ((PRel (RLe, lo, (TBound 0))), (PRel (RLe, (TBound 0), hi)))),
    (exists_body cs))

(** val exists_goal : pred list -> pred **)

let exists_goal =
  exists_body

(** val exists_goal_upstream : pred list -> pred **)

let exists_goal_upstream cs =
  last cs PTrue

(** val tr_exists_conj : term -> term -> pred list -> cexp **)

let tr_exists_conj lo hi cs =
  match tr_exists_ast (exists_ast_of lo hi cs) with
  | Some e -> e
  | None -> EExists ((tr_term lo), (tr_term hi), (tr_pred (exists_goal cs)))

(** val tr_exists_conj_upstream : term -> term -> pred list -> cexp **)

let tr_exists_conj_upstream lo hi cs =
  match tr_exists_ast_upstream (exists_ast_of lo hi cs) with
  | Some e -> e
  | None ->
    EExists ((tr_term lo), (tr_term hi), (tr_pred (exists_goal_upstream cs)))

type q = { qnum : Zarith_shim.z; qden : Zarith_shim.z }

(** val qeq_bool : q -> q -> bool **)

let qeq_bool x y =
  Zarith_shim.z_eqb (Zarith_shim.z_mul x.qnum y.qden)
    (Zarith_shim.z_mul y.qnum x.qden)

(** val qle_bool : q -> q -> bool **)

let qle_bool x y =
  Zarith_shim.z_leb (Zarith_shim.z_mul x.qnum y.qden)
    (Zarith_shim.z_mul y.qnum x.qden)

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

(** val is_nan : Zarith_shim.z -> Zarith_shim.z -> binary_float -> bool **)

let is_nan _ _ = function
| B754_nan -> true
| _ -> false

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

type f32 = binary_float

type f64 = binary_float

(** val f64_canonical_nan : binary_float0 **)

let f64_canonical_nan =
  B754_nan0 (false, (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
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
    Zarith_shim.z_one))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val f64_of_bits : Zarith_shim.z -> f64 **)

let f64_of_bits z0 =
  b2BSN (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
    (b64_of_bits z0)

(** val bits_of_f64 : f64 -> Zarith_shim.z **)

let bits_of_f64 x =
  bits_of_b64
    (bSN2B (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      f64_canonical_nan x)

(** val f32_of_bits : Zarith_shim.z -> f32 **)

let f32_of_bits z0 =
  b2BSN (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
    (b32_of_bits z0)

(** val b64_div : mode -> f64 -> f64 -> f64 **)

let b64_div m x y =
  bdiv (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) m x y

(** val b64_of_Z : Zarith_shim.z -> f64 **)

let b64_of_Z z0 =
  binary_normalize (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) Mode_NE z0
    Zarith_shim.z_zero false

(** val bf_to_Q :
    Zarith_shim.z -> Zarith_shim.z -> binary_float -> q option **)

let bf_to_Q _ _ = function
| B754_zero _ -> Some { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
| B754_finite (s, m, e) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero e
  then Some { qnum =
         (Zarith_shim.z_mul (cond_Zopp s m) (Zarith_shim.z_pow radix2 e));
         qden = Zarith_shim.z_one }
  else Some { qnum = (cond_Zopp s m); qden =
         ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x)
           (Zarith_shim.z_pow radix2 (Zarith_shim.z_opp e))) }
| _ -> None

(** val is_finite_q :
    Zarith_shim.z -> Zarith_shim.z -> binary_float -> bool **)

let is_finite_q prec emax x =
  match bf_to_Q prec emax x with
  | Some _ -> true
  | None -> false

(** val q_eq :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    binary_float -> binary_float -> bool option **)

let q_eq p1 e1 p2 e2 x y =
  match bf_to_Q p1 e1 x with
  | Some a ->
    (match bf_to_Q p2 e2 y with
     | Some b -> Some (qeq_bool a b)
     | None -> None)
  | None -> None

(** val q_lt :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    binary_float -> binary_float -> bool option **)

let q_lt p1 e1 p2 e2 x y =
  match bf_to_Q p1 e1 x with
  | Some a ->
    (match bf_to_Q p2 e2 y with
     | Some b -> Some (negb (qle_bool b a))
     | None -> None)
  | None -> None

(** val q_trunc : q -> Zarith_shim.z **)

let q_trunc q0 =
  Zarith_shim.z_quot q0.qnum q0.qden

(** val scaled_nd :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let scaled_nd a b k =
  if Zarith_shim.z_leb Zarith_shim.z_zero k
  then ((Zarith_shim.z_mul a
          (Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1
            (Zarith_shim.z_2p Zarith_shim.z_one))) k)),
         b)
  else (a,
         (Zarith_shim.z_mul b
           (Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1
             (Zarith_shim.z_2p Zarith_shim.z_one))) (Zarith_shim.z_opp k))))

(** val scaled :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let scaled a b k =
  let (n0, d) = scaled_nd a b k in Zarith_shim.z_fdiv n0 d

(** val scale_up :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let rec scale_up fuel digits a b k =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> k)
    (fun f ->
    if Zarith_shim.z_ltb (scaled a b k)
         (Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p Zarith_shim.z_one)))
           (Zarith_shim.z_sub digits Zarith_shim.z_one))
    then scale_up f digits a b (Zarith_shim.z_add k Zarith_shim.z_one)
    else k)
    fuel

(** val scale_down :
    int -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let rec scale_down fuel digits a b k =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> k)
    (fun f ->
    if Zarith_shim.z_leb
         (Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p Zarith_shim.z_one))) digits)
         (scaled a b k)
    then scale_down f digits a b (Zarith_shim.z_sub k Zarith_shim.z_one)
    else k)
    fuel

(** val div_rne : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let div_rne n0 d =
  let q0 = Zarith_shim.z_fdiv n0 d in
  let r = Zarith_shim.z_fmod n0 d in
  if Zarith_shim.z_ltb d
       (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r)
  then Zarith_shim.z_add q0 Zarith_shim.z_one
  else if Zarith_shim.z_eqb
            (Zarith_shim.z_mul (Zarith_shim.z_2p Zarith_shim.z_one) r) d
       then if (fun a -> Zarith_shim.z_eqb (Zarith_shim.z_land a Zarith_shim.z_one) Zarith_shim.z_zero)
                 q0
            then q0
            else Zarith_shim.z_add q0 Zarith_shim.z_one
       else q0

(** val sig_round : Zarith_shim.z -> q -> q **)

let sig_round digits q0 =
  let n0 = q0.qnum in
  let d = q0.qden in
  if Zarith_shim.z_eqb n0 Zarith_shim.z_zero
  then { qnum = Zarith_shim.z_zero; qden = Zarith_shim.z_one }
  else let a = Zarith_shim.z_abs n0 in
       let k0 = Zarith_shim.z_zero in
       let k =
         if Zarith_shim.z_leb
              (Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1
                (Zarith_shim.z_2p Zarith_shim.z_one))) digits)
              (scaled a d k0)
         then scale_down (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
                (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                0))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
                digits a d k0
         else scale_up (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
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
                (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                (Stdlib.succ (Stdlib.succ (Stdlib.succ (Stdlib.succ
                0))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))
                digits a d k0
       in
       let (nn, dd) = scaled_nd a d k in
       let m = div_rne nn dd in
       let sm =
         if Zarith_shim.z_ltb n0 Zarith_shim.z_zero
         then Zarith_shim.z_opp m
         else m
       in
       if Zarith_shim.z_leb Zarith_shim.z_zero k
       then { qnum = sm; qden =
              ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x)
                (Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1
                  (Zarith_shim.z_2p Zarith_shim.z_one))) k)) }
       else { qnum =
              (Zarith_shim.z_mul sm
                (Zarith_shim.z_pow (Zarith_shim.z_2p (Zarith_shim.z_2p1
                  (Zarith_shim.z_2p Zarith_shim.z_one)))
                  (Zarith_shim.z_opp k)));
              qden = Zarith_shim.z_one }

(** val print_g12 : q -> q **)

let print_g12 q0 =
  sig_round (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    Zarith_shim.z_one))) q0

(** val c_read_decimal : q -> f64 **)

let c_read_decimal q0 =
  b64_div Mode_NE (b64_of_Z q0.qnum) (b64_of_Z q0.qden)

(** val emit_literal_upstream : f64 -> f64 **)

let emit_literal_upstream l =
  match bf_to_Q (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) l with
  | Some q0 -> c_read_decimal (print_g12 q0)
  | None -> l

(** val emit_literal : f64 -> f64 **)

let emit_literal l =
  l

(** val c_feq : f64 -> f64 -> bool **)

let c_feq x y =
  match bcompare (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
          (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
          (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) x y with
  | Some c ->
    ((fun fEq fLt fGt c -> if c = 0 then fEq () else if c < 0 then fLt () else fGt ())
       (fun _ -> true)
       (fun _ -> false)
       (fun _ -> false)
       c)
  | None -> false

(** val cty_code : cty -> Zarith_shim.z **)

let cty_code = function
| CInt (bits, signed) ->
  (Zarith_shim.z_case
     (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1
     Zarith_shim.z_one)))
     (fun p ->
     Zarith_shim.z_pos_case
       (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1
       Zarith_shim.z_one)))
       (fun p0 ->
       Zarith_shim.z_pos_case
         (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1
         Zarith_shim.z_one)))
         (fun p1 ->
         Zarith_shim.z_pos_case
           (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1
           Zarith_shim.z_one)))
           (fun p2 ->
           Zarith_shim.z_pos_case
             (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1
             Zarith_shim.z_one)))
             (fun p3 ->
             Zarith_shim.z_pos_case
               (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1
               Zarith_shim.z_one)))
               (fun p4 ->
               Zarith_shim.z_pos_case
                 (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1
                 Zarith_shim.z_one)))
                 (fun p5 ->
                 Zarith_shim.z_pos_case
                   (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   Zarith_shim.z_one)))
                   (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   Zarith_shim.z_one)))
                   (fun _ ->
                   if signed
                   then Zarith_shim.z_one
                   else (Zarith_shim.z_2p (Zarith_shim.z_2p1
                          Zarith_shim.z_one)))
                   p5)
                 (fun _ ->
                 if signed
                 then Zarith_shim.z_zero
                 else (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
                 p4)
               (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1
               Zarith_shim.z_one)))
               p3)
             (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1
             Zarith_shim.z_one)))
             p2)
           (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1
           Zarith_shim.z_one)))
           p1)
         (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
         p0)
       (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
       p)
     (fun _ -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))
     bits)
| Gmpz -> (Zarith_shim.z_2p Zarith_shim.z_one)
| CFloat is_double ->
  if is_double
  then (Zarith_shim.z_2p1 (Zarith_shim.z_2p Zarith_shim.z_one))
  else (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))
| RealQ -> (Zarith_shim.z_2p1 Zarith_shim.z_one)
| NanTy -> (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))

(** val flag : Zarith_shim.z -> Zarith_shim.z -> bool **)

let flag =
  (fun a k -> if Zarith_shim.z_ltb k Zarith_shim.z_zero then false else Zarith_shim.z_eqb (Zarith_shim.z_land (Zarith_shim.z_shiftr a k) Zarith_shim.z_one) Zarith_shim.z_one)

(** val block_of :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    -> block **)

let block_of = function
| (p, inits) ->
  let (p0, flags) = p in
  let (base, size) = p0 in
  { b_base = base; b_size = size; b_alive = (flag flags Zarith_shim.z_zero);
  b_readonly = (flag flags Zarith_shim.z_one); b_heap =
  (flag flags (Zarith_shim.z_2p Zarith_shim.z_one)); b_init = (fun o ->
  existsb (Zarith_shim.z_eqb o) inits) }

(** val mem_of :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> mem **)

let mem_of l =
  map block_of l

(** val nth_z : Zarith_shim.z list -> int -> Zarith_shim.z **)

let nth_z l n0 =
  nth n0 l Zarith_shim.z_zero

(** val load_of :
    (Zarith_shim.z * Zarith_shim.z) list -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let load_of vals a _ =
  match find (fun p -> Zarith_shim.z_eqb (fst p) a) vals with
  | Some p -> let (_, v) = p in v
  | None -> Zarith_shim.z_zero

(** val state_of :
    Zarith_shim.z list -> Zarith_shim.z list ->
    (Zarith_shim.z * Zarith_shim.z) list ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> state **)

let state_of vars ptrs vals m =
  { st_var = (nth_z vars); st_ptr = (nth_z ptrs); st_load = (load_of vals);
    st_mem = (mem_of m) }

(** val outcome_code : outcome -> Zarith_shim.z **)

let outcome_code = function
| ONormal -> Zarith_shim.z_zero
| OAbort -> Zarith_shim.z_one
| OUB -> (Zarith_shim.z_2p Zarith_shim.z_one)

(** val tri_code : bool option -> Zarith_shim.z **)

let tri_code = function
| Some b -> if b then Zarith_shim.z_one else Zarith_shim.z_zero
| None -> Zarith_shim.z_opp Zarith_shim.z_one

(** val itv_pair : itv -> Zarith_shim.z * Zarith_shim.z **)

let itv_pair i =
  (i.ilo, i.ihi)

(** val binder_of :
    Zarith_shim.z -> bool -> bool -> (Zarith_shim.z * bool) option **)

let binder_of bits signed = function
| true -> Some (bits, signed)
| false -> None

(** val api_cint_min : Zarith_shim.z -> bool -> Zarith_shim.z **)

let api_cint_min =
  cint_min

(** val api_cint_max : Zarith_shim.z -> bool -> Zarith_shim.z **)

let api_cint_max =
  cint_max

(** val api_in_cint : Zarith_shim.z -> bool -> Zarith_shim.z -> bool **)

let api_in_cint =
  in_cint

(** val api_wrap : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z **)

let api_wrap =
  wrap

(** val api_eval_binop :
    binop -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option **)

let api_eval_binop =
  eval_binop

(** val api_c_div_overflow :
    Zarith_shim.z -> bool -> binop -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_c_div_overflow =
  c_div_overflow

(** val api_itv_add :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let api_itv_add alo ahi blo bhi =
  itv_pair (itv_add { ilo = alo; ihi = ahi } { ilo = blo; ihi = bhi })

(** val api_itv_sub :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let api_itv_sub alo ahi blo bhi =
  itv_pair (itv_sub { ilo = alo; ihi = ahi } { ilo = blo; ihi = bhi })

(** val api_itv_mul :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let api_itv_mul alo ahi blo bhi =
  itv_pair (itv_mul { ilo = alo; ihi = ahi } { ilo = blo; ihi = bhi })

(** val api_itv_quot :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let api_itv_quot alo ahi =
  itv_pair (itv_quot { ilo = alo; ihi = ahi })

(** val api_itv_shl :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z * Zarith_shim.z **)

let api_itv_shl alo ahi blo bhi =
  itv_pair (itv_shl { ilo = alo; ihi = ahi } { ilo = blo; ihi = bhi })

(** val api_itv_shr :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let api_itv_shr alo ahi =
  itv_pair (itv_shr { ilo = alo; ihi = ahi })

(** val api_type_of_itv : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_type_of_itv lo hi =
  cty_code (type_of_itv (Some { ilo = lo; ihi = hi }))

(** val tenv_of :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> tenv **)

let tenv_of vitv ditv =
  { te_var = (fun x ->
    let (l, h) = nth x vitv (Zarith_shim.z_zero, Zarith_shim.z_zero) in
    { ilo = l; ihi = h }); te_deref = (fun x ->
    let (l, h) = nth x ditv (Zarith_shim.z_zero, Zarith_shim.z_zero) in
    { ilo = l; ihi = h }) }

(** val api_interval_of_term :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> term -> (Zarith_shim.z * Zarith_shim.z) option **)

let api_interval_of_term vitv ditv t =
  option_map itv_pair (interval_of_term (tenv_of vitv ditv) [] t)

(** val api_type_of_term :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> term -> Zarith_shim.z **)

let api_type_of_term vitv ditv t =
  cty_code (type_of_term (tenv_of vitv ditv) [] t)

(** val api_machine_eval :
    Zarith_shim.z -> bool -> Zarith_shim.z list -> Zarith_shim.z list ->
    (Zarith_shim.z * Zarith_shim.z) list ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> term -> Zarith_shim.z option **)

let api_machine_eval bits signed vars ptrs vals m t =
  machine_eval bits signed (state_of vars ptrs vals m) [] t

(** val api_rem_type :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let api_rem_type alo ahi blo bhi =
  cty_code (rem_type { ilo = alo; ihi = ahi } { ilo = blo; ihi = bhi })

(** val api_rem_type_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z **)

let api_rem_type_upstream alo ahi blo bhi =
  cty_code
    (rem_type_upstream { ilo = alo; ihi = ahi } { ilo = blo; ihi = bhi })

(** val api_quantif_guard_ok :
    Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_quantif_guard_ok bits signed has_binder llo lhi hlo hhi =
  let (c, b) =
    quantif_guard_types (binder_of bits signed has_binder) { ilo = llo; ihi =
      lhi } { ilo = hlo; ihi = hhi }
  in
  operand_ok c b

(** val api_quantif_guard_ok_upstream :
    Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_quantif_guard_ok_upstream bits signed has_binder llo lhi hlo hhi =
  let (c, b) =
    quantif_guard_types_upstream (binder_of bits signed has_binder) { ilo =
      llo; ihi = lhi } { ilo = hlo; ihi = hhi }
  in
  operand_ok c b

(** val api_range_size_ok :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let api_range_size_ok esz n1lo n1hi n2lo n2hi =
  let (p, b) =
    range_size_types esz { ilo = n1lo; ihi = n1hi } { ilo = n2lo; ihi = n2hi }
  in
  let (c, a) = p in (&&) (operand_ok c a) (operand_ok c b)

(** val api_range_size_ok_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> bool **)

let api_range_size_ok_upstream esz n1lo n1hi n2lo n2hi =
  let (p, b) =
    range_size_types_upstream esz { ilo = n1lo; ihi = n1hi } { ilo = n2lo;
      ihi = n2hi }
  in
  let (c, a) = p in (&&) (operand_ok c a) (operand_ok c b)

(** val lt_of : bool -> ltype **)

let lt_of = function
| true -> LReal
| false -> LInteger

(** val api_arith_translates :
    Zarith_shim.z -> Zarith_shim.z -> bool -> bool -> bool **)

let api_arith_translates lo hi is_real ops_integral =
  match translate_arith_dispatch
          (real_binop_type (Some { ilo = lo; ihi = hi }) (lt_of is_real)
            ops_integral)
          (lt_of is_real) with
  | Some _ -> true
  | None -> false

(** val api_arith_translates_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool -> bool -> bool **)

let api_arith_translates_upstream lo hi is_real ops_integral =
  match translate_arith_dispatch
          (real_binop_type_upstream (Some { ilo = lo; ihi = hi })
            (lt_of is_real) ops_integral)
          (lt_of is_real) with
  | Some _ -> true
  | None -> false

(** val lk_of : Zarith_shim.z -> lval_kind **)

let lk_of k =
  if Zarith_shim.z_eqb k Zarith_shim.z_zero
  then LvVar
  else if Zarith_shim.z_eqb k Zarith_shim.z_one then LvField else LvBitfield

(** val api_gmp_init_ok : Zarith_shim.z -> Zarith_shim.z -> bool -> bool **)

let api_gmp_init_ok lk bits signed =
  match gmp_init_verified (lk_of lk) (CInt (bits, signed)) with
  | Some _ -> true
  | None -> false

(** val api_gmp_init_ok_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool -> bool **)

let api_gmp_init_ok_upstream lk bits signed =
  match gmp_init_upstream (lk_of lk) (CInt (bits, signed)) with
  | Some _ -> true
  | None -> false

(** val api_eval_term :
    Zarith_shim.z list -> Zarith_shim.z list ->
    (Zarith_shim.z * Zarith_shim.z) list ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> term -> Zarith_shim.z option **)

let api_eval_term vars ptrs vals m t =
  eval_term (state_of vars ptrs vals m) [] t

(** val api_eval_pred :
    Zarith_shim.z list -> Zarith_shim.z list ->
    (Zarith_shim.z * Zarith_shim.z) list ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> pred -> Zarith_shim.z **)

let api_eval_pred vars ptrs vals m p =
  tri_code (eval_pred (state_of vars ptrs vals m) [] p)

(** val api_rac_exec :
    Zarith_shim.z list -> Zarith_shim.z list ->
    (Zarith_shim.z * Zarith_shim.z) list ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> pred -> Zarith_shim.z **)

let api_rac_exec vars ptrs vals m p =
  outcome_code (rac_exec (state_of vars ptrs vals m) p)

(** val api_rac_exec_typed :
    (Zarith_shim.z * Zarith_shim.z) list -> (Zarith_shim.z * Zarith_shim.z)
    list -> Zarith_shim.z list -> Zarith_shim.z list ->
    (Zarith_shim.z * Zarith_shim.z) list ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> pred -> Zarith_shim.z **)

let api_rac_exec_typed vitv ditv vars ptrs vals m p =
  outcome_code
    (rac_exec_typed (tenv_of vitv ditv) (state_of vars ptrs vals m) p)

(** val api_rac_exec_regs_upstream :
    Zarith_shim.z list -> Zarith_shim.z list ->
    (Zarith_shim.z * Zarith_shim.z) list ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> pred -> Zarith_shim.z **)

let api_rac_exec_regs_upstream vars ptrs vals m p =
  outcome_code (rac_exec_regs_upstream (state_of vars ptrs vals m) p)

(** val api_rac_exec_init_upstream :
    Zarith_shim.z list -> Zarith_shim.z list ->
    (Zarith_shim.z * Zarith_shim.z) list ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> pred -> Zarith_shim.z **)

let api_rac_exec_init_upstream vars ptrs vals m p =
  outcome_code (rac_exec_init_upstream (state_of vars ptrs vals m) p)

(** val res_code : res -> Zarith_shim.z * Zarith_shim.z **)

let res_code = function
| RVal v -> (Zarith_shim.z_zero, v)
| RAbort -> (Zarith_shim.z_one, Zarith_shim.z_zero)
| RUB -> ((Zarith_shim.z_2p Zarith_shim.z_one), Zarith_shim.z_zero)

(** val api_rac_forall :
    Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> term -> term ->
    pred -> Zarith_shim.z * Zarith_shim.z **)

let api_rac_forall bits signed has_binder llo lhi hlo hhi vars lo hi body =
  res_code
    (eval_cexp (state_of vars [] [] []) []
      (tr_forall_typed (binder_of bits signed has_binder) { ilo = llo; ihi =
        lhi } { ilo = hlo; ihi = hhi } lo hi body))

(** val api_rac_forall_upstream :
    Zarith_shim.z -> bool -> bool -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z list -> term -> term ->
    pred -> Zarith_shim.z * Zarith_shim.z **)

let api_rac_forall_upstream bits signed has_binder llo lhi hlo hhi vars lo hi body =
  res_code
    (eval_cexp (state_of vars [] [] []) []
      (tr_forall_upstream (binder_of bits signed has_binder) { ilo = llo;
        ihi = lhi } { ilo = hlo; ihi = hhi } lo hi body))

(** val api_rac_valid_range :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> int -> term -> term -> Zarith_shim.z * Zarith_shim.z **)

let api_rac_valid_range esz n1lo n1hi n2lo n2hi vars ptrs m x lo hi =
  res_code
    (eval_cexp (state_of vars ptrs [] m) []
      (tr_mem_typed MValid x esz { ilo = n1lo; ihi = n1hi } { ilo = n2lo;
        ihi = n2hi } lo hi))

(** val api_rac_valid_range_upstream :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z list ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> int -> term -> term -> Zarith_shim.z * Zarith_shim.z **)

let api_rac_valid_range_upstream esz n1lo n1hi n2lo n2hi vars ptrs m x lo hi =
  res_code
    (eval_cexp (state_of vars ptrs [] m) []
      (tr_mem_upstream MValid x esz { ilo = n1lo; ihi = n1hi } { ilo = n2lo;
        ihi = n2hi } lo hi))

(** val api_rac_exists_conj :
    Zarith_shim.z list -> term -> term -> pred list ->
    Zarith_shim.z * Zarith_shim.z **)

let api_rac_exists_conj vars lo hi cs =
  res_code (eval_cexp (state_of vars [] [] []) [] (tr_exists_conj lo hi cs))

(** val api_rac_exists_conj_upstream :
    Zarith_shim.z list -> term -> term -> pred list ->
    Zarith_shim.z * Zarith_shim.z **)

let api_rac_exists_conj_upstream vars lo hi cs =
  res_code
    (eval_cexp (state_of vars [] [] []) [] (tr_exists_conj_upstream lo hi cs))

(** val api_rac_exists_ast :
    Zarith_shim.z list -> pred -> (Zarith_shim.z * Zarith_shim.z) option **)

let api_rac_exists_ast vars p =
  option_map (fun e -> res_code (eval_cexp (state_of vars [] [] []) [] e))
    (tr_exists_ast p)

(** val api_rac_exists_ast_upstream :
    Zarith_shim.z list -> pred -> (Zarith_shim.z * Zarith_shim.z) option **)

let api_rac_exists_ast_upstream vars p =
  option_map (fun e -> res_code (eval_cexp (state_of vars [] [] []) [] e))
    (tr_exists_ast_upstream p)

(** val api_sem_valid :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_sem_valid m a n0 =
  sem_valid (mem_of m) a n0

(** val api_sem_valid_read :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_sem_valid_read m a n0 =
  sem_valid_read (mem_of m) a n0

(** val api_sem_initialized :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_sem_initialized m a n0 =
  sem_initialized (mem_of m) a n0

(** val api_rac_valid :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_rac_valid m a n0 =
  rac_valid (mem_of m) a n0

(** val api_rac_valid_read :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_rac_valid_read m a n0 =
  rac_valid_read (mem_of m) a n0

(** val api_rac_initialized :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_rac_initialized m a n0 =
  rac_initialized (mem_of m) a n0

(** val api_rac_initialized_upstream :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_rac_initialized_upstream m a n0 =
  rac_initialized_upstream (mem_of m) a n0

(** val api_base_addr :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> Zarith_shim.z -> Zarith_shim.z option **)

let api_base_addr m a =
  rt_base_addr (mem_of m) a

(** val api_offset :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> Zarith_shim.z -> Zarith_shim.z option **)

let api_offset m a =
  rt_offset (mem_of m) a

(** val api_block_length :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> Zarith_shim.z -> Zarith_shim.z option **)

let api_block_length m a =
  rt_block_length (mem_of m) a

(** val api_freeable :
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> Zarith_shim.z -> bool **)

let api_freeable m a =
  rt_freeable (mem_of m) a

(** val api_separated :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_separated =
  sem_separated

(** val api_clamp_size : Zarith_shim.z -> Zarith_shim.z **)

let api_clamp_size =
  clamp_size

(** val api_slice_valid :
    Zarith_shim.z list ->
    (((Zarith_shim.z * Zarith_shim.z) * Zarith_shim.z) * Zarith_shim.z list)
    list -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_slice_valid keep m a n0 =
  sem_valid (slice (fun b -> existsb (Zarith_shim.z_eqb b) keep) (mem_of m)) a
    n0

(** val api_temporal_reuse :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> bool * bool **)

let api_temporal_reuse clock base size =
  let m0 = { t_blocks = []; t_clock = clock } in
  let (m1, p_old) = t_alloc m0 base size in
  let m2 = t_free m1 base in
  let (m3, p_new) = t_alloc m2 base size in
  ((t_valid m3 p_new), (t_dangling m3 p_old))

(** val api_shadow_access_ok : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_shadow_access_ok =
  shadow_word_access_ok

(** val api_shadow_access_ok_upstream :
    Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_shadow_access_ok_upstream =
  shadow_word_access_ok_upstream

(** val q_pair : q -> Zarith_shim.z * Zarith_shim.z **)

let q_pair q0 =
  (q0.qnum, q0.qden)

(** val api_f64_to_q :
    Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option **)

let api_f64_to_q bits =
  option_map q_pair
    (bf_to_Q (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      (f64_of_bits bits))

(** val api_f32_to_q :
    Zarith_shim.z -> (Zarith_shim.z * Zarith_shim.z) option **)

let api_f32_to_q bits =
  option_map q_pair
    (bf_to_Q (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
      (f32_of_bits bits))

(** val api_f64_eq_real : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_f64_eq_real a b =
  tri_code
    (q_eq (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      (f64_of_bits a) (f64_of_bits b))

(** val api_f64_lt_real : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_f64_lt_real a b =
  tri_code
    (q_lt (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
      (f64_of_bits a) (f64_of_bits b))

(** val api_f64_is_finite : Zarith_shim.z -> bool **)

let api_f64_is_finite a =
  is_finite_q (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
    (f64_of_bits a)

(** val api_f64_is_nan : Zarith_shim.z -> bool **)

let api_f64_is_nan a =
  is_nan (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
    (f64_of_bits a)

(** val api_q_trunc : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let api_q_trunc num den =
  q_trunc { qnum = num; qden =
    ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x) den) }

(** val api_print_g12 :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z * Zarith_shim.z **)

let api_print_g12 num den =
  q_pair
    (print_g12 { qnum = num; qden =
      ((fun x -> Zarith_shim.z_max Zarith_shim.z_one x) den) })

(** val api_emit_literal : Zarith_shim.z -> Zarith_shim.z **)

let api_emit_literal bits =
  bits_of_f64 (emit_literal (f64_of_bits bits))

(** val api_emit_literal_upstream : Zarith_shim.z -> Zarith_shim.z **)

let api_emit_literal_upstream bits =
  bits_of_f64 (emit_literal_upstream (f64_of_bits bits))

(** val api_c_feq : Zarith_shim.z -> Zarith_shim.z -> bool **)

let api_c_feq a b =
  c_feq (f64_of_bits a) (f64_of_bits b)
