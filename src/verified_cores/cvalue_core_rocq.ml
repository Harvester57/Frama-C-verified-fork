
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

(** val app : 'a1 list -> 'a1 list -> 'a1 list **)

let rec app l m =
  match l with
  | [] -> m
  | a :: l1 -> a :: (app l1 m)



(** val eqb : bool -> bool -> bool **)

let eqb b1 b2 =
  if b1 then b2 else if b2 then false else true

module Nat =
 struct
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
 end

(** val map : ('a1 -> 'a2) -> 'a1 list -> 'a2 list **)

let rec map f = function
| [] -> []
| a :: l0 -> (f a) :: (map f l0)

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

(** val ediv_eucl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let ediv_eucl a b =
  if Zarith_shim.z_gtb b Zarith_shim.z_zero
  then Zarith_shim.z_fdiv a b
  else if Zarith_shim.z_ltb b Zarith_shim.z_zero
       then Zarith_shim.z_opp (Zarith_shim.z_fdiv a (Zarith_shim.z_opp b))
       else Zarith_shim.z_zero

(** val erem_eucl : Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let erem_eucl a b =
  if Zarith_shim.z_gtb b Zarith_shim.z_zero
  then Zarith_shim.z_fmod a b
  else if Zarith_shim.z_ltb b Zarith_shim.z_zero
       then Zarith_shim.z_fmod a (Zarith_shim.z_opp b)
       else a

(** val z_cast : Zarith_shim.z -> bool -> Zarith_shim.z -> Zarith_shim.z **)

let z_cast size signed v =
  let factor = Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) size in
  if signed
  then let mask0 =
         Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub size Zarith_shim.z_one)
       in
       Zarith_shim.z_sub
         (Zarith_shim.z_fmod (Zarith_shim.z_add v mask0) factor) mask0
  else Zarith_shim.z_fmod v factor

(** val option_map : ('a1 -> 'a2) -> 'a1 option -> 'a2 option **)

let option_map f = function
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
       let mn' = option_map (fun a -> round_up_to_r a r' m) mn in
       let mx' = option_map (fun b -> round_down_to_r b r' m) mx in
       make_or_bottom mn' mx' r' m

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

(** val inject :
    Zarith_shim.z -> Zarith_shim.z -> bool -> flt -> flt -> fval or_bottom0 **)

let inject prec emax has_nan lo hi =
  if (||) ((fun _ _ -> Float_shim.f_is_nan) prec emax lo)
       ((fun _ _ -> Float_shim.f_is_nan) prec emax hi)
  then Bottom0
  else if flt_leb prec emax lo hi
       then Value0 (FItv (lo, hi, has_nan))
       else Bottom0

(** val top0 : Zarith_shim.z -> Zarith_shim.z -> fval **)

let top0 prec emax =
  FItv ((flt_neg_inf prec emax), (flt_pos_inf prec emax), true)

(** val top_finite : Zarith_shim.z -> Zarith_shim.z -> fval **)

let top_finite prec emax =
  FItv ((flt_min_fin prec emax), (Float_shim.f_max_fin prec emax), false)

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

type base_validity =
| VInvalid
| VEmpty
| VKnown of Zarith_shim.z * Zarith_shim.z
| VUnknown of Zarith_shim.z * Zarith_shim.z * Zarith_shim.z
| VVariable of bool * Zarith_shim.z * Zarith_shim.z

(** val is_weak_validity : base_validity -> bool **)

let is_weak_validity = function
| VVariable (weak, _, _) -> weak
| _ -> false

type 'a cval_or_bottom =
| CVBot
| CVVal of 'a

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

(** val eval_crel_bool : crel -> Zarith_shim.z -> Zarith_shim.z -> bool **)

let eval_crel_bool r x y =
  match r with
  | CLt -> Zarith_shim.z_ltb x y
  | CLe -> Zarith_shim.z_leb x y
  | CGt -> Zarith_shim.z_ltb y x
  | CGe -> Zarith_shim.z_leb y x
  | CEq -> Zarith_shim.z_eqb x y
  | CNe -> negb (Zarith_shim.z_eqb x y)

type ctruth =
| CTTrue
| CTFalse
| CTUnknown

(** val ctruth_of_ival : truth -> ctruth **)

let ctruth_of_ival = function
| True -> CTTrue
| False -> CTFalse
| Unknown -> CTUnknown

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

type base_env = base_id -> base_validity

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

type unop =
| UNeg
| UBNot
| ULNot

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

(** val is_subset_aux : int_set -> int_set -> bool **)

let rec is_subset_aux s1 s2 =
  match s1 with
  | [] -> true
  | x :: xs ->
    let rec go = function
    | [] -> false
    | y :: ys ->
      if Zarith_shim.z_ltb x y
      then false
      else if Zarith_shim.z_eqb x y then is_subset_aux xs ys else go ys
    in go s2

(** val is_subset : int_set -> int_set -> bool **)

let is_subset =
  is_subset_aux

(** val is_union : int_set -> int_set -> int_set **)

let rec is_union = function
| [] -> (fun s2 -> s2)
| x :: xs ->
  let rec go = function
  | [] -> x :: xs
  | y :: ys ->
    if Zarith_shim.z_ltb x y
    then x :: (is_union xs (y :: ys))
    else if Zarith_shim.z_eqb x y then x :: (is_union xs ys) else y :: (go ys)
  in go

(** val is_inter : int_set -> int_set -> int_set **)

let rec is_inter = function
| [] -> (fun _ -> [])
| x :: xs ->
  let rec go = function
  | [] -> []
  | y :: ys ->
    if Zarith_shim.z_ltb x y
    then is_inter xs (y :: ys)
    else if Zarith_shim.z_eqb x y then x :: (is_inter xs ys) else go ys
  in go

(** val is_filter : (Zarith_shim.z -> bool) -> int_set -> int_set **)

let is_filter =
  filter

(** val is_map : (Zarith_shim.z -> Zarith_shim.z) -> int_set -> int_set **)

let is_map f s =
  is_of_list (map f s)

(** val is_map2 :
    (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> int_set -> int_set ->
    int_set **)

let is_map2 f s1 s2 =
  is_of_list (flat_map (fun x -> map (fun y -> f x y) s2) s1)

(** val is_min : int_set -> Zarith_shim.z option **)

let is_min = function
| [] -> None
| x :: _ -> Some x

(** val is_last : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec is_last d = function
| [] -> d
| x :: xs -> is_last x xs

(** val is_max : int_set -> Zarith_shim.z option **)

let is_max = function
| [] -> None
| x :: xs -> Some (is_last x xs)

(** val is_intersects : int_set -> int_set -> bool **)

let is_intersects s1 s2 =
  match is_inter s1 s2 with
  | [] -> false
  | _ :: _ -> true

(** val is_eqb : int_set -> int_set -> bool **)

let rec is_eqb s1 s2 =
  match s1 with
  | [] -> (match s2 with
           | [] -> true
           | _ :: _ -> false)
  | x :: xs ->
    (match s2 with
     | [] -> false
     | y :: ys -> (&&) (Zarith_shim.z_eqb x y) (is_eqb xs ys))

(** val is_cardinal_zero_or_one : int_set -> bool **)

let is_cardinal_zero_or_one = function
| [] -> true
| _ :: l -> (match l with
             | [] -> true
             | _ :: _ -> false)

(** val is_contains_non_zero : int_set -> bool **)

let is_contains_non_zero s =
  existsb (fun z0 -> negb (Zarith_shim.z_eqb z0 Zarith_shim.z_zero)) s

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

(** val gen_arith : int -> Zarith_shim.z -> Zarith_shim.z -> int_set **)

let rec gen_arith n0 cur step =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> cur :: (gen_arith k (Zarith_shim.z_add cur step) step))
    n0

(** val is_of_itv_opt : Zarith_shim.z -> itv -> int_set option **)

let is_of_itv_opt sc t =
  match t.min with
  | Some a ->
    (match t.max with
     | Some b ->
       let m = t.modu in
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

(** val neg : itv -> itv **)

let neg t =
  { min = (option_map Zarith_shim.z_opp t.max); max =
    (option_map Zarith_shim.z_opp t.min); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_opp t.rem) t.modu); modu = t.modu }

(** val abs : itv -> itv **)

let abs t =
  match t.min with
  | Some mn ->
    if Zarith_shim.z_geb mn Zarith_shim.z_zero
    then t
    else (match t.max with
          | Some mx ->
            if Zarith_shim.z_leb mx Zarith_shim.z_zero
            then neg t
            else let m =
                   Zarith_shim.z_gcd t.modu (Zarith_shim.z_add t.rem t.rem)
                 in
                 let r = Zarith_shim.z_fmod t.rem m in
                 { min = (Some (round_up_to_r Zarith_shim.z_zero r m)); max =
                 (Some
                 (round_down_to_r
                   (Zarith_shim.z_max (Zarith_shim.z_opp mn) mx) r m));
                 rem = r; modu = m }
          | None ->
            let m = Zarith_shim.z_gcd t.modu (Zarith_shim.z_add t.rem t.rem)
            in
            let r = Zarith_shim.z_fmod t.rem m in
            { min = (Some (round_up_to_r Zarith_shim.z_zero r m)); max = None;
            rem = r; modu = m })
  | None ->
    (match t.max with
     | Some mx ->
       if Zarith_shim.z_leb mx Zarith_shim.z_zero
       then neg t
       else let m = Zarith_shim.z_gcd t.modu (Zarith_shim.z_add t.rem t.rem)
            in
            let r = Zarith_shim.z_fmod t.rem m in
            { min = (Some (round_up_to_r Zarith_shim.z_zero r m)); max = None;
            rem = r; modu = m }
     | None ->
       let m = Zarith_shim.z_gcd t.modu (Zarith_shim.z_add t.rem t.rem) in
       let r = Zarith_shim.z_fmod t.rem m in
       { min = (Some (round_up_to_r Zarith_shim.z_zero r m)); max = None;
       rem = r; modu = m })

(** val add_singleton_int : Zarith_shim.z -> itv -> itv **)

let add_singleton_int i t =
  { min = (option_map (Zarith_shim.z_add i) t.min); max =
    (option_map (Zarith_shim.z_add i) t.max); rem =
    (Zarith_shim.z_fmod (Zarith_shim.z_add i t.rem) t.modu); modu = t.modu }

(** val add : itv -> itv -> itv **)

let add t1 t2 =
  let m = Zarith_shim.z_gcd t1.modu t2.modu in
  let r = Zarith_shim.z_fmod (Zarith_shim.z_add t1.rem t2.rem) m in
  let mn = opt_map2 Zarith_shim.z_add t1.min t2.min in
  let mx = opt_map2 Zarith_shim.z_add t1.max t2.max in
  { min = mn; max = mx; rem = r; modu = m }

(** val sub : itv -> itv -> itv **)

let sub t1 t2 =
  add t1 (neg t2)

(** val scale : Zarith_shim.z -> itv -> itv **)

let scale f t =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then inject_singleton Zarith_shim.z_zero
  else if Zarith_shim.z_gtb f Zarith_shim.z_zero
       then let m = Zarith_shim.z_mul f t.modu in
            { min = (option_map (Zarith_shim.z_mul f) t.min); max =
            (option_map (Zarith_shim.z_mul f) t.max); rem =
            (Zarith_shim.z_fmod (Zarith_shim.z_mul f t.rem) m); modu = m }
       else let m = Zarith_shim.z_opp (Zarith_shim.z_mul f t.modu) in
            { min = (option_map (Zarith_shim.z_mul f) t.max); max =
            (option_map (Zarith_shim.z_mul f) t.min); rem =
            (Zarith_shim.z_fmod (Zarith_shim.z_mul f t.rem) m); modu = m }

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

(** val div : itv -> itv -> itv or_bottom **)

let div x y =
  div_generic Zarith_shim.z_quot x y

(** val ediv : itv -> itv -> itv or_bottom **)

let ediv x y =
  div_generic ediv_eucl x y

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

(** val complement_under :
    Zarith_shim.z -> Zarith_shim.z -> itv -> itv or_bottom **)

let complement_under lo hi t =
  let mk_rng = fun a b ->
    if Zarith_shim.z_leb a b
    then Value (inject_range (Some a) (Some b))
    else Bottom
  in
  (match t.min with
   | Some b ->
     (match t.max with
      | Some e ->
        let delta_min = Zarith_shim.z_sub b lo in
        let delta_max = Zarith_shim.z_sub hi e in
        if Zarith_shim.z_leb delta_min delta_max
        then mk_rng
               (Zarith_shim.z_max lo (Zarith_shim.z_add e Zarith_shim.z_one))
               hi
        else mk_rng lo
               (Zarith_shim.z_min hi (Zarith_shim.z_sub b Zarith_shim.z_one))
      | None ->
        mk_rng lo
          (Zarith_shim.z_min hi (Zarith_shim.z_sub b Zarith_shim.z_one)))
   | None ->
     (match t.max with
      | Some e ->
        mk_rng (Zarith_shim.z_max lo (Zarith_shim.z_add e Zarith_shim.z_one))
          hi
      | None -> Bottom))

(** val cast : Zarith_shim.z -> bool -> itv -> itv **)

let cast size signed t =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then top
  else let factor =
         Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) size
       in
       let mask0 =
         Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub size Zarith_shim.z_one)
       in
       let best_effort =
         let m = Zarith_shim.z_gcd factor t.modu in
         let r = Zarith_shim.z_fmod t.rem m in
         let lo =
           if signed then Zarith_shim.z_opp mask0 else Zarith_shim.z_zero
         in
         let hi =
           if signed
           then Zarith_shim.z_sub mask0 Zarith_shim.z_one
           else Zarith_shim.z_sub factor Zarith_shim.z_one
         in
         { min = (Some (round_up_to_r lo r m)); max = (Some
         (round_down_to_r hi r m)); rem = r; modu = m }
       in
       (match t.min with
        | Some mn ->
          (match t.max with
           | Some mx ->
             let hb_mn =
               if signed
               then Zarith_shim.z_fdiv (Zarith_shim.z_add mn mask0) factor
               else Zarith_shim.z_fdiv mn factor
             in
             let hb_mx =
               if signed
               then Zarith_shim.z_fdiv (Zarith_shim.z_add mx mask0) factor
               else Zarith_shim.z_fdiv mx factor
             in
             if Zarith_shim.z_eqb hb_mn hb_mx
             then if Zarith_shim.z_eqb hb_mn Zarith_shim.z_zero
                  then t
                  else let mn' = z_cast size signed mn in
                       let mx' = z_cast size signed mx in
                       let r' = Zarith_shim.z_fmod mn' t.modu in
                       { min = (Some mn'); max = (Some mx'); rem = r'; modu =
                       t.modu }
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

let bitwise_signed_not t =
  add_singleton_int (Zarith_shim.z_opp Zarith_shim.z_one) (neg t)

(** val bitwise_unsigned_not : Zarith_shim.z -> itv -> itv **)

let bitwise_unsigned_not size t =
  cast size false (bitwise_signed_not t)

(** val is_singleton_val : itv -> Zarith_shim.z option **)

let is_singleton_val t =
  match t.min with
  | Some a ->
    (match t.max with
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
     | Value res -> res)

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
   | Value res -> res)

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

let is_zero_singleton t =
  match is_singleton_val t with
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
                              (mul lhs { min = (Some fmin); max = (Some fmax);
                                rem = Zarith_shim.z_zero; modu = fmin })
                         else Value
                                (mul lhs { min = (Some fmin); max = None;
                                  rem = Zarith_shim.z_zero; modu = fmin })
                  | None ->
                    Value
                      (mul lhs { min = (Some fmin); max = None; rem =
                        Zarith_shim.z_zero; modu = fmin }))
          | None -> Value top)

(** val shift_right_exact : itv -> Zarith_shim.z -> itv **)

let shift_right_exact lhs s =
  let mn = option_map (fun a -> Zarith_shim.z_shiftr a s) lhs.min in
  let mx = option_map (fun b -> Zarith_shim.z_shiftr b s) lhs.max in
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
              option_map (fun a ->
                if Zarith_shim.z_ltb a Zarith_shim.z_zero
                then Zarith_shim.z_shiftr a shift_cap
                else Zarith_shim.z_zero) lhs.min
            in
            let mx =
              option_map (fun b ->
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
                           option_map (fun a ->
                             if Zarith_shim.z_ltb a Zarith_shim.z_zero
                             then Zarith_shim.z_shiftr a ymin
                             else Zarith_shim.z_shiftr a ymax) lhs.min
                         in
                         let mx =
                           option_map (fun b ->
                             if Zarith_shim.z_ltb b Zarith_shim.z_zero
                             then Zarith_shim.z_shiftr b ymax
                             else Zarith_shim.z_shiftr b ymin) lhs.max
                         in
                         Value (inject_range mn mx)
                    else let mn =
                           option_map (fun a ->
                             if Zarith_shim.z_ltb a Zarith_shim.z_zero
                             then Zarith_shim.z_shiftr a ymin
                             else Zarith_shim.z_zero) lhs.min
                         in
                         let mx =
                           option_map (fun b ->
                             if Zarith_shim.z_ltb b Zarith_shim.z_zero
                             then Zarith_shim.z_opp Zarith_shim.z_one
                             else Zarith_shim.z_shiftr b ymin) lhs.max
                         in
                         Value (inject_range mn mx)
             | None ->
               let mn =
                 option_map (fun a ->
                   if Zarith_shim.z_ltb a Zarith_shim.z_zero
                   then Zarith_shim.z_shiftr a ymin
                   else Zarith_shim.z_zero) lhs.min
               in
               let mx =
                 option_map (fun b ->
                   if Zarith_shim.z_ltb b Zarith_shim.z_zero
                   then Zarith_shim.z_opp Zarith_shim.z_one
                   else Zarith_shim.z_shiftr b ymin) lhs.max
               in
               Value (inject_range mn mx))
     | None -> Value top)

(** val extract_bits : Zarith_shim.z -> Zarith_shim.z -> itv -> itv **)

let extract_bits start stop t =
  if (||) (Zarith_shim.z_ltb start Zarith_shim.z_zero)
       (Zarith_shim.z_ltb stop start)
  then top
  else let width =
         Zarith_shim.z_add (Zarith_shim.z_sub stop start) Zarith_shim.z_one
       in
       let shifted =
         match shift_right t (inject_singleton start) with
         | Bottom -> top
         | Value s -> s
       in
       if Zarith_shim.z_leb width shift_cap
       then cast width false shifted
       else (match shifted.min with
             | Some a ->
               (match shifted.max with
                | Some b ->
                  if Zarith_shim.z_geb a Zarith_shim.z_zero
                  then inject_range (Some Zarith_shim.z_zero) (Some b)
                  else inject_range (Some Zarith_shim.z_zero) None
                | None -> inject_range (Some Zarith_shim.z_zero) None)
             | None -> inject_range (Some Zarith_shim.z_zero) None)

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
  | Lt -> narrow l (inject_range None (option_map Zarith_shim.z_pred r.max))
  | Le -> narrow l (inject_range None r.max)
  | Gt -> narrow l (inject_range (option_map Zarith_shim.z_succ r.min) None)
  | Ge -> narrow l (inject_range r.min None)
  | Eq -> narrow l r
  | Ne -> diff_if_one l r

(** val infty_lt0 : Zarith_shim.z option -> bool **)

let infty_lt0 = function
| Some a -> Zarith_shim.z_ltb a Zarith_shim.z_zero
| None -> true

(** val infty_div :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z option **)

let infty_div a b =
  match a with
  | Some va ->
    (match b with
     | Some vb -> Some (ediv_eucl va vb)
     | None -> Some Zarith_shim.z_zero)
  | None -> None

(** val infty_neg : Zarith_shim.z option -> Zarith_shim.z option **)

let infty_neg o =
  option_map Zarith_shim.z_opp o

(** val backward_mult_pos_left :
    Zarith_shim.z -> Zarith_shim.z option -> itv -> itv **)

let backward_mult_pos_left min_right max_right result =
  let min_res = result.min in
  let max_res = result.max in
  let min_left =
    infty_div min_res
      (if infty_lt0 min_res then Some min_right else max_right)
  in
  let max_left =
    infty_div max_res
      (if infty_lt0 max_res then max_right else Some min_right)
  in
  inject_range min_left max_left

(** val backward_mult_neg_left :
    Zarith_shim.z option -> Zarith_shim.z -> itv -> itv **)

let backward_mult_neg_left min_right max_right result =
  backward_mult_pos_left (Zarith_shim.z_opp max_right) (infty_neg min_right)
    (neg result)

(** val backward_mult_int_left : itv -> itv -> itv option or_bottom **)

let backward_mult_int_left right result =
  match right.min with
  | Some a ->
    (match right.max with
     | Some b ->
       if Zarith_shim.z_gtb a b
       then Bottom
       else if (&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
                 (Zarith_shim.z_eqb b Zarith_shim.z_zero)
            then if mem Zarith_shim.z_zero result then Value None else Bottom
            else if Zarith_shim.z_gtb a Zarith_shim.z_zero
                 then Value (Some (backward_mult_pos_left a (Some b) result))
                 else if Zarith_shim.z_geb a Zarith_shim.z_zero
                      then if mem Zarith_shim.z_zero result
                           then Value None
                           else Value (Some
                                  (backward_mult_pos_left Zarith_shim.z_one
                                    (Some b) result))
                      else if Zarith_shim.z_ltb b Zarith_shim.z_zero
                           then Value (Some
                                  (backward_mult_neg_left (Some a) b result))
                           else if Zarith_shim.z_eqb b Zarith_shim.z_zero
                                then if mem Zarith_shim.z_zero result
                                     then Value None
                                     else Value (Some
                                            (backward_mult_neg_left (Some a)
                                              (Zarith_shim.z_opp
                                              Zarith_shim.z_one) result))
                                else if mem Zarith_shim.z_zero result
                                     then Value None
                                     else Value (Some
                                            (join
                                              (backward_mult_pos_left
                                                Zarith_shim.z_one (Some b)
                                                result)
                                              (backward_mult_neg_left (Some a)
                                                (Zarith_shim.z_opp
                                                Zarith_shim.z_one) result)))
     | None ->
       if Zarith_shim.z_gtb a Zarith_shim.z_zero
       then Value (Some (backward_mult_pos_left a None result))
       else if Zarith_shim.z_geb a Zarith_shim.z_zero
            then if mem Zarith_shim.z_zero result
                 then Value None
                 else Value (Some
                        (backward_mult_pos_left Zarith_shim.z_one None result))
            else if mem Zarith_shim.z_zero result
                 then Value None
                 else Value (Some
                        (join
                          (backward_mult_pos_left Zarith_shim.z_one None
                            result)
                          (backward_mult_neg_left (Some a) (Zarith_shim.z_opp
                            Zarith_shim.z_one) result))))
  | None ->
    (match right.max with
     | Some b ->
       if Zarith_shim.z_ltb b Zarith_shim.z_zero
       then Value (Some (backward_mult_neg_left None b result))
       else if Zarith_shim.z_eqb b Zarith_shim.z_zero
            then if mem Zarith_shim.z_zero result
                 then Value None
                 else Value (Some
                        (backward_mult_neg_left None (Zarith_shim.z_opp
                          Zarith_shim.z_one) result))
            else if mem Zarith_shim.z_zero result
                 then Value None
                 else Value (Some
                        (join
                          (backward_mult_pos_left Zarith_shim.z_one (Some b)
                            result)
                          (backward_mult_neg_left None (Zarith_shim.z_opp
                            Zarith_shim.z_one) result)))
     | None -> Value None)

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

(** val backward_cast_narrow_gen :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval
    -> fval or_bottom0 **)

let backward_cast_narrow_gen p1 e1 p2 e2 = function
| FNaN -> Value0 FNaN
| FItv (lo, hi, hn) ->
  let lo' = Float_shim.f_conv p2 e2 p1 e1 Float_shim.UP lo in
  let hi' = Float_shim.f_conv p2 e2 p1 e1 Float_shim.DN hi in
  if flt_leb p1 e1 lo' hi'
  then Value0 (FItv (lo', hi', hn))
  else if hn then Value0 FNaN else Bottom0

(** val backward_cast_s2d : fval -> fval or_bottom0 **)

let backward_cast_s2d v =
  backward_cast_narrow_gen (prec_of Single) (emax_of Single) (prec_of Double)
    (emax_of Double) v

(** val backward_cast_widen_gen :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval
    -> fval or_bottom0 **)

let backward_cast_widen_gen p1 e1 p2 e2 = function
| FNaN -> Value0 FNaN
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
  Value0 (FItv (lo', hi', hn))

(** val backward_cast_d2s : fval -> fval or_bottom0 **)

let backward_cast_d2s v =
  backward_cast_widen_gen (prec_of Single) (emax_of Single) (prec_of Double)
    (emax_of Double) v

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

let min_int signed size =
  if signed
  then Zarith_shim.z_opp
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub size Zarith_shim.z_one))
  else Zarith_shim.z_zero

(** val max_int : bool -> Zarith_shim.z -> Zarith_shim.z **)

let max_int signed size =
  if signed
  then Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
           (Zarith_shim.z_sub size Zarith_shim.z_one))
         Zarith_shim.z_one
  else Zarith_shim.z_sub
         (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one) size)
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

let cast_float_to_int prec emax signed size v =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then Bottom0
  else (match v with
        | FNaN -> Bottom0
        | FItv (lo, hi, _) ->
          let min_i = min_int signed size in
          let max_i = max_int signed size in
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

(** val iv_to_itv_opt : ival -> itv option **)

let iv_to_itv_opt = function
| ISet s -> (match s with
             | [] -> None
             | _ :: _ -> Some (is_to_itv s))
| ITop t -> Some t
| _ -> None

(** val iv_of_itv : Zarith_shim.z -> itv -> ival **)

let iv_of_itv sc t =
  match is_of_itv_opt sc t with
  | Some s -> ISet s
  | None -> ITop t

(** val iv_of_itv_or_bottom : Zarith_shim.z -> itv or_bottom -> ival **)

let iv_of_itv_or_bottom sc = function
| Bottom -> ISet []
| Value t -> iv_of_itv sc t

(** val iv_bottom : ival **)

let iv_bottom =
  ISet []

(** val iv_zero : ival **)

let iv_zero =
  ISet (Zarith_shim.z_zero :: [])

(** val iv_one : ival **)

let iv_one =
  ISet (Zarith_shim.z_one :: [])

(** val iv_top : ival **)

let iv_top =
  ITop top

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

(** val iv_inject_interval :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z option ->
    Zarith_shim.z -> Zarith_shim.z -> ival **)

let iv_inject_interval sc mn mx r m =
  iv_of_itv_or_bottom sc (make mn mx r m)

(** val iv_inject_float32 : fval -> ival **)

let iv_inject_float32 fv =
  IFloat32 fv

(** val iv_inject_float64 : fval -> ival **)

let iv_inject_float64 fv =
  IFloat64 fv

(** val iv_is_bottom : ival -> bool **)

let iv_is_bottom = function
| ISet s -> (match s with
             | [] -> true
             | _ :: _ -> false)
| _ -> false

(** val iv_is_zero : ival -> bool **)

let iv_is_zero = function
| ISet s ->
  (match s with
   | [] -> false
   | z0 :: l ->
     (Zarith_shim.z_case
        (fun _ -> match l with
                  | [] -> true
                  | _ :: _ -> false)
        (fun _ -> false)
        (fun _ -> false)
        z0))
| ITop t ->
  (match t.min with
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
   | None -> false)
| _ -> false

(** val iv_is_int : ival -> bool **)

let iv_is_int = function
| ISet _ -> true
| ITop _ -> true
| _ -> false

(** val iv_is_float : ival -> bool **)

let iv_is_float = function
| ISet _ -> false
| ITop _ -> false
| _ -> true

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
| ITop t -> mem Zarith_shim.z_zero t

(** val iv_contains_non_zero : ival -> bool **)

let iv_contains_non_zero = function
| ISet s -> is_contains_non_zero s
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
| ITop t ->
  (match t.min with
   | Some z0 ->
     (Zarith_shim.z_case
        (fun _ ->
        match t.max with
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

(** val iv_cardinal_zero_or_one : ival -> bool **)

let iv_cardinal_zero_or_one = function
| ISet s -> is_cardinal_zero_or_one s
| IFloat32 fv ->
  (match fv with
   | FNaN -> false
   | FItv (lo, hi, hn) ->
     (&&) (negb hn)
       (flt_eqb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))) lo hi))
| IFloat64 fv ->
  (match fv with
   | FNaN -> false
   | FItv (lo, hi, hn) ->
     (&&) (negb hn)
       (flt_eqb (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) lo hi))
| ITop t ->
  (match t.min with
   | Some a ->
     (match t.max with
      | Some b -> Zarith_shim.z_eqb a b
      | None -> false)
   | None -> false)

(** val iv_project_small_set : ival -> int_set option **)

let iv_project_small_set = function
| ISet s -> Some s
| _ -> None

(** val fval_is_pos_zero_only :
    Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let fval_is_pos_zero_only prec emax = function
| FNaN -> false
| FItv (lo, hi, hn) ->
  (&&) ((&&) (negb hn) (flt_eqb prec emax lo (flt_pos_zero prec emax)))
    (flt_eqb prec emax hi (flt_pos_zero prec emax))

(** val iv_is_included : ival -> ival -> bool **)

let iv_is_included v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> true
     | _ :: _ ->
       (match v2 with
        | ISet s2 -> is_subset s1 s2
        | ITop t2 -> forallb (fun z0 -> mem z0 t2) s1
        | _ -> false))
  | IFloat32 fv1 ->
    (match v2 with
     | ISet s2 ->
       (&&) (is_mem Zarith_shim.z_zero s2)
         (fval_is_pos_zero_only (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv1)
     | IFloat32 fv2 ->
       is_included0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))) fv1 fv2
     | IFloat64 _ -> false
     | ITop t2 ->
       (&&) (mem Zarith_shim.z_zero t2)
         (fval_is_pos_zero_only (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv1))
  | IFloat64 fv1 ->
    (match v2 with
     | ISet s2 ->
       (&&) (is_mem Zarith_shim.z_zero s2)
         (fval_is_pos_zero_only (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
           fv1)
     | IFloat32 _ -> false
     | IFloat64 fv2 ->
       is_included0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv1 fv2
     | ITop t2 ->
       (&&) (mem Zarith_shim.z_zero t2)
         (fval_is_pos_zero_only (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
           fv1))
  | ITop t1 ->
    (match v2 with
     | ISet s2 ->
       (match is_of_itv_opt
                ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                  (length s2))
                t1 with
        | Some s1 -> is_subset s1 s2
        | None -> false)
     | ITop t2 -> is_included t1 t2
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
           | _ :: _ -> Some (is_promote_or_set sc (is_union s1 s2)))
        | ITop t2 -> Some (ITop (join (is_to_itv s1) t2))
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
  | ITop t1 ->
    (match v2 with
     | ISet s2 ->
       (match s2 with
        | [] -> Some v1
        | _ :: _ -> Some (ITop (join t1 (is_to_itv s2))))
     | ITop t2 -> Some (ITop (join t1 t2))
     | _ -> None)

(** val iv_narrow : Zarith_shim.z -> ival -> ival -> ival **)

let iv_narrow sc v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> iv_bottom
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> iv_bottom
           | _ :: _ -> ISet (is_inter s s2))
        | IFloat32 fv ->
          if (&&) (is_mem Zarith_shim.z_zero s)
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
          else iv_bottom
        | IFloat64 fv ->
          if (&&) (is_mem Zarith_shim.z_zero s)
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
          else iv_bottom
        | ITop t2 -> ISet (is_filter (fun z0 -> mem z0 t2) s)))
  | IFloat32 fv ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | _ :: _ ->
          if (&&) (is_mem Zarith_shim.z_zero s)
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
          else iv_bottom)
     | IFloat32 fv2 ->
       (match narrow0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one))))))) fv fv2 with
        | Bottom0 -> iv_bottom
        | Value0 fv0 -> IFloat32 fv0)
     | IFloat64 _ -> iv_bottom
     | ITop t ->
       if (&&) (mem Zarith_shim.z_zero t)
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
       else iv_bottom)
  | IFloat64 fv ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | _ :: _ ->
          if (&&) (is_mem Zarith_shim.z_zero s)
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
          else iv_bottom)
     | IFloat32 _ -> iv_bottom
     | IFloat64 fv2 ->
       (match narrow0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv fv2 with
        | Bottom0 -> iv_bottom
        | Value0 fv0 -> IFloat64 fv0)
     | ITop t ->
       if (&&) (mem Zarith_shim.z_zero t)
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
       else iv_bottom)
  | ITop t ->
    (match v2 with
     | ISet s2 ->
       (match s2 with
        | [] -> iv_bottom
        | _ :: _ -> ISet (is_filter (fun z0 -> mem z0 t) s2))
     | IFloat32 fv ->
       if (&&) (mem Zarith_shim.z_zero t)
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
       else iv_bottom
     | IFloat64 fv ->
       if (&&) (mem Zarith_shim.z_zero t)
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
       else iv_bottom
     | ITop t2 -> iv_of_itv_or_bottom sc (narrow t t2))

(** val iv_widen :
    Zarith_shim.z -> Zarith_shim.z list -> ival -> ival -> ival option **)

let iv_widen _ hints v1 v2 =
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
             if is_subset s2 s1
             then Some (ISet s1)
             else Some (ITop (widen hints (is_to_itv s1) (is_to_itv s2))))
        | ITop t2 -> Some (ITop (widen hints (is_to_itv s1) t2))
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
  | ITop t1 ->
    (match v2 with
     | ISet s2 ->
       (match s2 with
        | [] -> Some v1
        | _ :: _ -> Some (ITop (widen hints t1 (is_to_itv s2))))
     | ITop t2 -> Some (ITop (widen hints t1 t2))
     | _ -> None)

(** val iv_binop_int :
    Zarith_shim.z -> (Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z) -> (itv
    -> itv -> itv) -> ival -> ival -> ival **)

let iv_binop_int sc f_conc f_itv v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> iv_bottom
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> iv_bottom
           | _ :: _ -> is_promote_or_set sc (is_map2 f_conc s1 s2))
        | _ ->
          (match iv_to_itv_opt v1 with
           | Some t1 ->
             (match iv_to_itv_opt v2 with
              | Some t2 -> iv_of_itv sc (f_itv t1 t2)
              | None -> iv_bottom)
           | None -> iv_bottom)))
  | _ ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | _ :: _ ->
          (match iv_to_itv_opt v1 with
           | Some t1 ->
             (match iv_to_itv_opt v2 with
              | Some t2 -> iv_of_itv sc (f_itv t1 t2)
              | None -> iv_bottom)
           | None -> iv_bottom))
     | _ ->
       (match iv_to_itv_opt v1 with
        | Some t1 ->
          (match iv_to_itv_opt v2 with
           | Some t2 -> iv_of_itv sc (f_itv t1 t2)
           | None -> iv_bottom)
        | None -> iv_bottom))

(** val iv_add_int : Zarith_shim.z -> ival -> ival -> ival **)

let iv_add_int sc v1 v2 =
  iv_binop_int sc Zarith_shim.z_add add v1 v2

(** val iv_sub_int : Zarith_shim.z -> ival -> ival -> ival **)

let iv_sub_int sc v1 v2 =
  iv_binop_int sc Zarith_shim.z_sub sub v1 v2

(** val iv_mul : Zarith_shim.z -> ival -> ival -> ival **)

let iv_mul sc v1 v2 =
  iv_binop_int sc Zarith_shim.z_mul mul v1 v2

(** val iv_div : Zarith_shim.z -> ival -> ival -> ival **)

let iv_div sc v1 v2 =
  match iv_to_itv_opt v1 with
  | Some t1 ->
    (match iv_to_itv_opt v2 with
     | Some t2 -> iv_of_itv_or_bottom sc (div t1 t2)
     | None -> iv_bottom)
  | None -> iv_bottom

(** val iv_c_rem : Zarith_shim.z -> ival -> ival -> ival **)

let iv_c_rem sc v1 v2 =
  match iv_to_itv_opt v1 with
  | Some t1 ->
    (match iv_to_itv_opt v2 with
     | Some t2 -> iv_of_itv_or_bottom sc (c_rem t1 t2)
     | None -> iv_bottom)
  | None -> iv_bottom

(** val iv_cast_int_to_int :
    Zarith_shim.z -> Zarith_shim.z -> bool -> ival -> ival **)

let iv_cast_int_to_int sc size signed = function
| ISet s ->
  (match s with
   | [] -> iv_bottom
   | _ :: _ ->
     if Zarith_shim.z_leb size Zarith_shim.z_zero
     then iv_top
     else is_promote_or_set sc (is_map (z_cast size signed) s))
| ITop t -> iv_of_itv sc (cast size signed t)
| _ -> iv_bottom

(** val iv_bitwise_and : Zarith_shim.z -> ival -> ival -> ival **)

let iv_bitwise_and sc v1 v2 =
  iv_binop_int sc Zarith_shim.z_land bitwise_and v1 v2

(** val iv_bitwise_or : Zarith_shim.z -> ival -> ival -> ival **)

let iv_bitwise_or sc v1 v2 =
  iv_binop_int sc Zarith_shim.z_lor bitwise_or v1 v2

(** val iv_bitwise_xor : Zarith_shim.z -> ival -> ival -> ival **)

let iv_bitwise_xor sc v1 v2 =
  iv_binop_int sc Zarith_shim.z_lxor bitwise_xor v1 v2

(** val iv_bitwise_not :
    Zarith_shim.z -> Zarith_shim.z -> bool -> ival -> ival **)

let iv_bitwise_not sc size signed = function
| ISet s ->
  (match s with
   | [] -> iv_bottom
   | _ :: _ ->
     if signed
     then is_promote_or_set sc (is_map Zarith_shim.z_lnot s)
     else if Zarith_shim.z_leb size Zarith_shim.z_zero
          then iv_top
          else is_promote_or_set sc
                 (is_map (fun x ->
                   Zarith_shim.z_fmod (Zarith_shim.z_lnot x)
                     (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                       size))
                   s))
| ITop t ->
  if signed
  then iv_of_itv sc (bitwise_signed_not t)
  else iv_of_itv sc (bitwise_unsigned_not size t)
| _ -> iv_bottom

(** val iv_shift_left : Zarith_shim.z -> ival -> ival -> ival **)

let iv_shift_left sc v1 v2 =
  match iv_to_itv_opt v1 with
  | Some t1 ->
    (match iv_to_itv_opt v2 with
     | Some t2 -> iv_of_itv_or_bottom sc (shift_left t1 t2)
     | None -> iv_bottom)
  | None -> iv_bottom

(** val iv_shift_right : Zarith_shim.z -> ival -> ival -> ival **)

let iv_shift_right sc v1 v2 =
  match iv_to_itv_opt v1 with
  | Some t1 ->
    (match iv_to_itv_opt v2 with
     | Some t2 -> iv_of_itv_or_bottom sc (shift_right t1 t2)
     | None -> iv_bottom)
  | None -> iv_bottom

(** val iv_forward_comp_int : crel -> ival -> ival -> ctruth **)

let iv_forward_comp_int r v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> CTUnknown
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> CTUnknown
           | _ :: _ ->
             (match r with
              | CEq ->
                (match s1 with
                 | [] -> if is_intersects s1 s2 then CTUnknown else CTFalse
                 | a :: l ->
                   (match l with
                    | [] ->
                      (match s2 with
                       | [] ->
                         if is_intersects s1 s2 then CTUnknown else CTFalse
                       | b :: l0 ->
                         (match l0 with
                          | [] ->
                            if Zarith_shim.z_eqb a b then CTTrue else CTFalse
                          | _ :: _ ->
                            if is_intersects s1 s2 then CTUnknown else CTFalse))
                    | _ :: _ ->
                      if is_intersects s1 s2 then CTUnknown else CTFalse))
              | CNe ->
                (match s1 with
                 | [] -> if is_intersects s1 s2 then CTUnknown else CTTrue
                 | a :: l ->
                   (match l with
                    | [] ->
                      (match s2 with
                       | [] ->
                         if is_intersects s1 s2 then CTUnknown else CTTrue
                       | b :: l0 ->
                         (match l0 with
                          | [] ->
                            if Zarith_shim.z_eqb a b then CTFalse else CTTrue
                          | _ :: _ ->
                            if is_intersects s1 s2 then CTUnknown else CTTrue))
                    | _ :: _ ->
                      if is_intersects s1 s2 then CTUnknown else CTTrue))
              | _ ->
                ctruth_of_ival
                  (forward_comp (crel_to_ival r) (is_to_itv s1)
                    (is_to_itv s2))))
        | _ ->
          (match iv_to_itv_opt v1 with
           | Some t1 ->
             (match iv_to_itv_opt v2 with
              | Some t2 ->
                ctruth_of_ival (forward_comp (crel_to_ival r) t1 t2)
              | None -> CTUnknown)
           | None -> CTUnknown)))
  | _ ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> CTUnknown
        | _ :: _ ->
          (match iv_to_itv_opt v1 with
           | Some t1 ->
             (match iv_to_itv_opt v2 with
              | Some t2 ->
                ctruth_of_ival (forward_comp (crel_to_ival r) t1 t2)
              | None -> CTUnknown)
           | None -> CTUnknown))
     | _ ->
       (match iv_to_itv_opt v1 with
        | Some t1 ->
          (match iv_to_itv_opt v2 with
           | Some t2 -> ctruth_of_ival (forward_comp (crel_to_ival r) t1 t2)
           | None -> CTUnknown)
        | None -> CTUnknown))

(** val iv_backward_comp_int_left :
    Zarith_shim.z -> crel -> ival -> ival -> ival **)

let iv_backward_comp_int_left sc r v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> iv_bottom
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> iv_bottom
           | _ :: _ ->
             ISet
               (is_filter (fun x ->
                 existsb (fun y -> eval_crel_bool r x y) s2) s1))
        | _ ->
          (match iv_to_itv_opt v1 with
           | Some t1 ->
             (match iv_to_itv_opt v2 with
              | Some t2 ->
                let refined =
                  iv_of_itv_or_bottom sc
                    (backward_comp_left (crel_to_ival r) t1 t2)
                in
                iv_narrow sc v1 refined
              | None -> iv_bottom)
           | None -> iv_bottom)))
  | _ ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | _ :: _ ->
          (match iv_to_itv_opt v1 with
           | Some t1 ->
             (match iv_to_itv_opt v2 with
              | Some t2 ->
                let refined =
                  iv_of_itv_or_bottom sc
                    (backward_comp_left (crel_to_ival r) t1 t2)
                in
                iv_narrow sc v1 refined
              | None -> iv_bottom)
           | None -> iv_bottom))
     | _ ->
       (match iv_to_itv_opt v1 with
        | Some t1 ->
          (match iv_to_itv_opt v2 with
           | Some t2 ->
             let refined =
               iv_of_itv_or_bottom sc
                 (backward_comp_left (crel_to_ival r) t1 t2)
             in
             iv_narrow sc v1 refined
           | None -> iv_bottom)
        | None -> iv_bottom))

(** val iv_backward_mult_int_left :
    Zarith_shim.z -> ival -> ival -> ival option cval_or_bottom **)

let iv_backward_mult_int_left sc right result =
  match iv_to_itv_opt right with
  | Some t_right ->
    (match iv_to_itv_opt result with
     | Some t_result ->
       (match backward_mult_int_left t_right t_result with
        | Bottom -> CVBot
        | Value o ->
          (match o with
           | Some t -> CVVal (Some (iv_of_itv sc t))
           | None -> CVVal None))
     | None -> CVBot)
  | None -> CVBot

(** val f32_sign_bit : Zarith_shim.z **)

let f32_sign_bit =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one)))))))))))))))))))))))))))))))

(** val f32_pos_inf_bits : Zarith_shim.z **)

let f32_pos_inf_bits =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one))))))))))))))))))))))))))))))

(** val f32_neg_inf_bits : Zarith_shim.z **)

let f32_neg_inf_bits =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))))))))))))))))))))))))))))))

(** val f32_mod_bits : Zarith_shim.z **)

let f32_mod_bits =
  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    Zarith_shim.z_one))))))))))))))))))))))))))))))))

(** val f64_sign_bit : Zarith_shim.z **)

let f64_sign_bit =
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

(** val f64_pos_inf_bits : Zarith_shim.z **)

let f64_pos_inf_bits =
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

(** val f64_neg_inf_bits : Zarith_shim.z **)

let f64_neg_inf_bits =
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
    (Zarith_shim.z_2p1 (Zarith_shim.z_2p1
    Zarith_shim.z_one)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

(** val f64_mod_bits : Zarith_shim.z **)

let f64_mod_bits =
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

(** val opt_fval_join :
    Zarith_shim.z -> Zarith_shim.z -> fval option -> fval option -> fval
    option **)

let opt_fval_join prec emax o1 o2 =
  match o1 with
  | Some v1 ->
    (match o2 with
     | Some v2 -> Some (join0 prec emax v1 v2)
     | None -> o1)
  | None -> o2

(** val reinterpret_range_f32 :
    Zarith_shim.z -> Zarith_shim.z -> fval option **)

let reinterpret_range_f32 lo_u hi_u =
  let r_pos =
    let a = Zarith_shim.z_max lo_u Zarith_shim.z_zero in
    let b = Zarith_shim.z_min hi_u f32_pos_inf_bits in
    if Zarith_shim.z_leb a b
    then Some (FItv
           (((fun b -> let rec go i cur acc = if i = 32 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int32.shift_left 1l i else 0l in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int32.logor acc bit) in Int32.float_of_bits (go 0 b 0l))
              a),
           ((fun b -> let rec go i cur acc = if i = 32 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int32.shift_left 1l i else 0l in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int32.logor acc bit) in Int32.float_of_bits (go 0 b 0l))
             b),
           false))
    else None
  in
  let r_pnan =
    if Zarith_shim.z_leb
         (Zarith_shim.z_max lo_u
           (Zarith_shim.z_add f32_pos_inf_bits Zarith_shim.z_one))
         (Zarith_shim.z_min hi_u
           (Zarith_shim.z_sub f32_sign_bit Zarith_shim.z_one))
    then Some FNaN
    else None
  in
  let r_neg =
    let a = Zarith_shim.z_max lo_u f32_sign_bit in
    let b = Zarith_shim.z_min hi_u f32_neg_inf_bits in
    if Zarith_shim.z_leb a b
    then Some (FItv
           (((fun b -> let rec go i cur acc = if i = 32 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int32.shift_left 1l i else 0l in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int32.logor acc bit) in Int32.float_of_bits (go 0 b 0l))
              b),
           ((fun b -> let rec go i cur acc = if i = 32 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int32.shift_left 1l i else 0l in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int32.logor acc bit) in Int32.float_of_bits (go 0 b 0l))
             a),
           false))
    else None
  in
  let r_nnan =
    if Zarith_shim.z_leb
         (Zarith_shim.z_max lo_u
           (Zarith_shim.z_add f32_neg_inf_bits Zarith_shim.z_one))
         (Zarith_shim.z_min hi_u
           (Zarith_shim.z_sub f32_mod_bits Zarith_shim.z_one))
    then Some FNaN
    else None
  in
  opt_fval_join (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))
    (opt_fval_join (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) r_pos
      r_pnan)
    (opt_fval_join (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) r_neg
      r_nnan)

(** val reinterpret_range_f64 :
    Zarith_shim.z -> Zarith_shim.z -> fval option **)

let reinterpret_range_f64 lo_u hi_u =
  let r_pos =
    let a = Zarith_shim.z_max lo_u Zarith_shim.z_zero in
    let b = Zarith_shim.z_min hi_u f64_pos_inf_bits in
    if Zarith_shim.z_leb a b
    then Some (FItv
           (((fun b -> let rec go i cur acc = if i = 64 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int64.shift_left 1L i else 0L in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int64.logor acc bit) in Int64.float_of_bits (go 0 b 0L))
              a),
           ((fun b -> let rec go i cur acc = if i = 64 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int64.shift_left 1L i else 0L in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int64.logor acc bit) in Int64.float_of_bits (go 0 b 0L))
             b),
           false))
    else None
  in
  let r_pnan =
    if Zarith_shim.z_leb
         (Zarith_shim.z_max lo_u
           (Zarith_shim.z_add f64_pos_inf_bits Zarith_shim.z_one))
         (Zarith_shim.z_min hi_u
           (Zarith_shim.z_sub f64_sign_bit Zarith_shim.z_one))
    then Some FNaN
    else None
  in
  let r_neg =
    let a = Zarith_shim.z_max lo_u f64_sign_bit in
    let b = Zarith_shim.z_min hi_u f64_neg_inf_bits in
    if Zarith_shim.z_leb a b
    then Some (FItv
           (((fun b -> let rec go i cur acc = if i = 64 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int64.shift_left 1L i else 0L in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int64.logor acc bit) in Int64.float_of_bits (go 0 b 0L))
              b),
           ((fun b -> let rec go i cur acc = if i = 64 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int64.shift_left 1L i else 0L in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int64.logor acc bit) in Int64.float_of_bits (go 0 b 0L))
             a),
           false))
    else None
  in
  let r_nnan =
    if Zarith_shim.z_leb
         (Zarith_shim.z_max lo_u
           (Zarith_shim.z_add f64_neg_inf_bits Zarith_shim.z_one))
         (Zarith_shim.z_min hi_u
           (Zarith_shim.z_sub f64_mod_bits Zarith_shim.z_one))
    then Some FNaN
    else None
  in
  opt_fval_join (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
    (opt_fval_join (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) r_pos
      r_pnan)
    (opt_fval_join (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
      (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
      (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) r_neg
      r_nnan)

(** val join_fval_list :
    Zarith_shim.z -> Zarith_shim.z -> (Zarith_shim.z -> flt) -> Zarith_shim.z
    list -> fval option **)

let rec join_fval_list prec emax f = function
| [] -> None
| x :: xs ->
  opt_fval_join prec emax (Some (singleton prec emax (f x)))
    (join_fval_list prec emax f xs)

(** val iv_reinterpret_as_float : fprec -> ival -> ival **)

let iv_reinterpret_as_float p iv =
  match p with
  | Single ->
    (match iv with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | _ :: _ ->
          (match join_fval_list (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p Zarith_shim.z_one))))))) (fun z0 ->
                   (fun b -> let rec go i cur acc = if i = 32 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int32.shift_left 1l i else 0l in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int32.logor acc bit) in Int32.float_of_bits (go 0 b 0l))
                     (z_cast (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))) false z0))
                   s with
           | Some fv -> IFloat32 fv
           | None -> iv_bottom))
     | IFloat32 _ -> iv
     | IFloat64 _ -> iv_bottom
     | ITop t ->
       let tu =
         cast (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))) false t
       in
       (match tu.min with
        | Some lo ->
          (match tu.max with
           | Some hi ->
             (match reinterpret_range_f32 lo hi with
              | Some fv -> IFloat32 fv
              | None ->
                IFloat32
                  (top0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
                    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                    Zarith_shim.z_one)))))))))
           | None ->
             IFloat32
               (top0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 Zarith_shim.z_one)))))))))
        | None ->
          IFloat32
            (top0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              Zarith_shim.z_one))))))))))
  | Double ->
    (match iv with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | _ :: _ ->
          (match join_fval_list (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                   (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                   Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                   (Zarith_shim.z_2p (Zarith_shim.z_2p
                   Zarith_shim.z_one)))))))))) (fun z0 ->
                   (fun b -> let rec go i cur acc = if i = 64 then acc else let bit = if Zarith_shim.z_eqb (Zarith_shim.z_land cur Zarith_shim.z_one) Zarith_shim.z_one then Int64.shift_left 1L i else 0L in go (i + 1) (Zarith_shim.z_shiftr cur Zarith_shim.z_one) (Int64.logor acc bit) in Int64.float_of_bits (go 0 b 0L))
                     (z_cast (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p Zarith_shim.z_one)))))) false z0))
                   s with
           | Some fv -> IFloat64 fv
           | None -> iv_bottom))
     | IFloat32 _ -> iv_bottom
     | IFloat64 _ -> iv
     | ITop t ->
       let tu =
         cast (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one)))))) false t
       in
       (match tu.min with
        | Some lo ->
          (match tu.max with
           | Some hi ->
             (match reinterpret_range_f64 lo hi with
              | Some fv -> IFloat64 fv
              | None ->
                IFloat64
                  (top0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                    (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                    Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                    (Zarith_shim.z_2p (Zarith_shim.z_2p
                    Zarith_shim.z_one))))))))))))
           | None ->
             IFloat64
               (top0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                 (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                 (Zarith_shim.z_2p Zarith_shim.z_one))))))))))))
        | None ->
          IFloat64
            (top0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))

(** val opt_range_join :
    (Zarith_shim.z * Zarith_shim.z) option -> (Zarith_shim.z * Zarith_shim.z)
    option -> (Zarith_shim.z * Zarith_shim.z) option **)

let opt_range_join r1 r2 =
  match r1 with
  | Some p ->
    let (a1, b1) = p in
    (match r2 with
     | Some p0 ->
       let (a2, b2) = p0 in
       Some ((Zarith_shim.z_min a1 a2), (Zarith_shim.z_max b1 b2))
     | None -> r1)
  | None -> r2

(** val f32_bits_range : fval -> Zarith_shim.z * Zarith_shim.z **)

let f32_bits_range = function
| FNaN ->
  ((Zarith_shim.z_add f32_pos_inf_bits Zarith_shim.z_one),
    (Zarith_shim.z_sub f32_mod_bits Zarith_shim.z_one))
| FItv (lo, hi, hn) ->
  let r_neg =
    if flt_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))) lo
         (flt_neg_zero (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))))
    then let hi_n =
           flt_min (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             Zarith_shim.z_one))))))) hi
             (flt_neg_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p Zarith_shim.z_one))))))))
         in
         Some
         (((fun f -> let b = Int32.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int32.logand (Int32.shift_right_logical b i) 1l in go (i - 1) (if bit = 0l then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 31 Zarith_shim.z_zero)
            hi_n),
         ((fun f -> let b = Int32.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int32.logand (Int32.shift_right_logical b i) 1l in go (i - 1) (if bit = 0l then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 31 Zarith_shim.z_zero)
           lo))
    else None
  in
  let r_pos =
    if flt_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one)))))))
         (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))))
         hi
    then let lo_p =
           flt_max (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             Zarith_shim.z_one))))))) lo
             (flt_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p Zarith_shim.z_one))))))))
         in
         Some
         (((fun f -> let b = Int32.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int32.logand (Int32.shift_right_logical b i) 1l in go (i - 1) (if bit = 0l then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 31 Zarith_shim.z_zero)
            lo_p),
         ((fun f -> let b = Int32.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int32.logand (Int32.shift_right_logical b i) 1l in go (i - 1) (if bit = 0l then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 31 Zarith_shim.z_zero)
           hi))
    else None
  in
  let r_nan =
    if hn
    then Some ((Zarith_shim.z_add f32_pos_inf_bits Zarith_shim.z_one),
           (Zarith_shim.z_sub f32_mod_bits Zarith_shim.z_one))
    else None
  in
  (match opt_range_join (opt_range_join r_neg r_pos) r_nan with
   | Some p -> p
   | None ->
     (Zarith_shim.z_zero, (Zarith_shim.z_sub f32_mod_bits Zarith_shim.z_one)))

(** val f64_bits_range : fval -> Zarith_shim.z * Zarith_shim.z **)

let f64_bits_range = function
| FNaN ->
  ((Zarith_shim.z_add f64_pos_inf_bits Zarith_shim.z_one),
    (Zarith_shim.z_sub f64_mod_bits Zarith_shim.z_one))
| FItv (lo, hi, hn) ->
  let r_neg =
    if flt_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) lo
         (flt_neg_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))
    then let hi_n =
           flt_min (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
             (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) hi
             (flt_neg_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
               (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
               Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p
               Zarith_shim.z_one)))))))))))
         in
         Some
         (((fun f -> let b = Int64.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int64.logand (Int64.shift_right_logical b i) 1L in go (i - 1) (if bit = 0L then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 63 Zarith_shim.z_zero)
            hi_n),
         ((fun f -> let b = Int64.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int64.logand (Int64.shift_right_logical b i) 1L in go (i - 1) (if bit = 0L then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 63 Zarith_shim.z_zero)
           lo))
    else None
  in
  let r_pos =
    if flt_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
         (flt_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))
         hi
    then let lo_p =
           flt_max (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
             (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
             (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) lo
             (flt_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
               (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
               Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p
               Zarith_shim.z_one)))))))))))
         in
         Some
         (((fun f -> let b = Int64.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int64.logand (Int64.shift_right_logical b i) 1L in go (i - 1) (if bit = 0L then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 63 Zarith_shim.z_zero)
            lo_p),
         ((fun f -> let b = Int64.bits_of_float f in let rec go i acc = if i < 0 then acc else let bit = Int64.logand (Int64.shift_right_logical b i) 1L in go (i - 1) (if bit = 0L then Zarith_shim.z_double acc else Zarith_shim.z_succ_double acc) in go 63 Zarith_shim.z_zero)
           hi))
    else None
  in
  let r_nan =
    if hn
    then Some ((Zarith_shim.z_add f64_pos_inf_bits Zarith_shim.z_one),
           (Zarith_shim.z_sub f64_mod_bits Zarith_shim.z_one))
    else None
  in
  (match opt_range_join (opt_range_join r_neg r_pos) r_nan with
   | Some p -> p
   | None ->
     (Zarith_shim.z_zero, (Zarith_shim.z_sub f64_mod_bits Zarith_shim.z_one)))

(** val iv_reinterpret_as_int :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival **)

let iv_reinterpret_as_int sc signed size iv = match iv with
| IFloat32 fv ->
  let (lo, hi) = f32_bits_range fv in
  iv_cast_int_to_int sc size signed (iv_inject_range sc (Some lo) (Some hi))
| IFloat64 fv ->
  let (lo, hi) = f64_bits_range fv in
  iv_cast_int_to_int sc size signed (iv_inject_range sc (Some lo) (Some hi))
| _ -> iv_cast_int_to_int sc size signed iv

(** val iv_cast_float_to_int :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival **)

let iv_cast_float_to_int sc signed size iv = match iv with
| IFloat32 fv ->
  (match cast_float_to_int (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))))) signed size fv with
   | Bottom0 -> iv_bottom
   | Value0 p -> let (lo, hi) = p in iv_inject_range sc (Some lo) (Some hi))
| IFloat64 fv ->
  (match cast_float_to_int (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
           signed size fv with
   | Bottom0 -> iv_bottom
   | Value0 p -> let (lo, hi) = p in iv_inject_range sc (Some lo) (Some hi))
| _ ->
  if (&&) (iv_contains_zero iv) (Zarith_shim.z_ltb Zarith_shim.z_zero size)
  then iv_inject_singleton sc Zarith_shim.z_zero
  else iv_bottom

(** val iv_cast_int_to_float : fprec -> ival -> ival **)

let iv_cast_int_to_float p iv =
  match iv_to_itv_opt iv with
  | Some t ->
    (match p with
     | Single ->
       IFloat32
         (cast_int_to_float (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))))) t.min t.max)
     | Double ->
       IFloat64
         (cast_int_to_float (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
           t.min t.max))
  | None -> iv_bottom

(** val trunc_preimage_lo :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> flt **)

let trunc_preimage_lo prec emax = function
| Some a ->
  let cand =
    if Zarith_shim.z_ltb Zarith_shim.z_zero a
    then Float_shim.f_of_Z prec emax Float_shim.UP a
    else Float_shim.f_next prec emax
           (Float_shim.f_of_Z prec emax Float_shim.DN
             (Zarith_shim.z_sub a Zarith_shim.z_one))
  in
  if (fun _ _ -> Float_shim.f_is_nan) prec emax cand
  then flt_min_fin prec emax
  else (match (fun _ _ -> Float_shim.f_trunc_to_Z) prec emax
                (Float_shim.f_prev prec emax cand) with
        | Some zp ->
          if Zarith_shim.z_ltb zp a then cand else flt_min_fin prec emax
        | None -> flt_min_fin prec emax)
| None -> flt_min_fin prec emax

(** val trunc_preimage_hi :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> flt **)

let trunc_preimage_hi prec emax = function
| Some b ->
  let cand =
    if Zarith_shim.z_ltb b Zarith_shim.z_zero
    then Float_shim.f_of_Z prec emax Float_shim.DN b
    else Float_shim.f_prev prec emax
           (Float_shim.f_of_Z prec emax Float_shim.UP
             (Zarith_shim.z_add b Zarith_shim.z_one))
  in
  if (fun _ _ -> Float_shim.f_is_nan) prec emax cand
  then Float_shim.f_max_fin prec emax
  else (match (fun _ _ -> Float_shim.f_trunc_to_Z) prec emax
                (Float_shim.f_next prec emax cand) with
        | Some zn ->
          if Zarith_shim.z_ltb b zn
          then cand
          else Float_shim.f_max_fin prec emax
        | None -> Float_shim.f_max_fin prec emax)
| None -> Float_shim.f_max_fin prec emax

(** val trunc_preimage_fval :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z
    option -> fval option **)

let trunc_preimage_fval prec emax mn mx =
  let lo = trunc_preimage_lo prec emax mn in
  let hi = trunc_preimage_hi prec emax mx in
  if flt_leb prec emax lo hi then Some (FItv (lo, hi, false)) else None

(** val iv_cast_float_to_int_inverse : fprec -> ival -> ival option **)

let iv_cast_float_to_int_inverse p iv =
  match iv_to_itv_opt iv with
  | Some t ->
    (match p with
     | Single ->
       (match trunc_preimage_fval (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p Zarith_shim.z_one))))))) t.min t.max with
        | Some fv -> Some (IFloat32 fv)
        | None -> None)
     | Double ->
       (match trunc_preimage_fval (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one)))))))))) t.min t.max with
        | Some fv -> Some (IFloat64 fv)
        | None -> None))
  | None -> None

(** val int_of_flt_preimage_lo :
    Zarith_shim.z -> Zarith_shim.z -> flt -> Zarith_shim.z option **)

let int_of_flt_preimage_lo prec emax lo =
  let cand_opt =
    if flt_eqb prec emax lo (flt_neg_inf prec emax)
    then None
    else if flt_eqb prec emax lo (flt_pos_inf prec emax)
         then Some
                (Zarith_shim.z_sub
                  (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                    emax)
                  (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                    (Zarith_shim.z_sub (Zarith_shim.z_sub emax prec)
                      Zarith_shim.z_one)))
         else (match (fun _ _ x -> Float_shim.f_trunc_to_Z (Float_shim.f_floor x))
                       prec emax (Float_shim.f_prev prec emax lo) with
               | Some zp ->
                 (match (fun _ _ x -> Float_shim.f_trunc_to_Z (Float_shim.f_ceil x))
                          prec emax lo with
                  | Some zlo ->
                    let cand =
                      if Zarith_shim.z_leb zlo
                           (Zarith_shim.z_add zp Zarith_shim.z_one)
                      then zlo
                      else let mid =
                             Zarith_shim.z_fdiv (Zarith_shim.z_add zp zlo)
                               (Zarith_shim.z_2p Zarith_shim.z_one)
                           in
                           if flt_leb prec emax lo
                                (Float_shim.f_of_Z prec emax Float_shim.NE
                                  mid)
                           then mid
                           else Zarith_shim.z_add mid Zarith_shim.z_one
                    in
                    Some cand
                  | None -> None)
               | None -> None)
  in
  (match cand_opt with
   | Some c ->
     if flt_ltb prec emax
          (Float_shim.f_of_Z prec emax Float_shim.NE
            (Zarith_shim.z_sub c Zarith_shim.z_one))
          lo
     then Some c
     else None
   | None -> None)

(** val int_of_flt_preimage_hi :
    Zarith_shim.z -> Zarith_shim.z -> flt -> Zarith_shim.z option **)

let int_of_flt_preimage_hi prec emax hi =
  let cand_opt =
    if flt_eqb prec emax hi (flt_pos_inf prec emax)
    then None
    else if flt_eqb prec emax hi (flt_neg_inf prec emax)
         then Some
                (Zarith_shim.z_opp
                  (Zarith_shim.z_sub
                    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                      emax)
                    (Zarith_shim.z_pow (Zarith_shim.z_2p Zarith_shim.z_one)
                      (Zarith_shim.z_sub (Zarith_shim.z_sub emax prec)
                        Zarith_shim.z_one))))
         else (match (fun _ _ x -> Float_shim.f_trunc_to_Z (Float_shim.f_floor x))
                       prec emax hi with
               | Some zhi ->
                 (match (fun _ _ x -> Float_shim.f_trunc_to_Z (Float_shim.f_ceil x))
                          prec emax (Float_shim.f_next prec emax hi) with
                  | Some zn ->
                    let cand =
                      if Zarith_shim.z_leb zn
                           (Zarith_shim.z_add zhi Zarith_shim.z_one)
                      then zhi
                      else let mid =
                             Zarith_shim.z_fdiv (Zarith_shim.z_add zhi zn)
                               (Zarith_shim.z_2p Zarith_shim.z_one)
                           in
                           if flt_leb prec emax
                                (Float_shim.f_of_Z prec emax Float_shim.NE
                                  mid)
                                hi
                           then mid
                           else Zarith_shim.z_sub mid Zarith_shim.z_one
                    in
                    Some cand
                  | None -> None)
               | None -> None)
  in
  (match cand_opt with
   | Some c ->
     if flt_ltb prec emax hi
          (Float_shim.f_of_Z prec emax Float_shim.NE
            (Zarith_shim.z_add c Zarith_shim.z_one))
     then Some c
     else None
   | None -> None)

(** val int_of_fval_preimage :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> fval -> ival option **)

let int_of_fval_preimage sc prec emax = function
| FNaN -> None
| FItv (lo, hi, _) ->
  let mn = int_of_flt_preimage_lo prec emax lo in
  let mx = int_of_flt_preimage_hi prec emax hi in
  (match mn with
   | Some a ->
     (match mx with
      | Some b ->
        if Zarith_shim.z_ltb b a
        then None
        else Some (iv_inject_range sc mn mx)
      | None -> Some (iv_inject_range sc mn mx))
   | None -> Some (iv_inject_range sc mn mx))

(** val iv_cast_int_to_float_inverse :
    Zarith_shim.z -> fprec -> ival -> ival option **)

let iv_cast_int_to_float_inverse sc p iv =
  match p with
  | Single ->
    (match iv with
     | IFloat32 fv ->
       int_of_fval_preimage sc (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv
     | IFloat64 _ -> None
     | _ ->
       if iv_contains_zero iv
       then Some (iv_inject_singleton sc Zarith_shim.z_zero)
       else None)
  | Double ->
    (match iv with
     | IFloat32 _ -> None
     | IFloat64 fv ->
       int_of_fval_preimage sc (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv
     | _ ->
       if iv_contains_zero iv
       then Some (iv_inject_singleton sc Zarith_shim.z_zero)
       else None)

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

(** val bs_filter : (base_id -> bool) -> base_set -> base_set **)

let bs_filter p = function
| BSTop -> BSTop
| BSFin l -> BSFin (filter p l)

(** val bs_remove : base_id -> base_set -> base_set **)

let bs_remove b = function
| BSTop -> BSTop
| BSFin l -> BSFin (sorted_remove b l)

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

(** val ival_is_zero_b : ival -> bool **)

let ival_is_zero_b = function
| ISet s ->
  (match s with
   | [] -> false
   | x :: l ->
     (match l with
      | [] -> Zarith_shim.z_eqb x Zarith_shim.z_zero
      | _ :: _ -> false))
| ITop iv ->
  (match iv.min with
   | Some a ->
     (match iv.max with
      | Some b ->
        (&&) (Zarith_shim.z_eqb a Zarith_shim.z_zero)
          (Zarith_shim.z_eqb b Zarith_shim.z_zero)
      | None -> false)
   | None -> false)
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

(** val ival_cardinal_zero_or_one_b : ival -> bool **)

let ival_cardinal_zero_or_one_b = function
| ISet s ->
  (match s with
   | [] -> true
   | _ :: l -> (match l with
                | [] -> true
                | _ :: _ -> false))
| IFloat32 fv ->
  (match fv with
   | FNaN -> true
   | FItv (lo, hi, has_nan) ->
     (&&) (negb has_nan)
       (flt_eqb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))) lo hi))
| IFloat64 fv ->
  (match fv with
   | FNaN -> true
   | FItv (lo, hi, has_nan) ->
     (&&) (negb has_nan)
       (flt_eqb (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) lo hi))
| ITop iv ->
  (match iv.min with
   | Some a ->
     (match iv.max with
      | Some b -> Zarith_shim.z_eqb a b
      | None -> false)
   | None -> false)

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

(** val cv_is_arithmetic : cval -> bool **)

let cv_is_arithmetic = function
| CVTop (_, _) -> false
| CVMap m ->
  (match m with
   | [] -> true
   | p :: l ->
     let (b, _) = p in
     (match l with
      | [] -> Zarith_shim.z_eqb b base_null
      | _ :: _ -> false))

(** val cv_is_isotropic : cval -> bool **)

let cv_is_isotropic = function
| CVTop (_, _) -> true
| CVMap m ->
  (match m with
   | [] -> true
   | p :: l ->
     let (b, iv) = p in
     (match l with
      | [] -> (&&) (Zarith_shim.z_eqb b base_null) (ival_is_zero_b iv)
      | _ :: _ -> false))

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

(** val cv_cardinal_zero_or_one : cval -> bool **)

let cv_cardinal_zero_or_one = function
| CVTop (_, _) -> false
| CVMap m ->
  (match m with
   | [] -> true
   | p :: l ->
     let (_, iv) = p in
     (match l with
      | [] -> ival_cardinal_zero_or_one_b iv
      | _ :: _ -> false))

(** val cv_may_reach : base_id -> cval -> bool **)

let cv_may_reach b = function
| CVTop (bs, _) ->
  if Zarith_shim.z_eqb b base_null then true else bs_mem_b b bs
| CVMap m -> (match map_lookup b m with
              | Some _ -> true
              | None -> false)

(** val cv_topify_with_origin : origin -> cval -> cval **)

let cv_topify_with_origin org = function
| CVTop (bs, _) -> CVTop (bs, org)
| CVMap m ->
  (match m with
   | [] -> cv_bottom
   | _ :: _ -> CVTop ((cv_map_bases m), org))

(** val cv_filter_base : (base_id -> bool) -> cval -> cval **)

let cv_filter_base p = function
| CVTop (bs, org) -> CVTop ((bs_filter p bs), org)
| CVMap m -> CVMap (cv_map_filter p m)

(** val cv_remove_escaping_locals : (base_id -> bool) -> cval -> cval **)

let cv_remove_escaping_locals is_local v =
  cv_filter_base (fun b ->
    (||) (Zarith_shim.z_eqb b base_null) (negb (is_local b))) v

(** val cv_replace_base : base_id -> base_id -> cval -> cval **)

let cv_replace_base b_old b_new v =
  if (||)
       ((||) (Zarith_shim.z_leb b_old Zarith_shim.z_zero)
         (Zarith_shim.z_leb b_new Zarith_shim.z_zero))
       (Zarith_shim.z_eqb b_old b_new)
  then v
  else (match v with
        | CVTop (bs, org) ->
          if bs_mem_b b_old bs
          then CVTop ((bs_union (bs_remove b_old bs) (bs_singleton b_new)),
                 org)
          else CVTop (bs, org)
        | CVMap m ->
          (match map_lookup b_old m with
           | Some iv_old ->
             let m1 = cv_map_remove b_old m in
             (match map_lookup b_new m1 with
              | Some iv_new ->
                let iv_joined = ITop
                  (join (ival_to_itv_over iv_old) (ival_to_itv_over iv_new))
                in
                CVMap (cv_map_insert b_new iv_joined m1)
              | None -> CVMap (cv_map_insert b_new iv_old m1))
           | None -> CVMap m))

(** val iv_is_included0 : ival -> ival -> bool **)

let iv_is_included0 v1 v2 =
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

(** val iv_join0 : Zarith_shim.z -> ival -> ival -> ival option **)

let iv_join0 sc v1 v2 =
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

(** val iv_narrow0 : ival -> ival -> ival **)

let iv_narrow0 v1 v2 =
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

(** val iv_widen0 :
    Zarith_shim.z -> Zarith_shim.z list -> ival -> ival -> ival option **)

let iv_widen0 sc hints v1 v2 =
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
           then (&&) (iv_is_included0 v1 v2) (cv_map_is_included rest1 rest2)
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
           then let v = iv_narrow0 v1 v2 in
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
             (match cv_map_merge_opt (iv_join0 sc) m1 m2 with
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
             (match cv_map_merge_opt (iv_widen0 sc hints) m1 m2 with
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

(** val cv_anisotropic_cast : Zarith_shim.z -> cval -> cval **)

let cv_anisotropic_cast size v =
  if cv_is_isotropic v
  then v
  else if Zarith_shim.z_leb size Zarith_shim.z_zero
       then cv_topify_with_origin Zarith_shim.z_zero v
       else (match v with
             | CVTop (_, _) -> v
             | CVMap m ->
               (match m with
                | [] -> v
                | p :: l ->
                  let (b, i) = p in
                  (match i with
                   | IFloat32 _ ->
                     (match l with
                      | [] ->
                        if (&&) (Zarith_shim.z_eqb b base_null)
                             (Zarith_shim.z_eqb size (Zarith_shim.z_2p
                               (Zarith_shim.z_2p (Zarith_shim.z_2p
                               (Zarith_shim.z_2p (Zarith_shim.z_2p
                               Zarith_shim.z_one))))))
                        then v
                        else cv_topify_with_origin Zarith_shim.z_zero v
                      | _ :: _ -> v)
                   | IFloat64 _ ->
                     (match l with
                      | [] ->
                        if (&&) (Zarith_shim.z_eqb b base_null)
                             (Zarith_shim.z_eqb size (Zarith_shim.z_2p
                               (Zarith_shim.z_2p (Zarith_shim.z_2p
                               (Zarith_shim.z_2p (Zarith_shim.z_2p
                               (Zarith_shim.z_2p Zarith_shim.z_one)))))))
                        then v
                        else cv_topify_with_origin Zarith_shim.z_zero v
                      | _ :: _ -> v)
                   | _ -> v)))

(** val cv_extract_bits :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> cval -> cval **)

let cv_extract_bits le start stop _ v =
  if cv_is_isotropic v
  then v
  else if (&&) ((&&) le (Zarith_shim.z_leb Zarith_shim.z_zero start))
            (Zarith_shim.z_leb start stop)
       then (match v with
             | CVTop (_, _) -> cv_topify_with_origin Zarith_shim.z_zero v
             | CVMap m ->
               (match m with
                | [] -> cv_topify_with_origin Zarith_shim.z_zero v
                | p :: l ->
                  let (b, iv) = p in
                  (match l with
                   | [] ->
                     if (&&) (Zarith_shim.z_eqb b base_null)
                          (ival_is_int_only_b iv)
                     then CVMap ((base_null, (ITop
                            (extract_bits start stop (ival_to_itv_over iv)))) :: [])
                     else cv_topify_with_origin Zarith_shim.z_zero v
                   | _ :: _ -> cv_topify_with_origin Zarith_shim.z_zero v)))
       else cv_topify_with_origin Zarith_shim.z_zero v

(** val cv_shift_bits : Zarith_shim.z -> cval -> cval **)

let cv_shift_bits shift v =
  if Zarith_shim.z_eqb shift Zarith_shim.z_zero
  then v
  else if cv_is_isotropic v
       then v
       else if Zarith_shim.z_ltb Zarith_shim.z_zero shift
            then (match v with
                  | CVTop (_, _) -> cv_topify_with_origin Zarith_shim.z_zero v
                  | CVMap m ->
                    (match m with
                     | [] -> cv_topify_with_origin Zarith_shim.z_zero v
                     | p :: l ->
                       let (b, iv) = p in
                       (match l with
                        | [] ->
                          if (&&) (Zarith_shim.z_eqb b base_null)
                               (ival_is_int_only_b iv)
                          then (match shift_left (ival_to_itv_over iv)
                                        (inject_singleton shift) with
                                | Bottom -> cv_bottom
                                | Value res ->
                                  CVMap ((base_null, (ITop res)) :: []))
                          else cv_topify_with_origin Zarith_shim.z_zero v
                        | _ :: _ -> cv_topify_with_origin Zarith_shim.z_zero v)))
            else cv_topify_with_origin Zarith_shim.z_zero v

(** val cv_merge_neutral_element : cval **)

let cv_merge_neutral_element =
  cv_singleton_zero

(** val cv_merge_distinct_bits : bool -> cval -> cval -> cval **)

let cv_merge_distinct_bits _ v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else if cv_is_zero v1
       then v2
       else if cv_is_zero v2
            then v1
            else (match v1 with
                  | CVTop (_, _) ->
                    cv_join default_small_cardinal
                      (cv_topify_with_origin Zarith_shim.z_zero v1)
                      (cv_topify_with_origin Zarith_shim.z_zero v2)
                  | CVMap m ->
                    (match m with
                     | [] ->
                       cv_join default_small_cardinal
                         (cv_topify_with_origin Zarith_shim.z_zero v1)
                         (cv_topify_with_origin Zarith_shim.z_zero v2)
                     | p :: l ->
                       let (b1, iv1) = p in
                       (match l with
                        | [] ->
                          (match v2 with
                           | CVTop (_, _) ->
                             cv_join default_small_cardinal
                               (cv_topify_with_origin Zarith_shim.z_zero v1)
                               (cv_topify_with_origin Zarith_shim.z_zero v2)
                           | CVMap m0 ->
                             (match m0 with
                              | [] ->
                                cv_join default_small_cardinal
                                  (cv_topify_with_origin Zarith_shim.z_zero
                                    v1)
                                  (cv_topify_with_origin Zarith_shim.z_zero
                                    v2)
                              | p0 :: l0 ->
                                let (b2, iv2) = p0 in
                                (match l0 with
                                 | [] ->
                                   if (&&)
                                        ((&&)
                                          ((&&)
                                            (Zarith_shim.z_eqb b1 base_null)
                                            (Zarith_shim.z_eqb b2 base_null))
                                          (ival_is_int_only_b iv1))
                                        (ival_is_int_only_b iv2)
                                   then CVMap ((base_null, (ITop
                                          (bitwise_or (ival_to_itv_over iv1)
                                            (ival_to_itv_over iv2)))) :: [])
                                   else cv_join default_small_cardinal
                                          (cv_topify_with_origin
                                            Zarith_shim.z_zero v1)
                                          (cv_topify_with_origin
                                            Zarith_shim.z_zero v2)
                                 | _ :: _ ->
                                   cv_join default_small_cardinal
                                     (cv_topify_with_origin Zarith_shim.z_zero
                                       v1)
                                     (cv_topify_with_origin Zarith_shim.z_zero
                                       v2))))
                        | _ :: _ ->
                          cv_join default_small_cardinal
                            (cv_topify_with_origin Zarith_shim.z_zero v1)
                            (cv_topify_with_origin Zarith_shim.z_zero v2))))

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

(** val bwd_neg_fval : Zarith_shim.z -> Zarith_shim.z -> fval -> fval **)

let bwd_neg_fval prec emax = function
| FNaN -> FNaN
| FItv (lo, hi, hn) ->
  FItv (((fun _ _ -> Float_shim.f_neg) prec emax hi),
    ((fun _ _ -> Float_shim.f_neg) prec emax lo), hn)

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

(** val contains_infinity : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let contains_infinity prec emax v =
  (||) (contains_neg_infinity prec emax v) (contains_pos_infinity prec emax v)

(** val backward_add_one :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval or_bottom0 **)

let backward_add_one prec emax other result =
  if (||) (contains_infinity prec emax result)
       ((&&) (contains_nan prec emax other) (contains_nan prec emax result))
  then Value0 (top0 prec emax)
  else let reduced_for_nan =
         if contains_nan prec emax result
         then let t0 = FNaN in
              let t1 =
                if contains_pos_infinity prec emax other
                then add_neg_infinity prec emax t0
                else t0
              in
              let t2 =
                if contains_neg_infinity prec emax other
                then add_pos_infinity prec emax t1
                else t1
              in
              Value0 t2
         else Bottom0
       in
       let reduced_for_finite =
         match result with
         | FNaN -> Bottom0
         | FItv (bres, eres, _) ->
           (match narrow0 prec emax (top_finite prec emax) other with
            | Bottom0 -> Bottom0
            | Value0 f ->
              (match f with
               | FNaN -> Bottom0
               | FItv (bother, eother, _) ->
                 let bres' = flt_prev_ieee prec emax bres in
                 let eres' = flt_next_ieee prec emax eres in
                 let b = Float_shim.f_sub prec emax Float_shim.UP bres' eother
                 in
                 let e = Float_shim.f_sub prec emax Float_shim.DN eres' bother
                 in
                 inject prec emax false b e))
       in
       ob_join prec emax reduced_for_finite reduced_for_nan

(** val backward_add :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval -> (fval * fval)
    or_bottom0 **)

let backward_add prec emax left right result =
  match backward_add_one prec emax right result with
  | Bottom0 -> Bottom0
  | Value0 l_pre ->
    (match narrow0 prec emax left l_pre with
     | Bottom0 -> Bottom0
     | Value0 left' ->
       (match backward_add_one prec emax left result with
        | Bottom0 -> Bottom0
        | Value0 r_pre ->
          (match narrow0 prec emax right r_pre with
           | Bottom0 -> Bottom0
           | Value0 right' -> Value0 (left', right'))))

(** val backward_sub :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval -> (fval * fval)
    or_bottom0 **)

let backward_sub prec emax left right result =
  match backward_add prec emax left (bwd_neg_fval prec emax right) result with
  | Bottom0 -> Bottom0
  | Value0 p ->
    let (left', nright') = p in
    Value0 (left', (bwd_neg_fval prec emax nright'))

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
                               | Value res ->
                                 CVMap ((base_null, (ITop res)) :: []))
                         else cv_topify_pair v1 v2
                       | _ :: _ -> cv_topify_pair v1 v2)))
              | _ :: _ -> cv_topify_pair v1 v2)))

(** val cv_lift_unop_itv : (itv -> itv) -> cval -> cval **)

let cv_lift_unop_itv f v = match v with
| CVTop (_, _) -> cv_topify_with_origin Zarith_shim.z_zero v
| CVMap m ->
  (match m with
   | [] -> cv_bottom
   | p :: l ->
     let (b, iv) = p in
     (match l with
      | [] ->
        if (&&) (Zarith_shim.z_eqb b base_null) (ival_is_int_only_b iv)
        then CVMap ((base_null, (ITop (f (ival_to_itv_over iv)))) :: [])
        else cv_topify_with_origin Zarith_shim.z_zero v
      | _ :: _ -> cv_topify_with_origin Zarith_shim.z_zero v))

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
                                          sub (ival_to_itv_over iv1)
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
                                              | Value res ->
                                                CVMap ((base_null, (ITop
                                                  res)) :: []))
                                   else if Zarith_shim.z_eqb b2 base_null
                                        then let delta =
                                               scale factor
                                                 (ival_to_itv_over iv2)
                                             in
                                             CVMap ((b1, (ITop
                                             (sub (ival_to_itv_over iv1)
                                               delta))) :: [])
                                        else cv_topify_pair v1 v2
                              else cv_topify_pair v1 v2
                            | _ :: _ -> cv_topify_pair v1 v2)))
                   | _ :: _ -> cv_topify_pair v1 v2)))

(** val cv_cast_int_to_int : Zarith_shim.z -> bool -> cval -> cval **)

let cv_cast_int_to_int size signed v =
  if Zarith_shim.z_leb size Zarith_shim.z_zero
  then cv_topify_with_origin Zarith_shim.z_zero v
  else (match v with
        | CVTop (bs, org) -> CVTop (bs, org)
        | CVMap m ->
          CVMap
            (cv_map_values (fun k iv ->
              if Zarith_shim.z_eqb k base_null
              then ITop (cast size signed (ival_to_itv_over iv))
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

(** val cv_bitwise_not : cval -> cval **)

let cv_bitwise_not =
  cv_lift_unop_itv bitwise_signed_not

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

(** val cv_backward_comp_int_left : crel -> cval -> cval -> cval **)

let cv_backward_comp_int_left op v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match v1 with
        | CVTop (_, _) -> v1
        | CVMap m ->
          (match m with
           | [] -> v1
           | p :: l ->
             let (b1, iv1) = p in
             (match l with
              | [] ->
                (match v2 with
                 | CVTop (_, _) -> v1
                 | CVMap m0 ->
                   (match m0 with
                    | [] -> v1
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
                         then (match backward_comp_left (crel_to_ival op)
                                       (ival_to_itv_over iv1)
                                       (ival_to_itv_over iv2) with
                               | Bottom -> cv_bottom
                               | Value res ->
                                 CVMap ((base_null, (ITop res)) :: []))
                         else v1
                       | _ :: _ -> v1)))
              | _ :: _ -> v1)))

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

(** val cv_backward_mult_int_left :
    cval -> cval -> cval option cval_or_bottom **)

let cv_backward_mult_int_left right result =
  if (||) (cv_is_bottom right) (cv_is_bottom result)
  then CVBot
  else (match right with
        | CVTop (_, _) -> CVVal None
        | CVMap m ->
          (match m with
           | [] -> CVVal None
           | p :: l ->
             let (b1, iv1) = p in
             (match l with
              | [] ->
                (match result with
                 | CVTop (_, _) -> CVVal None
                 | CVMap m0 ->
                   (match m0 with
                    | [] -> CVVal None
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
                         then (match backward_mult_int_left
                                       (ival_to_itv_over iv1)
                                       (ival_to_itv_over iv2) with
                               | Bottom -> CVBot
                               | Value o ->
                                 (match o with
                                  | Some t ->
                                    CVVal (Some (CVMap ((base_null, (ITop
                                      t)) :: [])))
                                  | None -> CVVal None))
                         else CVVal None
                       | _ :: _ -> CVVal None)))
              | _ :: _ -> CVVal None)))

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

(** val sub0 : Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> fval **)

let sub0 prec emax v1 v2 =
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
           (match neg2 with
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

(** val crel_swap : crel -> crel **)

let crel_swap = function
| CLt -> CGt
| CLe -> CGe
| CGt -> CLt
| CGe -> CLe
| x -> x

(** val crel_neg : crel -> crel **)

let crel_neg = function
| CLt -> CGe
| CLe -> CGt
| CGt -> CLe
| CGe -> CLt
| CEq -> CNe
| CNe -> CEq

(** val is_equality_rel : crel -> bool **)

let is_equality_rel = function
| CEq -> true
| CNe -> true
| _ -> false

(** val binop_to_crel : binop -> crel option **)

let binop_to_crel = function
| BLt -> Some CLt
| BGt -> Some CGt
| BLe -> Some CLe
| BGe -> Some CGe
| BEq -> Some CEq
| BNe -> Some CNe
| _ -> None

(** val ik_bounds_itv : ikind -> itv **)

let ik_bounds_itv ik =
  if Zarith_shim.z_leb ik.ik_size Zarith_shim.z_zero
  then top
  else inject_range (Some (min_int ik.ik_signed ik.ik_size)) (Some
         (max_int ik.ik_signed ik.ik_size))

(** val ik_bounds_cval : ikind -> cval **)

let ik_bounds_cval ik =
  CVMap ((base_null, (ITop (ik_bounds_itv ik))) :: [])

(** val no_overflow_int : ikind -> cval -> bool **)

let no_overflow_int ik v_math =
  (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero ik.ik_size)
    (cv_is_included v_math (ik_bounds_cval ik))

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

(** val cv_non_bottom_opt : cval -> cval option **)

let cv_non_bottom_opt v =
  if cv_is_bottom v then None else Some v

(** val ival_remove_zero : ival -> ival **)

let ival_remove_zero iv = match iv with
| ISet s -> ISet (sorted_remove Zarith_shim.z_zero s)
| ITop t ->
  (match backward_comp_left Ne t (inject_singleton Zarith_shim.z_zero) with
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

(** val range_cval : Zarith_shim.z -> Zarith_shim.z -> cval **)

let range_cval lo hi =
  CVMap ((base_null, (ITop (inject_range (Some lo) (Some hi)))) :: [])

(** val assume_bounded :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> cval -> cval atruth **)

let assume_bounded _ lo hi v =
  if Zarith_shim.z_ltb hi lo
  then TFalse
  else let rng = range_cval lo hi in
       if cv_is_included v rng
       then TTrue
       else let r = cv_narrow v rng in
            if cv_is_bottom r then TFalse else TUnknown r

(** val assume_not_nan : fprec -> cval -> cval atruth **)

let assume_not_nan p = function
| CVTop (bs, org) -> TUnknown (CVTop (bs, org))
| CVMap m ->
  (match map_lookup base_null m with
   | Some i ->
     (match i with
      | IFloat32 fv ->
        (match p with
         | Single ->
           (match fv with
            | FNaN ->
              let m' = cv_map_remove base_null m in
              (match m' with
               | [] -> TFalse
               | _ :: _ -> TUnknown (CVMap m'))
            | FItv (lo, hi, b) ->
              if b
              then TUnknown (CVMap
                     (cv_map_insert base_null (IFloat32 (FItv (lo, hi,
                       false))) m))
              else TTrue)
         | Double -> TTrue)
      | IFloat64 fv ->
        (match p with
         | Single -> TTrue
         | Double ->
           (match fv with
            | FNaN ->
              let m' = cv_map_remove base_null m in
              (match m' with
               | [] -> TFalse
               | _ :: _ -> TUnknown (CVMap m'))
            | FItv (lo, hi, b) ->
              if b
              then TUnknown (CVMap
                     (cv_map_insert base_null (IFloat64 (FItv (lo, hi,
                       false))) m))
              else TTrue))
      | _ -> TTrue)
   | None -> TTrue)

(** val assume_pointer : Zarith_shim.z -> cval -> cval atruth **)

let assume_pointer _ = function
| CVTop (bs, org) -> TUnknown (CVTop (bs, org))
| CVMap m ->
  (match map_lookup base_null m with
   | Some iv ->
     if ival_is_zero_b iv
     then TTrue
     else let keep_zero =
            match iv with
            | ISet s -> sorted_mem_b Zarith_shim.z_zero s
            | IFloat32 fv ->
              contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv
            | IFloat64 fv ->
              contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one)))))))))) fv
            | ITop t -> mem Zarith_shim.z_zero t
          in
          if keep_zero
          then TUnknown (CVMap
                 (cv_map_insert base_null (ITop
                   (inject_singleton Zarith_shim.z_zero)) m))
          else let m' = cv_map_remove base_null m in
               (match m' with
                | [] -> TFalse
                | _ :: _ -> TUnknown (CVMap m'))
   | None -> TTrue)

(** val align_itv : Zarith_shim.z -> itv **)

let align_itv align =
  { min = None; max = None; rem = Zarith_shim.z_zero; modu = align }

(** val cv_map_narrow_ival :
    ival -> (base_id * ival) list -> (base_id * ival) list **)

let rec cv_map_narrow_ival target = function
| [] -> []
| p :: rest ->
  let (k, v) = p in
  let v' = iv_narrow0 v target in
  if ival_is_bottom_b v'
  then cv_map_narrow_ival target rest
  else (k, v') :: (cv_map_narrow_ival target rest)

(** val assume_aligned :
    Zarith_shim.z -> Zarith_shim.z -> cval -> cval atruth **)

let assume_aligned _ align v =
  if Zarith_shim.z_leb align Zarith_shim.z_zero
  then TFalse
  else (match v with
        | CVTop (bs, org) -> TUnknown (CVTop (bs, org))
        | CVMap m ->
          let target = ITop (align_itv align) in
          if forallb (fun kv ->
               (&&) (ival_is_int_only_b (snd kv))
                 (iv_is_included0 (snd kv) target))
               m
          then TTrue
          else let m' = cv_map_narrow_ival target m in
               (match m' with
                | [] -> TFalse
                | _ :: _ -> TUnknown (CVMap m')))

(** val valid_ptr_or_one_past_bounds :
    base_validity -> (Zarith_shim.z * Zarith_shim.z) option **)

let valid_ptr_or_one_past_bounds = function
| VInvalid -> None
| VEmpty -> Some (Zarith_shim.z_zero, Zarith_shim.z_zero)
| VKnown (lo, hi) ->
  if Zarith_shim.z_leb lo (Zarith_shim.z_add hi Zarith_shim.z_one)
  then Some (lo, (Zarith_shim.z_add hi Zarith_shim.z_one))
  else None
| VUnknown (lo, _, max_hi) ->
  if Zarith_shim.z_leb lo (Zarith_shim.z_add max_hi Zarith_shim.z_one)
  then Some (lo, (Zarith_shim.z_add max_hi Zarith_shim.z_one))
  else None
| VVariable (_, _, max_alloc) ->
  if Zarith_shim.z_leb Zarith_shim.z_zero
       (Zarith_shim.z_add max_alloc Zarith_shim.z_one)
  then Some (Zarith_shim.z_zero,
         (Zarith_shim.z_add max_alloc Zarith_shim.z_one))
  else None

(** val ptr_valid_ival : base_validity -> ival option **)

let ptr_valid_ival val0 =
  match valid_ptr_or_one_past_bounds val0 with
  | Some p ->
    let (lo, hi) = p in Some (ITop (inject_range (Some lo) (Some hi)))
  | None -> None

(** val assume_comparable :
    base_env -> Zarith_shim.z -> crel -> cval -> cval -> (cval * cval) atruth **)

let assume_comparable env _ r v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then TTrue
  else if (&&) (cv_is_arithmetic v1) (cv_is_arithmetic v2)
       then TTrue
       else (match v1 with
             | CVTop (_, _) -> TUnknown (v1, v2)
             | CVMap m ->
               (match m with
                | [] -> TUnknown (v1, v2)
                | p :: l ->
                  let (b1, iv1) = p in
                  (match l with
                   | [] ->
                     (match v2 with
                      | CVTop (_, _) -> TUnknown (v1, v2)
                      | CVMap m0 ->
                        (match m0 with
                         | [] -> TUnknown (v1, v2)
                         | p0 :: l0 ->
                           let (b2, iv2) = p0 in
                           (match l0 with
                            | [] ->
                              if Zarith_shim.z_eqb b1 base_null
                              then if negb (is_equality_rel r)
                                   then TFalse
                                   else (match ptr_valid_ival (env b2) with
                                         | Some val_iv2 ->
                                           if (&&) (ival_is_zero_b iv1)
                                                (iv_is_included0 iv2 val_iv2)
                                           then TTrue
                                           else let z_iv = ITop
                                                  (inject_singleton
                                                    Zarith_shim.z_zero)
                                                in
                                                let iv1' = iv_narrow0 iv1 z_iv
                                                in
                                                let iv2' =
                                                  iv_narrow0 iv2 val_iv2
                                                in
                                                if (||)
                                                     (ival_is_bottom_b iv1')
                                                     (ival_is_bottom_b iv2')
                                                then TFalse
                                                else TUnknown ((CVMap
                                                       ((base_null,
                                                       iv1') :: [])), (CVMap
                                                       ((b2, iv2') :: [])))
                                         | None -> TFalse)
                              else if Zarith_shim.z_eqb b2 base_null
                                   then if negb (is_equality_rel r)
                                        then TFalse
                                        else (match ptr_valid_ival (env b1) with
                                              | Some val_iv1 ->
                                                if (&&)
                                                     (iv_is_included0 iv1
                                                       val_iv1)
                                                     (ival_is_zero_b iv2)
                                                then TTrue
                                                else let z_iv = ITop
                                                       (inject_singleton
                                                         Zarith_shim.z_zero)
                                                     in
                                                     let iv1' =
                                                       iv_narrow0 iv1 val_iv1
                                                     in
                                                     let iv2' =
                                                       iv_narrow0 iv2 z_iv
                                                     in
                                                     if (||)
                                                          (ival_is_bottom_b
                                                            iv1')
                                                          (ival_is_bottom_b
                                                            iv2')
                                                     then TFalse
                                                     else TUnknown ((CVMap
                                                            ((b1,
                                                            iv1') :: [])),
                                                            (CVMap
                                                            ((base_null,
                                                            iv2') :: [])))
                                              | None -> TFalse)
                                   else let base_ok =
                                          if Zarith_shim.z_eqb b1 b2
                                          then if is_weak_validity (env b1)
                                               then is_equality_rel r
                                               else true
                                          else is_equality_rel r
                                        in
                                        if negb base_ok
                                        then TFalse
                                        else (match ptr_valid_ival (env b1) with
                                              | Some val_iv1 ->
                                                (match ptr_valid_ival (env b2) with
                                                 | Some val_iv2 ->
                                                   if (&&)
                                                        (iv_is_included0 iv1
                                                          val_iv1)
                                                        (iv_is_included0 iv2
                                                          val_iv2)
                                                   then TTrue
                                                   else let iv1' =
                                                          iv_narrow0 iv1
                                                            val_iv1
                                                        in
                                                        let iv2' =
                                                          iv_narrow0 iv2
                                                            val_iv2
                                                        in
                                                        if (||)
                                                             (ival_is_bottom_b
                                                               iv1')
                                                             (ival_is_bottom_b
                                                               iv2')
                                                        then TFalse
                                                        else TUnknown ((CVMap
                                                               ((b1,
                                                               iv1') :: [])),
                                                               (CVMap ((b2,
                                                               iv2') :: [])))
                                                 | None -> TFalse)
                                              | None -> TFalse)
                            | _ :: _ -> TUnknown (v1, v2))))
                   | _ :: _ -> TUnknown (v1, v2))))

(** val rewrap_integer : Zarith_shim.z -> ikind -> cval -> cval **)

let rewrap_integer _ ik v =
  cv_cast_int_to_int ik.ik_size ik.ik_signed v

(** val forward_unop : Zarith_shim.z -> unop -> ctype -> cval -> cval **)

let forward_unop sc op ty v =
  if cv_is_bottom v
  then cv_bottom
  else (match op with
        | UNeg ->
          (match ty with
           | CTInt ik -> rewrap_integer sc ik (cv_lift_unop_itv neg v)
           | CTFloat p ->
             (match p with
              | Single ->
                (match cv_extract_f32 v with
                 | Some fv ->
                   cv_inject_float32
                     (neg0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))) fv)
                 | None -> cv_bottom)
              | Double ->
                (match cv_extract_f64 v with
                 | Some fv ->
                   cv_inject_float64
                     (neg0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))) fv)
                 | None -> cv_bottom))
           | CTPtr _ -> cv_lift_unop_itv neg v)
        | UBNot ->
          (match ty with
           | CTInt ik -> rewrap_integer sc ik (cv_bitwise_not v)
           | CTFloat _ -> cv_topify_with_origin Zarith_shim.z_zero v
           | CTPtr _ -> cv_bitwise_not v)
        | ULNot ->
          if cv_contains_zero v
          then if cv_contains_non_zero v
               then cv_inject_ival
                      (iv_inject_set sc
                        (Zarith_shim.z_zero :: (Zarith_shim.z_one :: [])))
               else cv_inject_ival (iv_inject_singleton sc Zarith_shim.z_one)
          else if cv_contains_non_zero v
               then cv_inject_ival (iv_inject_singleton sc Zarith_shim.z_zero)
               else cv_bottom)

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

(** val cv_of_fval_truth : truth0 -> cval **)

let cv_of_fval_truth = function
| True0 ->
  CVMap ((base_null, (ITop (inject_singleton Zarith_shim.z_one))) :: [])
| False0 ->
  CVMap ((base_null, (ITop (inject_singleton Zarith_shim.z_zero))) :: [])
| Unknown0 ->
  CVMap ((base_null, (ITop
    (inject_range (Some Zarith_shim.z_zero) (Some Zarith_shim.z_one)))) :: [])

(** val forward_binop_float : fprec -> binop -> cval -> cval -> cval **)

let forward_binop_float p op v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else (match p with
        | Single ->
          (match cv_extract_f32 v1 with
           | Some fv1 ->
             (match cv_extract_f32 v2 with
              | Some fv2 ->
                (match op with
                 | BPlusA ->
                   cv_inject_float32
                     (add0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))) fv1 fv2)
                 | BMinusA ->
                   cv_inject_float32
                     (sub0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))) fv1 fv2)
                 | BMult ->
                   cv_inject_float32
                     (mul0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))) fv1 fv2)
                 | BDiv ->
                   cv_inject_float32
                     (div0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))) fv1 fv2)
                 | BLt ->
                   cv_of_fval_truth
                     (forward_comp0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))) Lt0 fv1 fv2)
                 | BGt ->
                   cv_of_fval_truth
                     (forward_comp0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))) Gt0 fv1 fv2)
                 | BLe ->
                   cv_of_fval_truth
                     (forward_comp0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))) Le0 fv1 fv2)
                 | BGe ->
                   cv_of_fval_truth
                     (forward_comp0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))) Ge0 fv1 fv2)
                 | BEq ->
                   cv_of_fval_truth
                     (forward_comp0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))) Eq0 fv1 fv2)
                 | BNe ->
                   cv_of_fval_truth
                     (forward_comp0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one)))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one))))))) Ne0 fv1 fv2)
                 | _ -> cv_top)
              | None -> cv_bottom)
           | None -> cv_bottom)
        | Double ->
          (match cv_extract_f64 v1 with
           | Some fv1 ->
             (match cv_extract_f64 v2 with
              | Some fv2 ->
                (match op with
                 | BPlusA ->
                   cv_inject_float64
                     (add0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))) fv1 fv2)
                 | BMinusA ->
                   cv_inject_float64
                     (sub0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))) fv1 fv2)
                 | BMult ->
                   cv_inject_float64
                     (mul0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))) fv1 fv2)
                 | BDiv ->
                   cv_inject_float64
                     (div0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))) fv1 fv2)
                 | BLt ->
                   cv_of_fval_truth
                     (forward_comp0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))) Lt0 fv1 fv2)
                 | BGt ->
                   cv_of_fval_truth
                     (forward_comp0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))) Gt0 fv1 fv2)
                 | BLe ->
                   cv_of_fval_truth
                     (forward_comp0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))) Le0 fv1 fv2)
                 | BGe ->
                   cv_of_fval_truth
                     (forward_comp0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))) Ge0 fv1 fv2)
                 | BEq ->
                   cv_of_fval_truth
                     (forward_comp0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))) Eq0 fv1 fv2)
                 | BNe ->
                   cv_of_fval_truth
                     (forward_comp0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                       (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                       Zarith_shim.z_one))))) (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))) Ne0 fv1 fv2)
                 | _ -> cv_top)
              | None -> cv_bottom)
           | None -> cv_bottom))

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

(** val reinterpret : Zarith_shim.z -> ctype -> cval -> cval **)

let reinterpret sc ty = function
| CVTop (bs, org) -> CVTop (bs, org)
| CVMap m ->
  (match m with
   | [] -> cv_bottom
   | _ :: _ ->
     (match ty with
      | CTInt ik ->
        if Zarith_shim.z_leb ik.ik_size Zarith_shim.z_zero
        then cv_topify_with_origin Zarith_shim.z_zero (CVMap m)
        else (match map_lookup base_null m with
              | Some iv ->
                let iv' = iv_reinterpret_as_int sc ik.ik_signed ik.ik_size iv
                in
                if ival_is_bottom_b iv'
                then CVMap (cv_map_remove base_null m)
                else CVMap (cv_map_insert base_null iv' m)
              | None -> CVMap m)
      | CTFloat p ->
        (match m with
         | [] -> cv_topify_with_origin Zarith_shim.z_zero (CVMap m)
         | p0 :: l ->
           let (b, iv) = p0 in
           (match l with
            | [] ->
              if Zarith_shim.z_eqb b base_null
              then cv_inject_ival (iv_reinterpret_as_float p iv)
              else cv_topify_with_origin Zarith_shim.z_zero (CVMap m)
            | _ :: _ -> cv_topify_with_origin Zarith_shim.z_zero (CVMap m)))
      | CTPtr _ ->
        if cv_map_all_int_only m
        then CVMap m
        else cv_topify_with_origin Zarith_shim.z_zero (CVMap m)))

(** val backward_unop :
    Zarith_shim.z -> unop -> ctype -> cval -> cval -> cval option **)

let backward_unop sc op ty v res =
  if (||) (cv_is_bottom v) (cv_is_bottom res)
  then None
  else (match op with
        | UNeg ->
          (match ty with
           | CTInt ik ->
             if no_overflow_int ik (cv_lift_unop_itv neg v)
             then cv_non_bottom_opt (cv_narrow v (cv_lift_unop_itv neg res))
             else Some v
           | CTFloat p ->
             (match p with
              | Single ->
                (match cv_extract_f32 res with
                 | Some fv_res ->
                   cv_non_bottom_opt
                     (cv_narrow v
                       (cv_inject_float32
                         (neg0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                           (Zarith_shim.z_2p (Zarith_shim.z_2p1
                           Zarith_shim.z_one)))) (Zarith_shim.z_2p
                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                           Zarith_shim.z_one))))))) fv_res)))
                 | None -> None)
              | Double ->
                (match cv_extract_f64 res with
                 | Some fv_res ->
                   cv_non_bottom_opt
                     (cv_narrow v
                       (cv_inject_float64
                         (neg0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                           (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                           (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                           (Zarith_shim.z_2p (Zarith_shim.z_2p
                           Zarith_shim.z_one)))))))))) fv_res)))
                 | None -> None))
           | CTPtr _ -> Some v)
        | UBNot ->
          (match ty with
           | CTInt ik ->
             if no_overflow_int ik (cv_bitwise_not v)
             then cv_non_bottom_opt (cv_narrow v (cv_bitwise_not res))
             else Some v
           | _ -> Some v)
        | ULNot ->
          (match ty with
           | CTInt _ ->
             if negb (cv_contains_zero res)
             then cv_non_bottom_opt
                    (cv_narrow v (CVMap ((base_null, (ITop
                      (inject_singleton Zarith_shim.z_zero))) :: [])))
             else if negb (cv_contains_non_zero res)
                  then (match assume_non_zero sc v with
                        | TTrue -> Some v
                        | TFalse -> None
                        | TUnknown v' -> cv_non_bottom_opt v')
                  else Some v
           | _ -> Some v))

(** val cv_pair_non_bottom_opt : cval -> cval -> (cval * cval) option **)

let cv_pair_non_bottom_opt v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2) then None else Some (v1, v2)

(** val backward_binop :
    Zarith_shim.z -> binop -> ctype -> cval -> cval -> cval -> (cval * cval)
    option **)

let backward_binop _ op ty v1 v2 res =
  if (||) ((||) (cv_is_bottom v1) (cv_is_bottom v2)) (cv_is_bottom res)
  then None
  else (match ty with
        | CTInt ik ->
          (match op with
           | BPlusA ->
             if no_overflow_int ik (cv_add_untyped Zarith_shim.z_one v1 v2)
             then cv_pair_non_bottom_opt
                    (cv_narrow v1
                      (cv_sub_untyped_pointwise Zarith_shim.z_one res v2))
                    (cv_narrow v2
                      (cv_sub_untyped_pointwise Zarith_shim.z_one res v1))
             else Some (v1, v2)
           | BMinusA ->
             if no_overflow_int ik
                  (cv_sub_untyped_pointwise Zarith_shim.z_one v1 v2)
             then cv_pair_non_bottom_opt
                    (cv_narrow v1 (cv_add_untyped Zarith_shim.z_one res v2))
                    (cv_narrow v2
                      (cv_sub_untyped_pointwise Zarith_shim.z_one v1 res))
             else Some (v1, v2)
           | BMult ->
             if no_overflow_int ik (cv_mul v1 v2)
             then (match cv_backward_mult_int_left v2 res with
                   | CVBot -> None
                   | CVVal o1 ->
                     (match cv_backward_mult_int_left v1 res with
                      | CVBot -> None
                      | CVVal o2 ->
                        let v1' =
                          match o1 with
                          | Some c1 -> cv_narrow v1 c1
                          | None -> v1
                        in
                        let v2' =
                          match o2 with
                          | Some c2 -> cv_narrow v2 c2
                          | None -> v2
                        in
                        cv_pair_non_bottom_opt v1' v2'))
             else Some (v1, v2)
           | BShiftlt ->
             if Zarith_shim.z_leb ik.ik_size Zarith_shim.z_zero
             then Some (v1, v2)
             else let shift_rng =
                    range_cval Zarith_shim.z_zero
                      (Zarith_shim.z_sub ik.ik_size Zarith_shim.z_one)
                  in
                  let v2' = cv_narrow v2 shift_rng in
                  if cv_is_bottom v2'
                  then None
                  else if no_overflow_int ik (cv_shift_left v1 v2')
                       then let v1' = cv_narrow v1 (cv_shift_right res v2') in
                            cv_pair_non_bottom_opt v1' v2'
                       else Some (v1, v2')
           | BLt ->
             (match binop_to_crel op with
              | Some r ->
                if negb (cv_contains_zero res)
                then cv_pair_non_bottom_opt
                       (cv_backward_comp_int_left r v1 v2)
                       (cv_backward_comp_int_left (crel_swap r) v2 v1)
                else if negb (cv_contains_non_zero res)
                     then cv_pair_non_bottom_opt
                            (cv_backward_comp_int_left (crel_neg r) v1 v2)
                            (cv_backward_comp_int_left
                              (crel_swap (crel_neg r)) v2 v1)
                     else Some (v1, v2)
              | None -> Some (v1, v2))
           | BGt ->
             (match binop_to_crel op with
              | Some r ->
                if negb (cv_contains_zero res)
                then cv_pair_non_bottom_opt
                       (cv_backward_comp_int_left r v1 v2)
                       (cv_backward_comp_int_left (crel_swap r) v2 v1)
                else if negb (cv_contains_non_zero res)
                     then cv_pair_non_bottom_opt
                            (cv_backward_comp_int_left (crel_neg r) v1 v2)
                            (cv_backward_comp_int_left
                              (crel_swap (crel_neg r)) v2 v1)
                     else Some (v1, v2)
              | None -> Some (v1, v2))
           | BLe ->
             (match binop_to_crel op with
              | Some r ->
                if negb (cv_contains_zero res)
                then cv_pair_non_bottom_opt
                       (cv_backward_comp_int_left r v1 v2)
                       (cv_backward_comp_int_left (crel_swap r) v2 v1)
                else if negb (cv_contains_non_zero res)
                     then cv_pair_non_bottom_opt
                            (cv_backward_comp_int_left (crel_neg r) v1 v2)
                            (cv_backward_comp_int_left
                              (crel_swap (crel_neg r)) v2 v1)
                     else Some (v1, v2)
              | None -> Some (v1, v2))
           | BGe ->
             (match binop_to_crel op with
              | Some r ->
                if negb (cv_contains_zero res)
                then cv_pair_non_bottom_opt
                       (cv_backward_comp_int_left r v1 v2)
                       (cv_backward_comp_int_left (crel_swap r) v2 v1)
                else if negb (cv_contains_non_zero res)
                     then cv_pair_non_bottom_opt
                            (cv_backward_comp_int_left (crel_neg r) v1 v2)
                            (cv_backward_comp_int_left
                              (crel_swap (crel_neg r)) v2 v1)
                     else Some (v1, v2)
              | None -> Some (v1, v2))
           | BEq ->
             (match binop_to_crel op with
              | Some r ->
                if negb (cv_contains_zero res)
                then cv_pair_non_bottom_opt
                       (cv_backward_comp_int_left r v1 v2)
                       (cv_backward_comp_int_left (crel_swap r) v2 v1)
                else if negb (cv_contains_non_zero res)
                     then cv_pair_non_bottom_opt
                            (cv_backward_comp_int_left (crel_neg r) v1 v2)
                            (cv_backward_comp_int_left
                              (crel_swap (crel_neg r)) v2 v1)
                     else Some (v1, v2)
              | None -> Some (v1, v2))
           | BNe ->
             (match binop_to_crel op with
              | Some r ->
                if negb (cv_contains_zero res)
                then cv_pair_non_bottom_opt
                       (cv_backward_comp_int_left r v1 v2)
                       (cv_backward_comp_int_left (crel_swap r) v2 v1)
                else if negb (cv_contains_non_zero res)
                     then cv_pair_non_bottom_opt
                            (cv_backward_comp_int_left (crel_neg r) v1 v2)
                            (cv_backward_comp_int_left
                              (crel_swap (crel_neg r)) v2 v1)
                     else Some (v1, v2)
              | None -> Some (v1, v2))
           | _ -> Some (v1, v2))
        | CTFloat p ->
          (match p with
           | Single ->
             (match op with
              | BPlusA ->
                (match cv_extract_f32 v1 with
                 | Some fv1 ->
                   (match cv_extract_f32 v2 with
                    | Some fv2 ->
                      (match cv_extract_f32 res with
                       | Some fvr ->
                         (match backward_add (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p Zarith_shim.z_one)))))))
                                  fv1 fv2 fvr with
                          | Bottom0 -> None
                          | Value0 p0 ->
                            let (l', r') = p0 in
                            cv_pair_non_bottom_opt
                              (cv_narrow v1 (cv_inject_float32 l'))
                              (cv_narrow v2 (cv_inject_float32 r')))
                       | None -> None)
                    | None -> None)
                 | None -> None)
              | BMinusA ->
                (match cv_extract_f32 v1 with
                 | Some fv1 ->
                   (match cv_extract_f32 v2 with
                    | Some fv2 ->
                      (match cv_extract_f32 res with
                       | Some fvr ->
                         (match backward_sub (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p Zarith_shim.z_one)))))))
                                  fv1 fv2 fvr with
                          | Bottom0 -> None
                          | Value0 p0 ->
                            let (l', r') = p0 in
                            cv_pair_non_bottom_opt
                              (cv_narrow v1 (cv_inject_float32 l'))
                              (cv_narrow v2 (cv_inject_float32 r')))
                       | None -> None)
                    | None -> None)
                 | None -> None)
              | BLt ->
                (match binop_to_crel op with
                 | Some r ->
                   if negb (cv_contains_zero res)
                   then cv_pair_non_bottom_opt
                          (cv_backward_comp_float32_left_true r v1 v2)
                          (cv_backward_comp_float32_left_true (crel_swap r) v2
                            v1)
                   else if negb (cv_contains_non_zero res)
                        then cv_pair_non_bottom_opt
                               (cv_backward_comp_float32_left_false r v1 v2)
                               (cv_backward_comp_float32_left_false
                                 (crel_swap r) v2 v1)
                        else Some (v1, v2)
                 | None -> Some (v1, v2))
              | BGt ->
                (match binop_to_crel op with
                 | Some r ->
                   if negb (cv_contains_zero res)
                   then cv_pair_non_bottom_opt
                          (cv_backward_comp_float32_left_true r v1 v2)
                          (cv_backward_comp_float32_left_true (crel_swap r) v2
                            v1)
                   else if negb (cv_contains_non_zero res)
                        then cv_pair_non_bottom_opt
                               (cv_backward_comp_float32_left_false r v1 v2)
                               (cv_backward_comp_float32_left_false
                                 (crel_swap r) v2 v1)
                        else Some (v1, v2)
                 | None -> Some (v1, v2))
              | BLe ->
                (match binop_to_crel op with
                 | Some r ->
                   if negb (cv_contains_zero res)
                   then cv_pair_non_bottom_opt
                          (cv_backward_comp_float32_left_true r v1 v2)
                          (cv_backward_comp_float32_left_true (crel_swap r) v2
                            v1)
                   else if negb (cv_contains_non_zero res)
                        then cv_pair_non_bottom_opt
                               (cv_backward_comp_float32_left_false r v1 v2)
                               (cv_backward_comp_float32_left_false
                                 (crel_swap r) v2 v1)
                        else Some (v1, v2)
                 | None -> Some (v1, v2))
              | BGe ->
                (match binop_to_crel op with
                 | Some r ->
                   if negb (cv_contains_zero res)
                   then cv_pair_non_bottom_opt
                          (cv_backward_comp_float32_left_true r v1 v2)
                          (cv_backward_comp_float32_left_true (crel_swap r) v2
                            v1)
                   else if negb (cv_contains_non_zero res)
                        then cv_pair_non_bottom_opt
                               (cv_backward_comp_float32_left_false r v1 v2)
                               (cv_backward_comp_float32_left_false
                                 (crel_swap r) v2 v1)
                        else Some (v1, v2)
                 | None -> Some (v1, v2))
              | BEq ->
                (match binop_to_crel op with
                 | Some r ->
                   if negb (cv_contains_zero res)
                   then cv_pair_non_bottom_opt
                          (cv_backward_comp_float32_left_true r v1 v2)
                          (cv_backward_comp_float32_left_true (crel_swap r) v2
                            v1)
                   else if negb (cv_contains_non_zero res)
                        then cv_pair_non_bottom_opt
                               (cv_backward_comp_float32_left_false r v1 v2)
                               (cv_backward_comp_float32_left_false
                                 (crel_swap r) v2 v1)
                        else Some (v1, v2)
                 | None -> Some (v1, v2))
              | BNe ->
                (match binop_to_crel op with
                 | Some r ->
                   if negb (cv_contains_zero res)
                   then cv_pair_non_bottom_opt
                          (cv_backward_comp_float32_left_true r v1 v2)
                          (cv_backward_comp_float32_left_true (crel_swap r) v2
                            v1)
                   else if negb (cv_contains_non_zero res)
                        then cv_pair_non_bottom_opt
                               (cv_backward_comp_float32_left_false r v1 v2)
                               (cv_backward_comp_float32_left_false
                                 (crel_swap r) v2 v1)
                        else Some (v1, v2)
                 | None -> Some (v1, v2))
              | _ -> Some (v1, v2))
           | Double ->
             (match op with
              | BPlusA ->
                (match cv_extract_f64 v1 with
                 | Some fv1 ->
                   (match cv_extract_f64 v2 with
                    | Some fv2 ->
                      (match cv_extract_f64 res with
                       | Some fvr ->
                         (match backward_add (Zarith_shim.z_2p1
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                  Zarith_shim.z_one))))) (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p
                                  Zarith_shim.z_one)))))))))) fv1 fv2 fvr with
                          | Bottom0 -> None
                          | Value0 p0 ->
                            let (l', r') = p0 in
                            cv_pair_non_bottom_opt
                              (cv_narrow v1 (cv_inject_float64 l'))
                              (cv_narrow v2 (cv_inject_float64 r')))
                       | None -> None)
                    | None -> None)
                 | None -> None)
              | BMinusA ->
                (match cv_extract_f64 v1 with
                 | Some fv1 ->
                   (match cv_extract_f64 v2 with
                    | Some fv2 ->
                      (match cv_extract_f64 res with
                       | Some fvr ->
                         (match backward_sub (Zarith_shim.z_2p1
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p1
                                  Zarith_shim.z_one))))) (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p (Zarith_shim.z_2p
                                  (Zarith_shim.z_2p
                                  Zarith_shim.z_one)))))))))) fv1 fv2 fvr with
                          | Bottom0 -> None
                          | Value0 p0 ->
                            let (l', r') = p0 in
                            cv_pair_non_bottom_opt
                              (cv_narrow v1 (cv_inject_float64 l'))
                              (cv_narrow v2 (cv_inject_float64 r')))
                       | None -> None)
                    | None -> None)
                 | None -> None)
              | BLt ->
                (match binop_to_crel op with
                 | Some r ->
                   if negb (cv_contains_zero res)
                   then cv_pair_non_bottom_opt
                          (cv_backward_comp_float64_left_true r v1 v2)
                          (cv_backward_comp_float64_left_true (crel_swap r) v2
                            v1)
                   else if negb (cv_contains_non_zero res)
                        then cv_pair_non_bottom_opt
                               (cv_backward_comp_float64_left_false r v1 v2)
                               (cv_backward_comp_float64_left_false
                                 (crel_swap r) v2 v1)
                        else Some (v1, v2)
                 | None -> Some (v1, v2))
              | BGt ->
                (match binop_to_crel op with
                 | Some r ->
                   if negb (cv_contains_zero res)
                   then cv_pair_non_bottom_opt
                          (cv_backward_comp_float64_left_true r v1 v2)
                          (cv_backward_comp_float64_left_true (crel_swap r) v2
                            v1)
                   else if negb (cv_contains_non_zero res)
                        then cv_pair_non_bottom_opt
                               (cv_backward_comp_float64_left_false r v1 v2)
                               (cv_backward_comp_float64_left_false
                                 (crel_swap r) v2 v1)
                        else Some (v1, v2)
                 | None -> Some (v1, v2))
              | BLe ->
                (match binop_to_crel op with
                 | Some r ->
                   if negb (cv_contains_zero res)
                   then cv_pair_non_bottom_opt
                          (cv_backward_comp_float64_left_true r v1 v2)
                          (cv_backward_comp_float64_left_true (crel_swap r) v2
                            v1)
                   else if negb (cv_contains_non_zero res)
                        then cv_pair_non_bottom_opt
                               (cv_backward_comp_float64_left_false r v1 v2)
                               (cv_backward_comp_float64_left_false
                                 (crel_swap r) v2 v1)
                        else Some (v1, v2)
                 | None -> Some (v1, v2))
              | BGe ->
                (match binop_to_crel op with
                 | Some r ->
                   if negb (cv_contains_zero res)
                   then cv_pair_non_bottom_opt
                          (cv_backward_comp_float64_left_true r v1 v2)
                          (cv_backward_comp_float64_left_true (crel_swap r) v2
                            v1)
                   else if negb (cv_contains_non_zero res)
                        then cv_pair_non_bottom_opt
                               (cv_backward_comp_float64_left_false r v1 v2)
                               (cv_backward_comp_float64_left_false
                                 (crel_swap r) v2 v1)
                        else Some (v1, v2)
                 | None -> Some (v1, v2))
              | BEq ->
                (match binop_to_crel op with
                 | Some r ->
                   if negb (cv_contains_zero res)
                   then cv_pair_non_bottom_opt
                          (cv_backward_comp_float64_left_true r v1 v2)
                          (cv_backward_comp_float64_left_true (crel_swap r) v2
                            v1)
                   else if negb (cv_contains_non_zero res)
                        then cv_pair_non_bottom_opt
                               (cv_backward_comp_float64_left_false r v1 v2)
                               (cv_backward_comp_float64_left_false
                                 (crel_swap r) v2 v1)
                        else Some (v1, v2)
                 | None -> Some (v1, v2))
              | BNe ->
                (match binop_to_crel op with
                 | Some r ->
                   if negb (cv_contains_zero res)
                   then cv_pair_non_bottom_opt
                          (cv_backward_comp_float64_left_true r v1 v2)
                          (cv_backward_comp_float64_left_true (crel_swap r) v2
                            v1)
                   else if negb (cv_contains_non_zero res)
                        then cv_pair_non_bottom_opt
                               (cv_backward_comp_float64_left_false r v1 v2)
                               (cv_backward_comp_float64_left_false
                                 (crel_swap r) v2 v1)
                        else Some (v1, v2)
                 | None -> Some (v1, v2))
              | _ -> Some (v1, v2)))
        | CTPtr _ -> Some (v1, v2))

(** val backward_cast :
    Zarith_shim.z -> ctype -> ctype -> cval -> cval -> cval option **)

let backward_cast sc src dst v res =
  if (||) (cv_is_bottom v) (cv_is_bottom res)
  then None
  else (match src with
        | CTInt _ ->
          (match dst with
           | CTInt ik2 ->
             if no_overflow_int ik2 v
             then cv_non_bottom_opt (cv_narrow v res)
             else Some v
           | CTFloat p ->
             (match res with
              | CVTop (_, _) -> Some v
              | CVMap m ->
                (match map_lookup base_null m with
                 | Some iv_res ->
                   (match iv_cast_int_to_float_inverse sc p iv_res with
                    | Some iv_pre ->
                      cv_non_bottom_opt (cv_narrow v (cv_inject_ival iv_pre))
                    | None -> None)
                 | None -> None))
           | CTPtr _ -> Some v)
        | CTFloat p ->
          (match p with
           | Single ->
             (match dst with
              | CTInt ik ->
                let res_b =
                  if Zarith_shim.z_ltb Zarith_shim.z_zero ik.ik_size
                  then cv_narrow res (ik_bounds_cval ik)
                  else res
                in
                (match res_b with
                 | CVTop (_, _) -> Some v
                 | CVMap m ->
                   (match map_lookup base_null m with
                    | Some iv_res ->
                      (match iv_cast_float_to_int_inverse p iv_res with
                       | Some iv_pre ->
                         cv_non_bottom_opt
                           (cv_narrow v (cv_inject_ival iv_pre))
                       | None -> None)
                    | None -> None))
              | CTFloat p0 ->
                (match p0 with
                 | Single -> cv_non_bottom_opt (cv_narrow v res)
                 | Double ->
                   (match cv_extract_f64 res with
                    | Some fv_res ->
                      (match backward_cast_s2d fv_res with
                       | Bottom0 -> None
                       | Value0 fv_pre ->
                         cv_non_bottom_opt
                           (cv_narrow v (cv_inject_float32 fv_pre)))
                    | None -> None))
              | CTPtr _ -> Some v)
           | Double ->
             (match dst with
              | CTInt ik ->
                let res_b =
                  if Zarith_shim.z_ltb Zarith_shim.z_zero ik.ik_size
                  then cv_narrow res (ik_bounds_cval ik)
                  else res
                in
                (match res_b with
                 | CVTop (_, _) -> Some v
                 | CVMap m ->
                   (match map_lookup base_null m with
                    | Some iv_res ->
                      (match iv_cast_float_to_int_inverse p iv_res with
                       | Some iv_pre ->
                         cv_non_bottom_opt
                           (cv_narrow v (cv_inject_ival iv_pre))
                       | None -> None)
                    | None -> None))
              | CTFloat p0 ->
                (match p0 with
                 | Single ->
                   (match cv_extract_f32 res with
                    | Some fv_res ->
                      (match backward_cast_d2s fv_res with
                       | Bottom0 -> None
                       | Value0 fv_pre ->
                         cv_non_bottom_opt
                           (cv_narrow v (cv_inject_float64 fv_pre)))
                    | None -> None)
                 | Double -> cv_non_bottom_opt (cv_narrow v res))
              | CTPtr _ -> Some v))
        | CTPtr _ -> Some v)

(** val sc_default : Zarith_shim.z **)

let sc_default =
  default_small_cardinal

(** val api_iv_bottom : ival **)

let api_iv_bottom =
  iv_bottom

(** val api_iv_zero : ival **)

let api_iv_zero =
  iv_zero

(** val api_iv_one : ival **)

let api_iv_one =
  iv_one

(** val api_iv_top : ival **)

let api_iv_top =
  iv_top

(** val api_iv_inject_singleton : Zarith_shim.z -> ival **)

let api_iv_inject_singleton z0 =
  iv_inject_singleton sc_default z0

(** val api_iv_inject_set : Zarith_shim.z list -> ival **)

let api_iv_inject_set l =
  iv_inject_set sc_default l

(** val api_iv_inject_range :
    Zarith_shim.z option -> Zarith_shim.z option -> ival **)

let api_iv_inject_range mn mx =
  iv_inject_range sc_default mn mx

(** val api_iv_inject_interval :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z ->
    Zarith_shim.z -> ival **)

let api_iv_inject_interval mn mx r m =
  iv_inject_interval sc_default mn mx r m

(** val api_iv_inject_float32 : fval -> ival **)

let api_iv_inject_float32 =
  iv_inject_float32

(** val api_iv_inject_float64 : fval -> ival **)

let api_iv_inject_float64 =
  iv_inject_float64

(** val api_iv_is_bottom : ival -> bool **)

let api_iv_is_bottom =
  iv_is_bottom

(** val api_iv_is_zero : ival -> bool **)

let api_iv_is_zero =
  iv_is_zero

(** val api_iv_is_int : ival -> bool **)

let api_iv_is_int =
  iv_is_int

(** val api_iv_is_float : ival -> bool **)

let api_iv_is_float =
  iv_is_float

(** val api_iv_contains_zero : ival -> bool **)

let api_iv_contains_zero =
  iv_contains_zero

(** val api_iv_contains_non_zero : ival -> bool **)

let api_iv_contains_non_zero =
  iv_contains_non_zero

(** val api_iv_cardinal_zero_or_one : ival -> bool **)

let api_iv_cardinal_zero_or_one =
  iv_cardinal_zero_or_one

(** val api_iv_project_small_set : ival -> int_set option **)

let api_iv_project_small_set =
  iv_project_small_set

(** val api_iv_is_included : ival -> ival -> bool **)

let api_iv_is_included =
  iv_is_included

(** val api_iv_join : ival -> ival -> ival option **)

let api_iv_join v1 v2 =
  iv_join sc_default v1 v2

(** val api_iv_narrow : ival -> ival -> ival **)

let api_iv_narrow v1 v2 =
  iv_narrow sc_default v1 v2

(** val api_iv_widen : Zarith_shim.z list -> ival -> ival -> ival option **)

let api_iv_widen hints v1 v2 =
  iv_widen sc_default hints v1 v2

(** val api_iv_add_int : ival -> ival -> ival **)

let api_iv_add_int v1 v2 =
  iv_add_int sc_default v1 v2

(** val api_iv_sub_int : ival -> ival -> ival **)

let api_iv_sub_int v1 v2 =
  iv_sub_int sc_default v1 v2

(** val api_iv_mul : ival -> ival -> ival **)

let api_iv_mul v1 v2 =
  iv_mul sc_default v1 v2

(** val api_iv_div : ival -> ival -> ival **)

let api_iv_div v1 v2 =
  iv_div sc_default v1 v2

(** val api_iv_c_rem : ival -> ival -> ival **)

let api_iv_c_rem v1 v2 =
  iv_c_rem sc_default v1 v2

(** val api_iv_cast_int_to_int : Zarith_shim.z -> bool -> ival -> ival **)

let api_iv_cast_int_to_int size signed v =
  iv_cast_int_to_int sc_default size signed v

(** val api_iv_bitwise_and : ival -> ival -> ival **)

let api_iv_bitwise_and v1 v2 =
  iv_bitwise_and sc_default v1 v2

(** val api_iv_bitwise_or : ival -> ival -> ival **)

let api_iv_bitwise_or v1 v2 =
  iv_bitwise_or sc_default v1 v2

(** val api_iv_bitwise_xor : ival -> ival -> ival **)

let api_iv_bitwise_xor v1 v2 =
  iv_bitwise_xor sc_default v1 v2

(** val api_iv_bitwise_not : Zarith_shim.z -> bool -> ival -> ival **)

let api_iv_bitwise_not size signed v =
  iv_bitwise_not sc_default size signed v

(** val api_iv_shift_left : ival -> ival -> ival **)

let api_iv_shift_left v1 v2 =
  iv_shift_left sc_default v1 v2

(** val api_iv_shift_right : ival -> ival -> ival **)

let api_iv_shift_right v1 v2 =
  iv_shift_right sc_default v1 v2

(** val api_iv_forward_comp_int : crel -> ival -> ival -> ctruth **)

let api_iv_forward_comp_int =
  iv_forward_comp_int

(** val api_iv_backward_comp_int_left : crel -> ival -> ival -> ival **)

let api_iv_backward_comp_int_left r v1 v2 =
  iv_backward_comp_int_left sc_default r v1 v2

(** val api_iv_backward_mult_int_left :
    ival -> ival -> ival option cval_or_bottom **)

let api_iv_backward_mult_int_left right result =
  iv_backward_mult_int_left sc_default right result

(** val api_iv_reinterpret_as_float : fprec -> ival -> ival **)

let api_iv_reinterpret_as_float =
  iv_reinterpret_as_float

(** val api_iv_reinterpret_as_int : bool -> Zarith_shim.z -> ival -> ival **)

let api_iv_reinterpret_as_int signed size iv =
  iv_reinterpret_as_int sc_default signed size iv

(** val api_iv_cast_float_to_int : bool -> Zarith_shim.z -> ival -> ival **)

let api_iv_cast_float_to_int signed size iv =
  iv_cast_float_to_int sc_default signed size iv

(** val api_iv_cast_int_to_float : fprec -> ival -> ival **)

let api_iv_cast_int_to_float =
  iv_cast_int_to_float

(** val api_iv_cast_float_to_int_inverse : fprec -> ival -> ival option **)

let api_iv_cast_float_to_int_inverse =
  iv_cast_float_to_int_inverse

(** val api_iv_cast_int_to_float_inverse : fprec -> ival -> ival option **)

let api_iv_cast_int_to_float_inverse p iv =
  iv_cast_int_to_float_inverse sc_default p iv

(** val api_cv_bottom : cval **)

let api_cv_bottom =
  cv_bottom

(** val api_cv_top : cval **)

let api_cv_top =
  cv_top

(** val api_cv_top_int : cval **)

let api_cv_top_int =
  cv_top_int

(** val api_cv_singleton_zero : cval **)

let api_cv_singleton_zero =
  cv_singleton_zero

(** val api_cv_inject_int : Zarith_shim.z -> cval **)

let api_cv_inject_int =
  cv_inject_int

(** val api_cv_inject_ival : ival -> cval **)

let api_cv_inject_ival =
  cv_inject_ival

(** val api_cv_inject_float32 : fval -> cval **)

let api_cv_inject_float32 =
  cv_inject_float32

(** val api_cv_inject_float64 : fval -> cval **)

let api_cv_inject_float64 =
  cv_inject_float64

(** val api_cv_inject_ptr : base_id -> ival -> cval **)

let api_cv_inject_ptr =
  cv_inject_ptr

(** val api_cv_is_bottom : cval -> bool **)

let api_cv_is_bottom =
  cv_is_bottom

(** val api_cv_is_arithmetic : cval -> bool **)

let api_cv_is_arithmetic =
  cv_is_arithmetic

(** val api_cv_is_isotropic : cval -> bool **)

let api_cv_is_isotropic =
  cv_is_isotropic

(** val api_cv_contains_zero : cval -> bool **)

let api_cv_contains_zero =
  cv_contains_zero

(** val api_cv_contains_non_zero : cval -> bool **)

let api_cv_contains_non_zero =
  cv_contains_non_zero

(** val api_cv_cardinal_zero_or_one : cval -> bool **)

let api_cv_cardinal_zero_or_one =
  cv_cardinal_zero_or_one

(** val api_cv_may_reach : base_id -> cval -> bool **)

let api_cv_may_reach =
  cv_may_reach

(** val api_cv_topify_with_origin : origin -> cval -> cval **)

let api_cv_topify_with_origin =
  cv_topify_with_origin

(** val api_cv_filter_base : (base_id -> bool) -> cval -> cval **)

let api_cv_filter_base =
  cv_filter_base

(** val api_cv_remove_escaping_locals : (base_id -> bool) -> cval -> cval **)

let api_cv_remove_escaping_locals =
  cv_remove_escaping_locals

(** val api_cv_replace_base : base_id -> base_id -> cval -> cval **)

let api_cv_replace_base =
  cv_replace_base

(** val api_cv_is_included : cval -> cval -> bool **)

let api_cv_is_included =
  cv_is_included

(** val api_cv_join : cval -> cval -> cval **)

let api_cv_join v1 v2 =
  cv_join sc_default v1 v2

(** val api_cv_narrow : cval -> cval -> cval **)

let api_cv_narrow =
  cv_narrow

(** val api_cv_widen : Zarith_shim.z list -> cval -> cval -> cval **)

let api_cv_widen hints v1 v2 =
  cv_widen sc_default hints v1 v2

(** val api_cv_anisotropic_cast : Zarith_shim.z -> cval -> cval **)

let api_cv_anisotropic_cast =
  cv_anisotropic_cast

(** val api_cv_extract_bits :
    bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> cval -> cval **)

let api_cv_extract_bits =
  cv_extract_bits

(** val api_cv_shift_bits : Zarith_shim.z -> cval -> cval **)

let api_cv_shift_bits =
  cv_shift_bits

(** val api_cv_merge_neutral_element : cval **)

let api_cv_merge_neutral_element =
  cv_merge_neutral_element

(** val api_cv_merge_distinct_bits : bool -> cval -> cval -> cval **)

let api_cv_merge_distinct_bits =
  cv_merge_distinct_bits

(** val api_cv_add_untyped : Zarith_shim.z -> cval -> cval -> cval **)

let api_cv_add_untyped =
  cv_add_untyped

(** val api_cv_sub_untyped_pointwise :
    Zarith_shim.z -> cval -> cval -> cval **)

let api_cv_sub_untyped_pointwise =
  cv_sub_untyped_pointwise

(** val api_cv_cast_int_to_int : Zarith_shim.z -> bool -> cval -> cval **)

let api_cv_cast_int_to_int =
  cv_cast_int_to_int

(** val api_cv_mul : cval -> cval -> cval **)

let api_cv_mul =
  cv_mul

(** val api_cv_div : cval -> cval -> cval **)

let api_cv_div =
  cv_div

(** val api_cv_c_rem : cval -> cval -> cval **)

let api_cv_c_rem =
  cv_c_rem

(** val api_cv_shift_left : cval -> cval -> cval **)

let api_cv_shift_left =
  cv_shift_left

(** val api_cv_shift_right : cval -> cval -> cval **)

let api_cv_shift_right =
  cv_shift_right

(** val api_cv_bitwise_and : cval -> cval -> cval **)

let api_cv_bitwise_and =
  cv_bitwise_and

(** val api_cv_bitwise_or : cval -> cval -> cval **)

let api_cv_bitwise_or =
  cv_bitwise_or

(** val api_cv_bitwise_xor : cval -> cval -> cval **)

let api_cv_bitwise_xor =
  cv_bitwise_xor

(** val api_cv_bitwise_not : cval -> cval **)

let api_cv_bitwise_not =
  cv_bitwise_not

(** val api_cv_forward_comp_int : crel -> cval -> cval -> ctruth **)

let api_cv_forward_comp_int =
  cv_forward_comp_int

(** val api_cv_backward_comp_int_left : crel -> cval -> cval -> cval **)

let api_cv_backward_comp_int_left =
  cv_backward_comp_int_left

(** val api_cv_backward_comp_float32_left_true :
    crel -> cval -> cval -> cval **)

let api_cv_backward_comp_float32_left_true =
  cv_backward_comp_float32_left_true

(** val api_cv_backward_comp_float32_left_false :
    crel -> cval -> cval -> cval **)

let api_cv_backward_comp_float32_left_false =
  cv_backward_comp_float32_left_false

(** val api_cv_backward_comp_float64_left_true :
    crel -> cval -> cval -> cval **)

let api_cv_backward_comp_float64_left_true =
  cv_backward_comp_float64_left_true

(** val api_cv_backward_comp_float64_left_false :
    crel -> cval -> cval -> cval **)

let api_cv_backward_comp_float64_left_false =
  cv_backward_comp_float64_left_false

(** val api_cv_backward_mult_int_left :
    cval -> cval -> cval option cval_or_bottom **)

let api_cv_backward_mult_int_left =
  cv_backward_mult_int_left

(** val api_assume_non_zero : cval -> cval atruth **)

let api_assume_non_zero v =
  assume_non_zero sc_default v

(** val api_assume_bounded :
    Zarith_shim.z -> Zarith_shim.z -> cval -> cval atruth **)

let api_assume_bounded lo hi v =
  assume_bounded sc_default lo hi v

(** val api_assume_not_nan : fprec -> cval -> cval atruth **)

let api_assume_not_nan =
  assume_not_nan

(** val api_assume_pointer : cval -> cval atruth **)

let api_assume_pointer v =
  assume_pointer sc_default v

(** val api_assume_aligned : Zarith_shim.z -> cval -> cval atruth **)

let api_assume_aligned align v =
  assume_aligned sc_default align v

(** val api_assume_comparable :
    base_env -> crel -> cval -> cval -> (cval * cval) atruth **)

let api_assume_comparable env r v1 v2 =
  assume_comparable env sc_default r v1 v2

(** val api_forward_unop : unop -> ctype -> cval -> cval **)

let api_forward_unop op ty v =
  forward_unop sc_default op ty v

(** val api_forward_binop_int : binop -> ikind -> cval -> cval -> cval **)

let api_forward_binop_int op ik v1 v2 =
  forward_binop_int sc_default op ik v1 v2

(** val api_forward_binop_float : fprec -> binop -> cval -> cval -> cval **)

let api_forward_binop_float =
  forward_binop_float

(** val api_forward_cast : ctype -> ctype -> cval -> cval **)

let api_forward_cast src dst v =
  forward_cast sc_default src dst v

(** val api_rewrap_integer : ikind -> cval -> cval **)

let api_rewrap_integer ik v =
  rewrap_integer sc_default ik v

(** val api_reinterpret : ctype -> cval -> cval **)

let api_reinterpret ty v =
  reinterpret sc_default ty v

(** val api_backward_unop : unop -> ctype -> cval -> cval -> cval option **)

let api_backward_unop op ty v res =
  backward_unop sc_default op ty v res

(** val api_backward_binop :
    binop -> ctype -> cval -> cval -> cval -> (cval * cval) option **)

let api_backward_binop op ty v1 v2 res =
  backward_binop sc_default op ty v1 v2 res

(** val api_backward_cast : ctype -> ctype -> cval -> cval -> cval option **)

let api_backward_cast src dst v res =
  backward_cast sc_default src dst v res

(** val cardinal : itv -> Zarith_shim.z option **)

let cardinal t =
  match t.min with
  | Some mn ->
    (match t.max with
     | Some mx ->
       Some
         (Zarith_shim.z_add (ediv_eucl (Zarith_shim.z_sub mx mn) t.modu)
           Zarith_shim.z_one)
     | None -> None)
  | None -> None

(** val cardinal_zero_or_one : itv -> bool **)

let cardinal_zero_or_one t =
  match t.min with
  | Some mn ->
    (match t.max with
     | Some mx -> Zarith_shim.z_eqb mn mx
     | None -> false)
  | None -> false

(** val intersects : itv -> itv -> bool **)

let intersects t1 t2 =
  match narrow t1 t2 with
  | Bottom -> false
  | Value _ -> true

(** val no_gap_bound :
    Zarith_shim.z option -> Zarith_shim.z option -> Zarith_shim.z -> bool **)

let no_gap_bound mx mn m =
  match mx with
  | Some b ->
    (match mn with
     | Some a -> Zarith_shim.z_leb a (Zarith_shim.z_add b m)
     | None -> true)
  | None -> true

(** val link : itv -> itv -> itv **)

let link t1 t2 =
  if (&&)
       ((&&)
         ((&&) (Zarith_shim.z_eqb t1.rem t2.rem)
           (Zarith_shim.z_eqb t1.modu t2.modu))
         (no_gap_bound t1.max t2.min t1.modu))
       (no_gap_bound t2.max t1.min t1.modu)
  then { min = (min_min t1.min t2.min); max = (max_max t1.max t2.max); rem =
         t1.rem; modu = t1.modu }
  else t1

(** val add_under : itv -> itv -> itv or_bottom **)

let add_under t1 t2 =
  if Zarith_shim.z_eqb t1.modu t2.modu
  then let m = t1.modu in
       let r = Zarith_shim.z_fmod (Zarith_shim.z_add t1.rem t2.rem) m in
       let mn = opt_map2 Zarith_shim.z_add t1.min t2.min in
       let mx = opt_map2 Zarith_shim.z_add t1.max t2.max in
       Value { min = mn; max = mx; rem = r; modu = m }
  else Bottom

(** val all_positives : itv -> bool **)

let all_positives t =
  match t.min with
  | Some m -> Zarith_shim.z_geb m Zarith_shim.z_zero
  | None -> false

(** val all_negatives : itv -> bool **)

let all_negatives t =
  match t.max with
  | Some m -> Zarith_shim.z_leb m Zarith_shim.z_zero
  | None -> false

(** val div_op : bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let div_op pos a f =
  if pos then ediv_eucl a f else Zarith_shim.z_quot a f

(** val scale_div_exact_cond : bool -> Zarith_shim.z -> itv -> bool **)

let scale_div_exact_cond pos f t =
  (&&)
    ((||) ((||) ((||) (all_negatives t) pos) (all_positives t))
      (Zarith_shim.z_eqb (erem_eucl t.rem f) Zarith_shim.z_zero))
    (Zarith_shim.z_eqb (erem_eucl t.modu f) Zarith_shim.z_zero)

(** val scale_div : bool -> Zarith_shim.z -> itv -> itv **)

let scale_div pos f t =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then top
  else let div_f = fun a -> div_op pos a f in
       let (r', m') =
         if scale_div_exact_cond pos f t
         then let m' = Zarith_shim.z_abs (div_f t.modu) in
              let r0 =
                if all_negatives t
                then Zarith_shim.z_sub t.rem t.modu
                else t.rem
              in
              ((Zarith_shim.z_fmod (div_f r0) m'), m')
         else (Zarith_shim.z_zero, Zarith_shim.z_one)
       in
       let dmn = option_map div_f t.min in
       let dmx = option_map div_f t.max in
       if Zarith_shim.z_gtb f Zarith_shim.z_zero
       then { min = dmn; max = dmx; rem = r'; modu = m' }
       else { min = dmx; max = dmn; rem = r'; modu = m' }

(** val scale_div_under : bool -> Zarith_shim.z -> itv -> itv or_bottom **)

let scale_div_under pos f t =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then Bottom
  else if scale_div_exact_cond pos f t
       then let div_f = fun a -> div_op pos a f in
            let m' = Zarith_shim.z_abs (div_f t.modu) in
            let r0 =
              if all_negatives t
              then Zarith_shim.z_sub t.rem t.modu
              else t.rem
            in
            let r' = Zarith_shim.z_fmod (div_f r0) m' in
            let dmn = option_map div_f t.min in
            let dmx = option_map div_f t.max in
            if Zarith_shim.z_gtb f Zarith_shim.z_zero
            then Value { min = dmn; max = dmx; rem = r'; modu = m' }
            else Value { min = dmx; max = dmn; rem = r'; modu = m' }
       else Bottom

(** val rem_op : bool -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let rem_op pos a f =
  if pos then erem_eucl a f else Zarith_shim.z_rem a f

(** val scale_rem : bool -> Zarith_shim.z -> itv -> itv **)

let scale_rem pos f t =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then top
  else let f' = Zarith_shim.z_abs f in
       let rem_f = fun a -> rem_op pos a f' in
       let m' = Zarith_shim.z_gcd f' t.modu in
       let r' = Zarith_shim.z_fmod t.rem m' in
       let (mn_rem, mx_rem) =
         match t.min with
         | Some mn ->
           (match t.max with
            | Some mx ->
              let div_f = fun a -> div_op pos a f' in
              if Zarith_shim.z_eqb (div_f mn) (div_f mx)
              then ((rem_f mn), (rem_f mx))
              else if pos
                   then ((round_up_to_r Zarith_shim.z_zero r' m'),
                          (round_down_to_r
                            (Zarith_shim.z_sub f' Zarith_shim.z_one) r' m'))
                   else let mn0 =
                          if all_positives t
                          then Zarith_shim.z_zero
                          else Zarith_shim.z_opp
                                 (Zarith_shim.z_sub f' Zarith_shim.z_one)
                        in
                        let mx0 =
                          if all_negatives t
                          then Zarith_shim.z_zero
                          else Zarith_shim.z_sub f' Zarith_shim.z_one
                        in
                        ((round_up_to_r mn0 r' m'),
                        (round_down_to_r mx0 r' m'))
            | None ->
              if pos
              then ((round_up_to_r Zarith_shim.z_zero r' m'),
                     (round_down_to_r (Zarith_shim.z_sub f' Zarith_shim.z_one)
                       r' m'))
              else let mn0 =
                     if all_positives t
                     then Zarith_shim.z_zero
                     else Zarith_shim.z_opp
                            (Zarith_shim.z_sub f' Zarith_shim.z_one)
                   in
                   let mx0 =
                     if all_negatives t
                     then Zarith_shim.z_zero
                     else Zarith_shim.z_sub f' Zarith_shim.z_one
                   in
                   ((round_up_to_r mn0 r' m'), (round_down_to_r mx0 r' m')))
         | None ->
           if pos
           then ((round_up_to_r Zarith_shim.z_zero r' m'),
                  (round_down_to_r (Zarith_shim.z_sub f' Zarith_shim.z_one) r'
                    m'))
           else let mn0 =
                  if all_positives t
                  then Zarith_shim.z_zero
                  else Zarith_shim.z_opp
                         (Zarith_shim.z_sub f' Zarith_shim.z_one)
                in
                let mx0 =
                  if all_negatives t
                  then Zarith_shim.z_zero
                  else Zarith_shim.z_sub f' Zarith_shim.z_one
                in
                ((round_up_to_r mn0 r' m'), (round_down_to_r mx0 r' m'))
       in
       { min = (Some mn_rem); max = (Some mx_rem); rem = r'; modu = m' }

(** val subdivide : itv -> (itv * itv) option **)

let subdivide t =
  match t.min with
  | Some mn ->
    (match t.max with
     | Some mx ->
       if Zarith_shim.z_ltb mn mx
       then let mean =
              ediv_eucl (Zarith_shim.z_add mn mx) (Zarith_shim.z_2p
                Zarith_shim.z_one)
            in
            let succmean = Zarith_shim.z_add mean Zarith_shim.z_one in
            let r = t.rem in
            let m = t.modu in
            let t1 = { min = (Some mn); max = (Some
              (round_down_to_r mean r m)); rem = r; modu = m }
            in
            let t2 = { min = (Some (round_up_to_r succmean r m)); max = (Some
              mx); rem = r; modu = m }
            in
            Some (t1, t2)
       else None
     | None -> None)
  | None -> None

(** val reduce_sign : itv -> bool -> itv or_bottom **)

let reduce_sign t b =
  let r = t.rem in
  let m = t.modu in
  if b
  then let mx' =
         match t.max with
         | Some u ->
           if Zarith_shim.z_ltb u Zarith_shim.z_zero
           then Some u
           else Some
                  (round_down_to_r (Zarith_shim.z_opp Zarith_shim.z_one) r m)
         | None ->
           Some (round_down_to_r (Zarith_shim.z_opp Zarith_shim.z_one) r m)
       in
       make_or_bottom t.min mx' r m
  else let mn' =
         match t.min with
         | Some l ->
           if Zarith_shim.z_leb Zarith_shim.z_zero l
           then Some l
           else Some (round_up_to_r Zarith_shim.z_zero r m)
         | None -> Some (round_up_to_r Zarith_shim.z_zero r m)
       in
       make_or_bottom mn' t.max r m

(** val z_testbit : Zarith_shim.z -> Zarith_shim.z -> bool **)

let z_testbit x i =
  if Zarith_shim.z_ltb i Zarith_shim.z_zero
  then false
  else Zarith_shim.z_eqb
         (Zarith_shim.z_land (Zarith_shim.z_shiftr x i) Zarith_shim.z_one)
         Zarith_shim.z_one

(** val reduce_bit : Zarith_shim.z -> itv -> bool -> itv or_bottom **)

let reduce_bit i t b =
  if Zarith_shim.z_ltb i Zarith_shim.z_zero
  then if b then Bottom else Value t
  else let r = t.rem in
       let m = t.modu in
       let power = Zarith_shim.z_shiftl Zarith_shim.z_one i in
       let mask0 =
         Zarith_shim.z_pred
           (Zarith_shim.z_shiftl Zarith_shim.z_one
             (Zarith_shim.z_add i Zarith_shim.z_one))
       in
       let mn' =
         match t.min with
         | Some l ->
           if negb (eqb (z_testbit l i) b)
           then let lo =
                  if b
                  then Zarith_shim.z_lor
                         (Zarith_shim.z_land l (Zarith_shim.z_lnot mask0))
                         power
                  else Zarith_shim.z_succ (Zarith_shim.z_lor l mask0)
                in
                Some (round_up_to_r lo r m)
           else Some l
         | None -> None
       in
       let mx' =
         match t.max with
         | Some u ->
           if negb (eqb (z_testbit u i) b)
           then let hi =
                  if b
                  then Zarith_shim.z_pred
                         (Zarith_shim.z_land u (Zarith_shim.z_lnot mask0))
                  else Zarith_shim.z_land (Zarith_shim.z_lor u mask0)
                         (Zarith_shim.z_lnot power)
                in
                Some (round_down_to_r hi r m)
           else Some u
         | None -> None
       in
       make_or_bottom mn' mx' r m

(** val is_singleton0 : Zarith_shim.z -> Zarith_shim.z -> fval -> bool **)

let is_singleton0 prec emax = function
| FNaN -> true
| FItv (lo, hi, has_nan) -> (&&) (flt_eqb prec emax lo hi) (negb has_nan)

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

(** val fval_subdivide :
    Zarith_shim.z -> Zarith_shim.z -> fval -> (fval * fval) option **)

let fval_subdivide prec emax = function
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
                 then Some ((FItv (b, (Float_shim.f_max_fin prec emax),
                        false)), (FItv ((flt_pos_inf prec emax),
                        (flt_pos_inf prec emax), false)))
                 else let nb = Float_shim.f_next prec emax b in
                      if flt_eqb prec emax nb e
                      then Some ((FItv (b, b, false)), (FItv (e, e, false)))
                      else let m0 = subdiv_avg_candidate prec emax b e in
                           let mid =
                             if (&&)
                                  ((&&)
                                    (negb
                                      ((fun _ _ -> Float_shim.f_is_nan) prec
                                        emax m0))
                                    (flt_leb prec emax b m0))
                                  (flt_ltb prec emax m0 e)
                             then m0
                             else b
                           in
                           let smid = Float_shim.f_next prec emax mid in
                           Some ((FItv (b, mid, false)), (FItv (smid, e,
                           false)))

(** val is_remove : Zarith_shim.z -> int_set -> int_set **)

let rec is_remove z0 = function
| [] -> []
| x :: xs ->
  if Zarith_shim.z_ltb z0 x
  then x :: xs
  else if Zarith_shim.z_eqb z0 x then xs else x :: (is_remove z0 xs)

(** val is_subdivide : int_set -> (int_set * int_set) option **)

let is_subdivide s = match s with
| [] -> None
| _ :: l ->
  (match l with
   | [] -> None
   | _ :: _ ->
     let mid =
       (fun a b -> if b = 0 then 0 else a / b) (length s) (Stdlib.succ
         (Stdlib.succ 0))
     in
     Some ((firstn mid s), (skipn mid s)))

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

(** val iv_eqb : ival -> ival -> bool **)

let iv_eqb v1 v2 =
  match v1 with
  | ISet s1 -> (match v2 with
                | ISet s2 -> is_eqb s1 s2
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
  | ITop t1 -> (match v2 with
                | ITop t2 -> itv_eqb t1 t2
                | _ -> false)

(** val gcd_with_set :
    Zarith_shim.z -> Zarith_shim.z -> int_set -> Zarith_shim.z **)

let rec gcd_with_set r modu0 = function
| [] -> modu0
| elt :: rest ->
  gcd_with_set r
    (Zarith_shim.z_gcd modu0 (Zarith_shim.z_abs (Zarith_shim.z_sub r elt)))
    rest

(** val join_set_and_itv : int_set -> itv -> itv **)

let join_set_and_itv s t =
  match s with
  | [] -> t
  | x :: xs ->
    let m' = gcd_with_set t.rem t.modu s in
    let r' = Zarith_shim.z_fmod t.rem m' in
    let mn' = option_map (fun a -> Zarith_shim.z_min a x) t.min in
    let mx' = option_map (fun b -> Zarith_shim.z_max b (is_last x xs)) t.max
    in
    { min = mn'; max = mx'; rem = r'; modu = m' }

(** val iv_join_v2 : Zarith_shim.z -> ival -> ival -> ival option **)

let iv_join_v2 sc v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> Some v2
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> Some v1
           | _ :: _ -> Some (is_promote_or_set sc (is_union s s2)))
        | ITop t -> Some (iv_of_itv sc (join_set_and_itv s t))
        | _ -> None))
  | IFloat32 f1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat32 f2 ->
       Some (IFloat32
         (join0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) f1 f2))
     | _ -> None)
  | IFloat64 f1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat64 f2 ->
       Some (IFloat64
         (join0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) f1 f2))
     | _ -> None)
  | ITop t1 ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> Some v1
        | _ :: _ -> Some (iv_of_itv sc (join_set_and_itv s t1)))
     | ITop t2 -> Some (iv_of_itv sc (join t1 t2))
     | _ -> None)

(** val iv_join_int_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let iv_join_int_v2 sc v1 v2 =
  match iv_join_v2 sc v1 v2 with
  | Some v -> v
  | None -> iv_top

(** val iv_project_singleton_int : ival -> Zarith_shim.z option **)

let iv_project_singleton_int = function
| ISet s ->
  (match s with
   | [] -> None
   | x :: l -> (match l with
                | [] -> Some x
                | _ :: _ -> None))
| ITop t ->
  (match t.min with
   | Some a ->
     (match t.max with
      | Some b -> if Zarith_shim.z_eqb a b then Some a else None
      | None -> None)
   | None -> None)
| _ -> None

(** val iv_diff_if_one : Zarith_shim.z -> ival -> ival -> ival **)

let iv_diff_if_one sc val0 rem0 =
  match iv_project_singleton_int rem0 with
  | Some v ->
    (match val0 with
     | ISet s -> ISet (is_remove v s)
     | ITop t ->
       let r = t.rem in
       let m = t.modu in
       (match t.min with
        | Some mn ->
          if Zarith_shim.z_eqb v mn
          then iv_of_itv_or_bottom sc
                 (make_or_bottom (Some (Zarith_shim.z_add mn m)) t.max r m)
          else (match t.max with
                | Some mx0 ->
                  if Zarith_shim.z_eqb v mx0
                  then iv_of_itv_or_bottom sc
                         (make_or_bottom (Some mn) (Some
                           (Zarith_shim.z_sub mx0 m)) r m)
                  else if (&&)
                            ((&&) (Zarith_shim.z_ltb Zarith_shim.z_zero sc)
                              (Zarith_shim.z_eqb (Zarith_shim.z_sub mx0 mn)
                                (Zarith_shim.z_mul m sc)))
                            (mem v t)
                       then ISet
                              (is_remove v
                                (gen_arith
                                  ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                                    (Zarith_shim.z_add sc Zarith_shim.z_one))
                                  mn m))
                       else val0
                | None -> val0)
        | None ->
          (match t.max with
           | Some mx0 ->
             if Zarith_shim.z_eqb v mx0
             then iv_of_itv_or_bottom sc
                    (make_or_bottom None (Some (Zarith_shim.z_sub mx0 m)) r m)
             else val0
           | None -> val0))
     | _ -> val0)
  | None -> val0

(** val iv_diff : Zarith_shim.z -> ival -> ival -> ival **)

let iv_diff =
  iv_diff_if_one

(** val iv_backward_comp_int_left_full :
    Zarith_shim.z -> crel -> ival -> ival -> ival **)

let iv_backward_comp_int_left_full sc op l r =
  match op with
  | CNe -> iv_diff_if_one sc l r
  | _ -> iv_backward_comp_int_left sc op l r

(** val size_widen_hints : Zarith_shim.z option -> Zarith_shim.z list **)

let size_widen_hints = function
| Some sz ->
  if (&&) (Zarith_shim.z_ltb Zarith_shim.z_zero sz)
       (Zarith_shim.z_leb sz (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))
  then let smin =
         Zarith_shim.z_opp
           (Zarith_shim.z_shiftl Zarith_shim.z_one
             (Zarith_shim.z_sub sz Zarith_shim.z_one))
       in
       let smax =
         Zarith_shim.z_sub
           (Zarith_shim.z_shiftl Zarith_shim.z_one
             (Zarith_shim.z_sub sz Zarith_shim.z_one))
           Zarith_shim.z_one
       in
       let umax =
         Zarith_shim.z_sub (Zarith_shim.z_shiftl Zarith_shim.z_one sz)
           Zarith_shim.z_one
       in
       smin :: (Zarith_shim.z_zero :: (Zarith_shim.z_one :: (smax :: (umax :: []))))
  else []
| None -> []

(** val iv_widen_full :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> ival ->
    ival -> ival option **)

let iv_widen_full sc size hints v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> Some v2
     | _ :: _ ->
       (match v2 with
        | ISet s0 ->
          (match s0 with
           | [] -> Some v1
           | _ :: _ ->
             if (&&) (iv_is_included v1 v2)
                  ((||) (iv_eqb v1 v2) (iv_cardinal_zero_or_one v1))
             then Some v2
             else (match iv_to_itv_opt v1 with
                   | Some t1 ->
                     (match iv_to_itv_opt v2 with
                      | Some t2 ->
                        let all_hints = app (size_widen_hints size) hints in
                        Some (iv_of_itv sc (widen all_hints t1 t2))
                      | None -> None)
                   | None -> None))
        | ITop _ ->
          if (&&) (iv_is_included v1 v2)
               ((||) (iv_eqb v1 v2) (iv_cardinal_zero_or_one v1))
          then Some v2
          else (match iv_to_itv_opt v1 with
                | Some t1 ->
                  (match iv_to_itv_opt v2 with
                   | Some t2 ->
                     let all_hints = app (size_widen_hints size) hints in
                     Some (iv_of_itv sc (widen all_hints t1 t2))
                   | None -> None)
                | None -> None)
        | _ -> None))
  | IFloat32 f1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat32 f2 ->
       if (&&)
            (is_included0 (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))) f1 f2)
            ((||)
              (fval_eqb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one))))))) f1 f2)
              (is_singleton0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p Zarith_shim.z_one))))))) f1))
       then Some (IFloat32 f2)
       else Some (IFloat32
              (widen0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one))))))) [] f1 f2))
     | _ -> None)
  | IFloat64 f1 ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> Some v1
                  | _ :: _ -> None)
     | IFloat64 f2 ->
       if (&&)
            (is_included0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
              Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
              f1 f2)
            ((||)
              (fval_eqb (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one)))))))))) f1 f2)
              (is_singleton0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one)))))))))) f1))
       then Some (IFloat64 f2)
       else Some (IFloat64
              (widen0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) [] f1 f2))
     | _ -> None)
  | ITop _ ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> Some v1
        | _ :: _ ->
          if (&&) (iv_is_included v1 v2)
               ((||) (iv_eqb v1 v2) (iv_cardinal_zero_or_one v1))
          then Some v2
          else (match iv_to_itv_opt v1 with
                | Some t1 ->
                  (match iv_to_itv_opt v2 with
                   | Some t2 ->
                     let all_hints = app (size_widen_hints size) hints in
                     Some (iv_of_itv sc (widen all_hints t1 t2))
                   | None -> None)
                | None -> None))
     | ITop _ ->
       if (&&) (iv_is_included v1 v2)
            ((||) (iv_eqb v1 v2) (iv_cardinal_zero_or_one v1))
       then Some v2
       else (match iv_to_itv_opt v1 with
             | Some t1 ->
               (match iv_to_itv_opt v2 with
                | Some t2 ->
                  let all_hints = app (size_widen_hints size) hints in
                  Some (iv_of_itv sc (widen all_hints t1 t2))
                | None -> None)
             | None -> None)
     | _ -> None)

(** val iv_cardinal : ival -> Zarith_shim.z option **)

let iv_cardinal = function
| ISet s ->
  Some
    ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
      (length s))
| IFloat32 fv ->
  if is_singleton0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv
  then Some Zarith_shim.z_one
  else None
| IFloat64 fv ->
  if is_singleton0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
       (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv
  then Some Zarith_shim.z_one
  else None
| ITop t -> cardinal t

(** val iv_intersects : ival -> ival -> bool **)

let iv_intersects v1 v2 =
  match v1 with
  | ISet s ->
    (match v2 with
     | ISet s2 -> is_intersects s s2
     | ITop t -> existsb (fun z0 -> mem z0 t) s
     | _ -> false)
  | ITop t1 ->
    (match v2 with
     | ISet s -> existsb (fun z0 -> mem z0 t1) s
     | ITop t2 -> intersects t1 t2
     | _ -> false)
  | _ -> false

(** val move_max_up :
    Zarith_shim.z -> Zarith_shim.z -> int_set -> Zarith_shim.z **)

let rec move_max_up m cur = function
| [] -> cur
| e :: rest ->
  let cur' = if Zarith_shim.z_eqb e (Zarith_shim.z_add cur m) then e else cur
  in
  move_max_up m cur' rest

(** val move_min_down :
    Zarith_shim.z -> int_set -> Zarith_shim.z -> Zarith_shim.z **)

let rec move_min_down m s cur =
  match s with
  | [] -> cur
  | e :: rest ->
    let cur' = move_min_down m rest cur in
    if Zarith_shim.z_eqb e (Zarith_shim.z_sub cur' m) then e else cur'

(** val link_set_and_itv : Zarith_shim.z -> int_set -> itv -> ival **)

let link_set_and_itv sc s t =
  let r = t.rem in
  let m = t.modu in
  let mn' = option_map (fun a -> move_min_down m s a) t.min in
  let mx' = option_map (fun b -> move_max_up m b s) t.max in
  iv_of_itv sc { min = mn'; max = mx'; rem = r; modu = m }

(** val iv_link : Zarith_shim.z -> ival -> ival -> ival **)

let iv_link sc v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> v2
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> v1
           | _ :: _ ->
             let u = is_union s s2 in
             if Zarith_shim.z_leb
                  ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                    (length u))
                  sc
             then ISet u
             else let t = is_to_itv u in
                  (match cardinal t with
                   | Some c ->
                     if Zarith_shim.z_eqb c
                          ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                            (length u))
                     then ITop t
                     else ISet s
                   | None -> ISet s))
        | ITop t -> link_set_and_itv sc s t
        | _ -> iv_bottom))
  | ITop t ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> v1
                  | _ :: _ -> link_set_and_itv sc s t)
     | ITop t2 -> iv_of_itv sc (link t t2)
     | _ -> iv_bottom)
  | _ ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> v1
                  | _ :: _ -> iv_bottom)
     | _ -> iv_bottom)

(** val iv_add_under : Zarith_shim.z -> ival -> ival -> ival **)

let iv_add_under sc v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> iv_bottom
     | x :: xs1 ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> iv_bottom
           | _ :: _ ->
             let m2 = is_map2 Zarith_shim.z_add (x :: xs1) s2 in
             if Zarith_shim.z_leb
                  ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                    (length m2))
                  sc
             then ISet m2
             else ISet (is_map (Zarith_shim.z_add x) s2))
        | ITop t -> iv_of_itv sc (add_singleton_int x t)
        | _ -> iv_bottom))
  | ITop t ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | x :: _ -> iv_of_itv sc (add_singleton_int x t))
     | ITop t2 -> iv_of_itv_or_bottom sc (add_under t t2)
     | _ -> iv_bottom)
  | _ -> iv_bottom

(** val iv_add_singleton : Zarith_shim.z -> Zarith_shim.z -> ival -> ival **)

let iv_add_singleton sc k = function
| ISet s -> ISet (is_map (Zarith_shim.z_add k) s)
| ITop t -> iv_of_itv sc (add_singleton_int k t)
| _ -> iv_top

(** val iv_neg : Zarith_shim.z -> ival -> ival **)

let iv_neg sc = function
| ISet s -> ISet (is_map Zarith_shim.z_opp s)
| ITop t -> iv_of_itv sc (neg t)
| _ -> iv_top

(** val iv_abs : Zarith_shim.z -> ival -> ival **)

let iv_abs sc = function
| ISet s -> ISet (is_map Zarith_shim.z_abs s)
| ITop t -> iv_of_itv sc (abs t)
| _ -> iv_top

(** val iv_scale : Zarith_shim.z -> Zarith_shim.z -> ival -> ival **)

let iv_scale sc f v =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then if iv_is_bottom v
       then iv_bottom
       else iv_inject_singleton sc Zarith_shim.z_zero
  else (match v with
        | ISet s -> ISet (is_map (Zarith_shim.z_mul f) s)
        | ITop t -> iv_of_itv sc (scale f t)
        | _ -> iv_top)

(** val iv_scale_div :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival **)

let iv_scale_div sc pos f v =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then iv_bottom
  else (match v with
        | ISet s -> ISet (is_map (fun x -> div_op pos x f) s)
        | ITop t -> iv_of_itv sc (scale_div pos f t)
        | _ -> iv_top)

(** val iv_scale_div_under :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival **)

let iv_scale_div_under sc pos f v =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then iv_bottom
  else (match v with
        | ISet s -> ISet (is_map (fun x -> div_op pos x f) s)
        | ITop t -> iv_of_itv_or_bottom sc (scale_div_under pos f t)
        | _ -> iv_bottom)

(** val iv_scale_rem :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival **)

let iv_scale_rem sc pos f v =
  if Zarith_shim.z_eqb f Zarith_shim.z_zero
  then iv_bottom
  else (match v with
        | ISet s -> ISet (is_map (fun x -> rem_op pos x f) s)
        | ITop t -> iv_of_itv sc (scale_rem pos f t)
        | _ -> iv_top)

(** val iv_subdivide : Zarith_shim.z -> ival -> (ival * ival) option **)

let iv_subdivide sc = function
| ISet s ->
  (match is_subdivide s with
   | Some p -> let (s1, s2) = p in Some ((ISet s1), (ISet s2))
   | None -> None)
| ITop t ->
  (match subdivide t with
   | Some p -> let (t1, t2) = p in Some ((iv_of_itv sc t1), (iv_of_itv sc t2))
   | None -> None)
| _ -> None

(** val z_extract_bits :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let z_extract_bits start stop x =
  rem_op true (div_op true x (Zarith_shim.z_shiftl Zarith_shim.z_one start))
    (Zarith_shim.z_shiftl Zarith_shim.z_one
      (Zarith_shim.z_add (Zarith_shim.z_sub stop start) Zarith_shim.z_one))

(** val iv_extract_bits :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> ival -> ival **)

let iv_extract_bits sc start stop v =
  if (||) (Zarith_shim.z_ltb start Zarith_shim.z_zero)
       (Zarith_shim.z_ltb stop start)
  then iv_top
  else if (||)
            (Zarith_shim.z_ltb (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))) start)
            (Zarith_shim.z_ltb (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))))))))
              (Zarith_shim.z_add (Zarith_shim.z_sub stop start)
                Zarith_shim.z_one))
       then iv_top
       else (match v with
             | ISet s -> ISet (is_map (z_extract_bits start stop) s)
             | ITop _ ->
               let dived =
                 iv_scale_div sc true
                   (Zarith_shim.z_shiftl Zarith_shim.z_one start) v
               in
               iv_scale_rem sc true
                 (Zarith_shim.z_shiftl Zarith_shim.z_one
                   (Zarith_shim.z_add (Zarith_shim.z_sub stop start)
                     Zarith_shim.z_one))
                 dived
             | _ -> iv_top)

(** val iv_create_all_values :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival **)

let iv_create_all_values sc signed size =
  if (||) (Zarith_shim.z_ltb size Zarith_shim.z_zero)
       (Zarith_shim.z_ltb (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))) size)
  then iv_top
  else if Zarith_shim.z_eqb size Zarith_shim.z_zero
       then iv_inject_singleton sc Zarith_shim.z_zero
       else if signed
            then let b =
                   Zarith_shim.z_shiftl Zarith_shim.z_one
                     (Zarith_shim.z_sub size Zarith_shim.z_one)
                 in
                 iv_inject_range sc (Some (Zarith_shim.z_opp b)) (Some
                   (Zarith_shim.z_sub b Zarith_shim.z_one))
            else let b = Zarith_shim.z_shiftl Zarith_shim.z_one size in
                 iv_inject_range sc (Some Zarith_shim.z_zero) (Some
                   (Zarith_shim.z_sub b Zarith_shim.z_one))

(** val iv_all_values : Zarith_shim.z -> Zarith_shim.z -> ival -> bool **)

let iv_all_values sc size v =
  if (||) (Zarith_shim.z_ltb size Zarith_shim.z_zero)
       (Zarith_shim.z_ltb (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))) size)
  then false
  else if Zarith_shim.z_eqb size Zarith_shim.z_zero
       then (&&) (negb (iv_is_bottom v)) (iv_is_int v)
       else (match v with
             | ISet s ->
               (&&)
                 (Zarith_shim.z_leb
                   (Zarith_shim.z_shiftl Zarith_shim.z_one size)
                   ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                     (length s)))
                 (iv_eqb (iv_cast_int_to_int sc size false (ISet s))
                   (iv_create_all_values sc false size))
             | ITop t ->
               (&&) (Zarith_shim.z_eqb t.modu Zarith_shim.z_one)
                 (match t.min with
                  | Some mn ->
                    (match t.max with
                     | Some mx ->
                       Zarith_shim.z_leb
                         (Zarith_shim.z_shiftl Zarith_shim.z_one size)
                         (Zarith_shim.z_add (Zarith_shim.z_sub mx mn)
                           Zarith_shim.z_one)
                     | None -> true)
                  | None -> true)
             | _ -> false)

(** val widest_gap_aux :
    Zarith_shim.z -> Zarith_shim.z -> int_set ->
    (Zarith_shim.z * Zarith_shim.z) option -> (Zarith_shim.z * Zarith_shim.z)
    option **)

let rec widest_gap_aux cur hi s best =
  let pick = fun a b acc ->
    if Zarith_shim.z_leb a b
    then (match acc with
          | Some p ->
            let (ba, bb) = p in
            if Zarith_shim.z_ltb (Zarith_shim.z_sub bb ba)
                 (Zarith_shim.z_sub b a)
            then Some (a, b)
            else acc
          | None -> Some (a, b))
    else acc
  in
  (match s with
   | [] -> pick cur hi best
   | x :: xs ->
     if Zarith_shim.z_ltb x cur
     then widest_gap_aux cur hi xs best
     else if Zarith_shim.z_ltb hi x
          then pick cur hi best
          else widest_gap_aux (Zarith_shim.z_add x Zarith_shim.z_one) hi xs
                 (pick cur (Zarith_shim.z_sub x Zarith_shim.z_one) best))

(** val iv_complement_under :
    Zarith_shim.z -> Zarith_shim.z -> bool -> ival -> ival **)

let iv_complement_under sc size signed v =
  if (||) (Zarith_shim.z_ltb size Zarith_shim.z_one)
       (Zarith_shim.z_ltb (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))) size)
  then iv_bottom
  else let b =
         Zarith_shim.z_shiftl Zarith_shim.z_one
           (if signed then Zarith_shim.z_sub size Zarith_shim.z_one else size)
       in
       let lo = if signed then Zarith_shim.z_opp b else Zarith_shim.z_zero in
       let hi = Zarith_shim.z_sub b Zarith_shim.z_one in
       (match v with
        | ISet s ->
          (match widest_gap_aux lo hi s None with
           | Some p -> let (a, c) = p in iv_inject_range sc (Some a) (Some c)
           | None -> iv_bottom)
        | ITop t -> iv_of_itv_or_bottom sc (complement_under lo hi t)
        | _ -> iv_bottom)

(** val iv_add_int_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let iv_add_int_v2 sc v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> iv_bottom
     | x :: l ->
       (match l with
        | [] ->
          (match v2 with
           | ISet s2 ->
             (match s2 with
              | [] -> iv_bottom
              | _ :: _ ->
                is_promote_or_set sc (is_map2 Zarith_shim.z_add s s2))
           | ITop t -> iv_add_singleton sc x (ITop t)
           | _ -> iv_top)
        | _ :: _ ->
          (match v2 with
           | ISet s2 ->
             (match s2 with
              | [] -> iv_bottom
              | _ :: _ ->
                is_promote_or_set sc (is_map2 Zarith_shim.z_add s s2))
           | ITop t -> iv_of_itv sc (add (is_to_itv s) t)
           | _ -> iv_top)))
  | ITop t1 ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | x :: l ->
          (match l with
           | [] -> iv_add_singleton sc x (ITop t1)
           | _ :: _ -> iv_of_itv sc (add t1 (is_to_itv s))))
     | ITop t2 -> iv_of_itv sc (add t1 t2)
     | _ -> iv_top)
  | _ ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> iv_bottom
                  | _ :: _ -> iv_top)
     | _ -> iv_top)

(** val iv_sub_int_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let iv_sub_int_v2 sc v1 v2 =
  iv_add_int_v2 sc v1 (iv_neg sc v2)

(** val iv_mul_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let iv_mul_v2 sc v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> iv_bottom
     | x :: l ->
       (match l with
        | [] ->
          (match v2 with
           | ISet s2 ->
             (match s2 with
              | [] -> iv_bottom
              | _ :: _ ->
                is_promote_or_set sc (is_map2 Zarith_shim.z_mul s s2))
           | ITop t -> iv_scale sc x (ITop t)
           | _ -> iv_top)
        | _ :: _ ->
          (match v2 with
           | ISet s2 ->
             (match s2 with
              | [] -> iv_bottom
              | _ :: _ ->
                is_promote_or_set sc (is_map2 Zarith_shim.z_mul s s2))
           | ITop t -> iv_of_itv sc (mul (is_to_itv s) t)
           | _ -> iv_top)))
  | ITop t1 ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | x :: l ->
          (match l with
           | [] -> iv_scale sc x (ITop t1)
           | _ :: _ -> iv_of_itv sc (mul t1 (is_to_itv s))))
     | ITop t2 -> iv_of_itv sc (mul t1 t2)
     | _ -> iv_top)
  | _ ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> iv_bottom
                  | _ :: _ -> iv_top)
     | _ -> iv_top)

(** val fold_join_z :
    Zarith_shim.z -> (Zarith_shim.z -> ival) -> Zarith_shim.z list -> ival ->
    ival **)

let rec fold_join_z sc f l acc =
  match l with
  | [] -> acc
  | y :: ys -> fold_join_z sc f ys (iv_join_int_v2 sc acc (f y))

(** val iv_div_generic_v2 : Zarith_shim.z -> bool -> ival -> ival -> ival **)

let iv_div_generic_v2 sc pos v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> iv_bottom
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> iv_bottom
           | _ :: _ ->
             fold_join_z sc (fun d -> iv_scale_div sc pos d v1) s2 iv_bottom)
        | ITop t2 ->
          (match iv_to_itv_opt v1 with
           | Some t1 ->
             let op = if pos then ediv else div in
             iv_of_itv_or_bottom sc (op t1 t2)
           | None -> iv_bottom)
        | _ -> iv_top))
  | ITop _ ->
    (match v2 with
     | ISet s2 ->
       (match s2 with
        | [] -> iv_bottom
        | _ :: _ ->
          fold_join_z sc (fun d -> iv_scale_div sc pos d v1) s2 iv_bottom)
     | ITop t2 ->
       (match iv_to_itv_opt v1 with
        | Some t1 ->
          let op = if pos then ediv else div in
          iv_of_itv_or_bottom sc (op t1 t2)
        | None -> iv_bottom)
     | _ -> iv_top)
  | _ ->
    (match v2 with
     | ISet s2 -> (match s2 with
                   | [] -> iv_bottom
                   | _ :: _ -> iv_top)
     | _ -> iv_top)

(** val iv_div_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let iv_div_v2 sc v1 v2 =
  iv_div_generic_v2 sc false v1 v2

(** val iv_ediv_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let iv_ediv_v2 sc v1 v2 =
  iv_div_generic_v2 sc true v1 v2

(** val iv_c_rem_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let iv_c_rem_v2 sc v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> iv_bottom
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> iv_bottom
           | _ :: _ ->
             let s2_nz =
               is_filter (fun d ->
                 negb (Zarith_shim.z_eqb d Zarith_shim.z_zero)) s2
             in
             is_promote_or_set sc (is_map2 Zarith_shim.z_rem s1 s2_nz))
        | ITop t2 ->
          (match iv_to_itv_opt v1 with
           | Some t1 -> iv_of_itv_or_bottom sc (c_rem t1 t2)
           | None -> iv_bottom)
        | _ -> iv_top))
  | ITop _ ->
    (match v2 with
     | ISet s2 ->
       (match s2 with
        | [] -> iv_bottom
        | _ :: _ ->
          fold_join_z sc (fun d -> iv_scale_rem sc false d v1) s2 iv_bottom)
     | ITop t2 ->
       (match iv_to_itv_opt v1 with
        | Some t1 -> iv_of_itv_or_bottom sc (c_rem t1 t2)
        | None -> iv_bottom)
     | _ -> iv_top)
  | _ ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> iv_bottom
                  | _ :: _ -> iv_top)
     | _ -> iv_top)

(** val iv_positive_integers : ival **)

let iv_positive_integers =
  ITop (inject_range (Some Zarith_shim.z_zero) None)

(** val iv_negative_integers : ival **)

let iv_negative_integers =
  ITop (inject_range None (Some Zarith_shim.z_zero))

(** val shift_overflow_fallback : ival -> ival **)

let shift_overflow_fallback v =
  if iv_is_included v iv_positive_integers
  then iv_positive_integers
  else if iv_is_included v iv_negative_integers
       then iv_negative_integers
       else iv_top

(** val iv_shift_aux_v2 : Zarith_shim.z -> bool -> ival -> ival -> ival **)

let iv_shift_aux_v2 sc is_right v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> iv_bottom
     | _ :: _ ->
       (match v2 with
        | ISet s0 ->
          (match s0 with
           | [] -> iv_bottom
           | _ :: _ ->
             let y_nonneg = iv_narrow sc iv_positive_integers v2 in
             (match y_nonneg with
              | ISet sy ->
                (match sy with
                 | [] -> iv_bottom
                 | _ :: _ ->
                   if existsb (fun n0 ->
                        Zarith_shim.z_ltb (Zarith_shim.z_2p (Zarith_shim.z_2p
                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                          (Zarith_shim.z_2p (Zarith_shim.z_2p
                          Zarith_shim.z_one)))))))))))) n0)
                        sy
                   then shift_overflow_fallback v1
                   else let step = fun n0 ->
                          let p = Zarith_shim.z_shiftl Zarith_shim.z_one n0 in
                          if is_right
                          then iv_scale_div sc true p v1
                          else iv_scale sc p v1
                        in
                        fold_join_z sc step sy iv_bottom)
              | ITop ty ->
                let ok_bound = fun o ->
                  match o with
                  | Some n0 ->
                    (&&) (Zarith_shim.z_leb Zarith_shim.z_zero n0)
                      (Zarith_shim.z_leb n0 (Zarith_shim.z_2p
                        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                        (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                        (Zarith_shim.z_2p (Zarith_shim.z_2p
                        Zarith_shim.z_one)))))))))))))
                  | None -> true
                in
                if (&&) (ok_bound ty.min) (ok_bound ty.max)
                then let pmn =
                       option_map (fun n0 ->
                         Zarith_shim.z_shiftl Zarith_shim.z_one n0) ty.min
                     in
                     let pmx =
                       option_map (fun n0 ->
                         Zarith_shim.z_shiftl Zarith_shim.z_one n0) ty.max
                     in
                     let modu0 =
                       match pmn with
                       | Some m -> m
                       | None -> Zarith_shim.z_one
                     in
                     let factor =
                       iv_inject_interval sc pmn pmx Zarith_shim.z_zero modu0
                     in
                     if is_right
                     then iv_ediv_v2 sc v1 factor
                     else iv_mul_v2 sc v1 factor
                else shift_overflow_fallback v1
              | _ -> iv_top))
        | ITop _ ->
          let y_nonneg = iv_narrow sc iv_positive_integers v2 in
          (match y_nonneg with
           | ISet sy ->
             (match sy with
              | [] -> iv_bottom
              | _ :: _ ->
                if existsb (fun n0 ->
                     Zarith_shim.z_ltb (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))) n0)
                     sy
                then shift_overflow_fallback v1
                else let step = fun n0 ->
                       let p = Zarith_shim.z_shiftl Zarith_shim.z_one n0 in
                       if is_right
                       then iv_scale_div sc true p v1
                       else iv_scale sc p v1
                     in
                     fold_join_z sc step sy iv_bottom)
           | ITop ty ->
             let ok_bound = fun o ->
               match o with
               | Some n0 ->
                 (&&) (Zarith_shim.z_leb Zarith_shim.z_zero n0)
                   (Zarith_shim.z_leb n0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))
               | None -> true
             in
             if (&&) (ok_bound ty.min) (ok_bound ty.max)
             then let pmn =
                    option_map (fun n0 ->
                      Zarith_shim.z_shiftl Zarith_shim.z_one n0) ty.min
                  in
                  let pmx =
                    option_map (fun n0 ->
                      Zarith_shim.z_shiftl Zarith_shim.z_one n0) ty.max
                  in
                  let modu0 =
                    match pmn with
                    | Some m -> m
                    | None -> Zarith_shim.z_one
                  in
                  let factor =
                    iv_inject_interval sc pmn pmx Zarith_shim.z_zero modu0
                  in
                  if is_right
                  then iv_ediv_v2 sc v1 factor
                  else iv_mul_v2 sc v1 factor
             else shift_overflow_fallback v1
           | _ -> iv_top)
        | _ -> iv_top))
  | ITop _ ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | _ :: _ ->
          let y_nonneg = iv_narrow sc iv_positive_integers v2 in
          (match y_nonneg with
           | ISet sy ->
             (match sy with
              | [] -> iv_bottom
              | _ :: _ ->
                if existsb (fun n0 ->
                     Zarith_shim.z_ltb (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))) n0)
                     sy
                then shift_overflow_fallback v1
                else let step = fun n0 ->
                       let p = Zarith_shim.z_shiftl Zarith_shim.z_one n0 in
                       if is_right
                       then iv_scale_div sc true p v1
                       else iv_scale sc p v1
                     in
                     fold_join_z sc step sy iv_bottom)
           | ITop ty ->
             let ok_bound = fun o ->
               match o with
               | Some n0 ->
                 (&&) (Zarith_shim.z_leb Zarith_shim.z_zero n0)
                   (Zarith_shim.z_leb n0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                     (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))
               | None -> true
             in
             if (&&) (ok_bound ty.min) (ok_bound ty.max)
             then let pmn =
                    option_map (fun n0 ->
                      Zarith_shim.z_shiftl Zarith_shim.z_one n0) ty.min
                  in
                  let pmx =
                    option_map (fun n0 ->
                      Zarith_shim.z_shiftl Zarith_shim.z_one n0) ty.max
                  in
                  let modu0 =
                    match pmn with
                    | Some m -> m
                    | None -> Zarith_shim.z_one
                  in
                  let factor =
                    iv_inject_interval sc pmn pmx Zarith_shim.z_zero modu0
                  in
                  if is_right
                  then iv_ediv_v2 sc v1 factor
                  else iv_mul_v2 sc v1 factor
             else shift_overflow_fallback v1
           | _ -> iv_top))
     | ITop _ ->
       let y_nonneg = iv_narrow sc iv_positive_integers v2 in
       (match y_nonneg with
        | ISet sy ->
          (match sy with
           | [] -> iv_bottom
           | _ :: _ ->
             if existsb (fun n0 ->
                  Zarith_shim.z_ltb (Zarith_shim.z_2p (Zarith_shim.z_2p
                    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                    (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))) n0)
                  sy
             then shift_overflow_fallback v1
             else let step = fun n0 ->
                    let p = Zarith_shim.z_shiftl Zarith_shim.z_one n0 in
                    if is_right
                    then iv_scale_div sc true p v1
                    else iv_scale sc p v1
                  in
                  fold_join_z sc step sy iv_bottom)
        | ITop ty ->
          let ok_bound = fun o ->
            match o with
            | Some n0 ->
              (&&) (Zarith_shim.z_leb Zarith_shim.z_zero n0)
                (Zarith_shim.z_leb n0 (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))))
            | None -> true
          in
          if (&&) (ok_bound ty.min) (ok_bound ty.max)
          then let pmn =
                 option_map (fun n0 ->
                   Zarith_shim.z_shiftl Zarith_shim.z_one n0) ty.min
               in
               let pmx =
                 option_map (fun n0 ->
                   Zarith_shim.z_shiftl Zarith_shim.z_one n0) ty.max
               in
               let modu0 =
                 match pmn with
                 | Some m -> m
                 | None -> Zarith_shim.z_one
               in
               let factor =
                 iv_inject_interval sc pmn pmx Zarith_shim.z_zero modu0
               in
               if is_right
               then iv_ediv_v2 sc v1 factor
               else iv_mul_v2 sc v1 factor
          else shift_overflow_fallback v1
        | _ -> iv_top)
     | _ -> iv_top)
  | _ ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> iv_bottom
                  | _ :: _ -> iv_top)
     | _ -> iv_top)

(** val iv_shift_left_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let iv_shift_left_v2 sc v1 v2 =
  iv_shift_aux_v2 sc false v1 v2

(** val iv_shift_right_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let iv_shift_right_v2 sc v1 v2 =
  iv_shift_aux_v2 sc true v1 v2

type bit_value =
| BOff
| BOn
| BBoth

(** val bit_eqb : bit_value -> bit_value -> bool **)

let bit_eqb b1 b2 =
  match b1 with
  | BOff -> (match b2 with
             | BOff -> true
             | _ -> false)
  | BOn -> (match b2 with
            | BOn -> true
            | _ -> false)
  | BBoth -> (match b2 with
              | BBoth -> true
              | _ -> false)

(** val bit_union : bit_value -> bit_value -> bit_value **)

let bit_union b1 b2 =
  if bit_eqb b1 b2 then b1 else BBoth

(** val bit_not : bit_value -> bit_value **)

let bit_not = function
| BOff -> BOn
| BOn -> BOff
| BBoth -> BBoth

type bw_op =
| BWAnd
| BWOr
| BWXor

(** val bw_concrete :
    bw_op -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z **)

let bw_concrete op x y =
  match op with
  | BWAnd -> Zarith_shim.z_land x y
  | BWOr -> Zarith_shim.z_lor x y
  | BWXor -> Zarith_shim.z_lxor x y

(** val bw_forward : bw_op -> bit_value -> bit_value -> bit_value **)

let bw_forward op v1 v2 =
  match op with
  | BWAnd ->
    (match v1 with
     | BOff -> BOff
     | BOn -> (match v2 with
               | BOff -> BOff
               | _ -> v2)
     | BBoth -> (match v2 with
                 | BOff -> BOff
                 | _ -> BBoth))
  | BWOr ->
    (match v1 with
     | BOff -> (match v2 with
                | BOn -> BOn
                | _ -> v2)
     | BOn -> BOn
     | BBoth -> (match v2 with
                 | BOff -> BBoth
                 | x -> x))
  | BWXor -> (match v1 with
              | BOff -> v2
              | BOn -> bit_not v2
              | BBoth -> BBoth)

(** val bw_backward : bw_op -> bit_value -> bool -> bit_value **)

let bw_backward op other target =
  match op with
  | BWAnd ->
    if target then BOn else (match other with
                             | BOn -> BOff
                             | _ -> BBoth)
  | BWOr ->
    if target then (match other with
                    | BOff -> BOn
                    | _ -> BBoth) else BOff
  | BWXor -> if target then bit_not other else other

(** val z_sign_bits : Zarith_shim.z -> Zarith_shim.z **)

let z_sign_bits x =
  if Zarith_shim.z_eqb x Zarith_shim.z_zero
  then Zarith_shim.z_zero
  else if Zarith_shim.z_ltb Zarith_shim.z_zero x
       then Zarith_shim.z_add (Zarith_shim.z_log2 x) Zarith_shim.z_one
       else if Zarith_shim.z_eqb x (Zarith_shim.z_opp Zarith_shim.z_one)
            then Zarith_shim.z_zero
            else Zarith_shim.z_add
                   (Zarith_shim.z_log2
                     (Zarith_shim.z_sub (Zarith_shim.z_opp x)
                       Zarith_shim.z_one))
                   Zarith_shim.z_one

(** val iv_min_max : ival -> Zarith_shim.z option * Zarith_shim.z option **)

let iv_min_max = function
| ISet s -> ((is_min s), (is_max s))
| ITop t -> (t.min, t.max)
| _ -> (None, None)

(** val iv_extract_sign : ival -> bit_value **)

let iv_extract_sign v =
  let (o, o0) = iv_min_max v in
  (match o with
   | Some l ->
     (match o0 with
      | Some u ->
        if Zarith_shim.z_ltb u Zarith_shim.z_zero
        then BOn
        else (match fst (iv_min_max v) with
              | Some l0 ->
                if Zarith_shim.z_leb Zarith_shim.z_zero l0
                then BOff
                else BBoth
              | None -> BBoth)
      | None -> if Zarith_shim.z_leb Zarith_shim.z_zero l then BOff else BBoth)
   | None ->
     (match o0 with
      | Some u ->
        if Zarith_shim.z_ltb u Zarith_shim.z_zero
        then BOn
        else (match fst (iv_min_max v) with
              | Some l ->
                if Zarith_shim.z_leb Zarith_shim.z_zero l then BOff else BBoth
              | None -> BBoth)
      | None -> BBoth))

(** val is_extract_bit_aux :
    Zarith_shim.z -> int_set -> bit_value -> bit_value **)

let rec is_extract_bit_aux i s acc =
  match s with
  | [] -> acc
  | x :: xs ->
    let b = if z_testbit x i then BOn else BOff in
    is_extract_bit_aux i xs (bit_union acc b)

(** val iv_extract_bit : Zarith_shim.z -> ival -> bit_value **)

let iv_extract_bit i v =
  if Zarith_shim.z_ltb i Zarith_shim.z_zero
  then BOff
  else (match v with
        | ISet s ->
          (match s with
           | [] -> BBoth
           | x :: xs ->
             is_extract_bit_aux i xs (if z_testbit x i then BOn else BOff))
        | ITop t ->
          (match t.min with
           | Some l ->
             (match t.max with
              | Some u ->
                if Zarith_shim.z_ltb (Zarith_shim.z_sub u l)
                     (Zarith_shim.z_shiftl Zarith_shim.z_one i)
                then bit_union (if z_testbit l i then BOn else BOff)
                       (if z_testbit u i then BOn else BOff)
                else BBoth
              | None -> BBoth)
           | None -> BBoth)
        | _ -> BBoth)

(** val iv_reduce_sign : Zarith_shim.z -> ival -> bit_value -> ival **)

let iv_reduce_sign sc v = function
| BOff ->
  (match v with
   | ISet s ->
     ISet (is_filter (fun x -> Zarith_shim.z_leb Zarith_shim.z_zero x) s)
   | ITop t -> iv_of_itv_or_bottom sc (reduce_sign t false)
   | _ -> v)
| BOn ->
  (match v with
   | ISet s ->
     ISet (is_filter (fun x -> Zarith_shim.z_ltb x Zarith_shim.z_zero) s)
   | ITop t -> iv_of_itv_or_bottom sc (reduce_sign t true)
   | _ -> v)
| BBoth -> v

(** val iv_reduce_bit :
    Zarith_shim.z -> Zarith_shim.z -> ival -> bit_value -> ival **)

let iv_reduce_bit sc i v = function
| BOff ->
  (match v with
   | ISet s -> ISet (is_filter (fun x -> negb (z_testbit x i)) s)
   | ITop t -> iv_of_itv_or_bottom sc (reduce_bit i t false)
   | _ -> v)
| BOn ->
  (match v with
   | ISet s -> ISet (is_filter (fun x -> z_testbit x i) s)
   | ITop t -> iv_of_itv_or_bottom sc (reduce_bit i t true)
   | _ -> v)
| BBoth -> v

(** val trailing_zeros_fuel : int -> Zarith_shim.z -> int **)

let rec trailing_zeros_fuel fuel m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> 0)
    (fun k ->
    if Zarith_shim.z_eqb (Zarith_shim.z_land m Zarith_shim.z_one)
         Zarith_shim.z_zero
    then Stdlib.succ
           (trailing_zeros_fuel k (Zarith_shim.z_shiftr m Zarith_shim.z_one))
    else 0)
    fuel

(** val z_trailing_zeros : Zarith_shim.z -> int **)

let z_trailing_zeros m =
  if Zarith_shim.z_leb m Zarith_shim.z_zero
  then 0
  else trailing_zeros_fuel
         ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
           (Zarith_shim.z_add (Zarith_shim.z_log2 m) Zarith_shim.z_one))
         m

type low_bit_mask = { lbm_len : int; lbm_bits : Zarith_shim.z;
                      lbm_lead : bit_value }

(** val lbm_bit : low_bit_mask -> Zarith_shim.z -> bit_value **)

let lbm_bit lm i =
  if Zarith_shim.z_ltb i
       ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
         lm.lbm_len)
  then if z_testbit lm.lbm_bits i then BOn else BOff
  else lm.lbm_lead

(** val iv_low_bit_mask : ival -> low_bit_mask **)

let iv_low_bit_mask v =
  match iv_project_singleton_int v with
  | Some x ->
    { lbm_len =
      ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
        (z_sign_bits x));
      lbm_bits = x; lbm_lead =
      (if Zarith_shim.z_ltb x Zarith_shim.z_zero then BOn else BOff) }
  | None ->
    (match iv_to_itv_opt v with
     | Some t ->
       { lbm_len = (z_trailing_zeros t.modu); lbm_bits = t.rem; lbm_lead =
         BBoth }
     | None ->
       { lbm_len = 0; lbm_bits = Zarith_shim.z_zero; lbm_lead = BBoth })

(** val compute_modulo_aux :
    bw_op -> low_bit_mask -> low_bit_mask -> Zarith_shim.z -> Zarith_shim.z ->
    int -> Zarith_shim.z * int **)

let rec compute_modulo_aux op lm1 lm2 rem0 i fuel =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> (rem0,
    ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
      i)))
    (fun k ->
    match bw_forward op (lbm_bit lm1 i) (lbm_bit lm2 i) with
    | BOff ->
      compute_modulo_aux op lm1 lm2 rem0
        (Zarith_shim.z_add i Zarith_shim.z_one) k
    | BOn ->
      compute_modulo_aux op lm1 lm2
        (Zarith_shim.z_lor rem0 (Zarith_shim.z_shiftl Zarith_shim.z_one i))
        (Zarith_shim.z_add i Zarith_shim.z_one) k
    | BBoth ->
      (rem0,
        ((fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
          i)))
    fuel

(** val compute_modulo : bw_op -> ival -> ival -> Zarith_shim.z * int **)

let compute_modulo op v1 v2 =
  let lm1 = iv_low_bit_mask v1 in
  let lm2 = iv_low_bit_mask v2 in
  let sz = Stdlib.max lm1.lbm_len lm2.lbm_len in
  compute_modulo_aux op lm1 lm2 Zarith_shim.z_zero Zarith_shim.z_zero sz

(** val iv_significant_bits : ival -> Zarith_shim.z option **)

let iv_significant_bits v =
  let (o, o0) = iv_min_max v in
  (match o with
   | Some l ->
     (match o0 with
      | Some u -> Some (Zarith_shim.z_max (z_sign_bits l) (z_sign_bits u))
      | None -> None)
   | None -> None)

(** val bw_result_size : bw_op -> ival -> ival -> Zarith_shim.z option **)

let bw_result_size op v1 v2 =
  let n1 = iv_significant_bits v1 in
  let n2 = iv_significant_bits v2 in
  let n1_ge =
    match n1 with
    | Some a ->
      (match n2 with
       | Some b -> Zarith_shim.z_leb b a
       | None -> false)
    | None -> true
  in
  if n1_ge
  then if bit_eqb (bw_forward op BBoth (iv_extract_sign v2)) BBoth
       then n1
       else n2
  else if bit_eqb (bw_forward op (iv_extract_sign v1) BBoth) BBoth
       then n2
       else n1

(** val compute_bound_loop :
    Zarith_shim.z -> bw_op -> bool -> int -> Zarith_shim.z -> ival -> ival ->
    Zarith_shim.z **)

let rec compute_bound_loop sc op lower k acc v1 v2 =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> acc)
    (fun k' ->
    let i =
      (let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
        k'
    in
    let b1 = iv_extract_bit i v1 in
    let b2 = iv_extract_bit i v2 in
    (match bw_forward op b1 b2 with
     | BOff -> compute_bound_loop sc op lower k' acc v1 v2
     | BOn ->
       compute_bound_loop sc op lower k'
         (Zarith_shim.z_lor acc (Zarith_shim.z_shiftl Zarith_shim.z_one i)) v1
         v2
     | BBoth ->
       let pref = negb lower in
       let v1' = iv_reduce_bit sc i v1 (bw_backward op b2 pref) in
       let v2' = iv_reduce_bit sc i v2 (bw_backward op b1 pref) in
       if (||) (iv_is_bottom v1') (iv_is_bottom v2')
       then let v1a = iv_reduce_bit sc i v1 (bw_backward op b2 lower) in
            let v2a = iv_reduce_bit sc i v2 (bw_backward op b1 lower) in
            let acc' =
              if lower
              then Zarith_shim.z_lor acc
                     (Zarith_shim.z_shiftl Zarith_shim.z_one i)
              else acc
            in
            if (||) (iv_is_bottom v1a) (iv_is_bottom v2a)
            then compute_bound_loop sc op lower k' acc' v1 v2
            else compute_bound_loop sc op lower k' acc' v1a v2a
       else let acc' =
              if pref
              then Zarith_shim.z_lor acc
                     (Zarith_shim.z_shiftl Zarith_shim.z_one i)
              else acc
            in
            compute_bound_loop sc op lower k' acc' v1' v2'))
    k

(** val compute_bound :
    Zarith_shim.z -> bw_op -> int -> ival -> ival -> bool -> Zarith_shim.z **)

let compute_bound sc op sz v1 v2 lower =
  let s1 = iv_extract_sign v1 in
  let s2 = iv_extract_sign v2 in
  let (p, v2_0) =
    match bw_forward op s1 s2 with
    | BOff -> ((false, v1), v2)
    | BOn -> ((true, v1), v2)
    | BBoth ->
      let v1' = iv_reduce_sign sc v1 (bw_backward op s2 lower) in
      let v2' = iv_reduce_sign sc v2 (bw_backward op s1 lower) in
      if (||) (iv_is_bottom v1') (iv_is_bottom v2')
      then let alt = negb lower in
           let v1a = iv_reduce_sign sc v1 (bw_backward op s2 alt) in
           let v2a = iv_reduce_sign sc v2 (bw_backward op s1 alt) in
           if (||) (iv_is_bottom v1a) (iv_is_bottom v2a)
           then ((alt, v1), v2)
           else ((alt, v1a), v2a)
      else ((lower, v1'), v2')
  in
  let (sb, v1_0) = p in
  let acc0 =
    if sb
    then Zarith_shim.z_opp
           (Zarith_shim.z_shiftl Zarith_shim.z_one
             ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
               sz))
    else Zarith_shim.z_zero
  in
  compute_bound_loop sc op lower sz acc0 v1_0 v2_0

type bw_state = (Zarith_shim.z * ival) * ival

(** val set_bit_state :
    Zarith_shim.z -> bw_op -> Zarith_shim.z -> bw_state list -> bw_state ->
    bw_state list **)

let set_bit_state sc op i acc = function
| (p, v2) ->
  let (r, v1) = p in
  let b1 = iv_extract_bit i v1 in
  let b2 = iv_extract_bit i v2 in
  (match bw_forward op b1 b2 with
   | BOff -> ((r, v1), v2) :: acc
   | BOn ->
     (((Zarith_shim.z_lor r (Zarith_shim.z_shiftl Zarith_shim.z_one i)), v1),
       v2) :: acc
   | BBoth ->
     let v1_off = iv_reduce_bit sc i v1 (bw_backward op b2 false) in
     let v2_off = iv_reduce_bit sc i v2 (bw_backward op b1 false) in
     let v1_on = iv_reduce_bit sc i v1 (bw_backward op b2 true) in
     let v2_on = iv_reduce_bit sc i v2 (bw_backward op b1 true) in
     let acc1 =
       if (||) (iv_is_bottom v1_off) (iv_is_bottom v2_off)
       then acc
       else ((r, v1_off), v2_off) :: acc
     in
     if (||) (iv_is_bottom v1_on) (iv_is_bottom v2_on)
     then acc1
     else (((Zarith_shim.z_lor r (Zarith_shim.z_shiftl Zarith_shim.z_one i)),
            v1_on), v2_on) :: acc1)

(** val set_sign_state :
    Zarith_shim.z -> bw_op -> int -> Zarith_shim.z -> ival -> ival -> bw_state
    list **)

let set_sign_state sc op sz r0 v1 v2 =
  let s1 = iv_extract_sign v1 in
  let s2 = iv_extract_sign v2 in
  let neg_mask =
    Zarith_shim.z_opp
      (Zarith_shim.z_shiftl Zarith_shim.z_one
        ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
          sz))
  in
  (match bw_forward op s1 s2 with
   | BOff -> ((r0, v1), v2) :: []
   | BOn -> (((Zarith_shim.z_lor neg_mask r0), v1), v2) :: []
   | BBoth ->
     let v1_off = iv_reduce_sign sc v1 (bw_backward op s2 false) in
     let v2_off = iv_reduce_sign sc v2 (bw_backward op s1 false) in
     let v1_on = iv_reduce_sign sc v1 (bw_backward op s2 true) in
     let v2_on = iv_reduce_sign sc v2 (bw_backward op s1 true) in
     let acc1 =
       if (||) (iv_is_bottom v1_off) (iv_is_bottom v2_off)
       then []
       else ((r0, v1_off), v2_off) :: []
     in
     if (||) (iv_is_bottom v1_on) (iv_is_bottom v2_on)
     then acc1
     else (((Zarith_shim.z_lor neg_mask r0), v1_on), v2_on) :: acc1)

(** val compute_small_set_loop :
    Zarith_shim.z -> bw_op -> int -> int -> bw_state list -> bw_state list
    option **)

let rec compute_small_set_loop sc op low_k steps states =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> Some states)
    (fun steps' ->
    let i =
      (let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
        ((+) low_k steps')
    in
    let states' = fold_left (set_bit_state sc op i) states [] in
    if Zarith_shim.z_ltb sc
         ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
           (length states'))
    then None
    else compute_small_set_loop sc op low_k steps' states')
    steps

(** val bw_state_admissible : bw_op -> bw_state -> bool **)

let bw_state_admissible op = function
| (p, v2) ->
  let (r, v1) = p in
  (match v1 with
   | ISet s1 ->
     (match v2 with
      | ISet s2 ->
        existsb (fun x1 ->
          existsb (fun x2 -> Zarith_shim.z_eqb (bw_concrete op x1 x2) r) s2)
          s1
      | _ -> true)
   | _ -> true)

(** val compute_small_set :
    Zarith_shim.z -> bw_op -> int -> int -> Zarith_shim.z -> ival -> ival ->
    ival option **)

let compute_small_set sc op sz low_k r0 v1 v2 =
  if Zarith_shim.z_ltb sc Zarith_shim.z_one
  then None
  else if (<) sz low_k
       then None
       else let init = set_sign_state sc op sz r0 v1 v2 in
            if Zarith_shim.z_ltb sc
                 ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                   (length init))
            then None
            else (match compute_small_set_loop sc op low_k
                          ((fun a b -> let d = a - b in if d < 0 then 0 else d)
                            sz low_k)
                          init with
                  | Some final_states ->
                    let kept = filter (bw_state_admissible op) final_states in
                    let vals = is_of_list (map (fun st -> fst (fst st)) kept)
                    in
                    if Zarith_shim.z_leb
                         ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                           (length vals))
                         sc
                    then Some (ISet vals)
                    else None
                  | None -> None)

(** val iv_bitwise_precise :
    Zarith_shim.z -> bw_op -> ival -> ival -> ival **)

let iv_bitwise_precise sc op v1 v2 =
  match v1 with
  | ISet s1 ->
    (match s1 with
     | [] -> iv_bottom
     | _ :: _ ->
       (match v2 with
        | ISet s2 ->
          (match s2 with
           | [] -> iv_bottom
           | _ :: _ -> is_promote_or_set sc (is_map2 (bw_concrete op) s1 s2))
        | ITop _ ->
          let (r, low_k) = compute_modulo op v1 v2 in
          let modu0 =
            Zarith_shim.z_shiftl Zarith_shim.z_one
              ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                low_k)
          in
          (match bw_result_size op v1 v2 with
           | Some sz ->
             if Zarith_shim.z_ltb (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))) sz
             then iv_inject_interval sc None None r modu0
             else let sz_n =
                    (fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                      sz
                  in
                  (match compute_small_set sc op sz_n low_k r v1 v2 with
                   | Some res -> res
                   | None ->
                     let mn = compute_bound sc op sz_n v1 v2 true in
                     let mx = compute_bound sc op sz_n v1 v2 false in
                     iv_inject_interval sc (Some mn) (Some mx) r modu0)
           | None -> iv_inject_interval sc None None r modu0)
        | _ -> iv_top))
  | ITop _ ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | _ :: _ ->
          let (r, low_k) = compute_modulo op v1 v2 in
          let modu0 =
            Zarith_shim.z_shiftl Zarith_shim.z_one
              ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
                low_k)
          in
          (match bw_result_size op v1 v2 with
           | Some sz ->
             if Zarith_shim.z_ltb (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                  (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))) sz
             then iv_inject_interval sc None None r modu0
             else let sz_n =
                    (fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                      sz
                  in
                  (match compute_small_set sc op sz_n low_k r v1 v2 with
                   | Some res -> res
                   | None ->
                     let mn = compute_bound sc op sz_n v1 v2 true in
                     let mx = compute_bound sc op sz_n v1 v2 false in
                     iv_inject_interval sc (Some mn) (Some mx) r modu0)
           | None -> iv_inject_interval sc None None r modu0))
     | ITop _ ->
       let (r, low_k) = compute_modulo op v1 v2 in
       let modu0 =
         Zarith_shim.z_shiftl Zarith_shim.z_one
           ((let rec of_int n = if n <= 0 then Zarith_shim.z_zero else if n = 1 then Zarith_shim.z_one else if n land 1 = 0 then Zarith_shim.z_2p (of_int (n lsr 1)) else Zarith_shim.z_2p1 (of_int (n lsr 1)) in of_int)
             low_k)
       in
       (match bw_result_size op v1 v2 with
        | Some sz ->
          if Zarith_shim.z_ltb (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
               (Zarith_shim.z_2p Zarith_shim.z_one)))))))))))) sz
          then iv_inject_interval sc None None r modu0
          else let sz_n =
                 (fun z -> if Zarith_shim.z_leb z Zarith_shim.z_zero then 0 else let rec to_int p = Zarith_shim.z_pos_case (fun q -> (to_int q lsl 1) lor 1) (fun q -> to_int q lsl 1) (fun () -> 1) p in to_int z)
                   sz
               in
               (match compute_small_set sc op sz_n low_k r v1 v2 with
                | Some res -> res
                | None ->
                  let mn = compute_bound sc op sz_n v1 v2 true in
                  let mx = compute_bound sc op sz_n v1 v2 false in
                  iv_inject_interval sc (Some mn) (Some mx) r modu0)
        | None -> iv_inject_interval sc None None r modu0)
     | _ -> iv_top)
  | _ ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> iv_bottom
                  | _ :: _ -> iv_top)
     | _ -> iv_top)

(** val iv_bitwise_and_precise : Zarith_shim.z -> ival -> ival -> ival **)

let iv_bitwise_and_precise sc v1 v2 =
  iv_bitwise_precise sc BWAnd v1 v2

(** val iv_bitwise_or_precise : Zarith_shim.z -> ival -> ival -> ival **)

let iv_bitwise_or_precise sc v1 v2 =
  iv_bitwise_precise sc BWOr v1 v2

(** val iv_bitwise_xor_precise : Zarith_shim.z -> ival -> ival -> ival **)

let iv_bitwise_xor_precise sc v1 v2 =
  iv_bitwise_precise sc BWXor v1 v2

(** val iv_is_top : ival -> bool **)

let iv_is_top = function
| ITop t -> itv_eqb t top
| _ -> false

(** val ival_narrow_full : Zarith_shim.z -> ival -> ival -> ival **)

let ival_narrow_full sc v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> iv_bottom
     | _ :: _ ->
       (match v2 with
        | ISet s0 ->
          (match s0 with
           | [] -> iv_bottom
           | _ :: _ -> iv_narrow sc v1 v2)
        | IFloat32 f ->
          if iv_is_top v1
          then IFloat32 f
          else if iv_is_zero v1
               then if contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p (Zarith_shim.z_2p1
                         Zarith_shim.z_one)))) (Zarith_shim.z_2p
                         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                         Zarith_shim.z_one))))))) f
                    then iv_inject_singleton sc Zarith_shim.z_zero
                    else iv_bottom
               else iv_top
        | IFloat64 f ->
          if iv_is_top v1
          then IFloat64 f
          else if iv_is_zero v1
               then if contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                         (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                         (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
                         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) f
                    then iv_inject_singleton sc Zarith_shim.z_zero
                    else iv_bottom
               else iv_top
        | ITop _ -> iv_narrow sc v1 v2))
  | IFloat32 f ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | _ :: _ ->
          if iv_is_top v2
          then IFloat32 f
          else if iv_is_zero v2
               then if contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p (Zarith_shim.z_2p1
                         Zarith_shim.z_one)))) (Zarith_shim.z_2p
                         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                         Zarith_shim.z_one))))))) f
                    then iv_inject_singleton sc Zarith_shim.z_zero
                    else iv_bottom
               else iv_top)
     | IFloat32 f0 ->
       (match narrow0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                Zarith_shim.z_one))))))) f f0 with
        | Bottom0 -> iv_bottom
        | Value0 f1 -> IFloat32 f1)
     | IFloat64 _ -> iv_top
     | ITop _ ->
       if iv_is_top v2
       then IFloat32 f
       else if iv_is_zero v2
            then if contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p1
                      Zarith_shim.z_one)))) (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                      Zarith_shim.z_one))))))) f
                 then iv_inject_singleton sc Zarith_shim.z_zero
                 else iv_bottom
            else iv_top)
  | IFloat64 f ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> iv_bottom
        | _ :: _ ->
          if iv_is_top v2
          then IFloat64 f
          else if iv_is_zero v2
               then if contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                         (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                         (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
                         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) f
                    then iv_inject_singleton sc Zarith_shim.z_zero
                    else iv_bottom
               else iv_top)
     | IFloat32 _ -> iv_top
     | IFloat64 f0 ->
       (match narrow0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) f f0 with
        | Bottom0 -> iv_bottom
        | Value0 f1 -> IFloat64 f1)
     | ITop _ ->
       if iv_is_top v2
       then IFloat64 f
       else if iv_is_zero v2
            then if contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                      Zarith_shim.z_one))))) (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                      Zarith_shim.z_one)))))))))) f
                 then iv_inject_singleton sc Zarith_shim.z_zero
                 else iv_bottom
            else iv_top)
  | ITop _ ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> iv_bottom
                  | _ :: _ -> iv_narrow sc v1 v2)
     | IFloat32 f ->
       if iv_is_top v1
       then IFloat32 f
       else if iv_is_zero v1
            then if contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p1
                      Zarith_shim.z_one)))) (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                      Zarith_shim.z_one))))))) f
                 then iv_inject_singleton sc Zarith_shim.z_zero
                 else iv_bottom
            else iv_top
     | IFloat64 f ->
       if iv_is_top v1
       then IFloat64 f
       else if iv_is_zero v1
            then if contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
                      (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
                      Zarith_shim.z_one))))) (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                      (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                      Zarith_shim.z_one)))))))))) f
                 then iv_inject_singleton sc Zarith_shim.z_zero
                 else iv_bottom
            else iv_top
     | ITop _ -> iv_narrow sc v1 v2)

(** val fval_intersects :
    Zarith_shim.z -> Zarith_shim.z -> fval -> fval -> bool **)

let fval_intersects prec emax f1 f2 =
  match narrow0 prec emax f1 f2 with
  | Bottom0 -> false
  | Value0 _ -> true

(** val ival_intersects_v2 : ival -> ival -> bool **)

let ival_intersects_v2 v1 v2 =
  match v1 with
  | ISet s ->
    (match s with
     | [] -> false
     | _ :: _ ->
       (match v2 with
        | ISet s0 ->
          (match s0 with
           | [] -> false
           | _ :: _ -> iv_intersects v1 v2)
        | IFloat32 f ->
          (&&) (iv_contains_zero v1)
            (contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))) f)
        | IFloat64 f ->
          (&&) (iv_contains_zero v1)
            (contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
              Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
              f)
        | ITop _ -> iv_intersects v1 v2))
  | IFloat32 f ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> false
        | _ :: _ ->
          (&&) (iv_contains_zero v2)
            (contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p Zarith_shim.z_one))))))) f))
     | IFloat32 f0 ->
       fval_intersects (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         Zarith_shim.z_one))))))) f f0
     | IFloat64 _ -> false
     | ITop _ ->
       (&&) (iv_contains_zero v2)
         (contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))))) f))
  | IFloat64 f ->
    (match v2 with
     | ISet s ->
       (match s with
        | [] -> false
        | _ :: _ ->
          (&&) (iv_contains_zero v2)
            (contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
              (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
              Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
              (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))))))
              f))
     | IFloat32 _ -> false
     | IFloat64 f0 ->
       fval_intersects (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) f f0
     | ITop _ ->
       (&&) (iv_contains_zero v2)
         (contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) f))
  | ITop _ ->
    (match v2 with
     | ISet s -> (match s with
                  | [] -> false
                  | _ :: _ -> iv_intersects v1 v2)
     | IFloat32 f ->
       (&&) (iv_contains_zero v1)
         (contains_pos_zero (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one))))))) f)
     | IFloat64 f ->
       (&&) (iv_contains_zero v1)
         (contains_pos_zero (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) f)
     | ITop _ -> iv_intersects v1 v2)

(** val fold_join_ranges :
    Zarith_shim.z -> ((Zarith_shim.z * Zarith_shim.z) -> ival) ->
    (Zarith_shim.z * Zarith_shim.z) list -> ival -> ival **)

let rec fold_join_ranges sc f rs acc =
  match rs with
  | [] -> acc
  | r :: rest -> fold_join_ranges sc f rest (iv_join_int_v2 sc acc (f r))

(** val ival_reinterpret_as_int_v2 :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival **)

let ival_reinterpret_as_int_v2 sc signed size v = match v with
| ISet s ->
  (match s with
   | [] -> iv_bottom
   | _ :: _ -> iv_cast_int_to_int sc size signed v)
| IFloat32 fv ->
  if Zarith_shim.z_eqb size (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))
  then let one = fun pat ->
         let (b, e) = pat in
         iv_cast_int_to_int sc (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))) signed
           (iv_inject_range sc (Some b) (Some e))
       in
       fold_join_ranges sc one (bits_of_float32_list fv) iv_bottom
  else iv_top
| IFloat64 fv ->
  if Zarith_shim.z_eqb size (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one))))))
  then let one = fun pat ->
         let (b, e) = pat in
         iv_cast_int_to_int sc (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p Zarith_shim.z_one)))))) signed
           (iv_inject_range sc (Some b) (Some e))
       in
       fold_join_ranges sc one (bits_of_float64_list fv) iv_bottom
  else iv_top
| ITop _ -> iv_cast_int_to_int sc size signed v

(** val ival_extract_bits_v2 :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> ival
    -> ival **)

let ival_extract_bits_v2 sc start stop size v = match v with
| ISet s ->
  (match s with
   | [] -> iv_bottom
   | _ :: _ -> iv_extract_bits sc start stop v)
| IFloat32 fv ->
  if Zarith_shim.z_eqb size (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one)))))
  then let one = fun pat ->
         let (b, e) = pat in
         iv_extract_bits sc start stop (iv_inject_range sc (Some b) (Some e))
       in
       fold_join_ranges sc one (bits_of_float32_list fv) iv_bottom
  else iv_top
| IFloat64 fv ->
  if Zarith_shim.z_eqb size (Zarith_shim.z_2p (Zarith_shim.z_2p
       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
       Zarith_shim.z_one))))))
  then let one = fun pat ->
         let (b, e) = pat in
         iv_extract_bits sc start stop (iv_inject_range sc (Some b) (Some e))
       in
       fold_join_ranges sc one (bits_of_float64_list fv) iv_bottom
  else iv_top
| ITop _ -> iv_extract_bits sc start stop v

(** val ival_subdivide : Zarith_shim.z -> ival -> (ival * ival) option **)

let ival_subdivide sc v = match v with
| IFloat32 fv ->
  (match fval_subdivide (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           Zarith_shim.z_one))))))) fv with
   | Some p -> let (f1, f2) = p in Some ((IFloat32 f1), (IFloat32 f2))
   | None -> None)
| IFloat64 fv ->
  (match fval_subdivide (Zarith_shim.z_2p1 (Zarith_shim.z_2p
           (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
           Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
           (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv with
   | Some p -> let (f1, f2) = p in Some ((IFloat64 f1), (IFloat64 f2))
   | None -> None)
| _ -> iv_subdivide sc v

(** val ival_cardinal : ival -> Zarith_shim.z option **)

let ival_cardinal =
  iv_cardinal

(** val ival_cardinal_zero_or_one : ival -> bool **)

let ival_cardinal_zero_or_one = function
| ISet s -> is_cardinal_zero_or_one s
| IFloat32 fv ->
  is_singleton0 (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one))))))) fv
| IFloat64 fv ->
  is_singleton0 (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
    (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) fv
| ITop t -> cardinal_zero_or_one t

(** val cv_contains_zero_v2 : (base_id -> ival -> bool) -> cval -> bool **)

let cv_contains_zero_v2 base_is_valid_zero_offset = function
| CVTop (_, _) -> true
| CVMap m ->
  existsb (fun kv ->
    let (b, ofs) = kv in
    if Zarith_shim.z_eqb b base_null
    then iv_contains_zero ofs
    else negb (base_is_valid_zero_offset b ofs)) m

(** val bs_eqb : base_set -> base_set -> bool **)

let bs_eqb bs1 bs2 =
  match bs1 with
  | BSTop -> (match bs2 with
              | BSTop -> true
              | BSFin _ -> false)
  | BSFin l1 -> (match bs2 with
                 | BSTop -> false
                 | BSFin l2 -> is_eqb l1 l2)

(** val cv_map_eqb :
    (base_id * ival) list -> (base_id * ival) list -> bool **)

let rec cv_map_eqb m1 m2 =
  match m1 with
  | [] -> (match m2 with
           | [] -> true
           | _ :: _ -> false)
  | p :: r1 ->
    let (k1, v1) = p in
    (match m2 with
     | [] -> false
     | p0 :: r2 ->
       let (k2, v2) = p0 in
       (&&) ((&&) (Zarith_shim.z_eqb k1 k2) (iv_eqb v1 v2)) (cv_map_eqb r1 r2))

(** val cv_eqb : cval -> cval -> bool **)

let cv_eqb v1 v2 =
  match v1 with
  | CVTop (bs1, o1) ->
    (match v2 with
     | CVTop (bs2, o2) -> (&&) (bs_eqb bs1 bs2) (Zarith_shim.z_eqb o1 o2)
     | CVMap _ -> false)
  | CVMap m1 ->
    (match v2 with
     | CVTop (_, _) -> false
     | CVMap m2 -> cv_map_eqb m1 m2)

(** val cv_cardinal_zero_or_one_v2 : cval -> bool **)

let cv_cardinal_zero_or_one_v2 = function
| CVTop (_, _) -> false
| CVMap m ->
  (match m with
   | [] -> true
   | p :: l ->
     let (_, iv) = p in
     (match l with
      | [] -> ival_cardinal_zero_or_one iv
      | _ :: _ -> false))

(** val cv_intersects_v2 : cval -> cval -> bool **)

let cv_intersects_v2 v1 v2 =
  match v1 with
  | CVTop (bs, _) ->
    (match v2 with
     | CVTop (_, _) -> true
     | CVMap m ->
       existsb (fun kv ->
         (||) (Zarith_shim.z_eqb (fst kv) base_null) (bs_mem_b (fst kv) bs)) m)
  | CVMap m1 ->
    (match v2 with
     | CVTop (bs, _) ->
       existsb (fun kv ->
         (||) (Zarith_shim.z_eqb (fst kv) base_null) (bs_mem_b (fst kv) bs))
         m1
     | CVMap m2 ->
       existsb (fun kv ->
         match map_lookup (fst kv) m2 with
         | Some iv2 -> ival_intersects_v2 (snd kv) iv2
         | None -> false) m1)

(** val ctruth_neg : ctruth -> ctruth **)

let ctruth_neg = function
| CTTrue -> CTFalse
| CTFalse -> CTTrue
| CTUnknown -> CTUnknown

(** val cv_forward_eq_int_v2 : cval -> cval -> ctruth **)

let cv_forward_eq_int_v2 v1 v2 =
  if (&&) (cv_eqb v1 v2) (cv_cardinal_zero_or_one_v2 v1)
  then CTTrue
  else if cv_intersects_v2 v1 v2 then CTUnknown else CTFalse

(** val cv_forward_rel_int_v2 : bool -> crel -> cval -> cval -> ctruth **)

let cv_forward_rel_int_v2 signed op v1 v2 =
  match v1 with
  | CVTop (_, _) -> CTUnknown
  | CVMap m ->
    (match m with
     | [] -> CTUnknown
     | p :: l ->
       let (k1, iv1) = p in
       (match l with
        | [] ->
          (match v2 with
           | CVTop (_, _) -> CTUnknown
           | CVMap m0 ->
             (match m0 with
              | [] -> CTUnknown
              | p0 :: l0 ->
                let (k2, iv2) = p0 in
                (match l0 with
                 | [] ->
                   if Zarith_shim.z_eqb k1 k2
                   then iv_forward_comp_int op iv1 iv2
                   else if signed
                        then CTUnknown
                        else let e1_zero = cv_is_zero v1 in
                             let e2_zero = cv_is_zero v2 in
                             (match op with
                              | CLt ->
                                if e1_zero
                                then CTTrue
                                else if e2_zero then CTFalse else CTUnknown
                              | CLe ->
                                if e1_zero
                                then CTTrue
                                else if e2_zero then CTFalse else CTUnknown
                              | CGt ->
                                if e2_zero
                                then CTTrue
                                else if e1_zero then CTFalse else CTUnknown
                              | CGe ->
                                if e2_zero
                                then CTTrue
                                else if e1_zero then CTFalse else CTUnknown
                              | _ -> CTUnknown)
                 | _ :: _ -> CTUnknown)))
        | _ :: _ -> CTUnknown))

(** val cv_forward_comp_int_v2 : bool -> crel -> cval -> cval -> ctruth **)

let cv_forward_comp_int_v2 signed op v1 v2 =
  match op with
  | CEq -> cv_forward_eq_int_v2 v1 v2
  | CNe -> ctruth_neg (cv_forward_eq_int_v2 v1 v2)
  | _ -> cv_forward_rel_int_v2 signed op v1 v2

(** val cv_map_set_or_remove :
    base_id -> ival -> (base_id * ival) list -> (base_id * ival) list **)

let cv_map_set_or_remove k iv m =
  if iv_is_bottom iv then cv_map_remove k m else cv_map_insert k iv m

(** val cv_diff_if_one : Zarith_shim.z -> cval -> cval -> cval **)

let cv_diff_if_one sc v1 v2 =
  match v1 with
  | CVTop (_, _) -> v1
  | CVMap m1 ->
    (match v2 with
     | CVTop (_, _) -> v1
     | CVMap m ->
       (match m with
        | [] -> v1
        | p :: l ->
          let (k, iv2) = p in
          (match l with
           | [] ->
             if ival_cardinal_zero_or_one iv2
             then (match map_lookup k m1 with
                   | Some iv1 ->
                     CVMap
                       (cv_map_set_or_remove k (iv_diff_if_one sc iv1 iv2) m1)
                   | None -> v1)
             else v1
           | _ :: _ -> v1)))

(** val cv_backward_comp_int_left_v2 :
    Zarith_shim.z -> crel -> cval -> cval -> cval **)

let cv_backward_comp_int_left_v2 sc op l r =
  match op with
  | CEq -> cv_narrow l r
  | CNe -> cv_diff_if_one sc l r
  | _ ->
    (match l with
     | CVTop (_, _) -> l
     | CVMap m1 ->
       (match r with
        | CVTop (_, _) -> l
        | CVMap m ->
          (match m with
           | [] -> l
           | p :: l0 ->
             let (k, iv2) = p in
             (match l0 with
              | [] ->
                let iv1 =
                  match map_lookup k m1 with
                  | Some iv -> iv
                  | None -> iv_bottom
                in
                let iv1' = iv_backward_comp_int_left_full sc op iv1 iv2 in
                let res = CVMap (cv_map_set_or_remove k iv1' m1) in
                if (&&) (negb (Zarith_shim.z_eqb k base_null))
                     (match op with
                      | CGt -> true
                      | CGe -> true
                      | _ -> false)
                then cv_diff_if_one sc res cv_singleton_zero
                else res
              | _ :: _ -> l))))

(** val cv_to_int_v2 :
    Zarith_shim.z -> (Zarith_shim.z -> bool -> ival -> ival) -> origin ->
    Zarith_shim.z -> Zarith_shim.z -> bool -> cval -> cval **)

let cv_to_int_v2 _ on_null org ptr_size size signed = function
| CVTop (bs, o) -> CVTop (bs, o)
| CVMap m ->
  let int_part =
    match map_lookup base_null m with
    | Some iv -> iv
    | None -> iv_bottom
  in
  let ptr_part = cv_map_remove base_null m in
  let int_part' = on_null size signed int_part in
  let m' = cv_map_set_or_remove base_null int_part' ptr_part in
  let no_garble =
    (||) (Zarith_shim.z_leb ptr_size size)
      (match ptr_part with
       | [] -> true
       | _ :: _ -> false)
  in
  if no_garble then CVMap m' else cv_topify_with_origin org (CVMap m')

(** val cv_cast_int_to_int_v2 :
    Zarith_shim.z -> origin -> Zarith_shim.z -> Zarith_shim.z -> bool -> cval
    -> cval **)

let cv_cast_int_to_int_v2 sc org ptr_size size signed v =
  cv_to_int_v2 sc (fun sz sg iv -> iv_cast_int_to_int sc sz sg iv) org
    ptr_size size signed v

(** val cv_reinterpret_as_int_v2 :
    Zarith_shim.z -> origin -> Zarith_shim.z -> Zarith_shim.z -> bool -> cval
    -> cval **)

let cv_reinterpret_as_int_v2 sc org ptr_size size signed v =
  cv_to_int_v2 sc (fun sz sg iv -> ival_reinterpret_as_int_v2 sc sg sz iv) org
    ptr_size size signed v

(** val cv_map_shift :
    Zarith_shim.z -> ival -> (base_id * ival) list -> (base_id * ival) list **)

let rec cv_map_shift sc ofs = function
| [] -> []
| p :: rest ->
  let (b, iv) = p in
  let iv' = iv_add_int_v2 sc iv ofs in
  if iv_is_bottom iv'
  then cv_map_shift sc ofs rest
  else (b, iv') :: (cv_map_shift sc ofs rest)

(** val cv_shift : Zarith_shim.z -> ival -> cval -> cval **)

let cv_shift sc ofs v =
  if iv_is_bottom ofs
  then cv_bottom
  else (match v with
        | CVTop (bs, o) -> CVTop (bs, o)
        | CVMap m -> CVMap (cv_map_shift sc ofs m))

(** val cv_add_untyped_v2 :
    Zarith_shim.z -> origin -> Zarith_shim.z -> cval -> cval -> cval **)

let cv_add_untyped_v2 sc org factor v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then cv_bottom
  else if Zarith_shim.z_eqb factor (Zarith_shim.z_opp Zarith_shim.z_one)
       then (match v1 with
             | CVTop (_, _) ->
               (match v2 with
                | CVTop (_, _) -> cv_topify_with_origin org (cv_join sc v1 v2)
                | CVMap m ->
                  (match m with
                   | [] -> cv_topify_with_origin org (cv_join sc v1 v2)
                   | p :: l ->
                     let (b2, o2) = p in
                     (match l with
                      | [] ->
                        if Zarith_shim.z_eqb b2 Zarith_shim.z_zero
                        then cv_shift sc
                               (iv_scale sc (Zarith_shim.z_opp
                                 Zarith_shim.z_one) o2)
                               v1
                        else cv_topify_with_origin org (cv_join sc v1 v2)
                      | _ :: _ -> cv_topify_with_origin org (cv_join sc v1 v2))))
             | CVMap m ->
               (match m with
                | [] ->
                  (match v2 with
                   | CVTop (_, _) ->
                     cv_topify_with_origin org (cv_join sc v1 v2)
                   | CVMap m0 ->
                     (match m0 with
                      | [] -> cv_topify_with_origin org (cv_join sc v1 v2)
                      | p :: l ->
                        let (b2, o2) = p in
                        (match l with
                         | [] ->
                           if Zarith_shim.z_eqb b2 Zarith_shim.z_zero
                           then cv_shift sc
                                  (iv_scale sc (Zarith_shim.z_opp
                                    Zarith_shim.z_one) o2)
                                  v1
                           else cv_topify_with_origin org (cv_join sc v1 v2)
                         | _ :: _ ->
                           cv_topify_with_origin org (cv_join sc v1 v2))))
                | p :: l ->
                  let (b1, o1) = p in
                  (match l with
                   | [] ->
                     (match v2 with
                      | CVTop (_, _) ->
                        cv_topify_with_origin org (cv_join sc v1 v2)
                      | CVMap m0 ->
                        (match m0 with
                         | [] -> cv_topify_with_origin org (cv_join sc v1 v2)
                         | p0 :: l0 ->
                           let (b2, o2) = p0 in
                           (match l0 with
                            | [] ->
                              if Zarith_shim.z_eqb b1 b2
                              then cv_inject_ival (iv_sub_int_v2 sc o1 o2)
                              else if Zarith_shim.z_eqb b2 Zarith_shim.z_zero
                                   then cv_shift sc
                                          (iv_scale sc (Zarith_shim.z_opp
                                            Zarith_shim.z_one) o2)
                                          v1
                                   else cv_topify_with_origin org
                                          (cv_join sc v1 v2)
                            | _ :: _ ->
                              cv_topify_with_origin org (cv_join sc v1 v2))))
                   | _ :: _ ->
                     (match v2 with
                      | CVTop (_, _) ->
                        cv_topify_with_origin org (cv_join sc v1 v2)
                      | CVMap m0 ->
                        (match m0 with
                         | [] -> cv_topify_with_origin org (cv_join sc v1 v2)
                         | p1 :: l1 ->
                           let (b2, o2) = p1 in
                           (match l1 with
                            | [] ->
                              if Zarith_shim.z_eqb b2 Zarith_shim.z_zero
                              then cv_shift sc
                                     (iv_scale sc (Zarith_shim.z_opp
                                       Zarith_shim.z_one) o2)
                                     v1
                              else cv_topify_with_origin org
                                     (cv_join sc v1 v2)
                            | _ :: _ ->
                              cv_topify_with_origin org (cv_join sc v1 v2)))))))
       else if Zarith_shim.z_eqb factor Zarith_shim.z_one
            then (match v2 with
                  | CVTop (_, _) ->
                    (match v1 with
                     | CVTop (_, _) ->
                       cv_topify_with_origin org (cv_join sc v1 v2)
                     | CVMap m ->
                       (match m with
                        | [] -> cv_topify_with_origin org (cv_join sc v1 v2)
                        | p :: l ->
                          let (b1, o1) = p in
                          (match l with
                           | [] ->
                             if Zarith_shim.z_eqb b1 Zarith_shim.z_zero
                             then cv_shift sc o1 v2
                             else cv_topify_with_origin org (cv_join sc v1 v2)
                           | _ :: _ ->
                             cv_topify_with_origin org (cv_join sc v1 v2))))
                  | CVMap m ->
                    (match m with
                     | [] ->
                       (match v1 with
                        | CVTop (_, _) ->
                          cv_topify_with_origin org (cv_join sc v1 v2)
                        | CVMap m0 ->
                          (match m0 with
                           | [] ->
                             cv_topify_with_origin org (cv_join sc v1 v2)
                           | p :: l ->
                             let (b1, o1) = p in
                             (match l with
                              | [] ->
                                if Zarith_shim.z_eqb b1 Zarith_shim.z_zero
                                then cv_shift sc o1 v2
                                else cv_topify_with_origin org
                                       (cv_join sc v1 v2)
                              | _ :: _ ->
                                cv_topify_with_origin org (cv_join sc v1 v2))))
                     | p :: l ->
                       let (b2, o2) = p in
                       (match l with
                        | [] ->
                          if Zarith_shim.z_eqb b2 Zarith_shim.z_zero
                          then cv_shift sc o2 v1
                          else (match v1 with
                                | CVTop (_, _) ->
                                  cv_topify_with_origin org (cv_join sc v1 v2)
                                | CVMap m0 ->
                                  (match m0 with
                                   | [] ->
                                     cv_topify_with_origin org
                                       (cv_join sc v1 v2)
                                   | p0 :: l0 ->
                                     let (b1, o1) = p0 in
                                     (match l0 with
                                      | [] ->
                                        if Zarith_shim.z_eqb b1
                                             Zarith_shim.z_zero
                                        then cv_shift sc o1 v2
                                        else cv_topify_with_origin org
                                               (cv_join sc v1 v2)
                                      | _ :: _ ->
                                        cv_topify_with_origin org
                                          (cv_join sc v1 v2))))
                        | _ :: _ ->
                          (match v1 with
                           | CVTop (_, _) ->
                             cv_topify_with_origin org (cv_join sc v1 v2)
                           | CVMap m0 ->
                             (match m0 with
                              | [] ->
                                cv_topify_with_origin org (cv_join sc v1 v2)
                              | p0 :: l0 ->
                                let (b1, o1) = p0 in
                                (match l0 with
                                 | [] ->
                                   if Zarith_shim.z_eqb b1 Zarith_shim.z_zero
                                   then cv_shift sc o1 v2
                                   else cv_topify_with_origin org
                                          (cv_join sc v1 v2)
                                 | _ :: _ ->
                                   cv_topify_with_origin org
                                     (cv_join sc v1 v2)))))))
            else (match v2 with
                  | CVTop (_, _) ->
                    cv_topify_with_origin org (cv_join sc v1 v2)
                  | CVMap m ->
                    (match m with
                     | [] -> cv_topify_with_origin org (cv_join sc v1 v2)
                     | p :: l ->
                       let (b2, o2) = p in
                       (match l with
                        | [] ->
                          if Zarith_shim.z_eqb b2 Zarith_shim.z_zero
                          then cv_shift sc (iv_scale sc factor o2) v1
                          else cv_topify_with_origin org (cv_join sc v1 v2)
                        | _ :: _ ->
                          cv_topify_with_origin org (cv_join sc v1 v2))))

(** val cv_map_shift_under :
    Zarith_shim.z -> ival -> (base_id * ival) list -> (base_id * ival) list **)

let rec cv_map_shift_under sc ofs = function
| [] -> []
| p :: rest ->
  let (b, iv) = p in
  let iv' = iv_add_under sc iv ofs in
  if iv_is_bottom iv'
  then cv_map_shift_under sc ofs rest
  else (b, iv') :: (cv_map_shift_under sc ofs rest)

(** val cv_shift_under : Zarith_shim.z -> ival -> cval -> cval **)

let cv_shift_under sc ofs v =
  if iv_is_bottom ofs
  then cv_bottom
  else (match v with
        | CVTop (_, _) -> cv_bottom
        | CVMap m -> CVMap (cv_map_shift_under sc ofs m))

(** val cv_add_untyped_under :
    Zarith_shim.z -> Zarith_shim.z -> cval -> cval -> cval **)

let cv_add_untyped_under sc factor v1 v2 =
  if Zarith_shim.z_eqb factor (Zarith_shim.z_opp Zarith_shim.z_one)
  then (match v1 with
        | CVTop (_, _) -> cv_bottom
        | CVMap m ->
          (match m with
           | [] -> cv_bottom
           | p :: l ->
             let (b1, o1) = p in
             (match l with
              | [] ->
                (match v2 with
                 | CVTop (_, _) -> cv_bottom
                 | CVMap m0 ->
                   (match m0 with
                    | [] -> cv_bottom
                    | p0 :: l0 ->
                      let (b2, o2) = p0 in
                      (match l0 with
                       | [] ->
                         if Zarith_shim.z_eqb b1 b2
                         then cv_inject_ival
                                (iv_add_under sc o1 (iv_neg sc o2))
                         else cv_bottom
                       | _ :: _ -> cv_bottom)))
              | _ :: _ -> cv_bottom)))
  else (match v2 with
        | CVTop (_, _) -> cv_bottom
        | CVMap m ->
          (match m with
           | [] -> cv_bottom
           | p :: l ->
             let (b2, o2) = p in
             (match l with
              | [] ->
                if Zarith_shim.z_eqb b2 Zarith_shim.z_zero
                then let ofs =
                       if Zarith_shim.z_eqb factor Zarith_shim.z_one
                       then o2
                       else iv_scale sc factor o2
                     in
                     cv_shift_under sc ofs v1
                else cv_bottom
              | _ :: _ -> cv_bottom)))

(** val cv_map_sub_pointwise :
    Zarith_shim.z -> (base_id * ival) list -> (base_id * ival) list -> ival ->
    ival **)

let rec cv_map_sub_pointwise sc m1 m2 acc =
  match m1 with
  | [] -> acc
  | p :: rest ->
    let (b, o1) = p in
    let acc' =
      match map_lookup b m2 with
      | Some o2 -> iv_join_int_v2 sc acc (iv_sub_int_v2 sc o1 o2)
      | None -> acc
    in
    cv_map_sub_pointwise sc rest m2 acc'

(** val cv_sub_untyped_pointwise_v2 :
    Zarith_shim.z -> cval -> cval -> ival **)

let cv_sub_untyped_pointwise_v2 sc v1 v2 =
  match v1 with
  | CVTop (_, _) -> iv_top
  | CVMap m1 ->
    (match v2 with
     | CVTop (_, _) -> iv_top
     | CVMap m2 -> cv_map_sub_pointwise sc m1 m2 iv_bottom)

(** val cv_arith_binop :
    Zarith_shim.z -> origin -> (ival -> ival -> ival) -> cval -> cval -> cval **)

let cv_arith_binop sc org f v1 v2 =
  match v1 with
  | CVTop (_, _) ->
    if (||) (cv_is_bottom v1) (cv_is_bottom v2)
    then cv_bottom
    else cv_topify_with_origin org (cv_join sc v1 v2)
  | CVMap m ->
    (match m with
     | [] ->
       if (||) (cv_is_bottom v1) (cv_is_bottom v2)
       then cv_bottom
       else cv_topify_with_origin org (cv_join sc v1 v2)
     | p :: l ->
       let (k1, iv1) = p in
       (match l with
        | [] ->
          (match v2 with
           | CVTop (_, _) ->
             if (||) (cv_is_bottom v1) (cv_is_bottom v2)
             then cv_bottom
             else cv_topify_with_origin org (cv_join sc v1 v2)
           | CVMap m0 ->
             (match m0 with
              | [] ->
                if (||) (cv_is_bottom v1) (cv_is_bottom v2)
                then cv_bottom
                else cv_topify_with_origin org (cv_join sc v1 v2)
              | p0 :: l0 ->
                let (k2, iv2) = p0 in
                (match l0 with
                 | [] ->
                   if (&&) (Zarith_shim.z_eqb k1 Zarith_shim.z_zero)
                        (Zarith_shim.z_eqb k2 Zarith_shim.z_zero)
                   then cv_inject_ival (f iv1 iv2)
                   else if (||) (cv_is_bottom v1) (cv_is_bottom v2)
                        then cv_bottom
                        else cv_topify_with_origin org (cv_join sc v1 v2)
                 | _ :: _ ->
                   if (||) (cv_is_bottom v1) (cv_is_bottom v2)
                   then cv_bottom
                   else cv_topify_with_origin org (cv_join sc v1 v2))))
        | _ :: _ ->
          if (||) (cv_is_bottom v1) (cv_is_bottom v2)
          then cv_bottom
          else cv_topify_with_origin org (cv_join sc v1 v2)))

(** val cv_bitwise_or_v2 : Zarith_shim.z -> origin -> cval -> cval -> cval **)

let cv_bitwise_or_v2 sc org v1 v2 =
  if cv_is_zero v1
  then v2
  else if cv_is_zero v2
       then v1
       else if (&&) (cv_eqb v1 v2) (cv_cardinal_zero_or_one_v2 v1)
            then v1
            else cv_arith_binop sc org (iv_bitwise_or_precise sc) v1 v2

(** val cv_bitwise_and_v2 :
    Zarith_shim.z -> origin -> cval -> cval -> cval **)

let cv_bitwise_and_v2 sc org v1 v2 =
  if (&&) (cv_eqb v1 v2) (cv_cardinal_zero_or_one_v2 v1)
  then v1
  else cv_arith_binop sc org (iv_bitwise_and_precise sc) v1 v2

(** val cv_bitwise_xor_v2 :
    Zarith_shim.z -> origin -> cval -> cval -> cval **)

let cv_bitwise_xor_v2 sc org v1 v2 =
  cv_arith_binop sc org (iv_bitwise_xor_precise sc) v1 v2

(** val cv_extract_bits_v2 :
    Zarith_shim.z -> origin -> bool -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> cval -> bool * cval **)

let cv_extract_bits_v2 sc org le start stop size ptr_size v = match v with
| CVTop (_, _) -> (false, v)
| CVMap m ->
  (match m with
   | [] -> (false, cv_bottom)
   | p :: l ->
     let (k, iv) = p in
     (match l with
      | [] ->
        if Zarith_shim.z_eqb k Zarith_shim.z_zero
        then let s0 =
               if le
               then start
               else Zarith_shim.z_sub
                      (Zarith_shim.z_sub size Zarith_shim.z_one) stop
             in
             let e0 =
               if le
               then stop
               else Zarith_shim.z_sub
                      (Zarith_shim.z_sub size Zarith_shim.z_one) start
             in
             (false, (cv_inject_ival (ival_extract_bits_v2 sc s0 e0 size iv)))
        else if (&&)
                  ((&&) (Zarith_shim.z_eqb start Zarith_shim.z_zero)
                    (Zarith_shim.z_eqb
                      (Zarith_shim.z_add stop Zarith_shim.z_one) ptr_size))
                  (Zarith_shim.z_eqb size ptr_size)
             then (false, v)
             else (true, (cv_topify_with_origin org v))
      | _ :: _ ->
        if (&&)
             ((&&) (Zarith_shim.z_eqb start Zarith_shim.z_zero)
               (Zarith_shim.z_eqb (Zarith_shim.z_add stop Zarith_shim.z_one)
                 ptr_size))
             (Zarith_shim.z_eqb size ptr_size)
        then (false, v)
        else (true, (cv_topify_with_origin org v))))

(** val restrict_topint_to_size :
    Zarith_shim.z -> Zarith_shim.z -> cval -> cval **)

let restrict_topint_to_size sc size v =
  if cv_eqb v cv_top_int
  then cv_inject_ival (iv_create_all_values sc false size)
  else v

(** val cv_shift_bits_v2 :
    Zarith_shim.z -> origin -> Zarith_shim.z -> Zarith_shim.z -> cval -> cval **)

let cv_shift_bits_v2 sc org offset size v =
  let v1 = restrict_topint_to_size sc size v in
  (match v1 with
   | CVTop (_, _) ->
     if Zarith_shim.z_eqb offset Zarith_shim.z_zero
     then v1
     else cv_topify_with_origin org v1
   | CVMap m ->
     (match m with
      | [] -> cv_bottom
      | p :: l ->
        let (k, iv) = p in
        (match l with
         | [] ->
           if Zarith_shim.z_eqb k Zarith_shim.z_zero
           then if (&&) (Zarith_shim.z_leb Zarith_shim.z_zero offset)
                     (Zarith_shim.z_leb offset (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
                       (Zarith_shim.z_2p (Zarith_shim.z_2p
                       Zarith_shim.z_one)))))))))))))
                then cv_inject_ival
                       (iv_scale sc
                         (Zarith_shim.z_shiftl Zarith_shim.z_one offset) iv)
                else cv_top_int
           else if Zarith_shim.z_eqb offset Zarith_shim.z_zero
                then v1
                else cv_topify_with_origin org v1
         | _ :: _ ->
           if Zarith_shim.z_eqb offset Zarith_shim.z_zero
           then v1
           else cv_topify_with_origin org v1)))

(** val cv_merge_distinct_bits_v2 :
    Zarith_shim.z -> origin -> bool -> cval -> cval -> cval **)

let cv_merge_distinct_bits_v2 sc org conflate_bottom v1 v2 =
  if (||) (cv_is_bottom v1) (cv_is_bottom v2)
  then if conflate_bottom
       then cv_bottom
       else cv_topify_with_origin org (cv_join sc v1 v2)
  else cv_add_untyped_v2 sc org Zarith_shim.z_one v1 v2

(** val cv_all_values_v2 : Zarith_shim.z -> Zarith_shim.z -> cval -> bool **)

let cv_all_values_v2 sc size v =
  if Zarith_shim.z_eqb size Zarith_shim.z_zero
  then true
  else (match v with
        | CVTop (_, _) -> false
        | CVMap m ->
          (match m with
           | [] -> false
           | p :: l ->
             let (k, iv) = p in
             (match l with
              | [] ->
                if Zarith_shim.z_eqb k Zarith_shim.z_zero
                then iv_all_values sc size iv
                else false
              | _ :: _ -> false)))

(** val cv_anisotropic_cast_v2 :
    Zarith_shim.z -> Zarith_shim.z -> cval -> cval **)

let cv_anisotropic_cast_v2 sc size v =
  if cv_all_values_v2 sc size v then cv_top_int else v

(** val api_iv_join_v2 : Zarith_shim.z -> ival -> ival -> ival option **)

let api_iv_join_v2 =
  iv_join_v2

(** val api_iv_join_int_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_join_int_v2 =
  iv_join_int_v2

(** val api_iv_diff_if_one : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_diff_if_one =
  iv_diff_if_one

(** val api_iv_diff : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_diff =
  iv_diff

(** val api_iv_backward_comp_int_left_full :
    Zarith_shim.z -> crel -> ival -> ival -> ival **)

let api_iv_backward_comp_int_left_full =
  iv_backward_comp_int_left_full

(** val api_iv_widen_full :
    Zarith_shim.z -> Zarith_shim.z option -> Zarith_shim.z list -> ival ->
    ival -> ival option **)

let api_iv_widen_full =
  iv_widen_full

(** val api_iv_cardinal : ival -> Zarith_shim.z option **)

let api_iv_cardinal =
  iv_cardinal

(** val api_iv_intersects : ival -> ival -> bool **)

let api_iv_intersects =
  iv_intersects

(** val api_iv_link : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_link =
  iv_link

(** val api_iv_add_under : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_add_under =
  iv_add_under

(** val api_iv_add_singleton :
    Zarith_shim.z -> Zarith_shim.z -> ival -> ival **)

let api_iv_add_singleton =
  iv_add_singleton

(** val api_iv_neg : Zarith_shim.z -> ival -> ival **)

let api_iv_neg =
  iv_neg

(** val api_iv_abs : Zarith_shim.z -> ival -> ival **)

let api_iv_abs =
  iv_abs

(** val api_iv_scale : Zarith_shim.z -> Zarith_shim.z -> ival -> ival **)

let api_iv_scale =
  iv_scale

(** val api_iv_scale_div :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival **)

let api_iv_scale_div =
  iv_scale_div

(** val api_iv_scale_div_under :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival **)

let api_iv_scale_div_under =
  iv_scale_div_under

(** val api_iv_scale_rem :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival **)

let api_iv_scale_rem =
  iv_scale_rem

(** val api_iv_subdivide : Zarith_shim.z -> ival -> (ival * ival) option **)

let api_iv_subdivide =
  iv_subdivide

(** val api_iv_extract_bits :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> ival -> ival **)

let api_iv_extract_bits =
  iv_extract_bits

(** val api_iv_create_all_values :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival **)

let api_iv_create_all_values =
  iv_create_all_values

(** val api_iv_all_values : Zarith_shim.z -> Zarith_shim.z -> ival -> bool **)

let api_iv_all_values =
  iv_all_values

(** val api_iv_complement_under :
    Zarith_shim.z -> Zarith_shim.z -> bool -> ival -> ival **)

let api_iv_complement_under =
  iv_complement_under

(** val api_iv_add_int_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_add_int_v2 =
  iv_add_int_v2

(** val api_iv_sub_int_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_sub_int_v2 =
  iv_sub_int_v2

(** val api_iv_mul_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_mul_v2 =
  iv_mul_v2

(** val api_iv_div_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_div_v2 =
  iv_div_v2

(** val api_iv_ediv_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_ediv_v2 =
  iv_ediv_v2

(** val api_iv_c_rem_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_c_rem_v2 =
  iv_c_rem_v2

(** val api_iv_shift_left_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_shift_left_v2 =
  iv_shift_left_v2

(** val api_iv_shift_right_v2 : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_shift_right_v2 =
  iv_shift_right_v2

(** val api_iv_bitwise_and_precise : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_bitwise_and_precise =
  iv_bitwise_and_precise

(** val api_iv_bitwise_or_precise : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_bitwise_or_precise =
  iv_bitwise_or_precise

(** val api_iv_bitwise_xor_precise : Zarith_shim.z -> ival -> ival -> ival **)

let api_iv_bitwise_xor_precise =
  iv_bitwise_xor_precise

(** val api_ival_narrow_full : Zarith_shim.z -> ival -> ival -> ival **)

let api_ival_narrow_full =
  ival_narrow_full

(** val api_ival_intersects_v2 : ival -> ival -> bool **)

let api_ival_intersects_v2 =
  ival_intersects_v2

(** val api_ival_reinterpret_as_int_v2 :
    Zarith_shim.z -> bool -> Zarith_shim.z -> ival -> ival **)

let api_ival_reinterpret_as_int_v2 =
  ival_reinterpret_as_int_v2

(** val api_ival_extract_bits_v2 :
    Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> Zarith_shim.z -> ival
    -> ival **)

let api_ival_extract_bits_v2 =
  ival_extract_bits_v2

(** val api_ival_subdivide : Zarith_shim.z -> ival -> (ival * ival) option **)

let api_ival_subdivide =
  ival_subdivide

(** val api_ival_cardinal : ival -> Zarith_shim.z option **)

let api_ival_cardinal =
  ival_cardinal

(** val api_ival_cardinal_zero_or_one : ival -> bool **)

let api_ival_cardinal_zero_or_one =
  ival_cardinal_zero_or_one

(** val api_cv_contains_zero_v2 :
    (base_id -> ival -> bool) -> cval -> bool **)

let api_cv_contains_zero_v2 =
  cv_contains_zero_v2

(** val api_cv_cardinal_zero_or_one_v2 : cval -> bool **)

let api_cv_cardinal_zero_or_one_v2 =
  cv_cardinal_zero_or_one_v2

(** val api_cv_intersects_v2 : cval -> cval -> bool **)

let api_cv_intersects_v2 =
  cv_intersects_v2

(** val api_cv_forward_comp_int_v2 :
    bool -> crel -> cval -> cval -> ctruth **)

let api_cv_forward_comp_int_v2 =
  cv_forward_comp_int_v2

(** val api_cv_diff_if_one : Zarith_shim.z -> cval -> cval -> cval **)

let api_cv_diff_if_one =
  cv_diff_if_one

(** val api_cv_backward_comp_int_left_v2 :
    Zarith_shim.z -> crel -> cval -> cval -> cval **)

let api_cv_backward_comp_int_left_v2 =
  cv_backward_comp_int_left_v2

(** val api_cv_cast_int_to_int_v2 :
    Zarith_shim.z -> origin -> Zarith_shim.z -> Zarith_shim.z -> bool -> cval
    -> cval **)

let api_cv_cast_int_to_int_v2 =
  cv_cast_int_to_int_v2

(** val api_cv_reinterpret_as_int_v2 :
    Zarith_shim.z -> origin -> Zarith_shim.z -> Zarith_shim.z -> bool -> cval
    -> cval **)

let api_cv_reinterpret_as_int_v2 =
  cv_reinterpret_as_int_v2

(** val api_cv_add_untyped_v2 :
    Zarith_shim.z -> origin -> Zarith_shim.z -> cval -> cval -> cval **)

let api_cv_add_untyped_v2 =
  cv_add_untyped_v2

(** val api_cv_add_untyped_under :
    Zarith_shim.z -> Zarith_shim.z -> cval -> cval -> cval **)

let api_cv_add_untyped_under =
  cv_add_untyped_under

(** val api_cv_sub_untyped_pointwise_v2 :
    Zarith_shim.z -> cval -> cval -> ival **)

let api_cv_sub_untyped_pointwise_v2 =
  cv_sub_untyped_pointwise_v2

(** val api_cv_bitwise_or_v2 :
    Zarith_shim.z -> origin -> cval -> cval -> cval **)

let api_cv_bitwise_or_v2 =
  cv_bitwise_or_v2

(** val api_cv_bitwise_and_v2 :
    Zarith_shim.z -> origin -> cval -> cval -> cval **)

let api_cv_bitwise_and_v2 =
  cv_bitwise_and_v2

(** val api_cv_bitwise_xor_v2 :
    Zarith_shim.z -> origin -> cval -> cval -> cval **)

let api_cv_bitwise_xor_v2 =
  cv_bitwise_xor_v2

(** val api_cv_extract_bits_v2 :
    Zarith_shim.z -> origin -> bool -> Zarith_shim.z -> Zarith_shim.z ->
    Zarith_shim.z -> Zarith_shim.z -> cval -> bool * cval **)

let api_cv_extract_bits_v2 =
  cv_extract_bits_v2

(** val api_cv_shift_bits_v2 :
    Zarith_shim.z -> origin -> Zarith_shim.z -> Zarith_shim.z -> cval -> cval **)

let api_cv_shift_bits_v2 =
  cv_shift_bits_v2

(** val api_cv_merge_distinct_bits_v2 :
    Zarith_shim.z -> origin -> bool -> cval -> cval -> cval **)

let api_cv_merge_distinct_bits_v2 =
  cv_merge_distinct_bits_v2

(** val api_cv_all_values_v2 :
    Zarith_shim.z -> Zarith_shim.z -> cval -> bool **)

let api_cv_all_values_v2 =
  cv_all_values_v2

(** val api_cv_anisotropic_cast_v2 :
    Zarith_shim.z -> Zarith_shim.z -> cval -> cval **)

let api_cv_anisotropic_cast_v2 =
  cv_anisotropic_cast_v2
