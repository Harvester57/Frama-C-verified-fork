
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



(** val mul : int -> int -> int **)

let rec mul n m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> 0)
    (fun p -> (+) m (mul p m))
    n

(** val sub : int -> int -> int **)

let rec sub n m =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> n)
    (fun k ->
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> n)
      (fun l -> sub k l)
      m)
    n

module Nat =
 struct
  (** val add : int -> int -> int **)

  let rec add n m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> m)
      (fun p -> Stdlib.succ (add p m))
      n

  (** val mul : int -> int -> int **)

  let rec mul n m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> 0)
      (fun p -> add m (mul p m))
      n

  (** val leb : int -> int -> bool **)

  let rec leb n m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> true)
      (fun n' ->
      (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
        (fun _ -> false)
        (fun m' -> leb n' m')
        m)
      n

  (** val ltb : int -> int -> bool **)

  let ltb n m =
    leb (Stdlib.succ n) m

  (** val pow : int -> int -> int **)

  let rec pow n m =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Stdlib.succ 0)
      (fun m0 -> mul n (pow n m0))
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

  let rec of_succ_nat n =
    (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
      (fun _ -> Zarith_shim.z_one)
      (fun x -> Zarith_shim.z_succ (of_succ_nat x))
      n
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

(** val repeat : 'a1 -> int -> 'a1 list **)

let rec repeat x n =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun k -> x :: (repeat x k))
    n

(** val firstn : int -> 'a1 list -> 'a1 list **)

let rec firstn n l =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> [])
    (fun n0 -> match l with
               | [] -> []
               | a :: l0 -> a :: (firstn n0 l0))
    n

(** val skipn : int -> 'a1 list -> 'a1 list **)

let rec skipn n l =
  (fun fO fS n -> if n = 0 then fO () else fS (n - 1))
    (fun _ -> l)
    (fun n0 -> match l with
               | [] -> []
               | _ :: l0 -> skipn n0 l0)
    n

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

type flt = float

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



type fval =
| FNaN
| FItv of flt * flt * bool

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

(** val join : itv -> itv -> itv **)

let join t1 t2 =
  let m =
    Zarith_shim.z_gcd (Zarith_shim.z_gcd t1.modu t2.modu)
      (Zarith_shim.z_abs (Zarith_shim.z_sub t1.rem t2.rem))
  in
  let r = Zarith_shim.z_fmod t1.rem m in
  let mn = min_min t1.min t2.min in
  let mx = max_max t1.max t2.max in { min = mn; max = mx; rem = r; modu = m }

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

(** val sorted_mem_b : Zarith_shim.z -> Zarith_shim.z list -> bool **)

let rec sorted_mem_b x = function
| [] -> false
| y :: ys ->
  if Zarith_shim.z_eqb x y
  then true
  else if Zarith_shim.z_ltb x y then false else sorted_mem_b x ys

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

(** val bs_singleton : base_id -> base_set **)

let bs_singleton b =
  if Zarith_shim.z_ltb Zarith_shim.z_zero b then BSFin (b :: []) else BSFin []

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

(** val list_last_Z : Zarith_shim.z -> Zarith_shim.z list -> Zarith_shim.z **)

let rec list_last_Z d = function
| [] -> d
| x :: xs -> list_last_Z x xs

(** val int_set_to_itv : int_set -> itv **)

let int_set_to_itv = function
| [] -> top
| x :: xs -> inject_range (Some x) (Some (list_last_Z x xs))

(** val cv_bottom : cval **)

let cv_bottom =
  CVMap []

(** val cv_top : cval **)

let cv_top =
  CVTop (BSTop, Zarith_shim.z_zero)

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

(** val sc_default : Zarith_shim.z **)

let sc_default =
  default_small_cardinal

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

(** val status_eqb : alarm_status -> alarm_status -> bool **)

let status_eqb s t =
  match s with
  | STTrue -> (match t with
               | STTrue -> true
               | _ -> false)
  | STFalse -> (match t with
                | STFalse -> true
                | _ -> false)
  | STUnknown -> (match t with
                  | STUnknown -> true
                  | _ -> false)

(** val as_status_join : alarm_status -> alarm_status -> alarm_status **)

let as_status_join s t =
  match s with
  | STTrue -> (match t with
               | STTrue -> STTrue
               | _ -> STUnknown)
  | STFalse -> (match t with
                | STTrue -> STUnknown
                | x -> x)
  | STUnknown -> STUnknown

(** val as_none : alarmset **)

let as_none =
  ASJust []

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

(** val al1 : alarm_kind -> Zarith_shim.z -> alarm_status -> alarmset **)

let al1 k site s =
  as_singleton s (alarm_key k site)

(** val split_int_set : int_set -> (int_set * int_set) option **)

let split_int_set s =
  if Nat.leb (length s) (Stdlib.succ 0)
  then None
  else Some ((firstn (Nat.div (length s) (Stdlib.succ (Stdlib.succ 0))) s),
         (skipn (Nat.div (length s) (Stdlib.succ (Stdlib.succ 0))) s))

(** val split_itv : itv -> (itv * itv) option **)

let split_itv t =
  let r = t.rem in
  let m = t.modu in
  (match t.min with
   | Some a ->
     (match t.max with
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
     (match t.max with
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
| ITop t ->
  (match split_itv t with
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
  let res = split_env_list_raw vs in
  if Nat.leb (length res) (Stdlib.succ 0) then None else Some res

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
| ITop t ->
  (match t.min with
   | Some a ->
     (match t.max with
      | Some b ->
        let m = t.modu in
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

(** val join_hyps : Zarith_shim.z -> cval list -> cval list -> cval list **)

let rec join_hyps sc h1 h2 =
  match h1 with
  | [] -> []
  | v1 :: r1 ->
    (match h2 with
     | [] -> []
     | v2 :: r2 -> (cv_join sc v1 v2) :: (join_hyps sc r1 r2))

(** val bottom_hyps : int -> cval list **)

let bottom_hyps n =
  repeat cv_bottom n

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

let flatten_disjuncts sc n ds =
  fold_left (flatten_step sc) ds { sd_hyps = (bottom_hyps n); sd_val =
    cv_bottom; sd_alarms = as_none }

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
| ITop t -> mem Zarith_shim.z_zero t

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

(** val subdiv_cv_contains_zero : cval -> bool **)

let subdiv_cv_contains_zero = function
| CVTop (_, _) -> true
| CVMap m ->
  (match map_lookup base_null m with
   | Some iv -> iv_contains_zero iv
   | None -> false)

(** val subdiv_cv_contains_non_zero : cval -> bool **)

let subdiv_cv_contains_non_zero = function
| CVTop (_, _) -> true
| CVMap m ->
  existsb (fun kv ->
    if Zarith_shim.z_eqb (fst kv) base_null
    then iv_contains_non_zero (snd kv)
    else true) m

(** val cond_may_hold_cval : bool -> cval -> bool **)

let cond_may_hold_cval positive0 v =
  if positive0
  then subdiv_cv_contains_non_zero v
  else subdiv_cv_contains_zero v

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

(** val api_flatten_disjuncts :
    int -> subdiv_disjunct list -> subdiv_disjunct **)

let api_flatten_disjuncts n ds =
  flatten_disjuncts subdiv_sc n ds

(** val api_cv_contains_non_zero : cval -> bool **)

let api_cv_contains_non_zero =
  subdiv_cv_contains_non_zero

(** val api_cond_may_hold_cval : bool -> cval -> bool **)

let api_cond_may_hold_cval =
  cond_may_hold_cval

(** val api_cv_range : Zarith_shim.z -> Zarith_shim.z -> cval **)

let api_cv_range lo hi =
  if Zarith_shim.z_leb lo hi
  then CVMap ((base_null, (ITop (inject_range (Some lo) (Some hi)))) :: [])
  else cv_bottom

(** val api_cv_f64_range : flt -> flt -> bool -> cval **)

let api_cv_f64_range lo hi has_nan =
  if (||)
       ((fun _ _ -> Float_shim.f_is_nan) (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) lo)
       ((fun _ _ -> Float_shim.f_is_nan) (Zarith_shim.z_2p1 (Zarith_shim.z_2p
         (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
         Zarith_shim.z_one))))) (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) hi)
  then cv_bottom
  else if flt_leb (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p1
            (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one)))))
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p Zarith_shim.z_one)))))))))) lo hi
       then cv_inject_float64 (FItv (lo, hi, has_nan))
       else cv_bottom

(** val api_cv_f32_range : flt -> flt -> bool -> cval **)

let api_cv_f32_range lo hi has_nan =
  if (||)
       ((fun _ _ -> Float_shim.f_is_nan) (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))))) lo)
       ((fun _ _ -> Float_shim.f_is_nan) (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p1 Zarith_shim.z_one))))
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
         (Zarith_shim.z_2p Zarith_shim.z_one))))))) hi)
  then cv_bottom
  else if flt_leb (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p1 Zarith_shim.z_one)))) (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            (Zarith_shim.z_2p (Zarith_shim.z_2p (Zarith_shim.z_2p
            Zarith_shim.z_one))))))) lo hi
       then cv_inject_float32 (FItv (lo, hi, has_nan))
       else cv_bottom

(** val api_disjunct_alarms : subdiv_disjunct -> alarmset **)

let api_disjunct_alarms d =
  d.sd_alarms

(** val api_disjunct_hyps : subdiv_disjunct -> cval list **)

let api_disjunct_hyps d =
  d.sd_hyps

(** val api_exported_ops : Zarith_shim.z **)

let api_exported_ops =
  (Zarith_shim.z_2p (Zarith_shim.z_2p1 (Zarith_shim.z_2p (Zarith_shim.z_2p
    (Zarith_shim.z_2p Zarith_shim.z_one)))))
